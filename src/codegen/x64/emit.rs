//! Instruction selection from register-allocated [`ir`](crate::codegen::ir) to x86-64.
//!
//! Each function's vregs are assigned by [`linear_scan`] to [`CALLEE_SAVED`] or [`CALLER_SAVED`]
//! registers, or to spill slots below the saved registers in its frame. `rax`, `rcx`, `rdx`, and `xmm0` to `xmm2` are
//! never allocated: instructions use them as scratch, such as `rdx:rax` for `idiv`, and an operand
//! that is in memory or too wide for an immediate is loaded into one first. For example,
//! `v2 = add v0, v1` with `v0` in `rbx`, `v1` in `r12`, and `v2` in `r13` becomes
//! `mov r13, rbx` then `add r13, r12`.

use super::{ARG_REGS, X64Generator};
use crate::codegen::context::{
    FALLIBLE_ROUTINES, REDUCE_PIO2, function_label, function_static, global_label, variant_label,
};
use crate::codegen::ir::opt::never_negative;
use crate::codegen::ir::{
    BinOp, BlockId, Callee, Cond, EarlyReturn, FIELDS_OFFSET, Function, Inst, Kernel, Operand,
    RcKind, Rounding, Terminator, VReg, variable_of,
};
use crate::codegen::regalloc::{Location, allocate, parallel_moves};
use crate::codegen::thread_block::{CALL_DEPTH, PROBE_FRAME, PROBE_STEP, STACK_SIZE};
use crate::codegen::{AssemblyGenerator, magic_signed};
use crate::stdlib::{INDEX_RANGE, MAX_CALL_DEPTH};
use std::collections::{HashMap, HashSet};
use std::fmt;

/// Registers that calls preserve, which are the only ones that can hold a value across a call.
const CALLEE_SAVED: [&str; 5] = ["rbx", "r12", "r13", "r14", "r15"];

/// Registers that calls clobber, which hold values that do not live across one.
const CALLER_SAVED: [&str; 6] = ["rsi", "rdi", "r8", "r9", "r10", "r11"];

/// The vector registers that can hold a float that crosses no call, all of which calls clobber.
/// `xmm0` to `xmm2` are scratch, and a packed loop takes these for itself.
const VECTOR: [&str; 13] = [
    "xmm3", "xmm4", "xmm5", "xmm6", "xmm7", "xmm8", "xmm9", "xmm10", "xmm11", "xmm12", "xmm13",
    "xmm14", "xmm15",
];

/// The registers a stone function returns its first values in. A tuple's values past these go in
/// an area the caller reserves just above the arguments it passes on the stack, so the callee
/// writes result `j` at `[rbp + 16 + 8 * (stack arguments + j - 3)]`. None of them is ever
/// allocated, so moving them into their destinations cannot overwrite one another.
const RESULT_REGS: [&str; 3] = ["rax", "rdx", "rcx"];

/// The registers that hold the ints a runtime error's message is filled with when code jumps to
/// a failure whose message has holes, such as the index and the length of
/// `list index out of range (index {}, length {})`. They are never allocated.
pub(super) const FAIL_VALUES: [&str; 2] = ["rcx", "rdx"];

/// Where a value is while generating code: a general register, a vector register holding a
/// float's bits, a slot in the frame, or an immediate.
///
/// Its `Display` is the operand text, such as `rbx`, `xmm3`, `QWORD PTR [rbp - 16]`, or `42`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Value {
    Reg(&'static str),
    Xmm(&'static str),
    /// A spill slot at `[rbp - offset]`.
    Stack(i32),
    Imm(i64),
}

impl fmt::Display for Value {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Value::Reg(reg) | Value::Xmm(reg) => write!(f, "{reg}"),
            Value::Stack(offset) => write!(f, "QWORD PTR [rbp - {offset}]"),
            Value::Imm(n) => write!(f, "{n}"),
        }
    }
}

/// The vector registers, by number.
const XMM: [&str; 16] = [
    "xmm0", "xmm1", "xmm2", "xmm3", "xmm4", "xmm5", "xmm6", "xmm7", "xmm8", "xmm9", "xmm10",
    "xmm11", "xmm12", "xmm13", "xmm14", "xmm15",
];

/// The 256-bit vector registers, by number, which share their low halves with [`XMM`].
const YMM: [&str; 16] = [
    "ymm0", "ymm1", "ymm2", "ymm3", "ymm4", "ymm5", "ymm6", "ymm7", "ymm8", "ymm9", "ymm10",
    "ymm11", "ymm12", "ymm13", "ymm14", "ymm15",
];

/// The 512-bit vector registers below 16, by number, which share their low halves with [`YMM`].
const ZMM: [&str; 16] = [
    "zmm0", "zmm1", "zmm2", "zmm3", "zmm4", "zmm5", "zmm6", "zmm7", "zmm8", "zmm9", "zmm10",
    "zmm11", "zmm12", "zmm13", "zmm14", "zmm15",
];

/// Returns the `xmm` register that is the low part of `reg`, such as `xmm3` for `ymm3` or
/// `zmm3` (and `xmm3` itself).
fn low_half(reg: &str) -> &'static str {
    XMM[reg[3..].parse::<usize>().unwrap_or_default()]
}

/// Returns the 32-bit name of the general register `reg`, such as `ebx` for `rbx` or `r12d` for
/// `r12`, whose writes clear the upper half.
fn dword_reg(reg: &str) -> String {
    if reg[1..].starts_with(|c: char| c.is_ascii_digit()) {
        format!("{reg}d")
    } else {
        format!("e{}", &reg[1..])
    }
}

/// Returns the name of the low byte of the general register `reg`, such as `bl` for `rbx`, `sil`
/// for `rsi`, or `r12b` for `r12`.
fn byte_reg(reg: &str) -> String {
    if reg[1..].starts_with(|c: char| c.is_ascii_digit()) {
        return format!("{reg}b");
    }
    match reg {
        "rsi" => "sil".to_string(),
        "rdi" => "dil".to_string(),
        "rsp" => "spl".to_string(),
        "rbp" => "bpl".to_string(),
        _ => format!("{}l", &reg[1..2]),
    }
}

/// The vector instructions a packed loop uses, the widest the target's level allows.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Vectors {
    /// SSE2, two elements at a time in `xmm` registers, on every x86-64 processor.
    Sse2,
    /// AVX2, four at a time in `ymm` registers, from `v3`.
    Avx2,
    /// AVX-512, eight at a time in `zmm` registers with opmasks, from `v4`.
    Avx512,
}

impl Vectors {
    /// Returns how many elements one register holds, such as 4 for AVX2.
    fn lanes(self) -> usize {
        match self {
            Vectors::Sse2 => 2,
            Vectors::Avx2 => 4,
            Vectors::Avx512 => 8,
        }
    }

    /// Returns the registers of this width, by number.
    fn registers(self) -> [&'static str; 16] {
        match self {
            Vectors::Sse2 => XMM,
            Vectors::Avx2 => YMM,
            Vectors::Avx512 => ZMM,
        }
    }
}

/// The registers of a packed loop while it is emitted.
struct Packing {
    /// The vector registers holding nothing, taken from the end.
    free: Vec<&'static str>,
    /// Each number in the kernel and the register holding it in every element.
    numbers: Vec<(Operand, &'static str)>,
    /// The register holding the sign bit in every element, for negating floats.
    sign: Option<&'static str>,
    float: bool,
    vectors: Vectors,
    /// The opmask register that selects the last elements, while an AVX-512 loop's tail is
    /// emitted.
    tail: Option<&'static str>,
    /// The label after the loop.
    stop: String,
}

impl Packing {
    fn take(&mut self) -> Result<&'static str, String> {
        self.free
            .pop()
            .ok_or_else(|| "packed arithmetic needs too many registers".to_string())
    }

    fn give(&mut self, reg: &'static str) {
        self.free.push(reg);
    }
}

/// Adds every number in `kernel` to `out`, left to right.
fn number_operands(kernel: &Kernel, out: &mut Vec<Operand>) {
    match kernel {
        Kernel::Number(value) => out.push(*value),
        Kernel::Element(_) => {}
        Kernel::Binary(_, lhs, rhs) => {
            number_operands(lhs, out);
            number_operands(rhs, out);
        }
        Kernel::Neg(operand) => number_operands(operand, out),
    }
}

/// Returns whether `kernel` negates anything.
fn has_neg(kernel: &Kernel) -> bool {
    match kernel {
        Kernel::Number(_) | Kernel::Element(_) => false,
        Kernel::Binary(_, lhs, rhs) => has_neg(lhs) || has_neg(rhs),
        Kernel::Neg(_) => true,
    }
}

/// Returns whether `n` fits the sign-extended 32-bit immediate most instructions take.
fn fits_i32(n: i64) -> bool {
    i32::try_from(n).is_ok()
}

/// The suffix of the conditional jump or `set` instruction for a signed int comparison.
///
/// For example, `cc(Cond::Le)` is `"le"`, as in `jle` and `setle`.
fn cc(cond: Cond) -> &'static str {
    match cond {
        Cond::Eq => "e",
        Cond::Ne => "ne",
        Cond::Lt => "l",
        Cond::Le => "le",
        Cond::Gt => "g",
        Cond::Ge => "ge",
    }
}

/// A function being emitted: where each vreg lives, and its labels.
struct Frame {
    locations: HashMap<VReg, Location<&'static str>>,
    saved: usize,
    blocks: Vec<String>,
    epilogue: String,
    is_main: bool,
    /// How many parameters arrive on the stack, above which the caller reserves room for the
    /// results past [`RESULT_REGS`].
    stack_params: usize,
    /// How far below `rbp` the room for values made in the frame starts (see
    /// [`Inst::StackEnum`]), under the saved registers and the spill slots.
    room: i64,
    /// The vregs that never hold an index counted from the end (see [`never_negative`]).
    natural: HashSet<VReg>,
}

impl Frame {
    fn value(&self, operand: Operand) -> Result<Value, String> {
        match operand {
            Operand::Imm(n) => Ok(Value::Imm(n)),
            Operand::Reg(reg) => match self.locations.get(&reg) {
                Some(Location::Reg(name)) if name.starts_with("xmm") => Ok(Value::Xmm(name)),
                Some(Location::Reg(name)) => Ok(Value::Reg(name)),
                Some(Location::Stack(slot)) => Ok(Value::Stack(8 * (self.saved + slot + 1) as i32)),
                None => Err(format!("{reg} was never allocated")),
            },
        }
    }

    fn reg(&self, reg: VReg) -> Result<Value, String> {
        self.value(Operand::Reg(reg))
    }

    /// Returns whether `index` is never an index counted from the end.
    fn natural(&self, index: Operand) -> bool {
        match index {
            Operand::Imm(n) => n >= 0,
            Operand::Reg(reg) => self.natural.contains(&reg),
        }
    }
}

impl X64Generator {
    /// Lowers the stack by `bytes`. In a threaded program, a frame of more than
    /// [`PROBE_FRAME`] bytes goes down a page at a time, touching each, so that it faults on the
    /// guard under its thread block rather than step over it onto the block.
    ///
    /// For example, 40,000 bytes in a threaded program are nine steps of `sub rsp, 4096` and
    /// `mov QWORD PTR [rsp], 0`, then `sub rsp, 3136`.
    pub(super) fn lower_stack(&mut self, bytes: i64) {
        let mut left = bytes;
        if self.ctx.threaded && bytes as u64 > PROBE_FRAME {
            let step = PROBE_STEP as i64;
            while left > step {
                self.emit(&format!("\tsub\trsp, {step}"));
                self.emit("\tmov\tQWORD PTR [rsp], 0");
                left -= step;
            }
        }
        self.emit(&format!("\tsub\trsp, {left}"));
    }

    /// Returns a label that stops the program with `message`, pointing at the instruction being
    /// emitted.
    fn fail_here(&mut self, message: &str) -> String {
        self.ctx.fail_at(message, self.span)
    }

    /// Allocates registers for `function` and emits it, from its label through its epilogue.
    pub(super) fn emit_function(&mut self, function: &Function) -> Result<(), String> {
        let (function, liveness, allocation) =
            allocate(function, &CALLEE_SAVED, &CALLER_SAVED, &VECTOR, &ARG_REGS);
        let function: &Function = &function;
        crate::debug!("{function}");
        crate::debug!("allocation: {:?}", allocation.locations);

        let saved = allocation.used_callee_saved.len();
        let locals = 8 * allocation.spill_slots as i64 + function.stack_room() as i64;
        let blocks = (0..function.blocks.len())
            .map(|_| self.ctx.new_label("block"))
            .collect();
        let frame = Frame {
            locations: allocation.locations,
            saved,
            room: 8 * saved as i64 + locals,
            blocks,
            epilogue: self.ctx.new_label("return"),
            is_main: function.name.is_none(),
            stack_params: function.params.len().saturating_sub(ARG_REGS.len()),
            natural: never_negative(function),
        };

        match &function.name {
            Some(name) if function.helper => self.emit(&format!("{name}:")),
            Some(name) => self.emit(&format!("{}:", function_label(name))),
            None => {
                self.emit("\t.globl\tmain");
                self.emit("main:");
            }
        }
        if let Some(early) = function.early_return() {
            self.early_return(function, &early);
        }
        self.emit("\tpush\trbp");
        self.emit("\tmov\trbp, rsp");
        if frame.is_main && self.ctx.walks_calls() {
            self.emit("\tmov\tQWORD PTR [rip + stone.main_frame], rbp");
        }
        if frame.is_main && self.ctx.uses(&["stone.args"]) {
            // argc is a C int, so only its low half is set
            self.emit("\tmov\tDWORD PTR [rip + stone.argc], edi");
            self.emit("\tmov\tQWORD PTR [rip + stone.argv], rsi");
        }
        if frame.is_main && self.ctx.needs_env() {
            self.emit("\tmov\tQWORD PTR [rip + stone.envp], rdx");
        }
        for reg in &allocation.used_callee_saved {
            self.emit(&format!("\tpush\t{reg}"));
        }
        if locals > 0 {
            self.lower_stack(locals);
        }

        if !frame.is_main && !function.helper {
            // the same limit as the interpreter, rather than overflowing the stack
            // each call checks the depth first, so the error points at the call
            if self.ctx.threaded {
                // the depth is the running thread's, at the bottom of its stack; rax is free
                self.emit("\tmov\trax, rsp");
                self.emit(&format!("\tand\trax, -{STACK_SIZE}"));
                self.emit(&format!("\tinc\tQWORD PTR [rax + {CALL_DEPTH}]"));
            } else {
                self.emit("\tinc\tQWORD PTR [rip + stone.call_depth]");
            }
        }

        // arguments arrive in ARG_REGS and, past the sixth, on the caller's stack
        let needed = |param: &VReg| liveness.live_at_entry[param.0 as usize];
        let mut moves = Vec::new();
        for (param, reg) in function.params.iter().zip(ARG_REGS) {
            if needed(param) {
                moves.push((frame.reg(*param)?, Value::Reg(reg)));
            }
        }
        for (dst, src) in parallel_moves(&moves, Value::Reg("rax")) {
            self.mov(dst, src);
        }
        let count = function.params.len();
        for (i, param) in function.params.iter().enumerate().skip(ARG_REGS.len()) {
            if needed(param) {
                let target = self.target(frame.reg(*param)?, None);
                let offset = 16 + 8 * (count - 1 - i);
                self.emit(&format!("\tmov\t{target}, QWORD PTR [rbp + {offset}]"));
                self.store(frame.reg(*param)?, target);
            }
        }

        for (i, block) in function.blocks.iter().enumerate() {
            self.emit(&format!("{}:", frame.blocks[i]));
            for (inst, origin) in block.insts.iter().zip(&block.spans) {
                self.span = origin.span;
                self.ctx.inlined = function.inlined_calls(*origin);
                self.emit_inst(&frame, inst)?;
            }
            self.span = block.term_span.span;
            self.ctx.inlined = function.inlined_calls(block.term_span);
            self.emit_terminator(&frame, &block.term, BlockId(i + 1))?;
        }
        self.ctx.inlined.clear();

        self.emit(&format!("{}:", frame.epilogue));
        if frame.is_main && self.ctx.counts_references {
            self.emit("\tcall\tstone.leak_check");
        }
        if !frame.is_main && !function.helper {
            if self.ctx.threaded {
                // the results are in rax, rdx, and rcx, and nothing is in r11
                self.emit("\tmov\tr11, rsp");
                self.emit(&format!("\tand\tr11, -{STACK_SIZE}"));
                self.emit(&format!("\tdec\tQWORD PTR [r11 + {CALL_DEPTH}]"));
            } else {
                self.emit("\tdec\tQWORD PTR [rip + stone.call_depth]");
            }
        }
        if allocation.used_callee_saved.is_empty() {
            self.emit("\tmov\trsp, rbp");
        } else {
            let saved = allocation.used_callee_saved.len();
            self.emit(&format!("\tlea\trsp, [rbp - {}]", 8 * saved));
            for reg in allocation.used_callee_saved.iter().rev() {
                self.emit(&format!("\tpop\t{reg}"));
            }
        }
        self.emit("\tpop\trbp");
        self.emit("\tret");
        Ok(())
    }

    /// Returns the register to compute a result for `dst` in: `dst` itself when it is a register
    /// that `avoid` does not need, and `rax` otherwise.
    fn target(&self, dst: Value, avoid: Option<Value>) -> &'static str {
        match dst {
            Value::Reg(reg) if avoid != Some(dst) => reg,
            _ => "rax",
        }
    }

    /// Emits a [`Inst::Packed`] loop, as wide as the target's level allows ([`Vectors`]): with
    /// SSE2, two elements at a time in `xmm3` to `xmm15`, which hold no vregs; at x86-64 `v3`
    /// and above with AVX2, four at a time in `ymm3` to `ymm15`; and at `v4` with AVX-512, eight
    /// at a time in `zmm3` to `zmm15`, then the last few under the opmask `k1`, so nothing is left
    /// for the single loop unless a zero divisor stopped it. `rcx` counts the elements done, `rdx`
    /// holds the number of whole groups' worth, and `rax` holds a pointer that was spilled. Each
    /// number is copied to every element of a register once, before the loop. An AVX loop ends
    /// with `vzeroupper`, since the rest of the program uses SSE instructions, which run slowly
    /// while the upper halves hold anything. Only AVX-512 multiplies ints (`vpmullq`), so below
    /// `v4` a kernel that does stops at once, leaving everything to the single loop.
    fn packed(
        &mut self,
        frame: &Frame,
        done: VReg,
        float: bool,
        kernel: &Kernel,
        out: Operand,
        len: Operand,
    ) -> Result<(), String> {
        let vectors = self.vectors();
        let done = frame.reg(done)?;
        if !float && kernel.multiplies() && vectors != Vectors::Avx512 {
            self.mov(done, Value::Imm(0));
            return Ok(());
        }
        let mut packing = Packing {
            free: (3..16).rev().map(|n| vectors.registers()[n]).collect(),
            numbers: Vec::new(),
            sign: None,
            float,
            vectors,
            tail: None,
            stop: self.ctx.new_label("packed_done"),
        };
        let mut numbers = Vec::new();
        number_operands(kernel, &mut numbers);
        for number in numbers {
            if packing.numbers.iter().any(|(n, _)| *n == number) {
                continue;
            }
            let reg = packing.take()?;
            let gpr = match frame.value(number)? {
                Value::Reg(gpr) => gpr,
                value => {
                    self.load("rax", value);
                    "rax"
                }
            };
            self.broadcast(vectors, reg, gpr);
            packing.numbers.push((number, reg));
        }
        if float && has_neg(kernel) {
            // flipping the sign bit of each element negates it
            let reg = packing.take()?;
            self.load("rax", Value::Imm(i64::MIN));
            self.broadcast(vectors, reg, "rax");
            packing.sign = Some(reg);
        }
        let step = vectors.lanes();
        let len = frame.value(len)?;
        let tail = self.ctx.new_label("packed_tail");
        self.load("rdx", len);
        self.emit(&format!("\tand\trdx, -{step}"));
        self.emit("\txor\tecx, ecx");
        self.emit("\ttest\trdx, rdx");
        let after = match vectors {
            Vectors::Avx512 => &tail,
            _ => &packing.stop,
        };
        self.emit(&format!("\tjz\t{after}"));
        let top = self.ctx.new_label("packed");
        self.emit(&format!("{top}:"));
        let (result, owned) = self.packed_node(frame, &mut packing, kernel)?;
        self.packed_store(frame, &packing, out, result)?;
        if owned {
            packing.give(result);
        }
        self.emit(&format!("\tadd\trcx, {step}"));
        self.emit("\tcmp\trcx, rdx");
        self.emit(&format!("\tjl\t{top}"));
        if vectors == Vectors::Avx512 {
            // the rest, fewer than a group, under a mask of as many low bits
            self.emit(&format!("{tail}:"));
            self.load("rdx", len);
            self.emit("\tsub\trdx, rcx");
            self.emit(&format!("\tjz\t{}", packing.stop));
            self.emit("\tmov\teax, -1");
            self.emit("\tbzhi\teax, eax, edx");
            self.emit("\tkmovb\tk1, eax");
            packing.tail = Some("k1");
            let (result, _) = self.packed_node(frame, &mut packing, kernel)?;
            self.packed_store(frame, &packing, out, result)?;
            self.emit("\tadd\trcx, rdx");
        }
        self.emit(&format!("{}:", packing.stop));
        if vectors != Vectors::Sse2 {
            self.emit("\tvzeroupper");
        }
        self.store(done, "rcx");
        Ok(())
    }

    /// Emits an [`Inst::IntSum`]: with SSE2, two slots at a time into `xmm0`; at x86-64 `v3` and
    /// above, four at a time into `ymm0` (AVX-512 too, since the loop waits on its loads, not its
    /// adds), then the halves added together. `rcx` counts the slots, `rdx` holds where the
    /// whole vectors end, and `rax` holds a pointer that was spilled and then the sum. Over a list
    /// of bytes (`bytes`), each vector is sixteen bytes, which `psadbw` against the zeros in
    /// `xmm2` adds into the two halves of `xmm1`, at every level.
    fn int_sum(
        &mut self,
        frame: &Frame,
        [sum, done]: [VReg; 2],
        data: Operand,
        from: Operand,
        to: Operand,
        bytes: bool,
    ) -> Result<(), String> {
        let (sum, done) = (frame.reg(sum)?, frame.reg(done)?);
        let (data, from, to) = (frame.value(data)?, frame.value(from)?, frame.value(to)?);
        let wide = self.vectors() != Vectors::Sse2 && !bytes;
        let lanes = match (bytes, wide) {
            (true, _) => 16,
            (false, true) => 4,
            (false, false) => 2,
        };
        let (top, end) = (self.ctx.new_label("sum"), self.ctx.new_label("sum_done"));
        self.load("rcx", from);
        self.load("rdx", to);
        self.emit(match wide {
            true => "\tvpxor\tymm0, ymm0, ymm0",
            false => "\tpxor\txmm0, xmm0",
        });
        // nothing when `to` is not past `from`, else whole vectors that leave at least one slot;
        // a count too large to be one wraps negative and adds nothing
        self.emit("\tcmp\trcx, rdx");
        self.emit(&format!("\tjge\t{end}"));
        self.emit("\tsub\trdx, rcx");
        self.emit("\tsub\trdx, 1");
        self.emit(&format!("\tand\trdx, -{lanes}"));
        self.emit(&format!("\tjle\t{end}"));
        self.emit("\tadd\trdx, rcx");
        let base = self.base(data, "rax");
        if bytes {
            self.emit("\tpxor\txmm2, xmm2");
        }
        self.emit(&format!("{top}:"));
        if bytes {
            self.emit(&format!("\tmovupd\txmm1, XMMWORD PTR [{base} + rcx]"));
            self.emit("\tpsadbw\txmm1, xmm2");
            self.emit("\tpaddq\txmm0, xmm1");
        } else if wide {
            self.emit(&format!("\tvmovupd\tymm1, YMMWORD PTR [{base} + rcx * 8]"));
            self.emit("\tvpaddq\tymm0, ymm0, ymm1");
        } else {
            self.emit(&format!("\tmovupd\txmm1, XMMWORD PTR [{base} + rcx * 8]"));
            self.emit("\tpaddq\txmm0, xmm1");
        }
        self.emit(&format!("\tadd\trcx, {lanes}"));
        self.emit("\tcmp\trcx, rdx");
        self.emit(&format!("\tjl\t{top}"));
        self.emit(&format!("{end}:"));
        if wide {
            self.emit("\tvextracti128\txmm1, ymm0, 1");
            self.emit("\tvpaddq\txmm0, xmm0, xmm1");
            self.emit("\tvzeroupper");
        }
        self.emit("\tmovapd\txmm1, xmm0");
        self.emit("\tunpckhpd\txmm1, xmm1");
        self.emit("\tpaddq\txmm0, xmm1");
        self.emit("\tmovq\trax, xmm0");
        self.store(sum, "rax");
        self.store(done, "rcx");
        Ok(())
    }

    /// Copies the low element of the vector register `reg` from the general register `gpr` to
    /// every element of `reg`.
    fn broadcast(&mut self, vectors: Vectors, reg: &'static str, gpr: &str) {
        let low = low_half(reg);
        match vectors {
            Vectors::Sse2 => {
                self.emit(&format!("\tmovq\t{low}, {gpr}"));
                self.emit(&format!("\tpunpcklqdq\t{reg}, {reg}"));
            }
            Vectors::Avx2 => {
                self.emit(&format!("\tmovq\t{low}, {gpr}"));
                self.emit(&format!("\tvpbroadcastq\t{reg}, {low}"));
            }
            Vectors::Avx512 => self.emit(&format!("\tvpbroadcastq\t{reg}, {gpr}")),
        }
    }

    /// Stores the group of results in `result` at the elements `rcx` counts to of `out`, only
    /// those the tail's mask selects if the tail is being emitted.
    fn packed_store(
        &mut self,
        frame: &Frame,
        packing: &Packing,
        out: Operand,
        result: &str,
    ) -> Result<(), String> {
        let base = self.base(frame.value(out)?, "rax");
        let mask = packing.tail.map(|k| format!("{{{k}}}")).unwrap_or_default();
        let line = match packing.vectors {
            Vectors::Sse2 => format!("\tmovupd\tXMMWORD PTR [{base} + rcx * 8], {result}"),
            Vectors::Avx2 => format!("\tvmovupd\tYMMWORD PTR [{base} + rcx * 8], {result}"),
            Vectors::Avx512 => {
                format!("\tvmovupd\tZMMWORD PTR [{base} + rcx * 8]{mask}, {result}")
            }
        };
        self.emit(&line);
        Ok(())
    }

    /// Emits the instructions for one node of a packed kernel inside the loop, returning the
    /// register holding its results and whether the node owns that register, which a broadcast
    /// number does not.
    fn packed_node(
        &mut self,
        frame: &Frame,
        packing: &mut Packing,
        node: &Kernel,
    ) -> Result<(&'static str, bool), String> {
        match node {
            Kernel::Number(value) => {
                let reg = packing
                    .numbers
                    .iter()
                    .find(|(n, _)| n == value)
                    .map(|(_, reg)| *reg)
                    .ok_or("a packed number was not broadcast")?;
                Ok((reg, false))
            }
            Kernel::Element(data) => {
                let reg = packing.take()?;
                let base = self.base(frame.value(*data)?, "rax");
                let line = match (packing.vectors, packing.tail) {
                    (Vectors::Sse2, _) => {
                        format!("\tmovupd\t{reg}, XMMWORD PTR [{base} + rcx * 8]")
                    }
                    (Vectors::Avx2, _) => {
                        format!("\tvmovupd\t{reg}, YMMWORD PTR [{base} + rcx * 8]")
                    }
                    // the elements past the end are never read, so they cannot fault
                    (Vectors::Avx512, Some(k)) => {
                        format!("\tvmovupd\t{reg}{{{k}}}{{z}}, ZMMWORD PTR [{base} + rcx * 8]")
                    }
                    (Vectors::Avx512, None) => {
                        format!("\tvmovupd\t{reg}, ZMMWORD PTR [{base} + rcx * 8]")
                    }
                };
                self.emit(&line);
                Ok((reg, true))
            }
            Kernel::Binary(..) | Kernel::Neg(_) if packing.vectors != Vectors::Sse2 => {
                self.packed_operation(frame, packing, node)
            }
            Kernel::Binary(op, lhs, rhs) => {
                let (lhs, lhs_owned) = self.packed_node(frame, packing, lhs)?;
                let (rhs, rhs_owned) = self.packed_node(frame, packing, rhs)?;
                let dst = if lhs_owned {
                    lhs
                } else {
                    let reg = packing.take()?;
                    self.emit(&format!("\tmovapd\t{reg}, {lhs}"));
                    reg
                };
                let mnemonic = match (op, packing.float) {
                    (BinOp::Add, true) => "addpd",
                    (BinOp::Sub, true) => "subpd",
                    (BinOp::Mul, true) => "mulpd",
                    (BinOp::Div, true) => {
                        // stop before a pair with a zero divisor, for the single loop to report
                        let zero = packing.take()?;
                        self.emit(&format!("\txorpd\t{zero}, {zero}"));
                        self.emit(&format!("\tcmppd\t{zero}, {rhs}, 0"));
                        self.emit(&format!("\tmovmskpd\teax, {zero}"));
                        self.emit("\ttest\teax, eax");
                        self.emit(&format!("\tjnz\t{}", packing.stop));
                        packing.give(zero);
                        "divpd"
                    }
                    (BinOp::Add, false) => "paddq",
                    (BinOp::Sub, false) => "psubq",
                    (BinOp::And, false) => "pand",
                    (BinOp::Or, false) => "por",
                    (BinOp::Xor, false) => "pxor",
                    _ => return Err(format!("{op:?} cannot be packed")),
                };
                self.emit(&format!("\t{mnemonic}\t{dst}, {rhs}"));
                if rhs_owned {
                    packing.give(rhs);
                }
                Ok((dst, true))
            }
            Kernel::Neg(operand) => {
                let (src, owned) = self.packed_node(frame, packing, operand)?;
                if packing.float {
                    let sign = packing.sign.ok_or("a packed negation has no sign mask")?;
                    let dst = if owned {
                        src
                    } else {
                        let reg = packing.take()?;
                        self.emit(&format!("\tmovapd\t{reg}, {src}"));
                        reg
                    };
                    self.emit(&format!("\txorpd\t{dst}, {sign}"));
                    Ok((dst, true))
                } else {
                    // 0 - x
                    let dst = packing.take()?;
                    self.emit(&format!("\tpxor\t{dst}, {dst}"));
                    self.emit(&format!("\tpsubq\t{dst}, {src}"));
                    if owned {
                        packing.give(src);
                    }
                    Ok((dst, true))
                }
            }
        }
    }

    /// Emits an operation of an AVX2 or AVX-512 kernel, as [`Self::packed_node`] does, with
    /// three-operand instructions that write their result over an operand the node owns, so
    /// nothing is copied.
    fn packed_operation(
        &mut self,
        frame: &Frame,
        packing: &mut Packing,
        node: &Kernel,
    ) -> Result<(&'static str, bool), String> {
        let avx512 = packing.vectors == Vectors::Avx512;
        // zeroing a zmm register takes AVX-512's own form, which ymm registers do not have
        let zero_with = if avx512 { "vpxorq" } else { "vpxor" };
        match node {
            Kernel::Binary(op, lhs, rhs) => {
                let (lhs, lhs_owned) = self.packed_node(frame, packing, lhs)?;
                let (rhs, rhs_owned) = self.packed_node(frame, packing, rhs)?;
                let mnemonic = match (op, packing.float) {
                    (BinOp::Add, true) => "vaddpd",
                    (BinOp::Sub, true) => "vsubpd",
                    (BinOp::Mul, true) => "vmulpd",
                    (BinOp::Div, true) => {
                        // stop before a group with a zero divisor, for the single loop to report
                        let zero = packing.take()?;
                        self.emit(&format!("\t{zero_with}\t{zero}, {zero}, {zero}"));
                        if avx512 {
                            let mask = packing.tail.map(|k| format!("{{{k}}}")).unwrap_or_default();
                            self.emit(&format!("\tvcmppd\tk2{mask}, {zero}, {rhs}, 0"));
                            self.emit("\tkortestb\tk2, k2");
                        } else {
                            self.emit(&format!("\tvcmppd\t{zero}, {zero}, {rhs}, 0"));
                            self.emit(&format!("\tvmovmskpd\teax, {zero}"));
                            self.emit("\ttest\teax, eax");
                        }
                        self.emit(&format!("\tjnz\t{}", packing.stop));
                        packing.give(zero);
                        "vdivpd"
                    }
                    (BinOp::Add, false) => "vpaddq",
                    (BinOp::Sub, false) => "vpsubq",
                    (BinOp::Mul, false) if avx512 => "vpmullq",
                    (BinOp::And, false) if avx512 => "vpandq",
                    (BinOp::Or, false) if avx512 => "vporq",
                    (BinOp::Xor, false) if avx512 => "vpxorq",
                    (BinOp::And, false) => "vpand",
                    (BinOp::Or, false) => "vpor",
                    (BinOp::Xor, false) => "vpxor",
                    _ => return Err(format!("{op:?} cannot be packed")),
                };
                let dst = match (lhs_owned, rhs_owned) {
                    (true, _) => lhs,
                    (false, true) => rhs,
                    (false, false) => packing.take()?,
                };
                self.emit(&format!("\t{mnemonic}\t{dst}, {lhs}, {rhs}"));
                if lhs_owned && rhs_owned {
                    packing.give(rhs);
                }
                Ok((dst, true))
            }
            Kernel::Neg(operand) => {
                let (src, owned) = self.packed_node(frame, packing, operand)?;
                if packing.float {
                    let sign = packing.sign.ok_or("a packed negation has no sign mask")?;
                    let dst = if owned { src } else { packing.take()? };
                    self.emit(&format!("\tvxorpd\t{dst}, {src}, {sign}"));
                    Ok((dst, true))
                } else {
                    // 0 - x
                    let zero = packing.take()?;
                    self.emit(&format!("\t{zero_with}\t{zero}, {zero}, {zero}"));
                    let dst = if owned { src } else { zero };
                    self.emit(&format!("\tvpsubq\t{dst}, {zero}, {src}"));
                    if owned {
                        packing.give(zero);
                    }
                    Ok((dst, true))
                }
            }
            Kernel::Number(_) | Kernel::Element(_) => self.packed_node(frame, packing, node),
        }
    }

    /// Moves `src` into `dst`, going through `rax` when both are in memory or the immediate is too
    /// wide to store directly.
    fn mov(&mut self, dst: Value, src: Value) {
        if dst == src {
            return;
        }
        match (dst, src) {
            (Value::Xmm(to), Value::Xmm(from)) => self.emit(&format!("\tmovapd\t{to}, {from}")),
            (Value::Xmm(to), Value::Imm(0)) => self.emit(&format!("\txorpd\t{to}, {to}")),
            // a float constant, read from .rodata
            (Value::Xmm(to), Value::Imm(n)) => {
                let constant = self.ctx.float_constant(n);
                self.emit(&format!("\tmovsd\t{to}, QWORD PTR [rip + {constant}]"));
            }
            (Value::Xmm(to), _) => self.emit(&format!("\tmovq\t{to}, {src}")),
            (_, Value::Xmm(from)) => self.emit(&format!("\tmovq\t{dst}, {from}")),
            (Value::Reg(reg), _) => self.emit(&format!("\tmov\t{reg}, {src}")),
            (_, Value::Reg(_)) => self.emit(&format!("\tmov\t{dst}, {src}")),
            (_, Value::Imm(n)) if fits_i32(n) => self.emit(&format!("\tmov\t{dst}, {n}")),
            _ => {
                self.emit(&format!("\tmov\trax, {src}"));
                self.emit(&format!("\tmov\t{dst}, rax"));
            }
        }
    }

    /// Loads `src` into register `reg`, unless it is already there.
    fn load(&mut self, reg: &'static str, src: Value) {
        self.mov(Value::Reg(reg), src);
    }

    /// Stores register `reg` into `dst`, unless `dst` is that register.
    fn store(&mut self, dst: Value, reg: &'static str) {
        self.mov(dst, Value::Reg(reg));
    }

    /// Returns `value` as the source operand of an arithmetic or compare instruction, which takes
    /// a register, memory, or a 32-bit immediate, loading a wider immediate into `scratch` first.
    fn source(&mut self, value: Value, scratch: &'static str) -> String {
        match value {
            Value::Xmm(_) => {
                self.load(scratch, value);
                scratch.to_string()
            }
            Value::Imm(n) if !fits_i32(n) => {
                self.load(scratch, value);
                scratch.to_string()
            }
            _ => value.to_string(),
        }
    }

    /// Returns a register holding the list pointer `list`, loading it into `scratch` if needed.
    fn base(&mut self, list: Value, scratch: &'static str) -> &'static str {
        match list {
            Value::Reg(reg) => reg,
            _ => {
                self.load(scratch, list);
                scratch
            }
        }
    }

    /// Moves a float's bits from `value` into an `xmm` register.
    fn load_xmm(&mut self, xmm: &str, value: Value) {
        match value {
            Value::Xmm(from) if from == xmm => {}
            Value::Xmm(from) => self.emit(&format!("\tmovapd\t{xmm}, {from}")),
            // 0.0 is all zero bits, and any other constant is read from .rodata
            Value::Imm(0) => self.emit(&format!("\txorpd\t{xmm}, {xmm}")),
            Value::Imm(bits) => {
                let constant = self.ctx.float_constant(bits);
                self.emit(&format!("\tmovsd\t{xmm}, QWORD PTR [rip + {constant}]"));
            }
            _ => self.emit(&format!("\tmovq\t{xmm}, {value}")),
        }
    }

    /// Moves a float's bits from the `xmm` register `xmm` to `dst`.
    fn store_xmm(&mut self, dst: Value, xmm: &str) {
        match dst {
            Value::Xmm(to) if to == xmm => {}
            Value::Xmm(to) => self.emit(&format!("\tmovapd\t{to}, {xmm}")),
            _ => self.emit(&format!("\tmovq\t{dst}, {xmm}")),
        }
    }

    /// Returns `value` as the source operand of a scalar SSE instruction, which takes a vector
    /// register or memory, moving a float in a general register or an immediate into `scratch`.
    fn float_source(&mut self, value: Value, scratch: &'static str) -> String {
        match value {
            Value::Xmm(_) | Value::Stack(_) => value.to_string(),
            // a constant other than 0.0 is read from .rodata
            Value::Imm(bits) if bits != 0 => {
                format!("QWORD PTR [rip + {}]", self.ctx.float_constant(bits))
            }
            _ => {
                self.load_xmm(scratch, value);
                scratch.to_string()
            }
        }
    }

    /// Emits `cmp lhs, rhs` for an int comparison, loading `lhs` into `rax` when `cmp` cannot
    /// take it as its first operand.
    fn compare_ints(&mut self, lhs: Value, rhs: Value) {
        if let (Value::Reg(reg), Value::Imm(0)) = (lhs, rhs) {
            // the same flags as `cmp reg, 0`, in fewer bytes
            self.emit(&format!("\ttest\t{reg}, {reg}"));
            return;
        }
        let lhs = match (lhs, rhs) {
            (Value::Imm(_) | Value::Xmm(_), _) | (Value::Stack(_), Value::Stack(_)) => {
                self.load("rax", lhs);
                "rax".to_string()
            }
            _ => lhs.to_string(),
        };
        let rhs = self.source(rhs, "rcx");
        self.emit(&format!("\tcmp\t{lhs}, {rhs}"));
    }

    /// Compares the floats `lhs` and `rhs` with `ucomisd`, ordered so that `jcc` with the
    /// returned `(true, false)` suffixes jumps when the comparison does or does not hold. It
    /// uses `xmm0` and `xmm1`.
    ///
    /// `ucomisd` sets ZF, PF, and CF when either side is nan, so `a < b` is computed as `b > a`
    /// with `ja`, which is false for nan. `==` and `!=` also need PF, which the caller checks.
    fn compare_floats(
        &mut self,
        cond: Cond,
        lhs: Value,
        rhs: Value,
    ) -> (&'static str, &'static str) {
        let (first, second) = match cond {
            Cond::Lt | Cond::Le => (rhs, lhs),
            _ => (lhs, rhs),
        };
        // the first operand must be a register, and the second may be memory
        let first = match first {
            Value::Xmm(reg) => reg,
            _ => {
                self.load_xmm("xmm0", first);
                "xmm0"
            }
        };
        let second = self.float_source(second, "xmm1");
        self.emit(&format!("\tucomisd\t{first}, {second}"));
        match cond {
            Cond::Lt | Cond::Gt => ("a", "be"),
            Cond::Le | Cond::Ge => ("ae", "b"),
            Cond::Eq => ("e", "ne"),
            Cond::Ne => ("ne", "e"),
        }
    }

    /// Jumps to `then` when flag condition `yes` holds and to `otherwise` when `no` does, leaving
    /// out a jump to `next`, the block that follows.
    fn branch(
        &mut self,
        frame: &Frame,
        (yes, no): (&str, &str),
        then: BlockId,
        otherwise: BlockId,
        next: BlockId,
    ) {
        if then == next {
            self.emit(&format!("\tj{no}\t{}", frame.blocks[otherwise.0]));
        } else {
            self.emit(&format!("\tj{yes}\t{}", frame.blocks[then.0]));
            if otherwise != next {
                self.emit(&format!("\tjmp\t{}", frame.blocks[otherwise.0]));
            }
        }
    }

    fn emit_terminator(
        &mut self,
        frame: &Frame,
        term: &Terminator,
        next: BlockId,
    ) -> Result<(), String> {
        match term {
            Terminator::Jump(target) => {
                if *target != next {
                    self.emit(&format!("\tjmp\t{}", frame.blocks[target.0]));
                }
            }
            Terminator::Branch {
                cond,
                then,
                otherwise,
            } => match frame.value(*cond)? {
                Value::Imm(n) => {
                    let target = if n != 0 { then } else { otherwise };
                    if *target != next {
                        self.emit(&format!("\tjmp\t{}", frame.blocks[target.0]));
                    }
                }
                value => {
                    match value {
                        Value::Reg(reg) => self.emit(&format!("\ttest\t{reg}, {reg}")),
                        _ => self.emit(&format!("\tcmp\t{value}, 0")),
                    }
                    self.branch(frame, ("ne", "e"), *then, *otherwise, next);
                }
            },
            Terminator::TestBranch {
                value,
                mask,
                then,
                otherwise,
            } => {
                let value = match frame.value(*value)? {
                    value @ (Value::Reg(_) | Value::Stack(_)) => value,
                    value => {
                        self.load("rax", value);
                        Value::Reg("rax")
                    }
                };
                let mask = self.source(Value::Imm(*mask), "rcx");
                self.emit(&format!("\ttest\t{value}, {mask}"));
                self.branch(frame, ("ne", "e"), *then, *otherwise, next);
            }
            Terminator::CmpBranch {
                cond,
                float,
                lhs,
                rhs,
                then,
                otherwise,
            } => {
                let (lhs, rhs) = (frame.value(*lhs)?, frame.value(*rhs)?);
                if *float {
                    let flags = self.compare_floats(*cond, lhs, rhs);
                    // a nan operand sets PF, which makes == false and != true
                    match cond {
                        Cond::Eq => self.emit(&format!("\tjp\t{}", frame.blocks[otherwise.0])),
                        Cond::Ne => self.emit(&format!("\tjp\t{}", frame.blocks[then.0])),
                        _ => {}
                    }
                    self.branch(frame, flags, *then, *otherwise, next);
                } else {
                    // an immediate can only be compared second
                    let (cond, lhs, rhs) = match (lhs, rhs) {
                        (Value::Imm(_), Value::Reg(_) | Value::Stack(_)) => (cond.swap(), rhs, lhs),
                        _ => (*cond, lhs, rhs),
                    };
                    self.compare_ints(lhs, rhs);
                    self.branch(
                        frame,
                        (cc(cond), cc(cond.negate())),
                        *then,
                        *otherwise,
                        next,
                    );
                }
            }
            Terminator::Fail(message, values) => {
                if values.len() > FAIL_VALUES.len() {
                    return Err(format!("too many values for the runtime error '{message}'"));
                }
                for (&reg, value) in FAIL_VALUES.iter().zip(values) {
                    let value = frame.value(*value)?;
                    self.load(reg, value);
                }
                let label = self.fail_here(message);
                self.emit(&format!("\tjmp\t{label}"));
            }
            Terminator::Return(values) => {
                let values = values
                    .iter()
                    .map(|value| frame.value(*value))
                    .collect::<Result<Vec<_>, _>>()?;
                // results past the registers go to the caller's area, through rdx, before any
                // result register is set
                for (j, value) in values.iter().enumerate().skip(RESULT_REGS.len()) {
                    let offset = 16 + 8 * (frame.stack_params + j - RESULT_REGS.len());
                    self.store_qword(&format!("[rbp + {offset}]"), *value);
                }
                for (reg, value) in RESULT_REGS.iter().zip(&values).skip(1) {
                    self.load(reg, *value);
                }
                match values.first() {
                    None | Some(Value::Imm(0)) => self.emit("\txor\trax, rax"),
                    Some(value) => self.load("rax", *value),
                }
                if next.0 < frame.blocks.len() {
                    self.emit(&format!("\tjmp\t{}", frame.epilogue));
                }
            }
        }
        Ok(())
    }

    fn emit_inst(&mut self, frame: &Frame, inst: &Inst) -> Result<(), String> {
        match inst {
            Inst::Trig { .. }
            | Inst::SinCos { .. }
            | Inst::Never { .. }
            | Inst::MinRowLen { .. } => {
                return Err(format!("'{inst}' should have been expanded"));
            }
            Inst::DataGet {
                dst,
                data,
                index,
                offset,
                bytes: true,
            } => {
                let (dst, data, index) =
                    (frame.reg(*dst)?, frame.value(*data)?, frame.value(*index)?);
                let byte = self.byte_slot(data, index, *offset);
                let target = self.target(dst, None);
                self.emit(&format!("\tmovzx\t{target}, byte ptr {byte}"));
                self.store(dst, target);
            }

            Inst::DataGet {
                dst,
                data,
                index,
                offset,
                bytes: false,
            } => {
                let (dst, data, index) =
                    (frame.reg(*dst)?, frame.value(*data)?, frame.value(*index)?);
                let slot = self.data_slot(data, index, *offset);
                match dst {
                    Value::Xmm(reg) => self.emit(&format!("\tmovq\t{reg}, QWORD PTR {slot}")),
                    _ => {
                        let target = self.target(dst, None);
                        self.emit(&format!("\tmov\t{target}, QWORD PTR {slot}"));
                        self.store(dst, target);
                    }
                }
            }

            Inst::DataSet {
                data,
                index,
                value,
                offset,
                bytes,
            } => {
                let (data, index, value) = (
                    frame.value(*data)?,
                    frame.value(*index)?,
                    frame.value(*value)?,
                );
                if *bytes {
                    let byte = self.byte_slot(data, index, *offset);
                    self.store_byte(&byte, value);
                } else {
                    let slot = self.data_slot(data, index, *offset);
                    self.store_qword(&slot, value);
                }
            }

            Inst::DepthCheck => self.depth_check(),

            Inst::ElementSlot {
                dst,
                list,
                index,
                width,
            } => {
                let natural = frame.natural(*index);
                let (dst, list, index) =
                    (frame.reg(*dst)?, frame.value(*list)?, frame.value(*index)?);
                self.element_slot(list, index, *width as i64, natural);
                self.store(dst, "rcx");
            }

            Inst::ListData { dst, list } => {
                let (dst, list) = (frame.reg(*dst)?, frame.value(*list)?);
                let base = self.base(list, "rax");
                let target = self.target(dst, None);
                self.emit(&format!("\tmov\t{target}, QWORD PTR [{base} + 16]"));
                self.store(dst, target);
            }

            Inst::Packed {
                done,
                float,
                kernel,
                out,
                len,
            } => self.packed(frame, *done, *float, kernel, *out, *len)?,

            Inst::Copy { dst, src } => {
                let (dst, src) = (frame.reg(*dst)?, frame.value(*src)?);
                self.mov(dst, src);
            }

            Inst::Binary {
                op: op @ (BinOp::Div | BinOp::Rem),
                dst,
                lhs,
                rhs,
            } => {
                let (dst, lhs, rhs) = (frame.reg(*dst)?, frame.value(*lhs)?, frame.value(*rhs)?);
                // idiv leaves the quotient in rax and the remainder in rdx
                let result = if *op == BinOp::Div { "rax" } else { "rdx" };
                self.load("rax", lhs);
                match rhs {
                    Value::Imm(divisor) if divisor != 0 && divisor != -1 => {
                        if *op == BinOp::Div {
                            self.divide_by_constant(divisor);
                        } else {
                            self.remainder_by_constant(divisor);
                        }
                    }
                    _ => {
                        self.load("rcx", rhs);
                        // idiv traps on both of these, so report them like the interpreter
                        let by_zero = self.fail_here("division by zero");
                        let divide = self.ctx.new_label("divide");
                        let done = self.ctx.new_label("divided");
                        self.emit("\ttest\trcx, rcx");
                        self.emit(&format!("\tjz\t{by_zero}"));
                        self.emit("\tcmp\trcx, -1");
                        self.emit(&format!("\tjne\t{divide}"));
                        if *op == BinOp::Div {
                            let overflow = self.fail_here("integer overflow in division");
                            // only the minimum overflows when negated
                            self.emit("\tmov\trdx, rax");
                            self.emit("\tneg\trdx");
                            self.emit(&format!("\tjo\t{overflow}"));
                        } else {
                            // anything % -1 is 0, including the minimum, where idiv would trap
                            self.emit("\txor\tedx, edx");
                            self.emit(&format!("\tjmp\t{done}"));
                        }
                        self.emit(&format!("{divide}:"));
                        self.emit("\tcqo"); // sign-extend rax into rdx
                        self.emit("\tidiv\trcx");
                        self.emit(&format!("{done}:"));
                    }
                }
                self.store(dst, result);
            }

            Inst::Binary {
                op: BinOp::Pow,
                dst,
                lhs,
                rhs,
            } => {
                let (dst, lhs, rhs) = (frame.reg(*dst)?, frame.value(*lhs)?, frame.value(*rhs)?);
                self.load("rcx", lhs);
                self.load("rdx", rhs);
                if !matches!(rhs, Value::Imm(n) if n >= 0) {
                    let negative = self.fail_here("negative exponent");
                    self.emit("\ttest\trdx, rdx");
                    self.emit(&format!("\tjs\t{negative}"));
                }
                self.emit("\tmov\teax, 1");
                self.power_loop("imul\trax, rcx", "imul\trcx, rcx");
                self.store(dst, "rax");
            }

            Inst::Binary { op, dst, lhs, rhs } => {
                let (dst, mut lhs, mut rhs) =
                    (frame.reg(*dst)?, frame.value(*lhs)?, frame.value(*rhs)?);
                // `a + b` is `b + a`, so the operand already in the destination can go first
                if matches!(
                    op,
                    BinOp::Add | BinOp::Mul | BinOp::And | BinOp::Or | BinOp::Xor
                ) && (rhs == dst || matches!(lhs, Value::Imm(_)))
                {
                    std::mem::swap(&mut lhs, &mut rhs);
                }
                let target = self.target(dst, Some(rhs));
                if self.three_address(*op, target, lhs, rhs) {
                    self.store(dst, target);
                    return Ok(());
                }
                self.load(target, lhs);
                match (op, rhs) {
                    (BinOp::Mul, Value::Imm(n)) if n > 1 && n & (n - 1) == 0 => {
                        let shift = n.trailing_zeros();
                        self.emit(&format!("\tshl\t{target}, {shift}"))
                    }
                    (BinOp::Mul, Value::Imm(n)) if fits_i32(n) => {
                        self.emit(&format!("\timul\t{target}, {target}, {n}"))
                    }
                    (BinOp::Xor, Value::Imm(-1)) => self.emit(&format!("\tnot\t{target}")),
                    // the processor takes a count's low 6 bits, as `BinOp::Shl` does
                    (BinOp::Shl | BinOp::Shr, Value::Imm(n)) => {
                        let name = if *op == BinOp::Shl { "shl" } else { "sar" };
                        self.emit(&format!("\t{name}\t{target}, {}", n & 63));
                    }
                    (BinOp::Shl | BinOp::Shr, _) => {
                        let name = if *op == BinOp::Shl { "shl" } else { "sar" };
                        self.load("rcx", rhs);
                        self.emit(&format!("\t{name}\t{target}, cl"));
                    }
                    _ => {
                        let name = match op {
                            BinOp::Add => "add",
                            BinOp::Sub => "sub",
                            BinOp::Mul => "imul",
                            BinOp::And => "and",
                            BinOp::Or => "or",
                            BinOp::Xor => "xor",
                            BinOp::Shl | BinOp::Shr => unreachable!("shifts are emitted above"),
                            BinOp::DivUnchecked => {
                                return Err("int division is always checked".to_string());
                            }
                            BinOp::Div | BinOp::Rem | BinOp::Pow => {
                                return Err(format!("{op:?} is emitted separately"));
                            }
                        };
                        let rhs = self.source(rhs, "rcx");
                        self.emit(&format!("\t{name}\t{target}, {rhs}"));
                    }
                }
                self.store(dst, target);
            }

            Inst::FloatBinary {
                op: BinOp::Rem,
                dst,
                lhs,
                rhs,
            } => {
                let (dst, lhs, rhs) = (frame.reg(*dst)?, frame.value(*lhs)?, frame.value(*rhs)?);
                self.load_xmm("xmm1", rhs);
                self.fail_on_float_zero("xmm1");
                // x87's fprem gives the exact remainder with the dividend's sign, as Rust's `%`
                // does, but only reduces the exponent by up to 63 per step, so repeat it until
                // C2 (bit 2 of ah) says the remainder is complete
                self.load("rcx", rhs);
                self.load("rdx", lhs);
                self.emit("\tpush\trcx");
                self.emit("\tpush\trdx");
                self.emit("\tfld\tQWORD PTR [rsp + 8]");
                self.emit("\tfld\tQWORD PTR [rsp]");
                let reduce = self.ctx.new_label("fprem");
                self.emit(&format!("{reduce}:"));
                self.emit("\tfprem");
                self.emit("\tfnstsw\tax");
                self.emit("\ttest\tah, 4");
                self.emit(&format!("\tjnz\t{reduce}"));
                // pop both x87 registers, leaving its stack empty
                self.emit("\tfstp\tQWORD PTR [rsp]");
                self.emit("\tfstp\tst(0)");
                self.emit("\tpop\trax");
                self.emit("\tadd\trsp, 8");
                self.store(dst, "rax");
            }

            Inst::FloatBinary {
                op: BinOp::Pow,
                dst,
                lhs,
                rhs,
            } => {
                let (dst, lhs, rhs) = (frame.reg(*dst)?, frame.value(*lhs)?, frame.value(*rhs)?);
                // the same operations as `stdlib::float_pow`: square and multiply by the
                // exponent's magnitude, then take the reciprocal if it was negative
                self.load_xmm("xmm1", lhs);
                self.emit(&format!("\tmov\trax, {}", 1.0f64.to_bits() as i64));
                self.emit("\tmovq\txmm0, rax");
                let negative = match rhs {
                    Value::Imm(n) => {
                        // the magnitude of the minimum is 2^63, which shr reads correctly
                        self.load("rdx", Value::Imm(n.unsigned_abs() as i64));
                        Some(n < 0)
                    }
                    _ => {
                        self.load("rdx", rhs);
                        self.emit("\tmov\trcx, rdx");
                        let positive = self.ctx.new_label("positive");
                        self.emit("\ttest\trdx, rdx");
                        self.emit(&format!("\tjns\t{positive}"));
                        self.emit("\tneg\trdx");
                        self.emit(&format!("{positive}:"));
                        None
                    }
                };
                self.power_loop("mulsd\txmm0, xmm1", "mulsd\txmm1, xmm1");
                let reciprocal = |r#gen: &mut Self| {
                    // rax still holds 1.0
                    r#gen.emit("\tmovq\txmm1, rax");
                    r#gen.emit("\tdivsd\txmm1, xmm0");
                    r#gen.emit("\tmovapd\txmm0, xmm1");
                };
                match negative {
                    Some(true) => reciprocal(self),
                    Some(false) => {}
                    None => {
                        let done = self.ctx.new_label("powered");
                        self.emit("\ttest\trcx, rcx");
                        self.emit(&format!("\tjns\t{done}"));
                        reciprocal(self);
                        self.emit(&format!("{done}:"));
                    }
                }
                self.store_xmm(dst, "xmm0");
            }

            Inst::FloatBinary { op, dst, lhs, rhs } => {
                let (dst, lhs, rhs) = (frame.reg(*dst)?, frame.value(*lhs)?, frame.value(*rhs)?);
                let instruction = match op {
                    BinOp::Add => "addsd",
                    BinOp::Sub => "subsd",
                    BinOp::Mul => "mulsd",
                    BinOp::Div | BinOp::DivUnchecked => "divsd",
                    BinOp::Rem | BinOp::Pow => {
                        return Err(format!("float {op:?} is emitted separately"));
                    }
                    BinOp::And | BinOp::Or | BinOp::Xor | BinOp::Shl | BinOp::Shr => {
                        return Err(format!("floats have no {op:?}"));
                    }
                };
                // + and * give the same bits either way round (any nan prints as nan), so the
                // operands swap to compute in dst's register or to read a constant from memory
                let swap = match (lhs, rhs) {
                    _ if !matches!(op, BinOp::Add | BinOp::Mul) => false,
                    _ if rhs == dst => lhs != dst,
                    (Value::Imm(bits), _) => bits != 0 && !matches!(rhs, Value::Imm(_)),
                    _ => false,
                };
                let (lhs, rhs) = if swap { (rhs, lhs) } else { (lhs, rhs) };
                // computed in dst's own register when it has one that the divisor is not in
                let result = match dst {
                    Value::Xmm(reg) if lhs == dst || rhs != dst => reg,
                    _ => "xmm0",
                };
                let rhs = match op {
                    BinOp::Div => {
                        // the divisor must be in a register to compare it with zero
                        let divisor = match rhs {
                            Value::Xmm(reg) => reg,
                            _ => {
                                self.load_xmm("xmm1", rhs);
                                "xmm1"
                            }
                        };
                        self.fail_on_float_zero(divisor);
                        divisor.to_string()
                    }
                    _ => self.float_source(rhs, "xmm1"),
                };
                self.load_xmm(result, lhs);
                self.emit(&format!("\t{instruction}\t{result}, {rhs}"));
                self.store_xmm(dst, result);
            }

            Inst::FloatNeg { dst, src } | Inst::FloatAbs { dst, src }
                if matches!(frame.reg(*dst)?, Value::Xmm(_)) =>
            {
                let (dst, src) = (frame.reg(*dst)?, frame.value(*src)?);
                let Value::Xmm(reg) = dst else {
                    unreachable!("the destination is a vector register")
                };
                // flip or clear the sign bit, which also changes 0.0 and nan like the
                // interpreter, with a mask from .rodata
                self.load_xmm(reg, src);
                let (instruction, mask) = match inst {
                    Inst::FloatNeg { .. } => ("xorpd", i64::MIN),
                    _ => ("andpd", i64::MAX),
                };
                let mask = self.ctx.vector_constant(mask);
                self.emit(&format!(
                    "\t{instruction}\t{reg}, XMMWORD PTR [rip + {mask}]"
                ));
            }

            Inst::Neg { dst, src } | Inst::FloatNeg { dst, src } | Inst::FloatAbs { dst, src } => {
                let (dst, src) = (frame.reg(*dst)?, frame.value(*src)?);
                let target = self.target(dst, None);
                self.load(target, src);
                match inst {
                    Inst::Neg { .. } => self.emit(&format!("\tneg\t{target}")),
                    // flip the sign bit, which also negates 0.0 and nan like the interpreter
                    Inst::FloatNeg { .. } => self.emit(&format!("\tbtc\t{target}, 63")),
                    _ => self.emit(&format!("\tbtr\t{target}, 63")),
                }
                self.store(dst, target);
            }

            Inst::IntSum {
                sum,
                done,
                data,
                from,
                to,
                bytes,
            } => self.int_sum(frame, [*sum, *done], *data, *from, *to, *bytes)?,

            Inst::FloatPair { op, dsts, lhs, rhs } => {
                let lhs = [frame.value(lhs[0])?, frame.value(lhs[1])?];
                let rhs = [frame.value(rhs[0])?, frame.value(rhs[1])?];
                let dsts = [frame.reg(dsts[0])?, frame.reg(dsts[1])?];
                // lane 0's zero divisor fails first, as its turn came first
                if *op == Some(BinOp::Div) {
                    for divisor in rhs {
                        self.load_xmm("xmm1", divisor);
                        self.fail_on_float_zero("xmm1");
                    }
                }
                // lane 0 in the low half and lane 1 in the high half of xmm0, and the right
                // operands likewise in xmm1
                self.load_xmm("xmm0", lhs[0]);
                self.load_xmm("xmm1", lhs[1]);
                self.emit("\tunpcklpd\txmm0, xmm1");
                match op {
                    None => self.emit("\tsqrtpd\txmm0, xmm0"),
                    Some(BinOp::Div | BinOp::DivUnchecked) => {
                        self.load_xmm("xmm1", rhs[0]);
                        self.load_xmm("xmm2", rhs[1]);
                        self.emit("\tunpcklpd\txmm1, xmm2");
                        self.emit("\tdivpd\txmm0, xmm1");
                    }
                    Some(op) => return Err(format!("no pair of float {op:?}")),
                }
                self.store_xmm(dsts[0], "xmm0");
                self.emit("\tunpckhpd\txmm0, xmm0");
                self.store_xmm(dsts[1], "xmm0");
            }

            Inst::FloatSqrt { dst, src } => {
                let (dst, src) = (frame.reg(*dst)?, frame.value(*src)?);
                let result = match dst {
                    Value::Xmm(reg) => reg,
                    _ => "xmm0",
                };
                let src = self.float_source(src, "xmm1");
                self.emit(&format!("\tsqrtsd\t{result}, {src}"));
                self.store_xmm(dst, result);
            }

            Inst::ReducePio2 { n, hi, lo, src } => {
                let src = frame.value(*src)?;
                self.load("rax", src);
                self.emit(&format!("\tcall\t{REDUCE_PIO2}"));
                for (dst, reg) in [(n, "rax"), (hi, "rdx"), (lo, "rcx")] {
                    let dst = frame.reg(*dst)?;
                    self.store(dst, reg);
                }
            }

            Inst::Not { dst, src } => {
                let (dst, src) = (frame.reg(*dst)?, frame.value(*src)?);
                self.load("rax", src);
                self.emit("\ttest\trax, rax");
                self.emit("\tsetz\tal");
                self.emit("\tmovzx\trax, al");
                self.store(dst, "rax");
            }

            Inst::BitCount { dst, src, leading } => {
                let (dst, src) = (frame.reg(*dst)?, frame.value(*src)?);
                self.load("rax", src);
                if super::bmi(self.target.level) {
                    let op = if *leading { "lzcnt" } else { "tzcnt" };
                    self.emit(&format!("\t{op}\trax, rax"));
                } else if *leading {
                    // bsr gives the highest bit's number, so 63 minus it, and 127 ^ 63 for 0
                    self.emit("\tbsr\trax, rax");
                    self.emit("\tmov\tecx, 127");
                    self.emit("\tcmove\trax, rcx");
                    self.emit("\txor\trax, 63");
                } else {
                    self.emit("\tbsf\trax, rax");
                    self.emit("\tmov\tecx, 64");
                    self.emit("\tcmove\trax, rcx");
                }
                self.store(dst, "rax");
            }

            Inst::Compare {
                cond,
                float,
                dst,
                lhs,
                rhs,
            } => {
                let (dst, lhs, rhs) = (frame.reg(*dst)?, frame.value(*lhs)?, frame.value(*rhs)?);
                if *float {
                    let (yes, _) = self.compare_floats(*cond, lhs, rhs);
                    self.emit(&format!("\tset{yes}\tal"));
                    match cond {
                        Cond::Eq => {
                            self.emit("\tsetnp\tcl");
                            self.emit("\tand\tal, cl");
                        }
                        Cond::Ne => {
                            self.emit("\tsetp\tcl");
                            self.emit("\tor\tal, cl");
                        }
                        _ => {}
                    }
                } else {
                    self.compare_ints(lhs, rhs);
                    self.emit(&format!("\tset{}\tal", cc(*cond)));
                }
                self.emit("\tmovzx\trax, al");
                self.store(dst, "rax");
            }

            Inst::LoadGlobal { dst, name, checked } => {
                let dst = frame.reg(*dst)?;
                let label = global_label(name);
                if *checked {
                    // a tuple's values are its own globals, all assigned together
                    let name = variable_of(name);
                    let fail = self.fail_here(&format!("'{name}' is used before it is assigned"));
                    self.emit(&format!("\tcmp\tQWORD PTR [rip + {label}.set], 0"));
                    self.emit(&format!("\tje\t{fail}"));
                }
                let target = self.target(dst, None);
                self.emit(&format!("\tmov\t{target}, QWORD PTR [rip + {label}]"));
                self.store(dst, target);
            }

            Inst::GpuMinLen { dst, record } => {
                let dst = frame.reg(*dst)?;
                let target = self.target(dst, None);
                self.emit(&format!(
                    "\tmov\t{target}, QWORD PTR [rip + {}]",
                    crate::codegen::gpu::min_length_label(*record)
                ));
                self.store(dst, target);
            }

            Inst::StoreGlobal { name, src } => {
                let label = global_label(name);
                match frame.value(*src)? {
                    Value::Reg(reg) => {
                        self.emit(&format!("\tmov\tQWORD PTR [rip + {label}], {reg}"))
                    }
                    Value::Imm(n) if fits_i32(n) => {
                        self.emit(&format!("\tmov\tQWORD PTR [rip + {label}], {n}"))
                    }
                    value => {
                        self.load("rax", value);
                        self.emit(&format!("\tmov\tQWORD PTR [rip + {label}], rax"));
                    }
                }
                self.emit(&format!("\tmov\tQWORD PTR [rip + {label}.set], 1"));
            }

            Inst::StrAddr { dst, text } => {
                let dst = frame.reg(*dst)?;
                let label = self.ctx.intern_string(text);
                let target = self.target(dst, None);
                self.emit(&format!("\tlea\t{target}, [rip + {label}]"));
                self.store(dst, target);
            }

            Inst::BytesAddr { dst, bytes } => {
                let dst = frame.reg(*dst)?;
                let label = self.ctx.intern_bytes(bytes);
                let target = self.target(dst, None);
                self.emit(&format!("\tlea\t{target}, [rip + {label}]"));
                self.store(dst, target);
            }

            Inst::EnumTag { dst, value } => {
                let (dst, value) = (frame.reg(*dst)?, frame.value(*value)?);
                let base = self.base(value, "rax");
                let target = self.target(dst, None);
                self.emit(&format!("\tmov\t{target}, QWORD PTR [{base}]"));
                self.store(dst, target);
            }

            Inst::FieldGet { dst, value, slot } => {
                let (dst, value) = (frame.reg(*dst)?, frame.value(*value)?);
                let base = self.base(value, "rax");
                let target = self.target(dst, None);
                let offset = FIELDS_OFFSET + 8 * *slot as i64;
                self.emit(&format!("\tmov\t{target}, QWORD PTR [{base} + {offset}]"));
                self.store(dst, target);
            }

            Inst::FieldInit { value, slot, src } => {
                let (value, src) = (frame.value(*value)?, frame.value(*src)?);
                let base = self.base(value, "rax");
                let offset = FIELDS_OFFSET + 8 * *slot as i64;
                self.store_qword(&format!("[{base} + {offset}]"), src);
            }

            Inst::StackEnum {
                dst,
                tag,
                kinds,
                at,
                ..
            } => {
                // the allocator header 0 says it is in a frame, then the count, tag, and kinds
                let header = frame.room - *at as i64;
                self.emit(&format!("\tmov\tQWORD PTR [rbp - {header}], 0"));
                self.emit(&format!("\tmov\tQWORD PTR [rbp - {}], 1", header - 8));
                let tag = frame.value(*tag)?;
                self.store_qword(&format!("[rbp - {}]", header - 16), tag);
                let kinds = Value::Imm(*kinds);
                self.store_qword(&format!("[rbp - {}]", header - 24), kinds);
                let dst = frame.reg(*dst)?;
                let target = self.target(dst, None);
                self.emit(&format!("\tlea\t{target}, [rbp - {}]", header - 16));
                self.store(dst, target);
            }

            Inst::VariantStatic { dst, tag } => {
                let dst = frame.reg(*dst)?;
                let target = self.target(dst, None);
                self.emit(&format!("\tlea\t{target}, [rip + {}]", variant_label(*tag)));
                self.store(dst, target);
            }

            Inst::FunctionAddress { dst, label } => {
                let dst = frame.reg(*dst)?;
                let target = self.target(dst, None);
                self.emit(&format!("\tlea\t{target}, [rip + {label}]"));
                self.store(dst, target);
            }

            Inst::FunctionStatic { dst, label } => {
                let dst = frame.reg(*dst)?;
                let target = self.target(dst, None);
                let value = function_static(label);
                self.emit(&format!("\tlea\trax, [rip + {label}]"));
                self.emit(&format!("\tmov\tQWORD PTR [rip + {value}], rax"));
                self.emit(&format!("\tlea\t{target}, [rip + {value}]"));
                self.store(dst, target);
            }

            Inst::ListLen { dst, list } => {
                let (dst, list) = (frame.reg(*dst)?, frame.value(*list)?);
                let base = self.base(list, "rax");
                let target = self.target(dst, None);
                self.emit(&format!("\tmov\t{target}, QWORD PTR [{base}]"));
                self.store(dst, target);
            }

            Inst::StrByte {
                dst,
                text,
                index,
                width,
            } => {
                let (dst, text, index) =
                    (frame.reg(*dst)?, frame.value(*text)?, frame.value(*index)?);
                let base = self.base(text, "rax");
                let byte = match index {
                    Value::Imm(n) if fits_i32(n) => format!("[{base} + {n}]"),
                    Value::Reg(reg) => format!("[{base} + {reg}]"),
                    _ => {
                        self.load("rcx", index);
                        format!("[{base} + rcx]")
                    }
                };
                let target = self.target(dst, None);
                match width {
                    1 => self.emit(&format!("\tmovzx\t{target}, byte ptr {byte}")),
                    2 => self.emit(&format!("\tmovzx\t{target}, word ptr {byte}")),
                    // a 32-bit load clears the upper half
                    4 => self.emit(&format!("\tmov\t{}, DWORD PTR {byte}", dword_reg(target))),
                    _ => self.emit(&format!("\tmov\t{target}, QWORD PTR {byte}")),
                }
                self.store(dst, target);
            }

            Inst::StrLen { dst, text } => {
                let (dst, text) = (frame.reg(*dst)?, frame.value(*text)?);
                let base = self.base(text, "rax");
                let target = self.target(dst, None);
                // a string's length is in its header, before its count
                self.emit(&format!("\tmov\t{target}, QWORD PTR [{base} - 16]"));
                self.store(dst, target);
            }

            Inst::ListLoad { dst, list, index } => {
                let natural = frame.natural(*index);
                let (dst, list, index) =
                    (frame.reg(*dst)?, frame.value(*list)?, frame.value(*index)?);
                let slot = self.list_slot(list, index, Some(natural));
                let target = self.target(dst, None);
                self.emit(&format!("\tmov\t{target}, QWORD PTR {slot}"));
                self.store(dst, target);
            }

            Inst::ListGet {
                dst,
                list,
                index,
                offset,
            } => {
                let (dst, list, index) =
                    (frame.reg(*dst)?, frame.value(*list)?, frame.value(*index)?);
                let slot = self.known_slot(list, index, *offset);
                match dst {
                    Value::Xmm(reg) => self.emit(&format!("\tmovq\t{reg}, QWORD PTR {slot}")),
                    _ => {
                        let target = self.target(dst, None);
                        self.emit(&format!("\tmov\t{target}, QWORD PTR {slot}"));
                        self.store(dst, target);
                    }
                }
            }

            Inst::ListStore {
                old,
                list,
                index,
                value,
            } => {
                let natural = frame.natural(*index);
                let (list, index, value) = (
                    frame.value(*list)?,
                    frame.value(*index)?,
                    frame.value(*value)?,
                );
                let slot = self.list_slot(list, index, Some(natural));
                // the slot needs rax and rcx and the value may need rdx, so the old element waits
                // in xmm0, since `old` may share a register with `value`
                if old.is_some() {
                    self.emit(&format!("\tmovq\txmm0, QWORD PTR {slot}"));
                }
                self.store_qword(&slot, value);
                if let Some(old) = old {
                    let old = frame.reg(*old)?;
                    self.emit(&format!("\tmovq\t{old}, xmm0"));
                }
            }

            Inst::ListSet {
                list,
                index,
                value,
                offset,
            } => {
                let (list, index, value) = (
                    frame.value(*list)?,
                    frame.value(*index)?,
                    frame.value(*value)?,
                );
                let slot = self.known_slot(list, index, *offset);
                self.store_qword(&slot, value);
            }

            Inst::Retain { src } => match frame.value(*src)? {
                // none, or a variable never assigned
                Value::Imm(0) => {}
                Value::Imm(_) => return Err("only a pointer can be retained".to_string()),
                value => {
                    let base = self.base(value, "rax");
                    let skip = self.ctx.new_label("retained");
                    self.emit(&format!("\ttest\t{base}, {base}"));
                    self.emit(&format!("\tjz\t{skip}"));
                    self.emit(&format!("\tinc\tQWORD PTR [{base} - 8]"));
                    self.emit(&format!("{skip}:"));
                }
            },

            Inst::Release { src, kind } => match frame.value(*src)? {
                Value::Imm(0) => {}
                Value::Imm(_) => return Err("only a pointer can be released".to_string()),
                value => {
                    let base = self.base(value, "rax");
                    let skip = self.ctx.new_label("released");
                    self.emit(&format!("\ttest\t{base}, {base}"));
                    self.emit(&format!("\tjz\t{skip}"));
                    self.emit(&format!("\tdec\tQWORD PTR [{base} - 8]"));
                    self.emit(&format!("\tjnz\t{skip}"));
                    // the last reference is gone, and the free routines take it in rax
                    self.load("rax", Value::Reg(base));
                    let routine = match kind {
                        RcKind::Str => "stone.free_str",
                        RcKind::List => "stone.free_list",
                        RcKind::Enum => "stone.free_enum",
                    };
                    self.emit(&format!("\tcall\t{routine}"));
                    self.emit(&format!("{skip}:"));
                }
            },

            Inst::ListUnique {
                dst,
                src,
                maybe_null,
            } => {
                let (dst, src) = (frame.reg(*dst)?, frame.value(*src)?);
                // a list nothing else refers to is changed in place, and any other is copied
                // first by `stone.list_copy`, which takes and returns it in rax
                self.load("rax", src);
                let skip = self.ctx.new_label("unique");
                if *maybe_null {
                    self.emit("\ttest\trax, rax");
                    self.emit(&format!("\tjz\t{skip}"));
                }
                self.emit("\tcmp\tQWORD PTR [rax - 8], 1");
                self.emit(&format!("\tje\t{skip}"));
                self.emit("\tcall\tstone.list_copy");
                self.emit(&format!("{skip}:"));
                self.store(dst, "rax");
            }

            Inst::ListInit { list, index, value } => {
                let (list, value) = (frame.value(*list)?, frame.value(*value)?);
                let slot = self.list_slot(list, Value::Imm(*index as i64), None);
                self.store_qword(&slot, value);
            }

            Inst::IntToFloat { dst, src } => {
                let (dst, src) = (frame.reg(*dst)?, frame.value(*src)?);
                let src = match src {
                    Value::Imm(_) => {
                        self.load("rax", src);
                        "rax".to_string()
                    }
                    _ => src.to_string(),
                };
                match dst {
                    Value::Xmm(reg) => {
                        // cvtsi2sd keeps the register's upper half, so clear it first rather
                        // than wait on whatever wrote it last
                        self.emit(&format!("\txorpd\t{reg}, {reg}"));
                        self.emit(&format!("\tcvtsi2sd\t{reg}, {src}"));
                    }
                    _ => {
                        self.emit(&format!("\tcvtsi2sd\txmm0, {src}"));
                        self.emit(&format!("\tmovq\t{dst}, xmm0"));
                    }
                }
            }

            Inst::FloatToInt {
                dst,
                src,
                checked: true,
                rounding,
            } => {
                let (dst, src) = (frame.reg(*dst)?, frame.value(*src)?);
                self.load("rax", src);
                self.gen_float_to_int(*rounding);
                self.store(dst, "rax");
            }

            Inst::FloatToInt {
                dst, src, rounding, ..
            } => {
                let (dst, src) = (frame.reg(*dst)?, frame.value(*src)?);
                let src = self.float_source(src, "xmm0");
                let target = self.target(dst, None);
                match rounding {
                    Rounding::Down if self.sse41() => {
                        self.emit(&format!("\troundsd\txmm1, {src}, 9"));
                        self.emit(&format!("\tcvttsd2si\t{target}, xmm1"));
                    }
                    _ => self.emit(&format!("\tcvttsd2si\t{target}, {src}")),
                }
                if *rounding == Rounding::Down && !self.sse41() {
                    self.step_down(target, &src);
                }
                self.store(dst, target);
            }

            Inst::Call { dsts, callee, args } => {
                let extra_results = dsts.len().saturating_sub(RESULT_REGS.len());
                // a runtime routine may give two values, in the first two result registers
                let most = match callee {
                    Callee::User(_) | Callee::Value(_) => usize::MAX,
                    Callee::Runtime(_) => 2,
                    _ => 1,
                };
                if dsts.len() > most {
                    return Err(format!("{callee} returns at most {most} values"));
                }
                if let Callee::User(_) | Callee::Value(_) = callee {
                    self.depth_check();
                }
                let mut values = Vec::new();
                for arg in args {
                    values.push(frame.value(*arg)?);
                }
                // room for the results past the registers, above the arguments
                if extra_results > 0 {
                    self.lower_stack(8 * extra_results as i64);
                }
                // arguments past the sixth go on the stack, the first deepest
                let extra = values.len().saturating_sub(ARG_REGS.len());
                for value in values.iter().skip(ARG_REGS.len()) {
                    match value {
                        Value::Imm(n) if !fits_i32(*n) => {
                            self.load("rax", *value);
                            self.emit("\tpush\trax");
                        }
                        Value::Imm(n) => self.emit(&format!("\tpush\t{n}")),
                        Value::Xmm(_) => {
                            self.load("rax", *value);
                            self.emit("\tpush\trax");
                        }
                        _ => self.emit(&format!("\tpush\t{value}")),
                    }
                }
                let mut moves: Vec<(Value, Value)> = ARG_REGS
                    .iter()
                    .zip(&values)
                    .map(|(reg, value)| (Value::Reg(reg), *value))
                    .collect();
                // a function value is called through r11, which holds no argument
                if let Callee::Value(function) = callee {
                    moves.push((Value::Reg("r11"), frame.value(*function)?));
                }
                for (to, from) in parallel_moves(&moves, Value::Reg("rax")) {
                    self.mov(to, from);
                }
                let label = match callee {
                    Callee::User(name) => function_label(name),
                    Callee::Runtime(label) => label.to_string(),
                    Callee::Print(ty) => self.ctx.print_routine(ty, false)?,
                    Callee::Helper(label) => label.clone(),
                    Callee::Value(_) => "r11".to_string(),
                };
                // the routine's own runtime errors point at this call, and a helper's leave the
                // calls this one was inlined through to the walk, which finds this call's return
                let inlined = matches!(callee, Callee::Helper(_))
                    .then(|| std::mem::take(&mut self.ctx.inlined));
                if (FALLIBLE_ROUTINES.contains(&label.as_str())
                    || matches!(callee, Callee::Helper(_)))
                    && let Some(site) = self.ctx.site_label(self.span)
                {
                    self.record_site(&site);
                }
                if let Some(inlined) = inlined {
                    self.ctx.inlined = inlined;
                }
                match callee {
                    Callee::Runtime("stone.list_append") if dsts.is_empty() => {
                        self.append_inline(false);
                    }
                    Callee::Runtime("stone.byte_list_append") if dsts.is_empty() => {
                        self.append_inline(true);
                    }
                    _ => self.emit(&format!("\tcall\t{label}")),
                }
                // the return address a runtime error's walk up the calls finds
                let returned = match callee {
                    Callee::User(_) | Callee::Value(_) => self.ctx.return_label(false, self.span),
                    // a join raises the error its task stopped with, from inside the runtime
                    Callee::Helper(_) | Callee::Runtime("stone.task_join") => {
                        self.ctx.return_label(true, self.span)
                    }
                    _ => None,
                };
                if let Some(label) = returned {
                    self.emit(&format!("{label}:"));
                }
                if extra > 0 {
                    self.emit(&format!("\tadd\trsp, {}", 8 * extra));
                }
                for (dst, reg) in dsts.iter().zip(RESULT_REGS) {
                    self.store(frame.reg(*dst)?, reg);
                }
                for (j, dst) in dsts.iter().enumerate().skip(RESULT_REGS.len()) {
                    let offset = 8 * (j - RESULT_REGS.len());
                    self.emit(&format!("\tmov\trax, QWORD PTR [rsp + {offset}]"));
                    self.store(frame.reg(*dst)?, "rax");
                }
                if extra_results > 0 {
                    self.emit(&format!("\tadd\trsp, {}", 8 * extra_results));
                }
            }
        }
        Ok(())
    }

    /// Emits the test and the return of `early` (see [`Function::early_return`]) on the argument
    /// registers as they arrive, before the frame is made, jumping past them to make it the
    /// other way. The call is not counted, which only matters to the calls a function makes.
    ///
    /// For example, `fib` starts `cmp rdi, 2`, `jge` to its frame, `mov rax, rdi`, and `ret`.
    fn early_return(&mut self, function: &Function, early: &EarlyReturn) {
        let arg = |operand: Operand| match operand {
            Operand::Imm(n) => Some(Value::Imm(n)),
            Operand::Reg(reg) => {
                let position = function.params.iter().position(|&param| param == reg)?;
                ARG_REGS.get(position).map(|&reg| Value::Reg(reg))
            }
        };
        let (Some(lhs), Some(rhs)) = (arg(early.lhs), arg(early.rhs)) else {
            return;
        };
        let Some(values) = early
            .values
            .iter()
            .map(|&value| arg(value))
            .collect::<Option<Vec<_>>>()
        else {
            return;
        };
        let (cond, lhs, rhs) = match (lhs, rhs) {
            (Value::Imm(_), Value::Reg(_)) => (early.cond.swap(), rhs, lhs),
            _ => (early.cond, lhs, rhs),
        };
        // compared in place, since a wide immediate would need rcx, an argument register
        let in_place = match rhs {
            Value::Imm(n) => fits_i32(n),
            _ => true,
        };
        if values.len() > RESULT_REGS.len() || !matches!(lhs, Value::Reg(_)) || !in_place {
            return;
        }
        let frame = self.ctx.new_label("frame");
        self.compare_ints(lhs, rhs);
        self.emit(&format!("\tj{}\t{frame}", cc(cond.negate())));
        let moves: Vec<(Value, Value)> = RESULT_REGS
            .iter()
            .zip(values)
            .map(|(&reg, value)| (Value::Reg(reg), value))
            .collect();
        for (to, from) in parallel_moves(&moves, Value::Reg("r11")) {
            self.mov(to, from);
        }
        self.emit("\tret");
        self.emit(&format!("{frame}:"));
    }

    /// Appends the slot in `rsi` to the list in `rdi` without a call when it has room, and calls
    /// `stone.list_append` to grow it otherwise, or for a list of bytes (`bytes`) the low byte of
    /// `rsi` and `stone.byte_list_append`. This uses `rax` and `rcx`.
    fn append_inline(&mut self, bytes: bool) {
        let grow = self.ctx.new_label("append_grow");
        let done = self.ctx.new_label("appended");
        self.emit("\tmov\trax, QWORD PTR [rdi]");
        self.emit("\tcmp\trax, QWORD PTR [rdi + 8]"); // the capacity
        self.emit(&format!("\tjge\t{grow}"));
        self.emit("\tmov\trcx, QWORD PTR [rdi + 16]");
        let (store, routine) = match bytes {
            true => ("\tmov\tBYTE PTR [rcx + rax], sil", "stone.byte_list_append"),
            false => ("\tmov\tQWORD PTR [rcx + rax * 8], rsi", "stone.list_append"),
        };
        self.emit(store);
        self.emit("\tinc\tQWORD PTR [rdi]");
        self.emit(&format!("\tjmp\t{done}"));
        self.emit(&format!("{grow}:"));
        self.emit(&format!("\tcall\t{routine}"));
        self.emit(&format!("{done}:"));
    }

    /// Writes `value` to the memory operand `slot`, through `rdx` if it is in memory itself or
    /// too wide an immediate.
    fn store_qword(&mut self, slot: &str, value: Value) {
        match value {
            Value::Reg(reg) => self.emit(&format!("\tmov\tQWORD PTR {slot}, {reg}")),
            Value::Xmm(reg) => self.emit(&format!("\tmovq\tQWORD PTR {slot}, {reg}")),
            Value::Imm(n) if fits_i32(n) => self.emit(&format!("\tmov\tQWORD PTR {slot}, {n}")),
            _ => {
                self.load("rdx", value);
                self.emit(&format!("\tmov\tQWORD PTR {slot}, rdx"));
            }
        }
    }

    /// Emits `target = lhs op rhs` as one `lea` or three-operand `imul` when `lhs` is not already in
    /// `target`, which saves copying it there first, and returns whether it did. Neither sets the
    /// flags, which nothing reads after arithmetic.
    ///
    /// For example, `rdi = r8 + 1` becomes `lea rdi, [r8 + 1]`, and `r8 = rdi * 3` becomes
    /// `lea r8, [rdi + rdi * 2]`.
    fn three_address(&mut self, op: BinOp, target: &str, lhs: Value, rhs: Value) -> bool {
        let line = match (op, lhs, rhs) {
            (_, Value::Reg(reg), _) if reg == target => return false,
            (BinOp::Add, Value::Reg(reg), Value::Imm(n)) if n > 0 && fits_i32(n) => {
                format!("lea\t{target}, [{reg} + {n}]")
            }
            (BinOp::Add, Value::Reg(reg), Value::Imm(n)) if n < 0 && fits_i32(n) => {
                format!("lea\t{target}, [{reg} - {}]", -n)
            }
            (BinOp::Sub, Value::Reg(reg), Value::Imm(n)) if n > 0 && fits_i32(n) => {
                format!("lea\t{target}, [{reg} - {n}]")
            }
            (BinOp::Add, Value::Reg(reg), Value::Reg(other)) if other != target => {
                format!("lea\t{target}, [{reg} + {other}]")
            }
            (BinOp::Mul, Value::Reg(reg), Value::Imm(n @ (3 | 5 | 9))) => {
                format!("lea\t{target}, [{reg} + {reg} * {}]", n - 1)
            }
            (BinOp::Mul, Value::Reg(_) | Value::Stack(_), Value::Imm(n))
                if fits_i32(n) && !(n > 1 && n & (n - 1) == 0) =>
            {
                format!("imul\t{target}, {lhs}, {n}")
            }
            _ => return false,
        };
        self.emit(&format!("\t{line}"));
        true
    }

    /// Returns the memory operand for element `index` of `list`, without its size prefix.
    ///
    /// When `check` is `Some`, a negative index counts from the end, and an index still out of
    /// range exits with an error; `Some(true)` says the index is never counted from the end (see
    /// [`never_negative`]), so it is compared with the length alone. A list is a pointer to a
    /// `{len, cap, data, kinds, width}` header (see [`super::builtins::list_runtime`]), so for
    /// example `xs[-1]` with `xs` of length 3 checks that `-1 + 3` is below 3 and returns
    /// `[rax + rcx * 8]` with `rax` holding `data` and `rcx` holding 2. This uses `rax` and `rcx`.
    fn list_slot(&mut self, list: Value, index: Value, check: Option<bool>) -> String {
        let base = self.base(list, "rax");
        let constant = match index {
            Value::Imm(n) if (0..1 << 28).contains(&n) => Some(n),
            _ => None,
        };
        // a natural index needs no adjusting, so it can stay in its own register
        let held = match (check, index) {
            (Some(true), Value::Reg(reg)) => reg,
            _ => "rcx",
        };
        if let Some(natural) = check {
            // the error reports the index as written and the length, in FAIL_VALUES
            let mut setup = vec![format!("\tmov\trdx, QWORD PTR [{base}]")];
            match constant {
                Some(n) => setup.push(format!("\tmov\trcx, {n}")),
                None if natural => setup.push(format!("\tmov\trcx, {held}")),
                None => {
                    // a negative index was counted from the end, and only a negative one is
                    // still negative after that, so the length comes off again
                    setup.push("\tmov\trax, rcx".to_string());
                    setup.push("\tsar\trax, 63".to_string());
                    setup.push("\tand\trax, rdx".to_string());
                    setup.push("\tsub\trcx, rax".to_string());
                }
            }
            let out_of_range = self.ctx.fail_at_after(INDEX_RANGE, self.span, setup);
            match constant {
                Some(n) => {
                    // the length is never negative, so a constant index is in range below it
                    self.emit(&format!("\tcmp\tQWORD PTR [{base}], {n}"));
                    self.emit(&format!("\tjle\t{out_of_range}"));
                }
                None => {
                    self.load(held, index);
                    if !natural {
                        let check = self.ctx.new_label("index_check");
                        self.emit("\ttest\trcx, rcx");
                        self.emit(&format!("\tjns\t{check}"));
                        // negative indexes count from the end
                        self.emit(&format!("\tadd\trcx, QWORD PTR [{base}]"));
                        self.emit(&format!("{check}:"));
                    }
                    // unsigned, so an index still negative after adjusting is out of range too
                    self.emit(&format!("\tcmp\t{held}, QWORD PTR [{base}]"));
                    self.emit(&format!("\tjae\t{out_of_range}"));
                }
            }
        } else if constant.is_none() {
            self.load("rcx", index);
        }
        self.emit(&format!("\tmov\trax, QWORD PTR [{base} + 16]"));
        match constant {
            Some(n) => format!("[rax + {}]", 8 * n),
            None => format!("[rax + {held} * 8]"),
        }
    }

    /// Jumps to the `recursion is too deep` failure if a call made here would nest more calls
    /// than the interpreter allows, rather than overflowing the stack.
    fn depth_check(&mut self) {
        let too_deep = self.fail_here(&format!(
            "recursion is too deep (more than {MAX_CALL_DEPTH} nested calls)"
        ));
        if self.ctx.threaded {
            // before the arguments move, so rax, which no value is kept in, is free
            self.emit("\tmov\trax, rsp");
            self.emit(&format!("\tand\trax, -{STACK_SIZE}"));
            self.emit(&format!(
                "\tcmp\tQWORD PTR [rax + {CALL_DEPTH}], {MAX_CALL_DEPTH}"
            ));
        } else {
            self.emit(&format!(
                "\tcmp\tQWORD PTR [rip + stone.call_depth], {MAX_CALL_DEPTH}"
            ));
        }
        self.emit(&format!("\tjge\t{too_deep}"));
    }

    /// Leaves in `rcx` the slot where element `index` of `list` starts, whose elements are
    /// `width` slots each, counting a negative index from the end and jumping to the
    /// `INDEX_RANGE` failure unless that is an element. This uses `rcx` and `rdx`, and `rax` for a
    /// list in memory.
    ///
    /// An index from 0 is checked against the slot count before it is multiplied, so the product
    /// cannot overflow, and then the slot it starts at is. A negative one must not be below minus
    /// the slot count, and then the slot count plus the index times the width must not be
    /// negative. For example, with 7 slots per element and 14 slots, index 1 starts at slot 7 and
    /// index -3 fails. A `natural` index (see [`never_negative`]) skips the negative case.
    fn element_slot(&mut self, list: Value, index: Value, width: i64, natural: bool) {
        let base = self.base(list, "rax");
        // the error reports the index as written and the number of elements, in FAIL_VALUES, and
        // stone.fail never returns, so its setup may use any register
        let mut setup = vec![format!("\tmov\trax, QWORD PTR [{base}]")];
        if width > 1 {
            setup.push("\tcqo".to_string());
            setup.push(format!("\tmov\trcx, {width}"));
            setup.push("\tidiv\trcx".to_string());
        }
        setup.push("\tmov\trdx, rax".to_string());
        setup.push(format!("\tmov\trcx, {index}"));
        let out_of_range = self.ctx.fail_at_after(INDEX_RANGE, self.span, setup);
        let done = self.ctx.new_label("slot_done");
        self.load("rcx", index);
        self.emit(&format!("\tmov\trdx, QWORD PTR [{base}]"));
        if !natural {
            let from_start = self.ctx.new_label("slot_from_start");
            self.emit("\ttest\trcx, rcx");
            self.emit(&format!("\tjns\t{from_start}"));
            // negative indexes count from the end
            self.emit("\tadd\trcx, rdx");
            self.emit(&format!("\tjs\t{out_of_range}"));
            if width > 1 {
                self.emit("\tsub\trcx, rdx");
                self.emit(&format!("\timul\trcx, rcx, {width}"));
                self.emit("\tadd\trcx, rdx");
                self.emit(&format!("\tjs\t{out_of_range}"));
            }
            self.emit(&format!("\tjmp\t{done}"));
            self.emit(&format!("{from_start}:"));
        }
        // unsigned, so a natural index that wrapped past the maximum is out of range too
        self.emit("\tcmp\trcx, rdx");
        self.emit(&format!("\tjae\t{out_of_range}"));
        if width > 1 {
            self.emit(&format!("\timul\trcx, rcx, {width}"));
            self.emit("\tcmp\trcx, rdx");
            self.emit(&format!("\tjge\t{out_of_range}"));
        }
        self.emit(&format!("{done}:"));
    }

    /// Returns the memory operand for slot `index + offset` of `list`, already known to be in
    /// range, without its size prefix, using an index in a register as it is. This uses `rax`,
    /// and `rcx` for an index in memory.
    ///
    /// For example, slot `r12 + 3` of a list in `rbx` is `[rax + r12 * 8 + 24]` after
    /// `mov rax, QWORD PTR [rbx + 16]`.
    fn known_slot(&mut self, list: Value, index: Value, offset: usize) -> String {
        let base = self.base(list, "rax");
        // an index in memory goes to rcx before rax is reused for the elements
        let index = match index {
            Value::Stack(_) | Value::Xmm(_) => {
                self.load("rcx", index);
                Value::Reg("rcx")
            }
            _ => index,
        };
        self.emit(&format!("\tmov\trax, QWORD PTR [{base} + 16]"));
        self.data_slot(Value::Reg("rax"), index, offset)
    }

    /// Returns the memory operand for slot `index + offset` of the elements starting at `data`,
    /// already known to be in range, without its size prefix, using an index in a register as it
    /// is. This uses `rax` for elements in memory and `rcx` for an index in memory.
    ///
    /// For example, slot `r12 + 3` of the elements at `rbx` is `[rbx + r12 * 8 + 24]`.
    fn data_slot(&mut self, data: Value, index: Value, offset: usize) -> String {
        let index = match index {
            Value::Stack(_) | Value::Xmm(_) => {
                self.load("rcx", index);
                Value::Reg("rcx")
            }
            _ => index,
        };
        let base = self.base(data, "rax");
        match index {
            Value::Imm(n) => format!("[{base} + {}]", 8 * (n + offset as i64)),
            _ if offset == 0 => format!("[{base} + {index} * 8]"),
            _ => format!("[{base} + {index} * 8 + {}]", 8 * offset),
        }
    }

    /// Returns the memory operand of byte `index + offset` of the list of bytes whose first
    /// element is at `data`, loading a spilled index into `rcx` and a spilled `data` into `rax`.
    ///
    /// For example, `data` in `r8` and `index` in `rsi` give `[r8 + rsi]`.
    fn byte_slot(&mut self, data: Value, index: Value, offset: usize) -> String {
        let index = match index {
            Value::Stack(_) | Value::Xmm(_) => {
                self.load("rcx", index);
                Value::Reg("rcx")
            }
            _ => index,
        };
        let base = self.base(data, "rax");
        match index {
            Value::Imm(n) => format!("[{base} + {}]", n + offset as i64),
            _ if offset == 0 => format!("[{base} + {index}]"),
            _ => format!("[{base} + {index} + {offset}]"),
        }
    }

    /// Writes the low byte of `value` to the memory operand `byte`, through `rdx` unless it is a
    /// general register or an immediate.
    fn store_byte(&mut self, byte: &str, value: Value) {
        match value {
            Value::Reg(reg) => self.emit(&format!("\tmov\tBYTE PTR {byte}, {}", byte_reg(reg))),
            Value::Imm(n) => self.emit(&format!("\tmov\tBYTE PTR {byte}, {}", n as u8)),
            _ => {
                self.load("rdx", value);
                self.emit(&format!("\tmov\tBYTE PTR {byte}, dl"));
            }
        }
    }

    /// Jumps to the `division by zero` failure if the float divisor in `xmm` is 0.0 or -0.0, as
    /// in the interpreter, rather than letting `/` or `%` give inf or nan. Clobbers `xmm2`.
    fn fail_on_float_zero(&mut self, xmm: &str) {
        let by_zero = self.fail_here("division by zero");
        let nonzero = self.ctx.new_label("nonzero");
        self.emit("\txorpd\txmm2, xmm2");
        self.emit(&format!("\tucomisd\t{xmm}, xmm2"));
        // a nan divisor also sets ZF, but PF tells it apart
        self.emit(&format!("\tjp\t{nonzero}"));
        self.emit(&format!("\tje\t{by_zero}"));
        self.emit(&format!("{nonzero}:"));
    }

    /// Emits the loop that raises a base to the exponent in `rdx` by squaring and multiplying,
    /// as `stdlib::int_pow` and `stdlib::float_pow` do. `multiply` folds the base into the
    /// result and `square` squares the base, and `rdx` ends at 0.
    ///
    /// For example, `power_loop("imul\trax, rcx", "imul\trcx, rcx")` leaves `rcx` to the power
    /// `rdx` in `rax`, if `rax` started at 1.
    fn power_loop(&mut self, multiply: &str, square: &str) {
        let top = self.ctx.new_label("pow");
        let skip = self.ctx.new_label("pow_skip");
        let done = self.ctx.new_label("pow_done");
        self.emit(&format!("{top}:"));
        self.emit("\ttest\trdx, rdx");
        self.emit(&format!("\tjz\t{done}"));
        self.emit("\ttest\tdl, 1");
        self.emit(&format!("\tjz\t{skip}"));
        self.emit(&format!("\t{multiply}"));
        self.emit(&format!("{skip}:"));
        self.emit(&format!("\t{square}"));
        self.emit("\tshr\trdx, 1");
        self.emit(&format!("\tjmp\t{top}"));
        self.emit(&format!("{done}:"));
    }

    /// Divides `rax` by a constant that is neither 0 nor -1, rounding toward zero like `idiv`.
    ///
    /// Neither `idiv` trap can happen for such a divisor, so no checks are emitted. A power of
    /// two becomes shifts, and any other divisor a multiplication by its magic number
    /// (`magic_quotient`). For example, dividing by `8` emits a bias for negative dividends and
    /// then `sar rax, 3`, and dividing by `10` emits `imul rdx` and shifts. Uses `rcx` and `rdx`.
    fn divide_by_constant(&mut self, divisor: i64) {
        let magnitude = divisor.unsigned_abs();
        if !magnitude.is_power_of_two() {
            self.magic_quotient(divisor);
            return;
        }

        let shift = magnitude.trailing_zeros();
        if shift > 0 {
            // an arithmetic shift rounds down, so first add 2^shift - 1 to a negative dividend
            self.emit("\tmov\trdx, rax");
            self.emit("\tsar\trdx, 63"); // all ones if negative
            self.emit(&format!("\tshr\trdx, {}", 64 - shift));
            self.emit("\tadd\trax, rdx");
            self.emit(&format!("\tsar\trax, {shift}"));
        }
        if divisor < 0 {
            // the quotient is never the minimum here, so negating it cannot overflow
            self.emit("\tneg\trax");
        }
    }

    /// Leaves in `rdx` the remainder of `rax` divided by a constant that is neither 0 nor -1,
    /// taking the dividend's sign like `idiv`.
    ///
    /// A power of two becomes shifts: the quotient rounded toward zero, as `divide_by_constant`
    /// computes it, shifted back and subtracted. The sign of the divisor never matters. For
    /// example, `x % 8` emits `sar rcx, 3`, `shl rcx, 3`, and `sub rdx, rcx`, and `x % 10`
    /// subtracts ten times the quotient `magic_quotient` gives.
    fn remainder_by_constant(&mut self, divisor: i64) {
        let magnitude = divisor.unsigned_abs();
        if !magnitude.is_power_of_two() {
            self.magic_quotient(divisor);
            // the product is no bigger than the dividend, so it cannot overflow
            if fits_i32(divisor) {
                self.emit(&format!("\timul\trax, rax, {divisor}"));
            } else {
                self.emit(&format!("\tmov\trdx, {divisor}"));
                self.emit("\timul\trax, rdx");
            }
            self.emit("\tmov\trdx, rcx");
            self.emit("\tsub\trdx, rax");
            return;
        }

        let shift = magnitude.trailing_zeros();
        if shift == 0 {
            self.emit("\txor\tedx, edx");
            return;
        }
        // an arithmetic shift rounds down, so first add 2^shift - 1 to a negative dividend
        self.emit("\tmov\trcx, rax");
        self.emit("\tsar\trcx, 63"); // all ones if negative
        self.emit(&format!("\tshr\trcx, {}", 64 - shift));
        self.emit("\tadd\trcx, rax");
        self.emit(&format!("\tsar\trcx, {shift}"));
        self.emit(&format!("\tshl\trcx, {shift}"));
        self.emit("\tmov\trdx, rax");
        self.emit("\tsub\trdx, rcx");
    }

    /// Divides `rax` by a constant whose magnitude is at least 3 and not a power of two, rounding
    /// toward zero like `idiv`, by multiplying by the divisor's magic number from
    /// [`magic_signed`]. Leaves the quotient in `rax` and the dividend in `rcx`, and uses `rdx`.
    ///
    /// For example, dividing by `7` takes the high half of the product with
    /// `5270498306774157605`, shifts it right by 1, and adds 1 if that is negative.
    fn magic_quotient(&mut self, divisor: i64) {
        let (multiplier, shift) = magic_signed(divisor);
        self.emit("\tmov\trcx, rax");
        self.emit(&format!("\tmov\trdx, {multiplier}"));
        self.emit("\timul\trdx"); // the high half of the product goes to rdx
        if divisor > 0 && multiplier < 0 {
            self.emit("\tadd\trdx, rcx");
        } else if divisor < 0 && multiplier > 0 {
            self.emit("\tsub\trdx, rcx");
        }
        if shift > 0 {
            self.emit(&format!("\tsar\trdx, {shift}"));
        }
        // a negative quotient rounds toward zero
        self.emit("\tmov\trax, rdx");
        self.emit("\tshr\trax, 63");
        self.emit("\tadd\trax, rdx");
    }

    /// Converts the float whose bits are in `rax` to an int in `rax`, dropping any fraction or,
    /// for `Rounding::Down`, rounding down: with `roundsd` first from x86-64 `v2`, and otherwise
    /// by stepping the truncated int down after ([`Self::step_down`]).
    ///
    /// `cvttsd2si` gives the minimum int for nan and for anything out of range, so that result
    /// exits with an error unless the float really was -2^63.
    fn gen_float_to_int(&mut self, rounding: Rounding) {
        let fail = self.fail_here("cannot convert float to int (nan or out of range)");
        let done = self.ctx.new_label("to_int");
        let round_first = rounding == Rounding::Down && self.sse41();
        self.emit("\tmovq\txmm0, rax");
        if round_first {
            // a float rounds down to an int exactly when it fits itself
            self.emit("\troundsd\txmm0, xmm0, 9");
            self.emit("\tmovq\trcx, xmm0");
        } else {
            self.emit("\tmov\trcx, rax");
        }
        self.emit("\tcvttsd2si\trax, xmm0");
        self.emit(&format!("\tmov\trdx, {}", i64::MIN));
        self.emit("\tcmp\trax, rdx");
        self.emit(&format!("\tjne\t{done}"));
        self.emit(&format!(
            "\tmov\trdx, {}",
            (i64::MIN as f64).to_bits() as i64
        ));
        self.emit("\tcmp\trcx, rdx");
        self.emit(&format!("\tjne\t{fail}"));
        self.emit(&format!("{done}:"));
        if rounding == Rounding::Down && !round_first {
            self.step_down("rax", "xmm0");
        }
    }

    /// Subtracts 1 from `int`, the float in the `xmm` register `float` truncated, if truncating
    /// went up, which only a negative float with a fraction does, so `int` becomes the float
    /// rounded down without a branch: the comparison's carry is the 1. It changes `xmm1`.
    fn step_down(&mut self, int: &str, float: &str) {
        self.emit(&format!("\tcvtsi2sd\txmm1, {int}"));
        self.emit(&format!("\tucomisd\t{float}, xmm1"));
        self.emit(&format!("\tsbb\t{int}, 0"));
    }
}
