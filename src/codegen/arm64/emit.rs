//! Instruction selection from register-allocated [`ir`](crate::codegen::ir) to arm64.
//!
//! Each function's vregs are assigned by [`linear_scan`] to [`CALLEE_SAVED`] or [`CALLER_SAVED`]
//! registers, or to spill slots in its frame. `x8` to `x11`, `x16`, `x17`, and `d0` to `d2` are
//! never allocated: instructions use them as scratch, and an operand that is in memory or is an
//! immediate an instruction cannot encode is loaded into one first. For example,
//! `v2 = add v0, v1` with `v0` in `x19`, `v1` in `x20`, and `v2` in `x21` becomes
//! `add x21, x19, x20`.
//!
//! A frame holds, from `x29` down: the saved `x29` and `x30` (at `x29` itself), the callee-saved
//! registers the function uses, its spill slots, and the arguments past the eighth of any call it
//! makes, so `sp` never moves in the body and every slot is addressed from it.

use super::{ARG_REGS, Arm64Generator, pop_frame, push_frame};
use crate::codegen::asm::arm64::{float_imm, logical_imm};
use crate::codegen::context::{
    FALLIBLE_ROUTINES, REDUCE_PIO2, function_label, function_static, global_label, variant_label,
};
use crate::codegen::ir::opt::never_negative;
use crate::codegen::ir::{
    BinOp, BlockId, Callee, Cond, EarlyReturn, FIELDS_OFFSET, Function, Inst, Kernel, Operand,
    RcKind, Rounding, Terminator, VReg, variable_of,
};
use crate::codegen::regalloc::{Location, allocate, parallel_moves};
use crate::codegen::thread_block::{PROBE_FRAME, PROBE_STEP};
use crate::codegen::{AssemblyGenerator, magic_signed};
use crate::stdlib::{INDEX_RANGE, MAX_CALL_DEPTH};
use std::collections::{HashMap, HashSet};

/// Registers that calls preserve, which are the only ones that can hold a value across a call.
const CALLEE_SAVED: [&str; 10] = [
    "x19", "x20", "x21", "x22", "x23", "x24", "x25", "x26", "x27", "x28",
];

/// Registers that calls clobber, which hold values that do not live across one. The free
/// routines and `stone.fmod` preserve all of them (see `builtins.rs`).
pub(super) const CALLER_SAVED: [&str; 12] = [
    "x0", "x1", "x2", "x3", "x4", "x5", "x6", "x7", "x12", "x13", "x14", "x15",
];

/// The `d` registers that can hold a float that crosses no call, all of which calls may clobber:
/// `d0` to `d2` are scratch, `d8` to `d15` would need saving, and a packed loop takes `v16` to
/// `v31` for itself while it runs.
const VECTOR: [&str; 21] = [
    "d3", "d4", "d5", "d6", "d7", "d16", "d17", "d18", "d19", "d20", "d21", "d22", "d23", "d24",
    "d25", "d26", "d27", "d28", "d29", "d30", "d31",
];

/// The registers a stone function returns its first values in, which are its argument
/// registers. A tuple's values past these go just above the arguments the caller passes on the
/// stack, at the bottom of the caller's frame, so the callee writes result `j` at
/// `[x29, #16 + 8 * (stack arguments + j - 8)]`.
const RESULT_REGS: [&str; 8] = ARG_REGS;

/// The registers that hold the ints a runtime error's message is filled with when code jumps to
/// a failure whose message has holes, such as the index and the length of
/// `list index out of range (index {}, length {})`. They are never allocated.
pub(super) const FAIL_VALUES: [&str; 2] = ["x10", "x11"];

/// The largest offset an 8-byte `ldr` or `str` can add to its base register.
const MAX_SCALED_OFFSET: i64 = 8 * 4095;

/// Where a value is while generating code: a general register, a `d` register holding a float's
/// bits, a slot in the frame, or an immediate.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Value {
    Reg(&'static str),
    Freg(&'static str),
    /// A spill slot at `[sp, #offset]`.
    Stack(i64),
    Imm(i64),
}

/// The registers of a packed loop while it is emitted, by the number of their `v` register (or
/// `z` register, which holds it as its low 128 bits).
struct Packing {
    /// The vector registers holding nothing, taken from the end.
    free: Vec<u32>,
    /// Each number in the kernel and the register holding it in every element.
    numbers: Vec<(Operand, u32)>,
    float: bool,
    /// Whether the loop uses SVE's `z` registers, as many elements at a time as they hold, rather
    /// than NEON's two.
    sve: bool,
    /// The label after the loop.
    stop: String,
}

impl Packing {
    fn take(&mut self) -> Result<u32, String> {
        self.free
            .pop()
            .ok_or_else(|| "packed arithmetic needs too many registers".to_string())
    }

    fn give(&mut self, reg: u32) {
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

/// Returns whether `n` is an immediate that `add`, `sub`, and `cmp` can take: 12 bits, optionally
/// shifted left by 12.
///
/// For example, `4095` and `4096` fit, and `4097` does not.
fn fits_arith(n: i64) -> bool {
    (0..1 << 12).contains(&n) || (n & 0xfff == 0 && (0..1 << 24).contains(&n))
}

/// The condition suffix for a signed int comparison, as in `b.lt` and `cset x0, lt`.
fn cc(cond: Cond) -> &'static str {
    match cond {
        Cond::Eq => "eq",
        Cond::Ne => "ne",
        Cond::Lt => "lt",
        Cond::Le => "le",
        Cond::Gt => "gt",
        Cond::Ge => "ge",
    }
}

/// The condition suffixes that hold after `fcmp` when a float comparison does and does not hold.
///
/// Comparing with nan sets the flags to unordered, under which `mi`, `ls`, `gt`, `ge`, and `eq`
/// are false and `ne` is true, just as in the interpreter. For example, `float_cc(Cond::Lt)` is
/// `("mi", "pl")`.
fn float_cc(cond: Cond) -> (&'static str, &'static str) {
    match cond {
        Cond::Lt => ("mi", "pl"),
        Cond::Le => ("ls", "hi"),
        Cond::Gt => ("gt", "le"),
        Cond::Ge => ("ge", "lt"),
        Cond::Eq => ("eq", "ne"),
        Cond::Ne => ("ne", "eq"),
    }
}

/// A function being emitted: where each vreg lives, and its labels.
struct Frame {
    locations: HashMap<VReg, Location<&'static str>>,
    /// The bytes at the bottom of the frame for arguments past the eighth, and results past
    /// [`RESULT_REGS`], of the calls the function makes, below the spill slots.
    outgoing: i64,
    /// Where the room for values made in the frame starts above `sp` (see [`Inst::StackEnum`]),
    /// above the spill slots.
    room: i64,
    blocks: Vec<String>,
    epilogue: String,
    /// How many parameters arrive on the stack, above which the caller has room for the results
    /// past [`RESULT_REGS`].
    stack_params: usize,
    /// The vregs that never hold an index counted from the end (see [`never_negative`]).
    natural: HashSet<VReg>,
}

impl Frame {
    fn value(&self, operand: Operand) -> Result<Value, String> {
        match operand {
            Operand::Imm(n) => Ok(Value::Imm(n)),
            Operand::Reg(reg) => match self.locations.get(&reg) {
                Some(Location::Reg(name)) if name.starts_with('d') => Ok(Value::Freg(name)),
                Some(Location::Reg(name)) => Ok(Value::Reg(name)),
                Some(Location::Stack(slot)) => Ok(Value::Stack(self.outgoing + 8 * *slot as i64)),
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

/// Rounds `bytes` up to the 16-byte alignment the stack pointer must keep.
///
/// For example, `align16(8)` is `16` and `align16(32)` is `32`.
fn align16(bytes: i64) -> i64 {
    (bytes + 15) & !15
}

impl Arm64Generator {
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

        let stack_args = function
            .blocks
            .iter()
            .flat_map(|block| &block.insts)
            .filter_map(|inst| match inst {
                Inst::Call { args, dsts, .. } => Some(
                    args.len().saturating_sub(ARG_REGS.len())
                        + dsts.len().saturating_sub(RESULT_REGS.len()),
                ),
                _ => None,
            })
            .max()
            .unwrap_or(0);
        let outgoing = align16(8 * stack_args as i64);
        let room = outgoing + align16(8 * allocation.spill_slots as i64);
        let locals = room + function.stack_room() as i64;

        let blocks = (0..function.blocks.len())
            .map(|_| self.ctx.new_label("block"))
            .collect();
        let frame = Frame {
            locations: allocation.locations,
            outgoing,
            room,
            blocks,
            epilogue: self.ctx.new_label("return"),
            stack_params: function.params.len().saturating_sub(ARG_REGS.len()),
            natural: never_negative(function),
        };
        let is_main = function.name.is_none();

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
        push_frame(self, &allocation.used_callee_saved);
        if is_main && self.ctx.walks_calls() {
            self.emit("\tadrp\tx16, stone.main_frame");
            self.emit("\tstr\tx29, [x16, :lo12:stone.main_frame]");
        }
        if locals > 0 {
            self.lower_stack(locals);
        }
        if is_main && self.ctx.uses(&["stone.args"]) {
            // argc is a C int, so only its low half is set
            self.emit("\tadrp\tx16, stone.argc");
            self.emit("\tstr\tw0, [x16, :lo12:stone.argc]");
            self.emit("\tadrp\tx16, stone.argv");
            self.emit("\tstr\tx1, [x16, :lo12:stone.argv]");
        }
        if is_main && self.ctx.needs_env() {
            self.emit("\tadrp\tx16, stone.envp");
            self.emit("\tstr\tx2, [x16, :lo12:stone.envp]");
        }

        if !is_main && !function.helper {
            // the same limit as the interpreter, rather than overflowing the stack
            // each call checks the depth first, so the error points at the call
            self.emit("\tadrp\tx16, stone.call_depth");
            self.emit("\tldr\tx17, [x16, :lo12:stone.call_depth]");
            self.emit("\tadd\tx17, x17, #1");
            self.emit("\tstr\tx17, [x16, :lo12:stone.call_depth]");
        }

        // arguments arrive in ARG_REGS and, past the eighth, at the bottom of the caller's frame
        let needed = |param: &VReg| liveness.live_at_entry[param.0 as usize];
        let mut moves = Vec::new();
        for (param, reg) in function.params.iter().zip(ARG_REGS) {
            if needed(param) {
                moves.push((frame.reg(*param)?, Value::Reg(reg)));
            }
        }
        for (dst, src) in parallel_moves(&moves, Value::Reg("x9")) {
            self.mov(dst, src);
        }
        for (i, param) in function.params.iter().enumerate().skip(ARG_REGS.len()) {
            if needed(param) {
                let dst = frame.reg(*param)?;
                let target = self.target(dst);
                let offset = 16 + 8 * (i - ARG_REGS.len());
                self.emit(&format!("\tldr\t{target}, [x29, #{offset}]"));
                self.store(dst, target);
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
        if is_main && self.ctx.counts_references {
            self.emit("\tbl\tstone.leak_check");
        }
        if !is_main && !function.helper {
            self.emit("\tadrp\tx16, stone.call_depth");
            self.emit("\tldr\tx17, [x16, :lo12:stone.call_depth]");
            self.emit("\tsub\tx17, x17, #1");
            self.emit("\tstr\tx17, [x16, :lo12:stone.call_depth]");
        }
        pop_frame(self, &allocation.used_callee_saved);
        Ok(())
    }

    /// Moves `sp` down (`sub`) or up (`add`) by `bytes`, a multiple of 16, through `x16` when the
    /// amount is too large for an immediate.
    /// Lowers the stack by `bytes`. In a threaded program, a frame of more than
    /// [`PROBE_FRAME`] bytes goes down a page at a time, touching each, so that it faults on the
    /// guard under its thread block rather than step over it onto the block.
    ///
    /// For example, 40,000 bytes in a threaded program are nine steps of `sub sp, sp, #4096` and
    /// `str xzr, [sp]`, then `sub sp, sp, #3136`.
    pub(super) fn lower_stack(&mut self, bytes: i64) {
        let mut left = bytes;
        if self.ctx.threaded && bytes as u64 > PROBE_FRAME {
            let step = PROBE_STEP as i64;
            while left > step {
                self.emit(&format!("\tsub\tsp, sp, #{step}"));
                self.emit("\tstr\txzr, [sp]");
                left -= step;
            }
        }
        self.adjust_sp("sub", left);
    }

    fn adjust_sp(&mut self, op: &str, bytes: i64) {
        if fits_arith(bytes) {
            self.emit(&format!("\t{op}\tsp, sp, #{bytes}"));
        } else {
            self.mov_imm("x16", bytes);
            self.emit(&format!("\t{op}\tsp, sp, x16"));
        }
    }

    /// Returns the memory operand for the spill slot at `offset` bytes above `sp`, computing its
    /// address in `x8` first when the offset is too large for `ldr` and `str`.
    fn slot(&mut self, offset: i64) -> String {
        if offset <= MAX_SCALED_OFFSET {
            format!("[sp, #{offset}]")
        } else {
            self.mov_imm("x8", offset);
            self.emit("\tadd\tx8, sp, x8");
            "[x8]".to_string()
        }
    }

    /// Puts the 64-bit constant `n` in `reg`, with one `mov` when it fits 16 bits, and otherwise
    /// a `movz` and a `movk` for each other halfword that is not zero.
    ///
    /// For example, `mov_imm("x9", 65536)` emits `movz x9, #0` and `movk x9, #1, lsl #16`.
    fn mov_imm(&mut self, reg: &str, n: i64) {
        if (-65536..65536).contains(&n) {
            self.emit(&format!("\tmov\t{reg}, #{n}"));
            return;
        }
        let bits = n as u64;
        self.emit(&format!("\tmovz\t{reg}, #{}", bits & 0xffff));
        for shift in [16, 32, 48] {
            let half = (bits >> shift) & 0xffff;
            if half != 0 {
                self.emit(&format!("\tmovk\t{reg}, #{half}, lsl #{shift}"));
            }
        }
    }

    /// Returns the register to compute a result for `dst` in: `dst` itself when it is a register,
    /// and `x9` otherwise.
    fn target(&self, dst: Value) -> &'static str {
        match dst {
            Value::Reg(reg) => reg,
            _ => "x9",
        }
    }

    /// Emits a [`Inst::Packed`] loop in `v16` to `v31`, which hold no vregs and which callers
    /// need not save: with NEON, two elements at a time, or on Linux at Armv9 and above with SVE
    /// ([`Arm64Generator::sve`]), as many as a `z` register holds, the last group under the
    /// predicate `whilelo` makes, so nothing is left for the single loop unless a zero divisor
    /// stopped it. `x10` counts the elements done, `x11` holds the number of whole pairs' worth
    /// (all of them under SVE), `x16` an element's address, and `x9` and `x17` a pointer or
    /// number that was not in a register. Each number is copied to every element of a register
    /// once, before the loop. Only SVE multiplies ints in vectors, so with NEON a kernel that
    /// does stops at once, leaving everything to the single loop.
    fn packed(
        &mut self,
        frame: &Frame,
        done: VReg,
        float: bool,
        kernel: &Kernel,
        out: Operand,
        len: Operand,
    ) -> Result<(), String> {
        let sve = self.sve();
        let done = frame.reg(done)?;
        if !float && kernel.multiplies() && !sve {
            self.emit("\tmov\tx10, #0");
            self.store(done, "x10");
            return Ok(());
        }
        let mut packing = Packing {
            free: (16..32).rev().collect(),
            numbers: Vec::new(),
            float,
            sve,
            stop: self.ctx.new_label("packed_done"),
        };
        let mut numbers = Vec::new();
        number_operands(kernel, &mut numbers);
        for number in numbers {
            if packing.numbers.iter().any(|(n, _)| *n == number) {
                continue;
            }
            let reg = packing.take()?;
            let value = frame.value(number)?;
            let gpr = match value {
                Value::Reg(gpr) => gpr,
                _ => {
                    self.load("x17", value);
                    "x17"
                }
            };
            match sve {
                true => self.emit(&format!("\tdup\tz{reg}.d, {gpr}")),
                false => self.emit(&format!("\tdup\tv{reg}.2d, {gpr}")),
            }
            packing.numbers.push((number, reg));
        }
        let len = frame.value(len)?;
        self.load("x11", len);
        self.emit("\tmov\tx10, #0");
        let top = self.ctx.new_label("packed");
        if sve {
            // p0 selects the elements of the group left, so the last group is a partial one
            let all = self.ctx.new_label("packed_all");
            self.emit("\twhilelo\tp0.d, x10, x11");
            self.emit(&format!("\tb.eq\t{all}"));
            self.emit(&format!("{top}:"));
            let (result, _) = self.packed_node(frame, &mut packing, kernel)?;
            let base = self.base(frame.value(out)?, "x9");
            self.emit(&format!(
                "\tst1d\t{{z{result}.d}}, p0, [{base}, x10, lsl #3]"
            ));
            self.emit("\tincd\tx10");
            self.emit("\twhilelo\tp0.d, x10, x11");
            self.emit(&format!("\tb.mi\t{top}"));
            self.emit(&format!("{all}:"));
            // past the end, since the last group may have been partial
            self.emit("\tmov\tx10, x11");
        } else {
            self.emit("\tlsr\tx11, x11, #1");
            self.emit("\tlsl\tx11, x11, #1");
            self.emit(&format!("\tcbz\tx11, {}", packing.stop));
            self.emit(&format!("{top}:"));
            let (result, _) = self.packed_node(frame, &mut packing, kernel)?;
            let base = self.base(frame.value(out)?, "x9");
            self.emit(&format!("\tadd\tx16, {base}, x10, lsl #3"));
            self.emit(&format!("\tstr\tq{result}, [x16]"));
            self.emit("\tadd\tx10, x10, #2");
            self.emit("\tcmp\tx10, x11");
            self.emit(&format!("\tb.lt\t{top}"));
        }
        self.emit(&format!("{}:", packing.stop));
        self.store(done, "x10");
        Ok(())
    }

    /// Emits the instructions for one node of a packed kernel inside the loop, returning the
    /// number of the vector register holding its results and whether the node owns that
    /// register, which a broadcast number does not.
    fn packed_node(
        &mut self,
        frame: &Frame,
        packing: &mut Packing,
        node: &Kernel,
    ) -> Result<(u32, bool), String> {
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
                let base = self.base(frame.value(*data)?, "x9");
                if packing.sve {
                    // the elements p0 leaves out are never read, so they cannot fault
                    self.emit(&format!(
                        "\tld1d\t{{z{reg}.d}}, p0/z, [{base}, x10, lsl #3]"
                    ));
                } else {
                    self.emit(&format!("\tadd\tx16, {base}, x10, lsl #3"));
                    self.emit(&format!("\tldr\tq{reg}, [x16]"));
                }
                Ok((reg, true))
            }
            Kernel::Binary(..) | Kernel::Neg(_) if packing.sve => {
                self.packed_sve(frame, packing, node)
            }
            Kernel::Binary(op, lhs, rhs) => {
                let (lhs, lhs_owned) = self.packed_node(frame, packing, lhs)?;
                let (rhs, rhs_owned) = self.packed_node(frame, packing, rhs)?;
                let dst = if lhs_owned { lhs } else { packing.take()? };
                let mnemonic = match (op, packing.float) {
                    (BinOp::Add, true) => "fadd",
                    (BinOp::Sub, true) => "fsub",
                    (BinOp::Mul, true) => "fmul",
                    (BinOp::Div, true) => {
                        // stop before a pair with a zero divisor, for the single loop to report
                        let zero = packing.take()?;
                        self.emit(&format!("\tfcmeq\tv{zero}.2d, v{rhs}.2d, #0.0"));
                        self.emit(&format!("\taddp\td{zero}, v{zero}.2d"));
                        self.emit(&format!("\tfmov\tx17, d{zero}"));
                        self.emit(&format!("\tcbnz\tx17, {}", packing.stop));
                        packing.give(zero);
                        "fdiv"
                    }
                    (BinOp::Add, false) => "add",
                    (BinOp::Sub, false) => "sub",
                    (BinOp::And, false) => "and",
                    (BinOp::Or, false) => "orr",
                    (BinOp::Xor, false) => "eor",
                    _ => return Err(format!("{op:?} cannot be packed")),
                };
                // the bitwise operations take whole registers of bytes
                let lanes = match op {
                    BinOp::And | BinOp::Or | BinOp::Xor => "16b",
                    _ => "2d",
                };
                self.emit(&format!(
                    "\t{mnemonic}\tv{dst}.{lanes}, v{lhs}.{lanes}, v{rhs}.{lanes}"
                ));
                if rhs_owned {
                    packing.give(rhs);
                }
                Ok((dst, true))
            }
            Kernel::Neg(operand) => {
                let (src, owned) = self.packed_node(frame, packing, operand)?;
                let dst = if owned { src } else { packing.take()? };
                let mnemonic = if packing.float { "fneg" } else { "neg" };
                self.emit(&format!("\t{mnemonic}\tv{dst}.2d, v{src}.2d"));
                Ok((dst, true))
            }
        }
    }

    /// Emits an operation of an SVE kernel, as [`Self::packed_node`] does. Arithmetic other than
    /// division takes three registers; division writes over its dividend, or over its divisor
    /// with `fdivr`, and otherwise copies the dividend first with `movprfx`.
    fn packed_sve(
        &mut self,
        frame: &Frame,
        packing: &mut Packing,
        node: &Kernel,
    ) -> Result<(u32, bool), String> {
        match node {
            Kernel::Binary(BinOp::Div, lhs, rhs) if packing.float => {
                let (lhs, lhs_owned) = self.packed_node(frame, packing, lhs)?;
                let (rhs, rhs_owned) = self.packed_node(frame, packing, rhs)?;
                // stop before a group with a zero divisor, for the single loop to report
                self.emit(&format!("\tfcmeq\tp1.d, p0/z, z{rhs}.d, #0.0"));
                self.emit("\tptest\tp0, p1.b");
                self.emit(&format!("\tb.ne\t{}", packing.stop));
                let dst = match (lhs_owned, rhs_owned) {
                    (true, _) => {
                        self.emit(&format!("\tfdiv\tz{lhs}.d, p0/m, z{lhs}.d, z{rhs}.d"));
                        if rhs_owned {
                            packing.give(rhs);
                        }
                        lhs
                    }
                    (false, true) => {
                        self.emit(&format!("\tfdivr\tz{rhs}.d, p0/m, z{rhs}.d, z{lhs}.d"));
                        rhs
                    }
                    (false, false) => {
                        let dst = packing.take()?;
                        self.emit(&format!("\tmovprfx\tz{dst}, z{lhs}"));
                        self.emit(&format!("\tfdiv\tz{dst}.d, p0/m, z{dst}.d, z{rhs}.d"));
                        dst
                    }
                };
                Ok((dst, true))
            }
            Kernel::Binary(op, lhs, rhs) => {
                let (lhs, lhs_owned) = self.packed_node(frame, packing, lhs)?;
                let (rhs, rhs_owned) = self.packed_node(frame, packing, rhs)?;
                let mnemonic = match (op, packing.float) {
                    (BinOp::Add, true) => "fadd",
                    (BinOp::Sub, true) => "fsub",
                    (BinOp::Mul, true) => "fmul",
                    (BinOp::Add, false) => "add",
                    (BinOp::Sub, false) => "sub",
                    // SVE2's, which wraps as stone's ints do
                    (BinOp::Mul, false) => "mul",
                    (BinOp::And, false) => "and",
                    (BinOp::Or, false) => "orr",
                    (BinOp::Xor, false) => "eor",
                    _ => return Err(format!("{op:?} cannot be packed")),
                };
                let dst = match (lhs_owned, rhs_owned) {
                    (true, _) => lhs,
                    (false, true) => rhs,
                    (false, false) => packing.take()?,
                };
                self.emit(&format!("\t{mnemonic}\tz{dst}.d, z{lhs}.d, z{rhs}.d"));
                if lhs_owned && rhs_owned {
                    packing.give(rhs);
                }
                Ok((dst, true))
            }
            Kernel::Neg(operand) => {
                let (src, owned) = self.packed_node(frame, packing, operand)?;
                let dst = if owned { src } else { packing.take()? };
                let mnemonic = if packing.float { "fneg" } else { "neg" };
                self.emit(&format!("\t{mnemonic}\tz{dst}.d, p0/m, z{src}.d"));
                Ok((dst, true))
            }
            Kernel::Number(_) | Kernel::Element(_) => self.packed_node(frame, packing, node),
        }
    }

    /// Loads `src` into register `reg`, unless it is already there.
    fn load(&mut self, reg: &'static str, src: Value) {
        match src {
            Value::Reg(from) if from == reg => {}
            Value::Reg(from) => self.emit(&format!("\tmov\t{reg}, {from}")),
            Value::Freg(from) => self.emit(&format!("\tfmov\t{reg}, {from}")),
            Value::Stack(offset) => {
                let slot = self.slot(offset);
                self.emit(&format!("\tldr\t{reg}, {slot}"));
            }
            Value::Imm(n) => self.mov_imm(reg, n),
        }
    }

    /// Stores register `reg` into `dst`, unless `dst` is that register.
    fn store(&mut self, dst: Value, reg: &'static str) {
        match dst {
            Value::Reg(to) if to == reg => {}
            Value::Reg(to) => self.emit(&format!("\tmov\t{to}, {reg}")),
            Value::Freg(to) => self.emit(&format!("\tfmov\t{to}, {reg}")),
            Value::Stack(offset) => {
                let slot = self.slot(offset);
                self.emit(&format!("\tstr\t{reg}, {slot}"));
            }
            Value::Imm(_) => {}
        }
    }

    /// Moves `src` into `dst`, going through `x16` when `dst` is in memory and `src` is not in a
    /// register.
    fn mov(&mut self, dst: Value, src: Value) {
        if dst == src {
            return;
        }
        match (dst, src) {
            (Value::Freg(to), _) => self.load_float(to, src),
            (_, Value::Freg(from)) => self.store_float(dst, from),
            (Value::Reg(reg), _) => self.load(reg, src),
            (_, Value::Reg(reg)) => self.store(dst, reg),
            _ => {
                let reg = self.operand(src, "x16");
                self.store(dst, reg);
            }
        }
    }

    /// Returns a register holding `value`, loading it into `scratch` unless it is already in one.
    /// Zero is `xzr`, so this is only for operands, never for addresses.
    fn operand(&mut self, value: Value, scratch: &'static str) -> &'static str {
        match value {
            Value::Reg(reg) => reg,
            Value::Imm(0) => "xzr",
            _ => {
                self.load(scratch, value);
                scratch
            }
        }
    }

    /// Returns a register holding `value`, loading it into `scratch` if needed, even for zero, so
    /// it works as an address or as the first operand of an instruction with an immediate.
    fn base(&mut self, value: Value, scratch: &'static str) -> &'static str {
        match value {
            Value::Reg(reg) => reg,
            _ => {
                self.load(scratch, value);
                scratch
            }
        }
    }

    /// Moves a float's bits from `value` into the `d` register `float`. A constant that `fmov`
    /// encodes is one instruction (`fmov d3, #0.5`), and any other but zero is read from the
    /// `.rodata` pool through `x16` (`adrp`, then `ldr d3, [x16, :lo12:.Lf64_..]`) rather than
    /// built in a general register first.
    fn load_float(&mut self, float: &str, value: Value) {
        match value {
            Value::Freg(from) if from == float => {}
            Value::Freg(from) => self.emit(&format!("\tfmov\t{float}, {from}")),
            Value::Stack(offset) => {
                let slot = self.slot(offset);
                self.emit(&format!("\tldr\t{float}, {slot}"));
            }
            Value::Imm(bits) if bits != 0 => {
                let value = f64::from_bits(bits as u64);
                if float_imm(value).is_some() {
                    // the shortest text that reads back as the value, which fmov's always is
                    self.emit(&format!("\tfmov\t{float}, #{value:?}"));
                } else {
                    let constant = self.ctx.float_constant(bits);
                    self.emit(&format!("\tadrp\tx16, {constant}"));
                    self.emit(&format!("\tldr\t{float}, [x16, :lo12:{constant}]"));
                }
            }
            _ => {
                let reg = self.operand(value, "x16");
                self.emit(&format!("\tfmov\t{float}, {reg}"));
            }
        }
    }

    /// Moves a float's bits from the `d` register `float` into `dst`.
    fn store_float(&mut self, dst: Value, float: &str) {
        match dst {
            Value::Freg(to) if to == float => {}
            Value::Freg(to) => self.emit(&format!("\tfmov\t{to}, {float}")),
            Value::Reg(reg) => self.emit(&format!("\tfmov\t{reg}, {float}")),
            Value::Stack(offset) => {
                let slot = self.slot(offset);
                self.emit(&format!("\tstr\t{float}, {slot}"));
            }
            Value::Imm(_) => {}
        }
    }

    /// Returns a `d` register holding the float `value`, moving it into `scratch` unless it is in
    /// one already.
    fn float_operand(&mut self, value: Value, scratch: &'static str) -> &'static str {
        match value {
            Value::Freg(reg) => reg,
            _ => {
                self.load_float(scratch, value);
                scratch
            }
        }
    }

    /// Returns the `d` register to compute a float for `dst` in: its own, or `d0`.
    fn float_target(dst: Value) -> &'static str {
        match dst {
            Value::Freg(reg) => reg,
            _ => "d0",
        }
    }

    /// Emits a comparison of `lhs` with the constant `n`, as `cmp` or `cmn` when the constant
    /// fits, and through `x11` otherwise. `lhs` is never `xzr` here, since the immediate forms
    /// read register 31 as `sp`.
    fn compare_with(&mut self, lhs: Value, n: i64) {
        let lhs = self.base(lhs, "x10");
        if fits_arith(n) {
            self.emit(&format!("\tcmp\t{lhs}, #{n}"));
        } else if n != i64::MIN && fits_arith(-n) {
            self.emit(&format!("\tcmn\t{lhs}, #{}", -n));
        } else {
            self.mov_imm("x11", n);
            self.emit(&format!("\tcmp\t{lhs}, x11"));
        }
    }

    /// Emits a signed comparison of `lhs` with `rhs`, swapping them when only `lhs` is an
    /// immediate, and returns the condition that then says whether `cond` held.
    fn compare_ints(&mut self, cond: Cond, lhs: Value, rhs: Value) -> Cond {
        let (cond, lhs, rhs) = match (lhs, rhs) {
            (Value::Imm(_), Value::Reg(_) | Value::Stack(_)) => (cond.swap(), rhs, lhs),
            _ => (cond, lhs, rhs),
        };
        match rhs {
            Value::Imm(n) => self.compare_with(lhs, n),
            _ => {
                let lhs = self.operand(lhs, "x10");
                let rhs = self.operand(rhs, "x11");
                self.emit(&format!("\tcmp\t{lhs}, {rhs}"));
            }
        }
        cond
    }

    /// Emits `fcmp` of the floats `lhs` and `rhs`, through `d0` and `d1`.
    fn compare_floats(&mut self, lhs: Value, rhs: Value) {
        self.load_float("d0", lhs);
        self.load_float("d1", rhs);
        self.emit("\tfcmp\td0, d1");
    }

    /// Jumps to `then` when condition `yes` holds and to `otherwise` when `no` does, leaving out
    /// a jump to `next`, the block that follows.
    fn branch(
        &mut self,
        frame: &Frame,
        (yes, no): (&str, &str),
        then: BlockId,
        otherwise: BlockId,
        next: BlockId,
    ) {
        if then == next {
            self.emit(&format!("\tb.{no}\t{}", frame.blocks[otherwise.0]));
        } else {
            self.emit(&format!("\tb.{yes}\t{}", frame.blocks[then.0]));
            if otherwise != next {
                self.emit(&format!("\tb\t{}", frame.blocks[otherwise.0]));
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
                    self.emit(&format!("\tb\t{}", frame.blocks[target.0]));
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
                        self.emit(&format!("\tb\t{}", frame.blocks[target.0]));
                    }
                }
                value => {
                    let reg = self.operand(value, "x10");
                    if *then == next {
                        self.emit(&format!("\tcbz\t{reg}, {}", frame.blocks[otherwise.0]));
                    } else {
                        self.emit(&format!("\tcbnz\t{reg}, {}", frame.blocks[then.0]));
                        if *otherwise != next {
                            self.emit(&format!("\tb\t{}", frame.blocks[otherwise.0]));
                        }
                    }
                }
            },
            Terminator::TestBranch {
                value,
                mask,
                then,
                otherwise,
            } => {
                // a run of ones from bit 0 is always a logical immediate
                let reg = self.operand(frame.value(*value)?, "x10");
                self.emit(&format!("\ttst\t{reg}, #{mask}"));
                self.branch(frame, ("ne", "eq"), *then, *otherwise, next);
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
                let zero_test = matches!(cond, Cond::Eq | Cond::Ne) && !*float;
                let tested = match (lhs, rhs) {
                    (Value::Imm(_), Value::Imm(_)) => None,
                    (value, Value::Imm(0)) | (Value::Imm(0), value) if zero_test => Some(value),
                    _ => None,
                };
                if let Some(value) = tested {
                    // cbz and cbnz compare with zero and branch in one
                    let reg = self.operand(value, "x10");
                    let (zero, nonzero) = match cond {
                        Cond::Eq => (then, otherwise),
                        _ => (otherwise, then),
                    };
                    if *nonzero == next {
                        self.emit(&format!("\tcbz\t{reg}, {}", frame.blocks[zero.0]));
                    } else {
                        self.emit(&format!("\tcbnz\t{reg}, {}", frame.blocks[nonzero.0]));
                        if *zero != next {
                            self.emit(&format!("\tb\t{}", frame.blocks[zero.0]));
                        }
                    }
                } else if *float {
                    self.compare_floats(lhs, rhs);
                    self.branch(frame, float_cc(*cond), *then, *otherwise, next);
                } else {
                    let cond = self.compare_ints(*cond, lhs, rhs);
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
                self.emit(&format!("\tb\t{label}"));
            }
            Terminator::Return(values) => {
                let values = values
                    .iter()
                    .map(|value| frame.value(*value))
                    .collect::<Result<Vec<_>, _>>()?;
                // results past the registers go to the caller's frame, before any is moved
                for (j, value) in values.iter().enumerate().skip(RESULT_REGS.len()) {
                    let offset = 16 + 8 * (frame.stack_params + j - RESULT_REGS.len()) as i64;
                    if offset > MAX_SCALED_OFFSET {
                        return Err("a function returns too many values".to_string());
                    }
                    let reg = self.operand(*value, "x9");
                    self.emit(&format!("\tstr\t{reg}, [x29, #{offset}]"));
                }
                match values[..] {
                    [] => self.emit("\tmov\tx0, #0"),
                    [value] => self.load("x0", value),
                    _ => {
                        let moves: Vec<(Value, Value)> = RESULT_REGS
                            .iter()
                            .zip(&values)
                            .map(|(reg, value)| (Value::Reg(reg), *value))
                            .collect();
                        for (to, from) in parallel_moves(&moves, Value::Reg("x9")) {
                            self.mov(to, from);
                        }
                    }
                }
                if next.0 < frame.blocks.len() {
                    self.emit(&format!("\tb\t{}", frame.epilogue));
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
                let target = self.target(dst);
                // a byte load into the low half clears the rest
                self.emit(&format!("\tldrb\tw{}, {byte}", &target[1..]));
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
                let target = match dst {
                    Value::Freg(reg) => reg,
                    _ => self.target(dst),
                };
                self.emit(&format!("\tldr\t{target}, {slot}"));
                self.store(dst, target);
            }

            Inst::DataSet {
                data,
                index,
                value,
                offset,
                bytes: true,
            } => {
                let (data, index, value) = (
                    frame.value(*data)?,
                    frame.value(*index)?,
                    frame.value(*value)?,
                );
                let byte = self.byte_slot(data, index, *offset);
                let reg = match self.operand(value, "x16") {
                    "xzr" => "wzr".to_string(),
                    reg => format!("w{}", &reg[1..]),
                };
                self.emit(&format!("\tstrb\t{reg}, {byte}"));
            }

            Inst::DataSet {
                data,
                index,
                value,
                offset,
                bytes: false,
            } => {
                let (data, index, value) = (
                    frame.value(*data)?,
                    frame.value(*index)?,
                    frame.value(*value)?,
                );
                let slot = self.data_slot(data, index, *offset);
                let reg = match value {
                    Value::Freg(reg) => reg,
                    _ => self.operand(value, "x16"),
                };
                self.emit(&format!("\tstr\t{reg}, {slot}"));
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
                self.store(dst, "x11");
            }

            Inst::ListData { dst, list } => {
                let (dst, list) = (frame.reg(*dst)?, frame.value(*list)?);
                let base = self.base(list, "x9");
                let target = self.target(dst);
                self.emit(&format!("\tldr\t{target}, [{base}, #16]"));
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
                let dividend = self.operand(lhs, "x10");
                match rhs {
                    Value::Imm(divisor) if divisor != 0 && divisor != -1 => {
                        if *op == BinOp::Div {
                            self.divide_by_constant(dividend, divisor);
                        } else {
                            self.remainder_by_constant(dividend, divisor);
                        }
                    }
                    _ => {
                        let divisor = self.base(rhs, "x11");
                        // sdiv gives 0 for both of these rather than failing, so report them
                        // like the interpreter
                        let by_zero = self.fail_here("division by zero");
                        let divide = self.ctx.new_label("divide");
                        let done = self.ctx.new_label("divided");
                        self.emit(&format!("\tcbz\t{divisor}, {by_zero}"));
                        self.emit(&format!("\tcmn\t{divisor}, #1"));
                        self.emit(&format!("\tb.ne\t{divide}"));
                        if *op == BinOp::Div {
                            let overflow = self.fail_here("integer overflow in division");
                            // only the minimum overflows when negated
                            self.emit(&format!("\tnegs\tx9, {dividend}"));
                            self.emit(&format!("\tb.vs\t{overflow}"));
                        } else {
                            // anything % -1 is 0, including the minimum
                            self.emit("\tmov\tx9, #0");
                        }
                        self.emit(&format!("\tb\t{done}"));
                        self.emit(&format!("{divide}:"));
                        self.emit(&format!("\tsdiv\tx9, {dividend}, {divisor}"));
                        if *op == BinOp::Rem {
                            self.emit(&format!("\tmsub\tx9, x9, {divisor}, {dividend}"));
                        }
                        self.emit(&format!("{done}:"));
                    }
                }
                self.store(dst, "x9");
            }

            Inst::Binary {
                op: BinOp::Pow,
                dst,
                lhs,
                rhs,
            } => {
                let (dst, lhs, rhs) = (frame.reg(*dst)?, frame.value(*lhs)?, frame.value(*rhs)?);
                self.load("x10", lhs);
                self.load("x11", rhs);
                if !matches!(rhs, Value::Imm(n) if n >= 0) {
                    let negative = self.fail_here("negative exponent");
                    self.emit("\tcmp\tx11, #0");
                    self.emit(&format!("\tb.lt\t{negative}"));
                }
                self.emit("\tmov\tx9, #1");
                self.power_loop("mul\tx9, x9, x10", "mul\tx10, x10, x10");
                self.store(dst, "x9");
            }

            Inst::Binary { op, dst, lhs, rhs } => {
                let (dst, mut lhs, mut rhs) =
                    (frame.reg(*dst)?, frame.value(*lhs)?, frame.value(*rhs)?);
                // `a + b` is `b + a`, so an immediate can go second, where `add` takes it
                if matches!(
                    op,
                    BinOp::Add | BinOp::Mul | BinOp::And | BinOp::Or | BinOp::Xor
                ) && matches!(lhs, Value::Imm(_))
                {
                    std::mem::swap(&mut lhs, &mut rhs);
                }
                let target = self.target(dst);
                // not xzr, which the immediate forms would read as sp
                let left = self.base(lhs, "x10");
                let name = match op {
                    BinOp::Add => "add",
                    BinOp::Sub => "sub",
                    BinOp::Mul => "mul",
                    BinOp::And => "and",
                    BinOp::Or => "orr",
                    BinOp::Xor => "eor",
                    BinOp::Shl => "lsl",
                    BinOp::Shr => "asr",
                    BinOp::DivUnchecked => return Err("int division is always checked".to_string()),
                    BinOp::Div | BinOp::Rem | BinOp::Pow => {
                        return Err(format!("{op:?} is emitted separately"));
                    }
                };
                match (op, rhs) {
                    (BinOp::Add | BinOp::Sub, Value::Imm(n)) if fits_arith(n) => {
                        self.emit(&format!("\t{name}\t{target}, {left}, #{n}"));
                    }
                    // a shift, or a shifted add for one more than a power of two, as in `3 * n`
                    (BinOp::Mul, Value::Imm(n)) if n > 1 && n & (n - 1) == 0 => {
                        let shift = n.trailing_zeros();
                        self.emit(&format!("\tlsl\t{target}, {left}, #{shift}"));
                    }
                    (BinOp::Mul, Value::Imm(n)) if n > 2 && (n - 1) & (n - 2) == 0 => {
                        let shift = (n - 1).trailing_zeros();
                        self.emit(&format!("\tadd\t{target}, {left}, {left}, lsl #{shift}"));
                    }
                    (BinOp::Add | BinOp::Sub, Value::Imm(n)) if n != i64::MIN && fits_arith(-n) => {
                        let flipped = if *op == BinOp::Add { "sub" } else { "add" };
                        self.emit(&format!("\t{flipped}\t{target}, {left}, #{}", -n));
                    }
                    (BinOp::Xor, Value::Imm(-1)) => self.emit(&format!("\tmvn\t{target}, {left}")),
                    (BinOp::And | BinOp::Or | BinOp::Xor, Value::Imm(n)) if logical_imm(n) => {
                        self.emit(&format!("\t{name}\t{target}, {left}, #{n}"));
                    }
                    // the processor takes a count's low 6 bits, as `BinOp::Shl` does
                    (BinOp::Shl | BinOp::Shr, Value::Imm(n)) => {
                        self.emit(&format!("\t{name}\t{target}, {left}, #{}", n & 63));
                    }
                    _ => {
                        let right = self.operand(rhs, "x11");
                        self.emit(&format!("\t{name}\t{target}, {left}, {right}"));
                    }
                }
                self.store(dst, target);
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
                self.load_float("d1", lhs);
                self.emit("\tfmov\td0, #1.0");
                let negative = match rhs {
                    Value::Imm(n) => {
                        // the magnitude of the minimum is 2^63, which lsr reads correctly
                        self.mov_imm("x11", n.unsigned_abs() as i64);
                        Some(n < 0)
                    }
                    _ => {
                        self.load("x10", rhs);
                        self.emit("\tcmp\tx10, #0");
                        self.emit("\tcneg\tx11, x10, lt");
                        None
                    }
                };
                self.power_loop("fmul\td0, d0, d1", "fmul\td1, d1, d1");
                let reciprocal = |r#gen: &mut Self| {
                    r#gen.emit("\tfmov\td1, #1.0");
                    r#gen.emit("\tfdiv\td0, d1, d0");
                };
                match negative {
                    Some(true) => reciprocal(self),
                    Some(false) => {}
                    None => {
                        let done = self.ctx.new_label("powered");
                        self.emit("\tcmp\tx10, #0");
                        self.emit(&format!("\tb.ge\t{done}"));
                        reciprocal(self);
                        self.emit(&format!("{done}:"));
                    }
                }
                self.store_float(dst, "d0");
            }

            Inst::FloatBinary {
                op: op @ (BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div | BinOp::DivUnchecked),
                dst,
                lhs,
                rhs,
            } => {
                let (dst, lhs, rhs) = (frame.reg(*dst)?, frame.value(*lhs)?, frame.value(*rhs)?);
                let left = self.float_operand(lhs, "d0");
                let right = self.float_operand(rhs, "d1");
                let name = match op {
                    BinOp::Add => "fadd",
                    BinOp::Sub => "fsub",
                    BinOp::Mul => "fmul",
                    BinOp::DivUnchecked => "fdiv",
                    _ => {
                        self.fail_on_float_zero(right);
                        "fdiv"
                    }
                };
                let target = Self::float_target(dst);
                self.emit(&format!("\t{name}\t{target}, {left}, {right}"));
                self.store_float(dst, target);
            }

            Inst::FloatBinary { op, dst, lhs, rhs } => {
                let (dst, lhs, rhs) = (frame.reg(*dst)?, frame.value(*lhs)?, frame.value(*rhs)?);
                self.load_float("d0", lhs);
                self.load_float("d1", rhs);
                match op {
                    BinOp::Rem => {
                        // fmod is exact, with the dividend's sign, as Rust's `%` is
                        self.fail_on_float_zero("d1");
                        self.uses_fmod = true;
                        self.emit("\tbl\tstone.fmod");
                    }
                    _ => return Err(format!("float {op:?} is emitted separately")),
                }
                self.store_float(dst, "d0");
            }

            Inst::FloatNeg { dst, src } | Inst::FloatAbs { dst, src }
                if matches!(frame.reg(*dst)?, Value::Freg(_)) =>
            {
                let (dst, src) = (frame.reg(*dst)?, frame.value(*src)?);
                // flips or clears the sign bit, which also changes 0.0 and nan like the
                // interpreter
                let src = self.float_operand(src, "d0");
                let target = Self::float_target(dst);
                let name = match inst {
                    Inst::FloatNeg { .. } => "fneg",
                    _ => "fabs",
                };
                self.emit(&format!("\t{name}\t{target}, {src}"));
            }

            Inst::Neg { dst, src } | Inst::FloatNeg { dst, src } | Inst::FloatAbs { dst, src } => {
                let (dst, src) = (frame.reg(*dst)?, frame.value(*src)?);
                let target = self.target(dst);
                let src = self.operand(src, "x10");
                match inst {
                    Inst::Neg { .. } => self.emit(&format!("\tneg\t{target}, {src}")),
                    // flip the sign bit, which also negates 0.0 and nan like the interpreter
                    Inst::FloatNeg { .. } => {
                        self.emit(&format!("\teor\t{target}, {src}, #0x8000000000000000"))
                    }
                    _ => self.emit(&format!("\tand\t{target}, {src}, #0x7fffffffffffffff")),
                }
                self.store(dst, target);
            }

            Inst::Not { dst, src } => {
                let (dst, src) = (frame.reg(*dst)?, frame.value(*src)?);
                let target = self.target(dst);
                self.compare_with(src, 0);
                self.emit(&format!("\tcset\t{target}, eq"));
                self.store(dst, target);
            }

            Inst::BitCount { dst, src, leading } => {
                let (dst, src) = (frame.reg(*dst)?, frame.value(*src)?);
                let target = self.target(dst);
                let src = self.base(src, "x10");
                if *leading {
                    self.emit(&format!("\tclz\t{target}, {src}"));
                } else {
                    self.emit(&format!("\trbit\t{target}, {src}"));
                    self.emit(&format!("\tclz\t{target}, {target}"));
                }
                self.store(dst, target);
            }

            Inst::Compare {
                cond,
                float,
                dst,
                lhs,
                rhs,
            } => {
                let (dst, lhs, rhs) = (frame.reg(*dst)?, frame.value(*lhs)?, frame.value(*rhs)?);
                let holds = if *float {
                    self.compare_floats(lhs, rhs);
                    float_cc(*cond).0
                } else {
                    cc(self.compare_ints(*cond, lhs, rhs))
                };
                let target = self.target(dst);
                self.emit(&format!("\tcset\t{target}, {holds}"));
                self.store(dst, target);
            }

            Inst::LoadGlobal { dst, name, checked } => {
                let dst = frame.reg(*dst)?;
                let label = global_label(name);
                if *checked {
                    // a tuple's values are its own globals, all assigned together
                    let name = variable_of(name);
                    let fail = self.fail_here(&format!("'{name}' is used before it is assigned"));
                    self.emit(&format!("\tadrp\tx16, {label}.set"));
                    self.emit(&format!("\tldr\tx17, [x16, :lo12:{label}.set]"));
                    self.emit(&format!("\tcbz\tx17, {fail}"));
                }
                let target = self.target(dst);
                self.emit(&format!("\tadrp\tx16, {label}"));
                self.emit(&format!("\tldr\t{target}, [x16, :lo12:{label}]"));
                self.store(dst, target);
            }

            Inst::GpuMinLen { dst, record } => {
                let dst = frame.reg(*dst)?;
                let label = crate::codegen::gpu::min_length_label(*record);
                let target = self.target(dst);
                self.emit(&format!("\tadrp\tx16, {label}"));
                self.emit(&format!("\tldr\t{target}, [x16, :lo12:{label}]"));
                self.store(dst, target);
            }

            Inst::StoreGlobal { name, src } => {
                let label = global_label(name);
                let src = frame.value(*src)?;
                let reg = self.operand(src, "x10");
                self.emit(&format!("\tadrp\tx16, {label}"));
                self.emit(&format!("\tstr\t{reg}, [x16, :lo12:{label}]"));
                self.emit(&format!("\tadrp\tx16, {label}.set"));
                self.emit("\tmov\tx17, #1");
                self.emit(&format!("\tstr\tx17, [x16, :lo12:{label}.set]"));
            }

            Inst::StrAddr { dst, text } => {
                let dst = frame.reg(*dst)?;
                let label = self.ctx.intern_string(text);
                let target = self.target(dst);
                super::address(self, target, &label);
                self.store(dst, target);
            }

            Inst::BytesAddr { dst, bytes } => {
                let dst = frame.reg(*dst)?;
                let label = self.ctx.intern_bytes(bytes);
                let target = self.target(dst);
                super::address(self, target, &label);
                self.store(dst, target);
            }

            Inst::EnumTag { dst, value } => {
                let (dst, value) = (frame.reg(*dst)?, frame.value(*value)?);
                let base = self.base(value, "x10");
                let target = self.target(dst);
                self.emit(&format!("\tldr\t{target}, [{base}]"));
                self.store(dst, target);
            }

            Inst::FieldGet { dst, value, slot } => {
                let (dst, value) = (frame.reg(*dst)?, frame.value(*value)?);
                let base = self.base(value, "x10");
                let target = self.target(dst);
                let offset = FIELDS_OFFSET + 8 * *slot as i64;
                self.emit(&format!("\tldr\t{target}, [{base}, #{offset}]"));
                self.store(dst, target);
            }

            Inst::FieldInit { value, slot, src } => {
                let (value, src) = (frame.value(*value)?, frame.value(*src)?);
                let base = self.base(value, "x10");
                let reg = self.operand(src, "x16");
                let offset = FIELDS_OFFSET + 8 * *slot as i64;
                self.emit(&format!("\tstr\t{reg}, [{base}, #{offset}]"));
            }

            Inst::StackEnum {
                dst,
                tag,
                kinds,
                at,
                ..
            } => {
                // the allocator header 0 says it is in a frame, then the count, tag, and kinds
                let header = frame.room + *at as i64;
                if fits_arith(header) {
                    self.emit(&format!("\tadd\tx16, sp, #{header}"));
                } else {
                    self.mov_imm("x17", header);
                    self.emit("\tadd\tx16, sp, x17");
                }
                self.emit("\tmov\tx17, #1");
                self.emit("\tstp\txzr, x17, [x16]");
                self.load("x17", frame.value(*tag)?);
                self.emit("\tstr\tx17, [x16, #16]");
                self.mov_imm("x17", *kinds);
                self.emit("\tstr\tx17, [x16, #24]");
                let dst = frame.reg(*dst)?;
                let target = self.target(dst);
                self.emit(&format!("\tadd\t{target}, x16, #{FIELDS_OFFSET}"));
                self.store(dst, target);
            }

            Inst::VariantStatic { dst, tag } => {
                let dst = frame.reg(*dst)?;
                let target = self.target(dst);
                super::address(self, target, &variant_label(*tag));
                self.store(dst, target);
            }

            Inst::FunctionAddress { dst, label } => {
                let dst = frame.reg(*dst)?;
                let target = self.target(dst);
                super::address(self, target, label);
                self.store(dst, target);
            }

            Inst::FunctionStatic { dst, label } => {
                let dst = frame.reg(*dst)?;
                let target = self.target(dst);
                super::address(self, "x16", label);
                super::address(self, target, &function_static(label));
                self.emit(&format!("\tstr\tx16, [{target}]"));
                self.store(dst, target);
            }

            Inst::ListLen { dst, list } => {
                let (dst, list) = (frame.reg(*dst)?, frame.value(*list)?);
                let base = self.base(list, "x10");
                let target = self.target(dst);
                self.emit(&format!("\tldr\t{target}, [{base}]"));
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
                let width = i64::from(*width);
                let base = self.base(text, "x10");
                let byte = match index {
                    // the scaled offset form takes a multiple of the width
                    Value::Imm(n) if n % width == 0 && (0..4096).contains(&(n / width)) => {
                        format!("[{base}, #{n}]")
                    }
                    _ => format!("[{base}, {}]", self.base(index, "x11")),
                };
                let target = self.target(dst);
                // a narrower load into the low half clears the rest
                let low = &target[1..];
                match width {
                    1 => self.emit(&format!("\tldrb\tw{low}, {byte}")),
                    2 => self.emit(&format!("\tldrh\tw{low}, {byte}")),
                    4 => self.emit(&format!("\tldr\tw{low}, {byte}")),
                    _ => self.emit(&format!("\tldr\t{target}, {byte}")),
                }
                self.store(dst, target);
            }

            Inst::StrLen { dst, text } => {
                let (dst, text) = (frame.reg(*dst)?, frame.value(*text)?);
                let base = self.base(text, "x10");
                let target = self.target(dst);
                // a string's length is in its header, before its count
                self.emit(&format!("\tldur\t{target}, [{base}, #-16]"));
                self.store(dst, target);
            }

            Inst::ListLoad { dst, list, index } => {
                let natural = frame.natural(*index);
                let (dst, list, index) =
                    (frame.reg(*dst)?, frame.value(*list)?, frame.value(*index)?);
                let slot = self.list_slot(list, index, Some(natural));
                let target = self.target(dst);
                self.emit(&format!("\tldr\t{target}, {slot}"));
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
                let target = match dst {
                    Value::Freg(reg) => reg,
                    _ => self.target(dst),
                };
                self.emit(&format!("\tldr\t{target}, {slot}"));
                self.store(dst, target);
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
                // `old` may share a register with `value`, so the old element waits in x9
                if old.is_some() {
                    self.emit(&format!("\tldr\tx9, {slot}"));
                }
                let reg = self.operand(value, "x16");
                self.emit(&format!("\tstr\t{reg}, {slot}"));
                if let Some(old) = old {
                    self.store(frame.reg(*old)?, "x9");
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
                let reg = match value {
                    Value::Freg(reg) => reg,
                    _ => self.operand(value, "x16"),
                };
                self.emit(&format!("\tstr\t{reg}, {slot}"));
            }

            Inst::ListInit { list, index, value } => {
                let (list, value) = (frame.value(*list)?, frame.value(*value)?);
                let slot = self.list_slot(list, Value::Imm(*index as i64), None);
                let reg = self.operand(value, "x16");
                self.emit(&format!("\tstr\t{reg}, {slot}"));
            }

            Inst::Retain { src } => match frame.value(*src)? {
                // none, or a variable never assigned
                Value::Imm(0) => {}
                Value::Imm(_) => return Err("only a pointer can be retained".to_string()),
                value => {
                    let base = self.base(value, "x10");
                    let skip = self.ctx.new_label("retained");
                    self.emit(&format!("\tcbz\t{base}, {skip}"));
                    self.emit(&format!("\tldur\tx16, [{base}, #-8]"));
                    self.emit("\tadd\tx16, x16, #1");
                    self.emit(&format!("\tstur\tx16, [{base}, #-8]"));
                    self.emit(&format!("{skip}:"));
                }
            },

            Inst::Release { src, kind } => match frame.value(*src)? {
                Value::Imm(0) => {}
                Value::Imm(_) => return Err("only a pointer can be released".to_string()),
                value => {
                    let base = self.base(value, "x10");
                    let skip = self.ctx.new_label("released");
                    self.emit(&format!("\tcbz\t{base}, {skip}"));
                    self.emit(&format!("\tldur\tx16, [{base}, #-8]"));
                    self.emit("\tsubs\tx16, x16, #1");
                    self.emit(&format!("\tstur\tx16, [{base}, #-8]"));
                    self.emit(&format!("\tb.ne\t{skip}"));
                    // the last reference is gone, and the free routines take it in x9
                    self.load("x9", Value::Reg(base));
                    let routine = match kind {
                        RcKind::Str => "stone.free_str",
                        RcKind::List => "stone.free_list",
                        RcKind::Enum => "stone.free_enum",
                    };
                    self.emit(&format!("\tbl\t{routine}"));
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
                // first by `stone.list_copy`, which takes and returns it in x9
                self.load("x9", src);
                let skip = self.ctx.new_label("unique");
                if *maybe_null {
                    self.emit(&format!("\tcbz\tx9, {skip}"));
                }
                self.emit("\tldur\tx16, [x9, #-8]");
                self.emit("\tcmp\tx16, #1");
                self.emit(&format!("\tb.eq\t{skip}"));
                self.emit("\tbl\tstone.list_copy");
                self.emit(&format!("{skip}:"));
                self.store(dst, "x9");
            }

            Inst::IntSum {
                sum,
                done,
                data,
                from,
                to,
                bytes,
            } => {
                // two slots at a time into v16, which holds no vreg; x9 counts the slots, x10
                // holds where the whole pairs end, and x17 points at the next pair; over bytes,
                // sixteen at a time, which `uaddlv` adds into the low lane of v17
                let (lanes, scale) = if *bytes { (16, "") } else { (2, ", lsl #3") };
                let (sum, done) = (frame.reg(*sum)?, frame.reg(*done)?);
                let (data, from, to) =
                    (frame.value(*data)?, frame.value(*from)?, frame.value(*to)?);
                let (top, end) = (self.ctx.new_label("sum"), self.ctx.new_label("sum_done"));
                self.load("x9", from);
                self.load("x10", to);
                self.emit("\teor\tv16.16b, v16.16b, v16.16b");
                // nothing when `to` is not past `from`, else whole pairs that leave at least one
                // slot; a count too large to be one wraps negative and adds nothing
                self.emit("\tcmp\tx9, x10");
                self.emit(&format!("\tb.ge\t{end}"));
                self.emit("\tsub\tx10, x10, x9");
                self.emit("\tsub\tx10, x10, #1");
                self.emit(&format!("\tands\tx10, x10, #-{lanes}"));
                self.emit(&format!("\tb.le\t{end}"));
                self.emit("\tadd\tx10, x10, x9");
                let base = self.base(data, "x11");
                self.emit(&format!("\tadd\tx17, {base}, x9{scale}"));
                self.emit(&format!("{top}:"));
                self.emit("\tldr\tq17, [x17]");
                if *bytes {
                    // writing the low lane clears the rest of the register
                    self.emit("\tuaddlv\th17, v17.16b");
                }
                self.emit("\tadd\tv16.2d, v16.2d, v17.2d");
                self.emit("\tadd\tx17, x17, #16");
                self.emit(&format!("\tadd\tx9, x9, #{lanes}"));
                self.emit("\tcmp\tx9, x10");
                self.emit(&format!("\tb.lt\t{top}"));
                self.emit(&format!("{end}:"));
                self.emit("\taddp\td16, v16.2d");
                self.emit("\tfmov\tx11, d16");
                self.store(sum, "x11");
                self.store(done, "x9");
            }

            Inst::FloatPair { op, dsts, lhs, rhs } => {
                let lhs = [frame.value(lhs[0])?, frame.value(lhs[1])?];
                let rhs = [frame.value(rhs[0])?, frame.value(rhs[1])?];
                let dsts = [frame.reg(dsts[0])?, frame.reg(dsts[1])?];
                // lane 0's zero divisor fails first, as its turn came first
                if *op == Some(BinOp::Div) {
                    for divisor in rhs {
                        self.load_float("d1", divisor);
                        self.fail_on_float_zero("d1");
                    }
                }
                // lane 0 in the low half and lane 1 in the high half of v0, and the right
                // operands likewise in v1
                self.load_float("d0", lhs[0]);
                self.load_float("d2", lhs[1]);
                self.emit("\tins\tv0.d[1], v2.d[0]");
                match op {
                    None => self.emit("\tfsqrt\tv0.2d, v0.2d"),
                    Some(BinOp::Div | BinOp::DivUnchecked) => {
                        self.load_float("d1", rhs[0]);
                        self.load_float("d2", rhs[1]);
                        self.emit("\tins\tv1.d[1], v2.d[0]");
                        self.emit("\tfdiv\tv0.2d, v0.2d, v1.2d");
                    }
                    Some(op) => return Err(format!("no pair of float {op:?}")),
                }
                self.emit("\tdup\td1, v0.d[1]");
                self.store_float(dsts[0], "d0");
                self.store_float(dsts[1], "d1");
            }

            Inst::FloatSqrt { dst, src } => {
                let (dst, src) = (frame.reg(*dst)?, frame.value(*src)?);
                let src = self.float_operand(src, "d0");
                let target = Self::float_target(dst);
                self.emit(&format!("\tfsqrt\t{target}, {src}"));
                self.store_float(dst, target);
            }

            Inst::ReducePio2 { n, hi, lo, src } => {
                let src = frame.value(*src)?;
                self.load("x9", src);
                self.emit(&format!("\tbl\t{REDUCE_PIO2}"));
                for (dst, reg) in [(n, "x9"), (hi, "x10"), (lo, "x11")] {
                    let dst = frame.reg(*dst)?;
                    self.store(dst, reg);
                }
            }

            Inst::IntToFloat { dst, src } => {
                let (dst, src) = (frame.reg(*dst)?, frame.value(*src)?);
                let src = self.operand(src, "x10");
                let target = Self::float_target(dst);
                self.emit(&format!("\tscvtf\t{target}, {src}"));
                self.store_float(dst, target);
            }

            Inst::FloatToInt {
                dst,
                src,
                checked,
                rounding,
            } => {
                let (dst, src) = (frame.reg(*dst)?, frame.value(*src)?);
                let src = match checked {
                    true => {
                        self.load_float("d0", src);
                        self.float_to_int();
                        "d0"
                    }
                    false => self.float_operand(src, "d0"),
                };
                let target = self.target(dst);
                // a float rounds down to an int exactly when it fits itself
                let mnemonic = match rounding {
                    Rounding::Zero => "fcvtzs",
                    Rounding::Down => "fcvtms",
                };
                self.emit(&format!("\t{mnemonic}\t{target}, {src}"));
                self.store(dst, target);
            }

            Inst::Call { dsts, callee, args } => {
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
                // arguments past the eighth go at the bottom of the frame, the first lowest
                for (k, value) in values.iter().skip(ARG_REGS.len()).enumerate() {
                    let reg = self.operand(*value, "x16");
                    self.emit(&format!("\tstr\t{reg}, [sp, #{}]", 8 * k));
                }
                // a function value is called through x17, which no vreg is ever in
                if let Callee::Value(function) = callee {
                    self.load("x17", frame.value(*function)?);
                }
                let moves: Vec<(Value, Value)> = ARG_REGS
                    .iter()
                    .zip(&values)
                    .map(|(reg, value)| (Value::Reg(reg), *value))
                    .collect();
                for (to, from) in parallel_moves(&moves, Value::Reg("x9")) {
                    self.mov(to, from);
                }
                let label = match callee {
                    Callee::User(name) => function_label(name),
                    Callee::Runtime(label) => label.to_string(),
                    Callee::Print(ty) => self.ctx.print_routine(ty, false)?,
                    Callee::Helper(label) => label.clone(),
                    Callee::Value(_) => "x17".to_string(),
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
                    Callee::Value(_) => self.emit(&format!("\tblr\t{label}")),
                    Callee::Runtime("stone.list_append") if dsts.is_empty() => {
                        self.append_inline(false);
                    }
                    Callee::Runtime("stone.byte_list_append") if dsts.is_empty() => {
                        self.append_inline(true);
                    }
                    _ => self.emit(&format!("\tbl\t{label}")),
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
                match dsts[..] {
                    [] => {}
                    [dst] => self.store(frame.reg(dst)?, "x0"),
                    _ => {
                        let mut moves = Vec::new();
                        for (dst, reg) in dsts.iter().zip(RESULT_REGS) {
                            moves.push((frame.reg(*dst)?, Value::Reg(reg)));
                        }
                        for (to, from) in parallel_moves(&moves, Value::Reg("x9")) {
                            self.mov(to, from);
                        }
                    }
                }
                // results past the registers are above the arguments, once those are moved
                let stack_args = args.len().saturating_sub(ARG_REGS.len());
                for (j, dst) in dsts.iter().enumerate().skip(RESULT_REGS.len()) {
                    let dst = frame.reg(*dst)?;
                    let target = self.target(dst);
                    let slot = self.slot(8 * (stack_args + j - RESULT_REGS.len()) as i64);
                    self.emit(&format!("\tldr\t{target}, {slot}"));
                    self.store(dst, target);
                }
            }
        }
        Ok(())
    }

    /// Returns the memory operand for element `index` of `list`.
    ///
    /// When `check` is `Some`, a negative index counts from the end, and an index still out of
    /// range exits with an error; `Some(true)` says the index is never counted from the end (see
    /// [`never_negative`]), so it is compared with the length alone. A list is a pointer to a
    /// `{len, cap, data, kinds, width}` header (see [`super::builtins::list_runtime`]), so for
    /// example `xs[-1]` with `xs` of length 3 checks
    /// that `-1 + 3` is below 3 and returns `[x17, x11, lsl #3]` with `x17` holding `data` and
    /// `x11` holding 2. This uses `x10`, `x11`, `x16`, and `x17`.
    fn list_slot(&mut self, list: Value, index: Value, check: Option<bool>) -> String {
        let base = self.base(list, "x10");
        let constant = match index {
            Value::Imm(n) if (0..4096).contains(&n) => Some(n),
            _ => None,
        };
        // a natural index needs no adjusting, so it can stay in its own register
        let held = match (check, index) {
            (Some(true), Value::Reg(reg)) => reg,
            _ => "x11",
        };
        if let Some(natural) = check {
            // the error reports the index as written and the length, in FAIL_VALUES
            let mut setup = match constant {
                Some(n) => vec![format!("\tmov\tx10, #{n}")],
                None if natural => vec![format!("\tmov\tx10, {held}")],
                None => vec![
                    // a negative index was counted from the end, and only a negative one is
                    // still negative after that, so the length comes off again
                    "\tasr\tx9, x11, #63".to_string(),
                    "\tand\tx9, x9, x16".to_string(),
                    "\tsub\tx10, x11, x9".to_string(),
                ],
            };
            setup.push("\tmov\tx11, x16".to_string());
            let out_of_range = self.ctx.fail_at_after(INDEX_RANGE, self.span, setup);
            self.emit(&format!("\tldr\tx16, [{base}]"));
            match constant {
                Some(n) => {
                    // the length is never negative, so a constant index is in range below it
                    self.emit(&format!("\tcmp\tx16, #{n}"));
                    self.emit(&format!("\tb.le\t{out_of_range}"));
                }
                None => {
                    self.load(held, index);
                    if !natural {
                        let check = self.ctx.new_label("index_check");
                        self.emit("\tcmp\tx11, #0");
                        self.emit(&format!("\tb.ge\t{check}"));
                        // negative indexes count from the end
                        self.emit("\tadd\tx11, x11, x16");
                        self.emit(&format!("{check}:"));
                    }
                    // unsigned, so an index still negative after adjusting is out of range too
                    self.emit(&format!("\tcmp\t{held}, x16"));
                    self.emit(&format!("\tb.hs\t{out_of_range}"));
                }
            }
        } else if constant.is_none() {
            self.load("x11", index);
        }
        self.emit(&format!("\tldr\tx17, [{base}, #16]"));
        match constant {
            Some(n) => format!("[x17, #{}]", 8 * n),
            None => format!("[x17, {held}, lsl #3]"),
        }
    }

    /// Emits the test and the return of `early` (see [`Function::early_return`]) on the argument
    /// registers as they arrive, before the frame is made, branching past them to make it the
    /// other way. The call is not counted, which only matters to the calls a function makes.
    ///
    /// For example, `fib` starts `cmp x0, #2`, `b.ge` to its frame, then `ret`, since `n` is
    /// already in `x0`.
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
        if values.len() > RESULT_REGS.len() || matches!((lhs, rhs), (Value::Imm(_), Value::Imm(_)))
        {
            return;
        }
        let frame = self.ctx.new_label("frame");
        let cond = self.compare_ints(early.cond, lhs, rhs);
        self.emit(&format!("\tb.{}\t{frame}", cc(cond.negate())));
        let moves: Vec<(Value, Value)> = RESULT_REGS
            .iter()
            .zip(values)
            .map(|(&reg, value)| (Value::Reg(reg), value))
            .collect();
        for (to, from) in parallel_moves(&moves, Value::Reg("x9")) {
            self.mov(to, from);
        }
        self.emit("\tret");
        self.emit(&format!("{frame}:"));
    }

    /// Appends the slot in `x1` to the list in `x0` without a call when it has room, and calls
    /// `stone.list_append` to grow it otherwise, or for a list of bytes (`bytes`) the low byte of
    /// `x1` and `stone.byte_list_append`. This uses `x9` and `x10`.
    fn append_inline(&mut self, bytes: bool) {
        let grow = self.ctx.new_label("append_grow");
        let done = self.ctx.new_label("appended");
        self.emit("\tldp\tx9, x10, [x0]"); // length and capacity
        self.emit("\tcmp\tx9, x10");
        self.emit(&format!("\tb.ge\t{grow}"));
        self.emit("\tldr\tx10, [x0, #16]");
        let (store, routine) = match bytes {
            true => ("\tstrb\tw1, [x10, x9]", "stone.byte_list_append"),
            false => ("\tstr\tx1, [x10, x9, lsl #3]", "stone.list_append"),
        };
        self.emit(store);
        self.emit("\tadd\tx9, x9, #1");
        self.emit("\tstr\tx9, [x0]");
        self.emit(&format!("\tb\t{done}"));
        self.emit(&format!("{grow}:"));
        self.emit(&format!("\tbl\t{routine}"));
        self.emit(&format!("{done}:"));
    }

    /// Branches to the `recursion is too deep` failure if a call made here would nest more calls
    /// than the interpreter allows, rather than overflowing the stack.
    fn depth_check(&mut self) {
        let too_deep = self.fail_here(&format!(
            "recursion is too deep (more than {MAX_CALL_DEPTH} nested calls)"
        ));
        self.emit("\tadrp\tx16, stone.call_depth");
        self.emit("\tldr\tx17, [x16, :lo12:stone.call_depth]");
        self.compare_with(Value::Reg("x17"), MAX_CALL_DEPTH as i64);
        self.emit(&format!("\tb.ge\t{too_deep}"));
    }

    /// Leaves in `x11` the slot where element `index` of `list` starts, whose elements are
    /// `width` slots each, counting a negative index from the end and branching to the
    /// `INDEX_RANGE` failure unless that is an element. This uses `x9`, `x16`, `x17`, and `x10`
    /// for a list in memory.
    ///
    /// An index from 0 is checked against the slot count before it is multiplied, so the product
    /// cannot overflow, and then the slot it starts at is. A negative one must not be below minus
    /// the slot count, and then the slot count plus the index times the width must not be
    /// negative. For example, with 7 slots per element and 14 slots, index 1 starts at slot 7 and
    /// index -3 fails. A `natural` index (see [`never_negative`]) skips the negative case.
    fn element_slot(&mut self, list: Value, index: Value, width: i64, natural: bool) {
        let base = self.base(list, "x10");
        // the error reports the index as written, kept in x17, and the number of elements, from
        // the slot count in x16, in FAIL_VALUES
        let mut setup = vec!["\tmov\tx10, x17".to_string()];
        if width > 1 {
            setup.push(format!("\tmov\tx9, #{width}"));
            setup.push("\tsdiv\tx11, x16, x9".to_string());
        } else {
            setup.push("\tmov\tx11, x16".to_string());
        }
        let out_of_range = self.ctx.fail_at_after(INDEX_RANGE, self.span, setup);
        let done = self.ctx.new_label("slot_done");
        self.load("x17", index);
        self.emit(&format!("\tldr\tx16, [{base}]"));
        if !natural {
            let from_start = self.ctx.new_label("slot_from_start");
            self.emit("\tcmp\tx17, #0");
            self.emit(&format!("\tb.ge\t{from_start}"));
            // negative indexes count from the end
            self.emit("\tadds\tx11, x17, x16");
            self.emit(&format!("\tb.mi\t{out_of_range}"));
            if width > 1 {
                self.emit(&format!("\tmov\tx9, #{width}"));
                self.emit("\tmul\tx11, x17, x9");
                self.emit("\tadds\tx11, x11, x16");
                self.emit(&format!("\tb.mi\t{out_of_range}"));
            }
            self.emit(&format!("\tb\t{done}"));
            self.emit(&format!("{from_start}:"));
        }
        // unsigned, so a natural index that wrapped past the maximum is out of range too
        self.emit("\tcmp\tx17, x16");
        self.emit(&format!("\tb.hs\t{out_of_range}"));
        if width > 1 {
            self.emit(&format!("\tmov\tx9, #{width}"));
            self.emit("\tmul\tx11, x17, x9");
            self.emit("\tcmp\tx11, x16");
            self.emit(&format!("\tb.ge\t{out_of_range}"));
        } else {
            self.emit("\tmov\tx11, x17");
        }
        self.emit(&format!("{done}:"));
    }

    /// Returns the memory operand for slot `index + offset` of `list`, already known to be in
    /// range, using an index in a register as it is. This uses `x17` for the elements, `x11` for
    /// an index in memory, and `x10` for a list in memory.
    ///
    /// For example, slot `x20 + 3` of a list in `x19` is `[x17, x20, lsl #3]` after
    /// `ldr x17, [x19, #16]` and `add x17, x17, #24`.
    fn known_slot(&mut self, list: Value, index: Value, offset: usize) -> String {
        let base = self.base(list, "x10");
        self.emit(&format!("\tldr\tx17, [{base}, #16]"));
        self.data_slot(Value::Reg("x17"), index, offset)
    }

    /// Returns the memory operand for slot `index + offset` of the elements starting at `data`,
    /// already known to be in range, using an index in a register as it is. This uses `x17` for
    /// elements in memory or past an offset, and `x11` for an index in memory.
    ///
    /// For example, slot `x20 + 3` of the elements at `x19` is `[x17, x20, lsl #3]` after
    /// `add x17, x19, #24`.
    fn data_slot(&mut self, data: Value, index: Value, offset: usize) -> String {
        let base = self.base(data, "x17");
        let index = match index {
            Value::Imm(n) if (0..4096).contains(&(n + offset as i64)) => {
                return format!("[{base}, #{}]", 8 * (n + offset as i64));
            }
            Value::Reg(reg) => reg,
            _ => {
                self.load("x11", index);
                "x11"
            }
        };
        if offset == 0 {
            return format!("[{base}, {index}, lsl #3]");
        }
        self.emit(&format!("\tadd\tx17, {base}, #{}", 8 * offset));
        format!("[x17, {index}, lsl #3]")
    }

    /// Returns the memory operand of byte `index + offset` of the list of bytes whose first
    /// element is at `data`, loading a spilled `data` into `x17` and a spilled index into `x11`.
    ///
    /// For example, `data` in `x19` and `index` in `x20` give `[x19, x20]`.
    fn byte_slot(&mut self, data: Value, index: Value, offset: usize) -> String {
        let base = self.base(data, "x17");
        let index = match index {
            Value::Imm(n) if (0..4096).contains(&(n + offset as i64)) => {
                return format!("[{base}, #{}]", n + offset as i64);
            }
            Value::Reg(reg) => reg,
            _ => {
                self.load("x11", index);
                "x11"
            }
        };
        if offset == 0 {
            return format!("[{base}, {index}]");
        }
        self.emit(&format!("\tadd\tx17, {base}, #{offset}"));
        format!("[x17, {index}]")
    }

    /// Jumps to the `division by zero` failure if the float divisor in `float` is 0.0 or -0.0, as
    /// in the interpreter, rather than letting `/` or `%` give inf or nan. A nan divisor compares
    /// unordered, which is not equal, so it is let through.
    fn fail_on_float_zero(&mut self, float: &str) {
        let by_zero = self.fail_here("division by zero");
        self.emit(&format!("\tfcmp\t{float}, #0.0"));
        self.emit(&format!("\tb.eq\t{by_zero}"));
    }

    /// Emits the loop that raises a base to the exponent in `x11` by squaring and multiplying,
    /// as `stdlib::int_pow` and `stdlib::float_pow` do. `multiply` folds the base into the
    /// result and `square` squares the base, and `x11` ends at 0.
    ///
    /// For example, `power_loop("mul\tx9, x9, x10", "mul\tx10, x10, x10")` leaves `x10` to the
    /// power `x11` in `x9`, if `x9` started at 1.
    fn power_loop(&mut self, multiply: &str, square: &str) {
        let top = self.ctx.new_label("pow");
        let skip = self.ctx.new_label("pow_skip");
        let done = self.ctx.new_label("pow_done");
        self.emit(&format!("{top}:"));
        self.emit(&format!("\tcbz\tx11, {done}"));
        self.emit(&format!("\ttbz\tx11, #0, {skip}"));
        self.emit(&format!("\t{multiply}"));
        self.emit(&format!("{skip}:"));
        self.emit(&format!("\t{square}"));
        self.emit("\tlsr\tx11, x11, #1");
        self.emit(&format!("\tb\t{top}"));
        self.emit(&format!("{done}:"));
    }

    /// Divides `dividend` by a constant that is neither 0 nor -1, rounding toward zero, leaving
    /// the quotient in `x9`.
    ///
    /// Neither overflow nor a zero divisor can happen for such a divisor, so no checks are
    /// emitted, and a power of two becomes shifts. For example, dividing by `8` adds a bias of 7
    /// to a negative dividend and then shifts right by 3, and dividing by `10` emits `sdiv`.
    fn divide_by_constant(&mut self, dividend: &str, divisor: i64) {
        let magnitude = divisor.unsigned_abs();
        if !magnitude.is_power_of_two() {
            self.magic_quotient(dividend, divisor);
            return;
        }

        let shift = magnitude.trailing_zeros();
        if shift > 0 {
            // an arithmetic shift rounds down, so first add 2^shift - 1 to a negative dividend
            self.emit(&format!("\tasr\tx9, {dividend}, #63")); // all ones if negative
            self.emit(&format!("\tadd\tx9, {dividend}, x9, lsr #{}", 64 - shift));
            self.emit(&format!("\tasr\tx9, x9, #{shift}"));
        } else {
            self.emit(&format!("\tmov\tx9, {dividend}"));
        }
        if divisor < 0 {
            // the quotient is never the minimum here, so negating it cannot overflow
            self.emit("\tneg\tx9, x9");
        }
    }

    /// Leaves in `x9` the remainder of `dividend` divided by a constant that is neither 0 nor -1,
    /// taking the dividend's sign.
    ///
    /// A power of two becomes shifts: the quotient rounded toward zero, as `divide_by_constant`
    /// computes it, shifted back and subtracted. The sign of the divisor never matters. For
    /// example, `x % 8` shifts right by 3, left by 3, and subtracts, and `x % 10` emits `sdiv`
    /// and `msub`.
    fn remainder_by_constant(&mut self, dividend: &str, divisor: i64) {
        let magnitude = divisor.unsigned_abs();
        if !magnitude.is_power_of_two() {
            self.magic_quotient(dividend, divisor);
            self.mov_imm("x11", divisor);
            self.emit(&format!("\tmsub\tx9, x9, x11, {dividend}"));
            return;
        }

        let shift = magnitude.trailing_zeros();
        if shift == 0 {
            self.emit("\tmov\tx9, #0");
            return;
        }
        // an arithmetic shift rounds down, so first add 2^shift - 1 to a negative dividend
        self.emit(&format!("\tasr\tx9, {dividend}, #63")); // all ones if negative
        self.emit(&format!("\tadd\tx9, {dividend}, x9, lsr #{}", 64 - shift));
        self.emit(&format!("\tasr\tx9, x9, #{shift}"));
        self.emit(&format!("\tlsl\tx9, x9, #{shift}"));
        self.emit(&format!("\tsub\tx9, {dividend}, x9"));
    }

    /// Leaves in `x9` the quotient of `dividend` by a constant whose magnitude is at least 3 and
    /// not a power of two, rounding toward zero like `sdiv`, by multiplying by the divisor's magic
    /// number from [`magic_signed`]. Uses `x11`.
    ///
    /// For example, dividing by `7` takes the high half of the product with
    /// `5270498306774157605`, shifts it right by 1, and adds 1 if that is negative.
    fn magic_quotient(&mut self, dividend: &str, divisor: i64) {
        let (multiplier, shift) = magic_signed(divisor);
        self.mov_imm("x11", multiplier);
        self.emit(&format!("\tsmulh\tx9, {dividend}, x11"));
        if divisor > 0 && multiplier < 0 {
            self.emit(&format!("\tadd\tx9, x9, {dividend}"));
        } else if divisor < 0 && multiplier > 0 {
            self.emit(&format!("\tsub\tx9, x9, {dividend}"));
        }
        if shift > 0 {
            self.emit(&format!("\tasr\tx9, x9, #{shift}"));
        }
        // a negative quotient rounds toward zero
        self.emit("\tadd\tx9, x9, x9, lsr #63");
    }

    /// Jumps to the conversion failure unless the float in `d0` truncates to an int, which is
    /// when it is a number from -2^63 up to but not including 2^63. `fcvtzs` would instead give 0
    /// for nan and the nearest int for anything out of range. Clobbers `d1` and `x16`.
    fn float_to_int(&mut self) {
        let fail = self.fail_here("cannot convert float to int (nan or out of range)");
        self.emit("\tfcmp\td0, d0");
        self.emit(&format!("\tb.vs\t{fail}")); // nan
        self.mov_imm("x16", (2f64.powi(63)).to_bits() as i64);
        self.emit("\tfmov\td1, x16");
        self.emit("\tfcmp\td0, d1");
        self.emit(&format!("\tb.ge\t{fail}"));
        self.mov_imm("x16", (-(2f64.powi(63))).to_bits() as i64);
        self.emit("\tfmov\td1, x16");
        self.emit("\tfcmp\td0, d1");
        self.emit(&format!("\tb.lt\t{fail}"));
    }
}
