//! A compact binary encoding of IR functions, which the optimizer's cache keys functions by and
//! keeps optimized functions in (see [`crate::codegen::cache`]).
//!
//! An encoding is a table of the strings it holds, each once, then the function's fields, every
//! number a LEB128 varint (signed ones zigzag first) and every string an index into the table.
//! Spans are not written: each is an index into a [`Spans`] table instead, so a function encodes
//! the same wherever it sits in its file, and two encodings differ only where the code does.
//!
//! For example, `fn f(v0): b0: v1 = add v0, 1; ret v1` encodes in about 20 bytes, and
//! [`decode`] gives the same function back with the spans the table holds.
//!
//! Decoding reads bytes that may be damaged, so it returns `None` rather than panic on anything
//! out of place, never allocates more than the bytes it reads could describe, and stops at
//! [`MAX_DEPTH`] nested values.

use super::{
    BinOp, Block, BlockId, Callee, Cond, Function, InlinedCall, Inst, Kernel, Operand, Origin,
    Precondition, RcKind, Rounding, Terminator, TrigFunc, VReg,
};
use crate::checker::{Handle, Type};
use crate::span::Span;
use std::collections::{HashMap, HashSet};
use std::sync::{Mutex, OnceLock};

/// How deeply types and kernels may nest in an encoding [`decode`] accepts.
pub const MAX_DEPTH: usize = 64;

/// The spans an encoding refers to by index, in the order each first appears.
///
/// A table that grows ([`Spans::growing`]) gives each new span the next index, as a function's
/// encoding for a key does; a fixed one ([`Spans::fixed`]) only finds spans it already holds, so
/// an optimized function is written with the indices of the spans of the function it came from.
#[derive(Clone, Debug, Default)]
pub struct Spans {
    spans: Vec<Span>,
    index: HashMap<Span, u32>,
    growing: bool,
}

impl Spans {
    /// Returns an empty table that takes in every span it is asked for.
    pub fn growing() -> Spans {
        Spans {
            growing: true,
            ..Spans::default()
        }
    }

    /// Returns this table, holding only the spans it holds now.
    pub fn fixed(mut self) -> Spans {
        self.growing = false;
        self
    }

    /// Returns the spans, by index.
    pub fn spans(&self) -> &[Span] {
        &self.spans
    }

    fn find(&mut self, span: Span) -> Option<u32> {
        if let Some(&i) = self.index.get(&span) {
            return Some(i);
        }
        if !self.growing {
            return None;
        }
        let i = u32::try_from(self.spans.len()).ok()?;
        self.spans.push(span);
        self.index.insert(span, i);
        Some(i)
    }
}

/// Returns the encoding of `function`, its spans written as indices into `spans`, or `None` if
/// `spans` is fixed and lacks one of them.
pub fn encode(function: &Function, spans: &mut Spans) -> Option<Vec<u8>> {
    let mut writer = Writer::new(spans);
    writer.function(function)?;
    Some(writer.finish())
}

/// Returns the function `bytes` encodes, its spans taken from `spans` by index, or `None` if
/// `bytes` is not an encoding [`encode`] wrote or refers to a span `spans` lacks.
pub fn decode(bytes: &[u8], spans: &[Span]) -> Option<Function> {
    let mut reader = Reader::new(bytes, spans)?;
    let function = reader.function()?;
    reader.done().then_some(function)
}

/// Returns `text` as a string that lives as long as the program, the same one for equal texts,
/// for the IR's `&'static str` fields (runtime labels and the passes [`Inst::Never`] names).
fn intern(text: &str) -> &'static str {
    static TEXTS: OnceLock<Mutex<HashSet<&'static str>>> = OnceLock::new();
    let mut texts = TEXTS
        .get_or_init(Mutex::default)
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner());
    if let Some(&interned) = texts.get(text) {
        return interned;
    }
    // each distinct text leaks once, and runtime labels are a few hundred at most
    let interned: &'static str = Box::leak(text.to_string().into_boxed_str());
    texts.insert(interned);
    interned
}

/// Writes values into an encoding: its body, plus the table of the strings it holds.
pub struct Writer<'a> {
    body: Vec<u8>,
    strings: Vec<String>,
    index: HashMap<String, u64>,
    spans: &'a mut Spans,
}

impl<'a> Writer<'a> {
    /// Returns a writer whose spans go into `spans`.
    pub fn new(spans: &'a mut Spans) -> Writer<'a> {
        Writer {
            body: Vec::new(),
            strings: Vec::new(),
            index: HashMap::new(),
            spans,
        }
    }

    /// Returns the encoding: the string table, then the body.
    pub fn finish(self) -> Vec<u8> {
        let mut out = Vec::with_capacity(self.body.len() + 16 * self.strings.len());
        put_unsigned(&mut out, self.strings.len() as u64);
        for text in &self.strings {
            put_unsigned(&mut out, text.len() as u64);
            out.extend_from_slice(text.as_bytes());
        }
        out.extend_from_slice(&self.body);
        out
    }

    /// Writes an unsigned number.
    pub fn unsigned(&mut self, n: u64) {
        put_unsigned(&mut self.body, n);
    }

    /// Writes a signed number.
    pub fn signed(&mut self, n: i64) {
        self.unsigned(((n << 1) ^ (n >> 63)) as u64);
    }

    /// Writes a signed number of up to 128 bits.
    pub fn wide(&mut self, n: i128) {
        let mut n = ((n << 1) ^ (n >> 127)) as u128;
        loop {
            let byte = (n & 0x7f) as u8;
            n >>= 7;
            if n == 0 {
                self.body.push(byte);
                return;
            }
            self.body.push(byte | 0x80);
        }
    }

    pub(crate) fn usize(&mut self, n: usize) {
        self.unsigned(n as u64);
    }

    pub(crate) fn byte(&mut self, b: u8) {
        self.body.push(b);
    }

    pub(crate) fn bool(&mut self, b: bool) {
        self.byte(u8::from(b));
    }

    /// Writes a string, as an index into the table.
    pub fn text(&mut self, text: &str) {
        let next = self.strings.len() as u64;
        let i = *self.index.entry(text.to_string()).or_insert_with(|| {
            self.strings.push(text.to_string());
            next
        });
        self.unsigned(i);
    }

    pub(crate) fn bytes(&mut self, bytes: &[u8]) {
        self.usize(bytes.len());
        self.body.extend_from_slice(bytes);
    }

    pub(crate) fn span(&mut self, span: Span) -> Option<()> {
        let i = self.spans.find(span)?;
        self.unsigned(u64::from(i));
        Some(())
    }

    fn vreg(&mut self, reg: VReg) {
        self.unsigned(u64::from(reg.0));
    }

    fn vregs(&mut self, regs: &[VReg]) {
        self.usize(regs.len());
        for &reg in regs {
            self.vreg(reg);
        }
    }

    fn block(&mut self, id: BlockId) {
        self.usize(id.0);
    }

    fn operand(&mut self, operand: Operand) {
        // the low bit tells a vreg from an immediate
        match operand {
            Operand::Reg(reg) => self.unsigned(u64::from(reg.0) << 1),
            Operand::Imm(n) => {
                self.byte(1);
                self.signed(n);
            }
        }
    }

    fn operands(&mut self, operands: &[Operand]) {
        self.usize(operands.len());
        for &operand in operands {
            self.operand(operand);
        }
    }

    fn cond(&mut self, cond: Cond) {
        self.byte(match cond {
            Cond::Eq => 0,
            Cond::Ne => 1,
            Cond::Lt => 2,
            Cond::Le => 3,
            Cond::Gt => 4,
            Cond::Ge => 5,
        });
    }

    fn bin_op(&mut self, op: BinOp) {
        self.byte(match op {
            BinOp::Add => 0,
            BinOp::Sub => 1,
            BinOp::Mul => 2,
            BinOp::Div => 3,
            BinOp::Rem => 4,
            BinOp::Pow => 5,
            BinOp::DivUnchecked => 6,
            BinOp::And => 7,
            BinOp::Or => 8,
            BinOp::Xor => 9,
            BinOp::Shl => 10,
            BinOp::Shr => 11,
        });
    }

    fn kernel(&mut self, kernel: &Kernel) {
        match kernel {
            Kernel::Element(value) => {
                self.byte(0);
                self.operand(*value);
            }
            Kernel::Number(value) => {
                self.byte(1);
                self.operand(*value);
            }
            Kernel::Binary(op, lhs, rhs) => {
                self.byte(2);
                self.bin_op(*op);
                self.kernel(lhs);
                self.kernel(rhs);
            }
            Kernel::Neg(operand) => {
                self.byte(3);
                self.kernel(operand);
            }
        }
    }

    pub(crate) fn ty(&mut self, ty: &Type) {
        match ty {
            Type::Int => self.byte(0),
            Type::Float => self.byte(1),
            Type::Bool => self.byte(2),
            Type::Str => self.byte(3),
            Type::Bytes => self.byte(4),
            Type::Unit => self.byte(5),
            Type::List(element) => {
                self.byte(6);
                self.ty(element);
            }
            Type::Map(key, value) => {
                self.byte(7);
                self.ty(key);
                self.ty(value);
            }
            Type::Tuple(types) => {
                self.byte(8);
                self.types(types);
            }
            Type::Enum { name, args } => {
                self.byte(9);
                self.text(name);
                self.types(args);
            }
            Type::Struct { name, args } => {
                self.byte(10);
                self.text(name);
                self.types(args);
            }
            Type::Param(name) => {
                self.byte(11);
                self.text(name);
            }
            Type::Function { params, ret } => {
                self.byte(12);
                self.types(params);
                self.ty(ret);
            }
            Type::Handle(handle) => {
                self.byte(13);
                self.byte(match handle {
                    Handle::Socket => 0,
                    Handle::Listener => 1,
                    Handle::Window => 2,
                    Handle::Task => 3,
                });
            }
            Type::Trait(name) => {
                self.byte(14);
                self.text(name);
            }
        }
    }

    pub(crate) fn types(&mut self, types: &[Type]) {
        self.usize(types.len());
        for ty in types {
            self.ty(ty);
        }
    }

    fn callee(&mut self, callee: &Callee) {
        match callee {
            Callee::User(label) => {
                self.byte(0);
                self.text(label);
            }
            Callee::Runtime(label) => {
                self.byte(1);
                self.text(label);
            }
            Callee::Print(ty) => {
                self.byte(2);
                self.ty(ty);
            }
            Callee::Helper(label) => {
                self.byte(3);
                self.text(label);
            }
            Callee::Value(value) => {
                self.byte(4);
                self.operand(*value);
            }
        }
    }

    fn origin(&mut self, origin: Origin) -> Option<()> {
        self.span(origin.span)?;
        self.unsigned(u64::from(origin.inlined));
        Some(())
    }

    /// Writes an instruction.
    pub fn inst(&mut self, inst: &Inst) {
        match inst {
            Inst::Copy { dst, src } => {
                self.byte(0);
                self.vreg(*dst);
                self.operand(*src);
            }
            Inst::Binary { op, dst, lhs, rhs } => {
                self.byte(1);
                self.bin_op(*op);
                self.vreg(*dst);
                self.operand(*lhs);
                self.operand(*rhs);
            }
            Inst::FloatBinary { op, dst, lhs, rhs } => {
                self.byte(2);
                self.bin_op(*op);
                self.vreg(*dst);
                self.operand(*lhs);
                self.operand(*rhs);
            }
            Inst::Neg { dst, src } => self.unary(3, *dst, *src),
            Inst::FloatNeg { dst, src } => self.unary(4, *dst, *src),
            Inst::FloatAbs { dst, src } => self.unary(5, *dst, *src),
            Inst::FloatSqrt { dst, src } => self.unary(6, *dst, *src),
            Inst::Trig { func, dst, args } => {
                self.byte(7);
                self.byte(match func {
                    TrigFunc::Sin => 0,
                    TrigFunc::Cos => 1,
                    TrigFunc::Tan => 2,
                    TrigFunc::Asin => 3,
                    TrigFunc::Acos => 4,
                    TrigFunc::Atan => 5,
                    TrigFunc::Atan2 => 6,
                });
                self.vreg(*dst);
                self.operands(args);
            }
            Inst::SinCos { sin, cos, src } => {
                self.byte(8);
                self.vreg(*sin);
                self.vreg(*cos);
                self.operand(*src);
            }
            Inst::ReducePio2 { n, hi, lo, src } => {
                self.byte(9);
                self.vreg(*n);
                self.vreg(*hi);
                self.vreg(*lo);
                self.operand(*src);
            }
            Inst::Not { dst, src } => self.unary(10, *dst, *src),
            Inst::BitCount { dst, src, leading } => {
                self.byte(11);
                self.vreg(*dst);
                self.operand(*src);
                self.bool(*leading);
            }
            Inst::Compare {
                cond,
                float,
                dst,
                lhs,
                rhs,
            } => {
                self.byte(12);
                self.cond(*cond);
                self.bool(*float);
                self.vreg(*dst);
                self.operand(*lhs);
                self.operand(*rhs);
            }
            Inst::LoadGlobal { dst, name, checked } => {
                self.byte(13);
                self.vreg(*dst);
                self.text(name);
                self.bool(*checked);
            }
            Inst::StoreGlobal { name, src } => {
                self.byte(14);
                self.text(name);
                self.operand(*src);
            }
            Inst::GpuMinLen { dst, record } => {
                self.byte(15);
                self.vreg(*dst);
                self.unsigned(u64::from(*record));
            }
            Inst::StrAddr { dst, text } => {
                self.byte(16);
                self.vreg(*dst);
                self.text(text);
            }
            Inst::BytesAddr { dst, bytes } => {
                self.byte(17);
                self.vreg(*dst);
                self.bytes(bytes);
            }
            Inst::ListLen { dst, list } => self.unary(18, *dst, *list),
            Inst::StrLen { dst, text } => self.unary(19, *dst, *text),
            Inst::StrByte {
                dst,
                text,
                index,
                width,
            } => {
                self.byte(20);
                self.vreg(*dst);
                self.operand(*text);
                self.operand(*index);
                self.byte(*width);
            }
            Inst::ListLoad { dst, list, index } => {
                self.byte(21);
                self.vreg(*dst);
                self.operand(*list);
                self.operand(*index);
            }
            Inst::ListStore {
                old,
                list,
                index,
                value,
            } => {
                self.byte(22);
                match old {
                    Some(old) => self.unsigned(u64::from(old.0) + 1),
                    None => self.byte(0),
                }
                self.operand(*list);
                self.operand(*index);
                self.operand(*value);
            }
            Inst::ListGet {
                dst,
                list,
                index,
                offset,
            } => {
                self.byte(23);
                self.vreg(*dst);
                self.operand(*list);
                self.operand(*index);
                self.usize(*offset);
            }
            Inst::ListSet {
                list,
                index,
                value,
                offset,
            } => {
                self.byte(24);
                self.operand(*list);
                self.operand(*index);
                self.operand(*value);
                self.usize(*offset);
            }
            Inst::ElementSlot {
                dst,
                list,
                index,
                width,
            } => {
                self.byte(25);
                self.vreg(*dst);
                self.operand(*list);
                self.operand(*index);
                self.usize(*width);
            }
            Inst::ListData { dst, list } => self.unary(26, *dst, *list),
            Inst::DataGet {
                dst,
                data,
                index,
                offset,
                bytes,
            } => {
                self.byte(27);
                self.vreg(*dst);
                self.operand(*data);
                self.operand(*index);
                self.usize(*offset);
                self.bool(*bytes);
            }
            Inst::DataSet {
                data,
                index,
                value,
                offset,
                bytes,
            } => {
                self.byte(28);
                self.operand(*data);
                self.operand(*index);
                self.operand(*value);
                self.usize(*offset);
                self.bool(*bytes);
            }
            Inst::Packed {
                done,
                float,
                kernel,
                out,
                len,
            } => {
                self.byte(29);
                self.vreg(*done);
                self.bool(*float);
                self.kernel(kernel);
                self.operand(*out);
                self.operand(*len);
            }
            Inst::ListUnique {
                dst,
                src,
                maybe_null,
            } => {
                self.byte(30);
                self.vreg(*dst);
                self.operand(*src);
                self.bool(*maybe_null);
            }
            Inst::ListInit { list, index, value } => {
                self.byte(31);
                self.operand(*list);
                self.usize(*index);
                self.operand(*value);
            }
            Inst::IntToFloat { dst, src } => self.unary(32, *dst, *src),
            Inst::FloatToInt {
                dst,
                src,
                checked,
                rounding,
            } => {
                self.byte(33);
                self.vreg(*dst);
                self.operand(*src);
                self.bool(*checked);
                self.byte(match rounding {
                    Rounding::Zero => 0,
                    Rounding::Down => 1,
                });
            }
            Inst::EnumTag { dst, value } => self.unary(34, *dst, *value),
            Inst::FieldGet { dst, value, slot } => {
                self.byte(35);
                self.vreg(*dst);
                self.operand(*value);
                self.usize(*slot);
            }
            Inst::FieldInit { value, slot, src } => {
                self.byte(36);
                self.operand(*value);
                self.usize(*slot);
                self.operand(*src);
            }
            Inst::VariantStatic { dst, tag } => {
                self.byte(37);
                self.vreg(*dst);
                self.usize(*tag);
            }
            Inst::Retain { src } => {
                self.byte(38);
                self.operand(*src);
            }
            Inst::Release { src, kind } => {
                self.byte(39);
                self.operand(*src);
                self.byte(match kind {
                    RcKind::Str => 0,
                    RcKind::List => 1,
                    RcKind::Enum => 2,
                });
            }
            Inst::FunctionAddress { dst, label } => {
                self.byte(40);
                self.vreg(*dst);
                self.text(label);
            }
            Inst::FunctionStatic { dst, label } => {
                self.byte(41);
                self.vreg(*dst);
                self.text(label);
            }
            Inst::DepthCheck => self.byte(42),
            Inst::MinRowLen { dst, list, count } => {
                self.byte(43);
                self.vreg(*dst);
                self.operand(*list);
                self.operand(*count);
            }
            Inst::Never {
                cond,
                float,
                lhs,
                rhs,
                what,
            } => {
                self.byte(44);
                self.cond(*cond);
                self.bool(*float);
                self.operand(*lhs);
                self.operand(*rhs);
                self.text(what);
            }
            Inst::Call { dsts, callee, args } => {
                self.byte(45);
                self.vregs(dsts);
                self.callee(callee);
                self.operands(args);
            }
            Inst::FloatPair { op, dsts, lhs, rhs } => {
                self.byte(46);
                self.bool(op.is_some());
                if let Some(op) = op {
                    self.bin_op(*op);
                }
                for &dst in dsts {
                    self.vreg(dst);
                }
                for &operand in lhs.iter().chain(rhs) {
                    self.operand(operand);
                }
            }
            Inst::IntSum {
                sum,
                done,
                data,
                from,
                to,
                bytes,
            } => {
                self.byte(47);
                self.vreg(*sum);
                self.vreg(*done);
                for operand in [data, from, to] {
                    self.operand(*operand);
                }
                self.bool(*bytes);
            }
            Inst::StackEnum {
                dst,
                tag,
                kinds,
                slots,
                at,
            } => {
                self.byte(48);
                self.vreg(*dst);
                self.operand(*tag);
                self.operand(Operand::Imm(*kinds));
                self.usize(*slots);
                self.usize(*at);
            }
        }
    }

    fn unary(&mut self, tag: u8, dst: VReg, src: Operand) {
        self.byte(tag);
        self.vreg(dst);
        self.operand(src);
    }

    fn insts(&mut self, insts: &[Inst]) {
        self.usize(insts.len());
        for inst in insts {
            self.inst(inst);
        }
    }

    fn terminator(&mut self, term: &Terminator) {
        match term {
            Terminator::Jump(target) => {
                self.byte(0);
                self.block(*target);
            }
            Terminator::Branch {
                cond,
                then,
                otherwise,
            } => {
                self.byte(1);
                self.operand(*cond);
                self.block(*then);
                self.block(*otherwise);
            }
            Terminator::CmpBranch {
                cond,
                float,
                lhs,
                rhs,
                then,
                otherwise,
            } => {
                self.byte(2);
                self.cond(*cond);
                self.bool(*float);
                self.operand(*lhs);
                self.operand(*rhs);
                self.block(*then);
                self.block(*otherwise);
            }
            Terminator::TestBranch {
                value,
                mask,
                then,
                otherwise,
            } => {
                self.byte(3);
                self.operand(*value);
                self.signed(*mask);
                self.block(*then);
                self.block(*otherwise);
            }
            Terminator::Return(values) => {
                self.byte(4);
                self.operands(values);
            }
            Terminator::Fail(message, values) => {
                self.byte(5);
                self.text(message);
                self.operands(values);
            }
        }
    }

    /// Writes a precondition.
    pub fn precondition(&mut self, precondition: &Precondition) {
        self.insts(&precondition.insts);
        self.cond(precondition.cond);
        self.operand(precondition.lhs);
        self.operand(precondition.rhs);
        self.block(precondition.check);
    }

    fn function(&mut self, function: &Function) -> Option<()> {
        match &function.name {
            Some(name) => {
                self.byte(1);
                self.text(name);
            }
            None => self.byte(0),
        }
        self.vregs(&function.params);
        self.unsigned(u64::from(function.vreg_count));
        self.bool(function.helper);
        self.usize(function.inlined.len());
        for call in &function.inlined {
            self.span(call.call)?;
            self.unsigned(u64::from(call.parent));
        }
        self.usize(function.preconditions.len());
        for precondition in &function.preconditions {
            self.precondition(precondition);
        }
        self.usize(function.blocks.len());
        for block in &function.blocks {
            self.insts(&block.insts);
            for &origin in &block.spans {
                self.origin(origin)?;
            }
            self.terminator(&block.term);
            self.origin(block.term_span)?;
            self.unsigned(u64::from(block.loop_depth));
        }
        Some(())
    }
}

/// Appends `n` to `out` as an unsigned LEB128 varint.
pub fn put_unsigned(out: &mut Vec<u8>, mut n: u64) {
    loop {
        let byte = (n & 0x7f) as u8;
        n >>= 7;
        if n == 0 {
            out.push(byte);
            return;
        }
        out.push(byte | 0x80);
    }
}

/// Returns the unsigned varint at the start of `bytes`, and how many bytes it took, or `None` if
/// there is none.
pub fn get_unsigned(bytes: &[u8]) -> Option<(u64, usize)> {
    let mut n = 0u64;
    for (i, &byte) in bytes.iter().enumerate().take(10) {
        n |= u64::from(byte & 0x7f).checked_shl(7 * i as u32)?;
        if byte & 0x80 == 0 {
            return Some((n, i + 1));
        }
    }
    None
}

/// Reads values back from an encoding a [`Writer`] wrote.
pub struct Reader<'a> {
    bytes: &'a [u8],
    at: usize,
    strings: Vec<&'a str>,
    spans: &'a [Span],
    depth: usize,
}

impl<'a> Reader<'a> {
    /// Returns a reader of `bytes`, having read its string table, whose spans come from `spans`,
    /// or `None` if the table is damaged.
    pub fn new(bytes: &'a [u8], spans: &'a [Span]) -> Option<Reader<'a>> {
        let mut reader = Reader {
            bytes,
            at: 0,
            strings: Vec::new(),
            spans,
            depth: 0,
        };
        let count = reader.unsigned()?;
        for _ in 0..count {
            let len = usize::try_from(reader.unsigned()?).ok()?;
            let text = std::str::from_utf8(reader.take(len)?).ok()?;
            reader.strings.push(text);
        }
        Some(reader)
    }

    /// Returns whether every byte was read.
    pub fn done(&self) -> bool {
        self.at == self.bytes.len()
    }

    fn take(&mut self, n: usize) -> Option<&'a [u8]> {
        let end = self.at.checked_add(n)?;
        let taken = self.bytes.get(self.at..end)?;
        self.at = end;
        Some(taken)
    }

    pub(crate) fn byte(&mut self) -> Option<u8> {
        let byte = *self.bytes.get(self.at)?;
        self.at += 1;
        Some(byte)
    }

    pub(crate) fn bool(&mut self) -> Option<bool> {
        match self.byte()? {
            0 => Some(false),
            1 => Some(true),
            _ => None,
        }
    }

    /// Reads an unsigned number.
    pub fn unsigned(&mut self) -> Option<u64> {
        let mut n = 0u64;
        for shift in (0..64).step_by(7) {
            let byte = self.byte()?;
            n |= u64::from(byte & 0x7f).checked_shl(shift)?;
            if byte & 0x80 == 0 {
                return Some(n);
            }
        }
        None
    }

    /// Reads a signed number.
    pub fn signed(&mut self) -> Option<i64> {
        let n = self.unsigned()?;
        Some(((n >> 1) as i64) ^ -((n & 1) as i64))
    }

    /// Reads a signed number of up to 128 bits.
    pub fn wide(&mut self) -> Option<i128> {
        let mut n = 0u128;
        for shift in (0..128).step_by(7) {
            let byte = self.byte()?;
            n |= u128::from(byte & 0x7f).checked_shl(shift)?;
            if byte & 0x80 == 0 {
                return Some(((n >> 1) as i128) ^ -((n & 1) as i128));
            }
        }
        None
    }

    pub(crate) fn usize(&mut self) -> Option<usize> {
        usize::try_from(self.unsigned()?).ok()
    }

    fn u32(&mut self) -> Option<u32> {
        u32::try_from(self.unsigned()?).ok()
    }

    /// Reads a string.
    pub fn text(&mut self) -> Option<&'a str> {
        let i = self.usize()?;
        self.strings.get(i).copied()
    }

    pub(crate) fn string(&mut self) -> Option<String> {
        self.text().map(str::to_string)
    }

    pub(crate) fn bytes(&mut self) -> Option<Vec<u8>> {
        let len = self.usize()?;
        self.take(len).map(<[u8]>::to_vec)
    }

    pub(crate) fn span(&mut self) -> Option<Span> {
        let i = self.usize()?;
        self.spans.get(i).copied()
    }

    fn vreg(&mut self) -> Option<VReg> {
        self.u32().map(VReg)
    }

    fn vregs(&mut self) -> Option<Vec<VReg>> {
        let count = self.usize()?;
        // each takes a byte at least, so a damaged count runs out of bytes, not memory
        (0..count).map(|_| self.vreg()).collect()
    }

    fn block(&mut self) -> Option<BlockId> {
        self.usize().map(BlockId)
    }

    fn operand(&mut self) -> Option<Operand> {
        let n = self.unsigned()?;
        if n == 1 {
            return self.signed().map(Operand::Imm);
        }
        if n & 1 == 1 {
            return None;
        }
        u32::try_from(n >> 1).ok().map(|r| Operand::Reg(VReg(r)))
    }

    fn operands(&mut self) -> Option<Vec<Operand>> {
        let count = self.usize()?;
        (0..count).map(|_| self.operand()).collect()
    }

    fn cond(&mut self) -> Option<Cond> {
        Some(match self.byte()? {
            0 => Cond::Eq,
            1 => Cond::Ne,
            2 => Cond::Lt,
            3 => Cond::Le,
            4 => Cond::Gt,
            5 => Cond::Ge,
            _ => return None,
        })
    }

    fn bin_op(&mut self) -> Option<BinOp> {
        Some(match self.byte()? {
            0 => BinOp::Add,
            1 => BinOp::Sub,
            2 => BinOp::Mul,
            3 => BinOp::Div,
            4 => BinOp::Rem,
            5 => BinOp::Pow,
            6 => BinOp::DivUnchecked,
            7 => BinOp::And,
            8 => BinOp::Or,
            9 => BinOp::Xor,
            10 => BinOp::Shl,
            11 => BinOp::Shr,
            _ => return None,
        })
    }

    pub(crate) fn nested<T>(&mut self, read: impl FnOnce(&mut Self) -> Option<T>) -> Option<T> {
        if self.depth >= MAX_DEPTH {
            return None;
        }
        self.depth += 1;
        let value = read(self);
        self.depth -= 1;
        value
    }

    fn kernel(&mut self) -> Option<Kernel> {
        self.nested(|r| {
            Some(match r.byte()? {
                0 => Kernel::Element(r.operand()?),
                1 => Kernel::Number(r.operand()?),
                2 => {
                    let op = r.bin_op()?;
                    Kernel::Binary(op, Box::new(r.kernel()?), Box::new(r.kernel()?))
                }
                3 => Kernel::Neg(Box::new(r.kernel()?)),
                _ => return None,
            })
        })
    }

    pub(crate) fn ty(&mut self) -> Option<Type> {
        self.nested(|r| {
            Some(match r.byte()? {
                0 => Type::Int,
                1 => Type::Float,
                2 => Type::Bool,
                3 => Type::Str,
                4 => Type::Bytes,
                5 => Type::Unit,
                6 => Type::List(Box::new(r.ty()?)),
                7 => Type::Map(Box::new(r.ty()?), Box::new(r.ty()?)),
                8 => Type::Tuple(r.types()?),
                9 => Type::Enum {
                    name: r.string()?,
                    args: r.types()?,
                },
                10 => Type::Struct {
                    name: r.string()?,
                    args: r.types()?,
                },
                11 => Type::Param(r.string()?),
                12 => Type::Function {
                    params: r.types()?,
                    ret: Box::new(r.ty()?),
                },
                13 => Type::Handle(match r.byte()? {
                    0 => Handle::Socket,
                    1 => Handle::Listener,
                    2 => Handle::Window,
                    3 => Handle::Task,
                    _ => return None,
                }),
                14 => Type::Trait(r.string()?),
                _ => return None,
            })
        })
    }

    pub(crate) fn types(&mut self) -> Option<Vec<Type>> {
        let count = self.usize()?;
        (0..count).map(|_| self.ty()).collect()
    }

    fn callee(&mut self) -> Option<Callee> {
        Some(match self.byte()? {
            0 => Callee::User(self.string()?),
            1 => Callee::Runtime(intern(self.text()?)),
            2 => Callee::Print(self.ty()?),
            3 => Callee::Helper(self.string()?),
            4 => Callee::Value(self.operand()?),
            _ => return None,
        })
    }

    fn origin(&mut self) -> Option<Origin> {
        Some(Origin {
            span: self.span()?,
            inlined: self.u32()?,
        })
    }

    /// Reads an instruction.
    pub fn inst(&mut self) -> Option<Inst> {
        Some(match self.byte()? {
            0 => Inst::Copy {
                dst: self.vreg()?,
                src: self.operand()?,
            },
            1 => Inst::Binary {
                op: self.bin_op()?,
                dst: self.vreg()?,
                lhs: self.operand()?,
                rhs: self.operand()?,
            },
            2 => Inst::FloatBinary {
                op: self.bin_op()?,
                dst: self.vreg()?,
                lhs: self.operand()?,
                rhs: self.operand()?,
            },
            3 => Inst::Neg {
                dst: self.vreg()?,
                src: self.operand()?,
            },
            4 => Inst::FloatNeg {
                dst: self.vreg()?,
                src: self.operand()?,
            },
            5 => Inst::FloatAbs {
                dst: self.vreg()?,
                src: self.operand()?,
            },
            6 => Inst::FloatSqrt {
                dst: self.vreg()?,
                src: self.operand()?,
            },
            7 => Inst::Trig {
                func: match self.byte()? {
                    0 => TrigFunc::Sin,
                    1 => TrigFunc::Cos,
                    2 => TrigFunc::Tan,
                    3 => TrigFunc::Asin,
                    4 => TrigFunc::Acos,
                    5 => TrigFunc::Atan,
                    6 => TrigFunc::Atan2,
                    _ => return None,
                },
                dst: self.vreg()?,
                args: self.operands()?,
            },
            8 => Inst::SinCos {
                sin: self.vreg()?,
                cos: self.vreg()?,
                src: self.operand()?,
            },
            9 => Inst::ReducePio2 {
                n: self.vreg()?,
                hi: self.vreg()?,
                lo: self.vreg()?,
                src: self.operand()?,
            },
            10 => Inst::Not {
                dst: self.vreg()?,
                src: self.operand()?,
            },
            11 => Inst::BitCount {
                dst: self.vreg()?,
                src: self.operand()?,
                leading: self.bool()?,
            },
            12 => Inst::Compare {
                cond: self.cond()?,
                float: self.bool()?,
                dst: self.vreg()?,
                lhs: self.operand()?,
                rhs: self.operand()?,
            },
            13 => Inst::LoadGlobal {
                dst: self.vreg()?,
                name: self.string()?,
                checked: self.bool()?,
            },
            14 => Inst::StoreGlobal {
                name: self.string()?,
                src: self.operand()?,
            },
            15 => Inst::GpuMinLen {
                dst: self.vreg()?,
                record: self.u32()?,
            },
            16 => Inst::StrAddr {
                dst: self.vreg()?,
                text: self.string()?,
            },
            17 => Inst::BytesAddr {
                dst: self.vreg()?,
                bytes: self.bytes()?,
            },
            18 => Inst::ListLen {
                dst: self.vreg()?,
                list: self.operand()?,
            },
            19 => Inst::StrLen {
                dst: self.vreg()?,
                text: self.operand()?,
            },
            20 => Inst::StrByte {
                dst: self.vreg()?,
                text: self.operand()?,
                index: self.operand()?,
                width: self.byte()?,
            },
            21 => Inst::ListLoad {
                dst: self.vreg()?,
                list: self.operand()?,
                index: self.operand()?,
            },
            22 => Inst::ListStore {
                old: match self.unsigned()? {
                    0 => None,
                    n => Some(VReg(u32::try_from(n - 1).ok()?)),
                },
                list: self.operand()?,
                index: self.operand()?,
                value: self.operand()?,
            },
            23 => Inst::ListGet {
                dst: self.vreg()?,
                list: self.operand()?,
                index: self.operand()?,
                offset: self.usize()?,
            },
            24 => Inst::ListSet {
                list: self.operand()?,
                index: self.operand()?,
                value: self.operand()?,
                offset: self.usize()?,
            },
            25 => Inst::ElementSlot {
                dst: self.vreg()?,
                list: self.operand()?,
                index: self.operand()?,
                width: self.usize()?,
            },
            26 => Inst::ListData {
                dst: self.vreg()?,
                list: self.operand()?,
            },
            27 => Inst::DataGet {
                dst: self.vreg()?,
                data: self.operand()?,
                index: self.operand()?,
                offset: self.usize()?,
                bytes: self.bool()?,
            },
            28 => Inst::DataSet {
                data: self.operand()?,
                index: self.operand()?,
                value: self.operand()?,
                offset: self.usize()?,
                bytes: self.bool()?,
            },
            29 => Inst::Packed {
                done: self.vreg()?,
                float: self.bool()?,
                kernel: self.kernel()?,
                out: self.operand()?,
                len: self.operand()?,
            },
            30 => Inst::ListUnique {
                dst: self.vreg()?,
                src: self.operand()?,
                maybe_null: self.bool()?,
            },
            31 => Inst::ListInit {
                list: self.operand()?,
                index: self.usize()?,
                value: self.operand()?,
            },
            32 => Inst::IntToFloat {
                dst: self.vreg()?,
                src: self.operand()?,
            },
            33 => Inst::FloatToInt {
                dst: self.vreg()?,
                src: self.operand()?,
                checked: self.bool()?,
                rounding: match self.byte()? {
                    0 => Rounding::Zero,
                    1 => Rounding::Down,
                    _ => return None,
                },
            },
            34 => Inst::EnumTag {
                dst: self.vreg()?,
                value: self.operand()?,
            },
            35 => Inst::FieldGet {
                dst: self.vreg()?,
                value: self.operand()?,
                slot: self.usize()?,
            },
            36 => Inst::FieldInit {
                value: self.operand()?,
                slot: self.usize()?,
                src: self.operand()?,
            },
            37 => Inst::VariantStatic {
                dst: self.vreg()?,
                tag: self.usize()?,
            },
            38 => Inst::Retain {
                src: self.operand()?,
            },
            39 => Inst::Release {
                src: self.operand()?,
                kind: match self.byte()? {
                    0 => RcKind::Str,
                    1 => RcKind::List,
                    2 => RcKind::Enum,
                    _ => return None,
                },
            },
            40 => Inst::FunctionAddress {
                dst: self.vreg()?,
                label: self.string()?,
            },
            41 => Inst::FunctionStatic {
                dst: self.vreg()?,
                label: self.string()?,
            },
            42 => Inst::DepthCheck,
            43 => Inst::MinRowLen {
                dst: self.vreg()?,
                list: self.operand()?,
                count: self.operand()?,
            },
            44 => Inst::Never {
                cond: self.cond()?,
                float: self.bool()?,
                lhs: self.operand()?,
                rhs: self.operand()?,
                what: intern(self.text()?),
            },
            45 => Inst::Call {
                dsts: self.vregs()?,
                callee: self.callee()?,
                args: self.operands()?,
            },
            46 => {
                let op = match self.bool()? {
                    true => Some(self.bin_op()?),
                    false => None,
                };
                let dsts = [self.vreg()?, self.vreg()?];
                let lhs = [self.operand()?, self.operand()?];
                let rhs = [self.operand()?, self.operand()?];
                Inst::FloatPair { op, dsts, lhs, rhs }
            }
            47 => Inst::IntSum {
                sum: self.vreg()?,
                done: self.vreg()?,
                data: self.operand()?,
                from: self.operand()?,
                to: self.operand()?,
                bytes: self.bool()?,
            },
            48 => Inst::StackEnum {
                dst: self.vreg()?,
                tag: self.operand()?,
                kinds: match self.operand()? {
                    Operand::Imm(kinds) => kinds,
                    Operand::Reg(_) => return None,
                },
                slots: self.usize()?,
                at: self.usize()?,
            },
            _ => return None,
        })
    }

    fn insts(&mut self) -> Option<Vec<Inst>> {
        let count = self.usize()?;
        (0..count).map(|_| self.inst()).collect()
    }

    fn terminator(&mut self) -> Option<Terminator> {
        Some(match self.byte()? {
            0 => Terminator::Jump(self.block()?),
            1 => Terminator::Branch {
                cond: self.operand()?,
                then: self.block()?,
                otherwise: self.block()?,
            },
            2 => Terminator::CmpBranch {
                cond: self.cond()?,
                float: self.bool()?,
                lhs: self.operand()?,
                rhs: self.operand()?,
                then: self.block()?,
                otherwise: self.block()?,
            },
            3 => Terminator::TestBranch {
                value: self.operand()?,
                mask: self.signed()?,
                then: self.block()?,
                otherwise: self.block()?,
            },
            4 => Terminator::Return(self.operands()?),
            5 => Terminator::Fail(self.string()?, self.operands()?),
            _ => return None,
        })
    }

    /// Reads a precondition.
    pub fn precondition(&mut self) -> Option<Precondition> {
        Some(Precondition {
            insts: self.insts()?,
            cond: self.cond()?,
            lhs: self.operand()?,
            rhs: self.operand()?,
            check: self.block()?,
        })
    }

    fn function(&mut self) -> Option<Function> {
        let name = match self.byte()? {
            0 => None,
            1 => Some(self.string()?),
            _ => return None,
        };
        let params = self.vregs()?;
        let vreg_count = self.u32()?;
        let helper = self.bool()?;
        let count = self.usize()?;
        let inlined = (0..count)
            .map(|_| {
                Some(InlinedCall {
                    call: self.span()?,
                    parent: self.u32()?,
                })
            })
            .collect::<Option<Vec<_>>>()?;
        let count = self.usize()?;
        let preconditions = (0..count)
            .map(|_| self.precondition())
            .collect::<Option<Vec<_>>>()?;
        let count = self.usize()?;
        let blocks = (0..count)
            .map(|_| {
                let insts = self.insts()?;
                let spans = (0..insts.len())
                    .map(|_| self.origin())
                    .collect::<Option<Vec<_>>>()?;
                Some(Block {
                    insts,
                    spans,
                    term: self.terminator()?,
                    term_span: self.origin()?,
                    loop_depth: self.u32()?,
                })
            })
            .collect::<Option<Vec<_>>>()?;
        Some(Function {
            name,
            params,
            blocks,
            vreg_count,
            helper,
            inlined,
            preconditions,
        })
    }
}

#[cfg(test)]
mod tests;
