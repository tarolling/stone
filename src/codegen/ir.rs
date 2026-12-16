//! A small, backend-independent intermediate representation that sits between the AST and
//! assembly.
//!
//! A [`Function`] is a list of [`Block`]s of [`Inst`]s over virtual registers ([`VReg`]), each
//! ending in a [`Terminator`]. It is not SSA: every stone local is one vreg for the whole
//! function, and temporaries get fresh vregs. Blocks are stored in layout order, which is also the
//! order liveness numbers instructions in and the order a backend emits them in.
//!
//! For example, `fn inc(x: int) -> int: ret x + 1` lowers to:
//!
//! ```text
//! fn inc(v0):
//! b0:
//!   v1 = add v0, 1
//!   ret v1
//! ```

pub mod codec;
pub mod inline;
pub mod layout;
pub mod lean;
pub mod liveness;
pub mod lower;
pub mod opt;
pub mod reach;
pub mod stats;
pub mod trig;
pub mod webs;

use crate::ast::CompOp;
use crate::checker::Type;
use crate::span::Span;
use std::fmt;

/// A virtual register, numbered from 0 within its function.
///
/// For example, `VReg(3)` prints as `v3`.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct VReg(pub u32);

/// A block's index in [`Function::blocks`], which is also its position in layout order.
///
/// For example, `BlockId(2)` prints as `b2`.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct BlockId(pub usize);

/// An instruction input: a vreg, or an immediate 64-bit value.
///
/// Floats are immediates of their bits and bools are 0 or 1, so for example the literal `1.5` is
/// `Imm(4609434218613702656)`. A counted value that is null, such as a variable whose value moved
/// away, is 0.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Operand {
    Reg(VReg),
    Imm(i64),
}

/// An arithmetic operator, for ints in [`Inst::Binary`] and floats in [`Inst::FloatBinary`].
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum BinOp {
    Add,
    Sub,
    Mul,
    Div,
    /// The remainder of `Div`, which takes the dividend's sign.
    Rem,
    /// `lhs` raised to the int `rhs`, by squaring and multiplying.
    Pow,
    /// A float division with no check of its divisor, which gives IEEE 754's infinity or nan for
    /// zero where `Div` stops the program. Only code the compiler writes itself uses it, as the
    /// polynomials of `math.asin` do, and only [`Inst::FloatBinary`] has it.
    DivUnchecked,
    /// The bits set in both ints, as `&` computes on ints and on bools, which are 0 or 1.
    And,
    /// The bits set in either int.
    Or,
    /// The bits set in exactly one int, which also gives `~x` as `x ^ -1`.
    Xor,
    /// `lhs` shifted left by the low 6 bits of `rhs`, as both processors shift. Lowering checks
    /// the count and the result first, so `<<` fails as the interpreter's does.
    Shl,
    /// `lhs` shifted right by the low 6 bits of `rhs`, copying its sign bit in, so rounding down.
    Shr,
}

/// A trigonometric function of the `math` module, as in [`Inst::Trig`].
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum TrigFunc {
    Sin,
    Cos,
    Tan,
    Asin,
    Acos,
    Atan,
    /// Of two arguments, `y` then `x`.
    Atan2,
}

impl TrigFunc {
    /// Returns the function a call of the `math` function with the linked name `name` computes.
    ///
    /// For example, `TrigFunc::of("math.atan2")` is `Some(TrigFunc::Atan2)`, and
    /// `TrigFunc::of("math.sqrt")` is `None`.
    pub fn of(name: &str) -> Option<TrigFunc> {
        Some(match name {
            "math.sin" => TrigFunc::Sin,
            "math.cos" => TrigFunc::Cos,
            "math.tan" => TrigFunc::Tan,
            "math.asin" => TrigFunc::Asin,
            "math.acos" => TrigFunc::Acos,
            "math.atan" => TrigFunc::Atan,
            "math.atan2" => TrigFunc::Atan2,
            _ => return None,
        })
    }

    /// Returns the function's name without its module, as IR dumps write it.
    pub fn name(self) -> &'static str {
        match self {
            TrigFunc::Sin => "sin",
            TrigFunc::Cos => "cos",
            TrigFunc::Tan => "tan",
            TrigFunc::Asin => "asin",
            TrigFunc::Acos => "acos",
            TrigFunc::Atan => "atan",
            TrigFunc::Atan2 => "atan2",
        }
    }

    /// Returns whether the function may reduce its argument with the prelude's
    /// `rem_pio2_large`, through [`Inst::ReducePio2`], once it is expanded.
    pub fn reduces(self) -> bool {
        matches!(self, TrigFunc::Sin | TrigFunc::Cos | TrigFunc::Tan)
    }
}

/// A comparison, as in [`Inst::Compare`] and [`Terminator::CmpBranch`].
///
/// For example, `Cond::of(&CompOp::LessThan)` is `Some(Cond::Lt)`, and its negation is `Cond::Ge`.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Cond {
    Eq,
    Ne,
    Lt,
    Le,
    Gt,
    Ge,
}

impl Cond {
    /// Returns the comparison a comparison operator makes of two values, or `None` for `in` and
    /// `not in`, which look inside their right operand instead.
    ///
    /// For example, `Cond::of(&CompOp::GreaterThan)` is `Some(Cond::Gt)`.
    pub fn of(op: &CompOp) -> Option<Cond> {
        Some(match op {
            CompOp::Equal => Cond::Eq,
            CompOp::NotEqual => Cond::Ne,
            CompOp::LessThan => Cond::Lt,
            CompOp::LessThanEqual => Cond::Le,
            CompOp::GreaterThan => Cond::Gt,
            CompOp::GreaterThanEqual => Cond::Ge,
            CompOp::In | CompOp::NotIn => return None,
        })
    }

    /// Returns the condition that holds exactly when `self` does not, for ints.
    ///
    /// For example, `Cond::Lt.negate()` is `Cond::Ge`. Floats need care, since every ordered
    /// comparison with nan is false, so a backend must not negate float conditions this way.
    pub fn negate(self) -> Cond {
        match self {
            Cond::Eq => Cond::Ne,
            Cond::Ne => Cond::Eq,
            Cond::Lt => Cond::Ge,
            Cond::Le => Cond::Gt,
            Cond::Gt => Cond::Le,
            Cond::Ge => Cond::Lt,
        }
    }

    /// Returns the condition that holds for `b ? a` exactly when `self` holds for `a ? b`.
    ///
    /// For example, `a < b` is `b > a`, so `Cond::Lt.swap()` is `Cond::Gt`.
    pub fn swap(self) -> Cond {
        match self {
            Cond::Eq => Cond::Eq,
            Cond::Ne => Cond::Ne,
            Cond::Lt => Cond::Gt,
            Cond::Le => Cond::Ge,
            Cond::Gt => Cond::Lt,
            Cond::Ge => Cond::Le,
        }
    }

    pub(crate) fn name(self) -> &'static str {
        match self {
            Cond::Eq => "eq",
            Cond::Ne => "ne",
            Cond::Lt => "lt",
            Cond::Le => "le",
            Cond::Gt => "gt",
            Cond::Ge => "ge",
        }
    }
}

/// What a counted value is, which tells [`Inst::Release`] how to free it.
///
/// Strings, lists, and enum values are counted: each holds how many variables, list slots, and
/// temporaries refer to it, and is freed when the last one lets go. Other values are not counted.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum RcKind {
    Str,
    List,
    Enum,
}

impl RcKind {
    /// Returns the kind of a value of type `ty`, or `None` if it is not counted.
    ///
    /// For example, `RcKind::of(&Type::Str)` is `Some(RcKind::Str)` and `RcKind::of(&Type::Int)`
    /// is `None`.
    pub fn of(ty: &Type) -> Option<RcKind> {
        match ty {
            // bytes are laid out as strings are
            Type::Str | Type::Bytes => Some(RcKind::Str),
            // a map is a list of its entries
            Type::List(_) | Type::Map(..) => Some(RcKind::List),
            // a handle is laid out as an enum value whose tag says what it is
            // a function value is laid out as an enum value whose tag is its code's address
            // and a trait value as one whose tag is its type's table of methods
            Type::Enum { .. } | Type::Handle(_) | Type::Function { .. } | Type::Trait(_) => {
                Some(RcKind::Enum)
            }
            _ => None,
        }
    }

    /// Returns the two bits that record how a slot of a list or an enum value is counted, which
    /// the runtime's free routines read: 0 for a value that is not counted, then 1 for a string,
    /// 2 for a list, and 3 for an enum value.
    pub fn code(kind: Option<RcKind>) -> i64 {
        match kind {
            None => 0,
            Some(RcKind::Str) => 1,
            Some(RcKind::List) => 2,
            Some(RcKind::Enum) => 3,
        }
    }

    /// Returns the codes of `kinds` side by side, two bits apiece, the first lowest.
    ///
    /// For example, `[None, Some(RcKind::Str), Some(RcKind::Enum)]` is `0b11_01_00`.
    pub fn codes(kinds: &[Option<RcKind>]) -> i64 {
        kinds
            .iter()
            .enumerate()
            .fold(0, |code, (i, kind)| code | RcKind::code(*kind) << (2 * i))
    }
}

/// Where the values of an enum value start: after its tag and the kinds of its slots.
pub const FIELDS_OFFSET: i64 = 16;

/// Returns the name of value `i` of the tuple variable `name`, once nested tuples are flattened,
/// which lowering keeps as a variable of its own.
///
/// For example, `leaf_name("t", 2)` is `t.2`, which no stone name can be, since names have no dots.
pub fn leaf_name(name: &str, i: usize) -> String {
    format!("{name}.{i}")
}

/// Returns the stone variable a variable of lowering belongs to: `name` itself, or the tuple
/// variable whose value it is.
///
/// For example, `variable_of("t.2")` is `t`, and `variable_of("xs")` is `xs`.
pub fn variable_of(name: &str) -> &str {
    name.split_once('.').map_or(name, |(variable, _)| variable)
}

/// What a [`Inst::Call`] calls.
#[derive(Clone, Debug, PartialEq)]
pub enum Callee {
    /// A stone function, by its stone name.
    User(String),
    /// A runtime routine by its assembly label, such as `stone.list_append`.
    Runtime(&'static str),
    /// The routine that prints one value of the type, which the backend picks and emits.
    Print(Type),
    /// A function lowering made for the program, such as the one that prints an enum, by its
    /// assembly label. Calling one is not counted as a call of a stone function.
    Helper(String),
    /// The code whose address the operand holds, the tag of a function value (see
    /// [`Inst::FunctionStatic`]), which takes the value itself first and borrows every argument.
    Value(Operand),
}

/// What a [`Inst::Packed`] loop computes for each element, over list data pointers from
/// [`Inst::ListData`] and numbers that are the same for every element.
///
/// For example, `a * 2.0 + b` is `fadd(fmul([v4], 4611686018427387904), [v5])`, where `[v4]` is
/// the element of the list whose elements start at `v4`.
#[derive(Clone, Debug, PartialEq)]
pub enum Kernel {
    /// The element of the list whose elements start at this address.
    Element(Operand),
    /// A number, the same for every element.
    Number(Operand),
    /// `Add`, `Sub`, or `Mul` of ints or floats, or `Div` of floats.
    Binary(BinOp, Box<Kernel>, Box<Kernel>),
    Neg(Box<Kernel>),
}

impl Kernel {
    /// Adds every operand of the kernel to `out`, left to right.
    pub fn operands(&self, out: &mut Vec<Operand>) {
        match self {
            Kernel::Element(value) | Kernel::Number(value) => out.push(*value),
            Kernel::Binary(_, lhs, rhs) => {
                lhs.operands(out);
                rhs.operands(out);
            }
            Kernel::Neg(operand) => operand.operands(out),
        }
    }

    /// Returns whether the kernel multiplies anything, which on ints needs a vector multiply
    /// that only some levels have (x86-64 `v4`'s `vpmullq`, SVE's `mul`).
    ///
    /// For example, it is true for `add(mul([v1], 3), [v2])` and false for `sub([v1], 3)`.
    pub fn multiplies(&self) -> bool {
        match self {
            Kernel::Element(_) | Kernel::Number(_) => false,
            Kernel::Binary(op, lhs, rhs) => {
                *op == BinOp::Mul || lhs.multiplies() || rhs.multiplies()
            }
            Kernel::Neg(operand) => operand.multiplies(),
        }
    }

    fn show(&self, float: bool, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let prefix = if float { "f" } else { "" };
        match self {
            Kernel::Element(value) => write!(f, "[{value}]"),
            Kernel::Number(value) => write!(f, "{value}"),
            Kernel::Binary(op, lhs, rhs) => {
                write!(f, "{prefix}{}(", bin_name(*op))?;
                lhs.show(float, f)?;
                write!(f, ", ")?;
                rhs.show(float, f)?;
                write!(f, ")")
            }
            Kernel::Neg(operand) => {
                write!(f, "{prefix}neg(")?;
                operand.show(float, f)?;
                write!(f, ")")
            }
        }
    }
}

/// How [`Inst::FloatToInt`] rounds a float that is not a whole number.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Rounding {
    /// Toward zero, as `int` does: 2.5 gives 2 and -2.5 gives -2.
    Zero,
    /// Toward negative infinity, as `math.floor` does: 2.5 gives 2 and -2.5 gives -3.
    Down,
}

/// One instruction. Every instruction reads all of its inputs before writing `dst`, so `dst` may
/// be the same vreg as an input.
#[derive(Clone, Debug, PartialEq)]
pub enum Inst {
    /// `dst = src`.
    Copy { dst: VReg, src: Operand },
    /// Wrapping int arithmetic. `Div` rounds toward zero and fails on a zero divisor and on
    /// `MIN / -1`, unless `rhs` is an immediate other than 0 and -1, which needs no checks. `Rem`
    /// fails on a zero divisor too, but `x % -1` is 0. `Pow` fails on a negative exponent and
    /// wraps like `stdlib::int_pow`.
    Binary {
        op: BinOp,
        dst: VReg,
        lhs: Operand,
        rhs: Operand,
    },
    /// Float arithmetic on bits. `Div` and `Rem` fail on a zero divisor. For `Pow`, `rhs` is an
    /// int exponent rather than float bits, and the result matches `stdlib::float_pow`.
    FloatBinary {
        op: BinOp,
        dst: VReg,
        lhs: Operand,
        rhs: Operand,
    },
    /// Wrapping int negation.
    Neg { dst: VReg, src: Operand },
    /// Float negation, which flips the sign bit.
    FloatNeg { dst: VReg, src: Operand },
    /// The absolute value of a float, which clears the sign bit, so it is 0.0 for -0.0 and
    /// leaves nan a nan.
    FloatAbs { dst: VReg, src: Operand },
    /// The correctly rounded square root of a float, which is nan for a negative one.
    FloatSqrt { dst: VReg, src: Operand },
    /// Two float operations of one kind side by side in one vector register, which only the
    /// optimizer's `pair` pass writes: the square roots of `lhs` when `op` is `None`, else
    /// `lhs op rhs` for `Div` or `DivUnchecked`, lane 0 into `dsts[0]` and lane 1 into `dsts[1]`.
    /// Each lane rounds on its own, as the scalar instruction would, and a checked division
    /// fails for lane 0's zero divisor before lane 1's, as `v4, v9 = fdiv2 [v1, v1], [v3, v8]`.
    FloatPair {
        op: Option<BinOp>,
        dsts: [VReg; 2],
        lhs: [Operand; 2],
        rhs: [Operand; 2],
    },
    /// The sum of the ints at slots `from` to below `done` of the list whose first element is at
    /// `data`, added a vector at a time, which only the optimizer's `sum` pass writes: `done` is
    /// `from` plus the most whole vectors that leave at least one slot below `to`, or `from` when
    /// `to` is not past it, for the loop that follows, which always runs a turn, to add the rest
    /// one at a time. Ints wrap, so adding them in any order
    /// gives the same sum. It is not a call: it uses only scratch registers. For example,
    /// `v7, v3 = int_sum v6, v3, v4` adds `data[v3]` up to below `v4` and moves `v3` on. Over a
    /// list of bytes (`bytes`), as in `v7, v3 = byte_sum v6, v3, v4`, each element is a byte
    /// from 0 to 255 and a vector holds sixteen.
    IntSum {
        sum: VReg,
        done: VReg,
        data: Operand,
        from: Operand,
        to: Operand,
        bytes: bool,
    },
    /// A call of a trigonometric function of `math` on floats, as `v3 = sin v2` or
    /// `v5 = atan2 v1, v2`, which only lowering writes: [`trig::share`] computes each value once,
    /// and [`trig::expand`] then replaces each with inline code before inlining, so nothing
    /// after sees one.
    Trig {
        func: TrigFunc,
        dst: VReg,
        args: Vec<Operand>,
    },
    /// The sine and the cosine of `src` together, as `v4, v6 = sincos v2`, which
    /// [`trig::share`] makes of a `sin` and a `cos` of the same value, reducing it once.
    SinCos { sin: VReg, cos: VReg, src: Operand },
    /// Reduces `src`, a positive finite float of at least `math::trig::MEDIUM`, by pi/2 with the
    /// prelude's `rem_pio2_large`, writing the quarter turns in it modulo 8 to `n`, as a float,
    /// and the rest, `hi + lo`, as in `v4, v5, v6 = reduce_pio2 v3`. A [`Inst::DepthCheck`]
    /// comes before it, since it calls a stone function. It does so through `stone.reduce_pio2`,
    /// which preserves every register a vreg can be in, so like [`Inst::Release`] it is not a
    /// call, and the floats around a `math.sin` keep their registers.
    ReducePio2 {
        n: VReg,
        hi: VReg,
        lo: VReg,
        src: Operand,
    },
    /// 1 if `src` is zero, else 0.
    Not { dst: VReg, src: Operand },
    /// How many of the 64 bits of `src` are 0 above its highest 1 bit (`leading`) or below its
    /// lowest one, 64 for 0.
    BitCount {
        dst: VReg,
        src: Operand,
        leading: bool,
    },
    /// 1 if the comparison holds, else 0. Ints compare signed, and floats compare with every
    /// ordered comparison involving nan false.
    Compare {
        cond: Cond,
        float: bool,
        dst: VReg,
        lhs: Operand,
        rhs: Operand,
    },
    /// Reads a global. A `checked` read fails if the global was never assigned.
    LoadGlobal {
        dst: VReg,
        name: String,
        checked: bool,
    },
    /// Writes a global, also marking it assigned.
    StoreGlobal { name: String, src: Operand },
    /// Reads the shortest list worth launching kernel record `record` on a GPU, from the table
    /// `stone.gpu_min_len` that the runtime fills on its first launch (0 until then, so the
    /// first launch always calls in).
    GpuMinLen { dst: VReg, record: u32 },
    /// The address of a string literal.
    StrAddr { dst: VReg, text: String },
    /// The address of a bytes literal, laid out as a string is.
    BytesAddr { dst: VReg, bytes: Vec<u8> },
    /// The length of a list.
    ListLen { dst: VReg, list: Operand },
    /// The length in bytes of a string or bytes value, from its header, as in `v1 = str_len v0`.
    StrLen { dst: VReg, text: Operand },
    /// The `width` bytes (1, 2, 4, or 8) from `index` on of a string or bytes, which must all be
    /// in range, as a little-endian int, one byte reading from 0 to 255 and eight wrapping, as
    /// in `v2 = str_byte v0, v1` or `v3 = bytes_load4 v0, v1`.
    StrByte {
        dst: VReg,
        text: Operand,
        index: Operand,
        width: u8,
    },
    /// `dst = list[index]`, counting a negative index from the end and failing when out of range.
    ListLoad {
        dst: VReg,
        list: Operand,
        index: Operand,
    },
    /// `list[index] = value`, with the same index rules as [`Inst::ListLoad`], also writing the
    /// element it replaces to `old` if there is one.
    ListStore {
        old: Option<VReg>,
        list: Operand,
        index: Operand,
        value: Operand,
    },
    /// `dst = list[index + offset]` for a slot already known to be in range, where `offset` is
    /// usually a field's place in an element starting at slot `index`.
    ListGet {
        dst: VReg,
        list: Operand,
        index: Operand,
        offset: usize,
    },
    /// `list[index + offset] = value` for a slot already known to be in range, in a list whose
    /// elements are not counted, so nothing is released.
    ListSet {
        list: Operand,
        index: Operand,
        value: Operand,
        offset: usize,
    },
    /// The slot where element `index` of `list` starts, whose elements are `width` slots each,
    /// counting a negative index from the end and failing with `stdlib::INDEX_RANGE` (the index
    /// as written and the number of elements) unless that is an element, as
    /// `v5 = element_slot v0, v3, 7`. A [`Inst::ListGet`] or [`Inst::ListSet`] of the slot, or of
    /// one after it in the same element, then needs no check.
    ElementSlot {
        dst: VReg,
        list: Operand,
        index: Operand,
        width: usize,
    },
    /// The address of the first element of a list.
    ListData { dst: VReg, list: Operand },
    /// `dst = data[index + offset]`, an element of the list whose first element is at `data`,
    /// from [`Inst::ListData`], at a slot already known to be in range. Only the optimizer makes
    /// it, for a list a loop reads without changing where its elements are, and for a list of
    /// bytes (`bytes`), whose elements are one byte each rather than a slot of eight, which it
    /// reads from 0 to 255, as in `v4 = byte_get v2, v3`.
    DataGet {
        dst: VReg,
        data: Operand,
        index: Operand,
        offset: usize,
        bytes: bool,
    },
    /// `data[index + offset] = value`, the store [`Inst::DataGet`] pairs with, into a list whose
    /// elements are not counted. Into a list of bytes (`bytes`), it stores the low byte of a
    /// value the optimizer proved is from 0 to 255, as in `byte_set v2, v3, 1`.
    DataSet {
        data: Operand,
        index: Operand,
        value: Operand,
        offset: usize,
        bytes: bool,
    },
    /// Computes `kernel` for the elements of lists two at a time, with packed (SIMD) instructions,
    /// on floats if `float` and ints otherwise, writing each result to the same position of the
    /// list whose elements start at `out`. It starts at position 0, does every whole pair below
    /// `len` it can, and writes to `done` the position where it stopped, for a loop over single
    /// elements to finish. A float division stops before a pair with a zero divisor, so that loop
    /// fails at the same element. It is not a call: it uses only registers no vreg is in.
    Packed {
        done: VReg,
        float: bool,
        kernel: Kernel,
        out: Operand,
        len: Operand,
    },
    /// Makes the list `src`, which a variable or a list slot holds, the only reference to its
    /// elements before they change: `dst` is `src` when nothing else refers to it, and otherwise a
    /// copy, in which case the holder gives up its reference to `src`. Whatever held `src` must
    /// then hold `dst`. Like [`Inst::Release`], it is not a call: copying preserves every register
    /// a vreg can be in. When `maybe_null`, as when the optimizer moved it before a loop that may
    /// not run, a null `src` stays null.
    ListUnique {
        dst: VReg,
        src: Operand,
        maybe_null: bool,
    },
    /// Fills slot `index` of a list that was just created with room for it.
    ListInit {
        list: Operand,
        index: usize,
        value: Operand,
    },
    /// Converts an int to the bits of the nearest float.
    IntToFloat { dst: VReg, src: Operand },
    /// Converts a float's bits to an int, dropping the fraction (`Rounding::Zero`) or rounding
    /// down (`Rounding::Down`, for `math.floor`). When `checked`, it fails on nan or overflow
    /// (`v2 = float_to_int v1`, `v2 = float_floor_to_int v1`); otherwise the float is known to
    /// fit, as when `int` has compared it with the bounds first (`v2 = float_trunc v1`,
    /// `v2 = float_floor v1`). A float rounds down to an int exactly when it fits itself, so
    /// both roundings check the same bounds.
    FloatToInt {
        dst: VReg,
        src: Operand,
        checked: bool,
        rounding: Rounding,
    },
    /// The tag of the enum value `value`, which says which of its enum's variants it is, numbered
    /// from 0 in the order the enum lists them.
    EnumTag { dst: VReg, value: Operand },
    /// Reads slot `slot` of the enum value `value`, a value of its variant, or one value of a
    /// tuple among them.
    FieldGet {
        dst: VReg,
        value: Operand,
        slot: usize,
    },
    /// Fills slot `slot` of an enum value that was just made with room for it.
    FieldInit {
        value: Operand,
        slot: usize,
        src: Operand,
    },
    /// Makes a new value laid out as an enum value in the function's own frame, which only the
    /// optimizer's `escape` pass writes, in place of a `stone.enum_new` whose value never
    /// outlives the function or the next run of the instruction: `dst` points at it, with the
    /// tag `tag`, the slot kinds `kinds`, room for `slots` slots, and a count of 1. Its header
    /// starts `at` bytes into the frame's room for such values. Releases count it as any value,
    /// and freeing it releases its slots but gives no memory back. For example,
    /// `v3 = stack_enum 1, 15, 2 @0` stands for `v3 = call stone.enum_new(1, 15, 2)`.
    StackEnum {
        dst: VReg,
        tag: Operand,
        kinds: i64,
        slots: usize,
        at: usize,
    },
    /// The address of the value of a variant without values whose tag is `tag`, which lives as
    /// long as the program, like a string literal, so it is borrowed.
    VariantStatic { dst: VReg, tag: usize },
    /// Adds a reference to the counted value `src`, unless it is null.
    Retain { src: Operand },
    /// Drops a reference to the counted value `src`, unless it is null, freeing it when no
    /// references are left. It is not a call: freeing preserves every register a vreg can be in.
    Release { src: Operand, kind: RcKind },
    /// Writes the address of the function at the assembly label `label` to `dst`, which makes a
    /// function value, as in `v1 = fn_addr fn.double`.
    FunctionAddress { dst: VReg, label: String },
    /// Writes to `dst` the immortal function value of the code at the assembly label `label`,
    /// one of a function that captures nothing, after writing the code's address into it, which
    /// no linker needs to place: `function_static(label)`, laid out as an enum value whose tag is
    /// the code's address and which holds nothing, as in `v1 = fn_static stone.fn_value.double`.
    FunctionStatic { dst: VReg, label: String },
    /// Stops the program with `recursion is too deep` if a call made here would nest one call
    /// too many, as the check before every call of a stone function does. It stands for a call
    /// the optimizer inlined, which calls nothing itself, so the limit stays the interpreter's.
    DepthCheck,
    /// `dst` is the fewest slots any of the first `count` elements of `list` has, each element
    /// being a list, or 0 when `count` is at most 0, as in `v5 = min_row_len v1, v2`. Only
    /// `opt::rows` makes one, in the guard before a loop nest that reads rows of a list it never
    /// changes, after checking that `count` is at most the list's length, and `opt::expand_rows`
    /// turns it into a loop after optimizing. Until then, passes treat it as reading `list` and
    /// `count` and failing never.
    MinRowLen {
        dst: VReg,
        list: Operand,
        count: Operand,
    },
    /// Stops the program with `compiler bug: <what>` if `lhs` compares with `rhs` as `cond`
    /// (signed ints, or floats as [`Inst::Compare`] compares them when `float`), as in
    /// `never_lt v3, 0 "ranges"`. It stands for a check an optimizer pass proved never fails and
    /// removed, which only a build with `STONE_VERIFY_FACTS` set keeps this way, so the golden
    /// programs and the fuzzer test every proof: after optimizing, `opt::expand_never` turns each
    /// into a comparison and a branch to the failure. Until then, passes treat it as something
    /// that never fails but must stay.
    Never {
        cond: Cond,
        float: bool,
        lhs: Operand,
        rhs: Operand,
        what: &'static str,
    },
    /// Calls a function with `args` and stores its results in `dsts`: none, one, or one for each
    /// value of a tuple a stone function returns, as in `v2, v3 = call divide(v0, v1)`. A call may
    /// change globals and lists, but never a caller's vregs.
    Call {
        dsts: Vec<VReg>,
        callee: Callee,
        args: Vec<Operand>,
    },
}

impl Inst {
    /// Returns the vregs this instruction writes.
    ///
    /// For example, `v2 = add v0, v1` defines `v2`, and `v2, v3 = call f()` defines both.
    pub fn defs(&self) -> Vec<VReg> {
        match self {
            Inst::Call { dsts, .. } => dsts.clone(),
            Inst::ReducePio2 { n, hi, lo, .. } => vec![*n, *hi, *lo],
            Inst::FloatPair { dsts, .. } => dsts.to_vec(),
            Inst::IntSum { sum, done, .. } => vec![*sum, *done],
            Inst::SinCos { sin, cos, .. } => vec![*sin, *cos],
            _ => self.def().into_iter().collect(),
        }
    }

    /// Returns the one vreg this instruction writes, if any, or the first a call writes.
    ///
    /// For example, `v2 = add v0, v1` defines `v2`.
    pub fn def(&self) -> Option<VReg> {
        match self {
            Inst::Copy { dst, .. }
            | Inst::Binary { dst, .. }
            | Inst::FloatBinary { dst, .. }
            | Inst::Neg { dst, .. }
            | Inst::FloatNeg { dst, .. }
            | Inst::FloatAbs { dst, .. }
            | Inst::FloatSqrt { dst, .. }
            | Inst::Not { dst, .. }
            | Inst::BitCount { dst, .. }
            | Inst::Compare { dst, .. }
            | Inst::LoadGlobal { dst, .. }
            | Inst::GpuMinLen { dst, .. }
            | Inst::StrAddr { dst, .. }
            | Inst::BytesAddr { dst, .. }
            | Inst::ListLen { dst, .. }
            | Inst::MinRowLen { dst, .. }
            | Inst::StrLen { dst, .. }
            | Inst::StrByte { dst, .. }
            | Inst::ListLoad { dst, .. }
            | Inst::ListGet { dst, .. }
            | Inst::ListData { dst, .. }
            | Inst::DataGet { dst, .. }
            | Inst::ElementSlot { dst, .. }
            | Inst::Packed { done: dst, .. }
            | Inst::ListUnique { dst, .. }
            | Inst::IntToFloat { dst, .. }
            | Inst::FloatToInt { dst, .. }
            | Inst::EnumTag { dst, .. }
            | Inst::FieldGet { dst, .. }
            | Inst::FunctionAddress { dst, .. }
            | Inst::StackEnum { dst, .. }
            | Inst::FunctionStatic { dst, .. }
            | Inst::VariantStatic { dst, .. } => Some(*dst),
            Inst::Call { dsts, .. } => dsts.first().copied(),
            Inst::ReducePio2 { n, .. } => Some(*n),
            Inst::Trig { dst, .. } => Some(*dst),
            Inst::SinCos { sin, .. } => Some(*sin),
            Inst::FloatPair { dsts, .. } => Some(dsts[0]),
            Inst::IntSum { sum, .. } => Some(*sum),
            Inst::ListStore { old: dst, .. } => *dst,
            Inst::StoreGlobal { .. }
            | Inst::ListInit { .. }
            | Inst::ListSet { .. }
            | Inst::DataSet { .. }
            | Inst::FieldInit { .. }
            | Inst::Retain { .. }
            | Inst::Release { .. }
            | Inst::Never { .. }
            | Inst::DepthCheck => None,
        }
    }

    /// Returns the operands this instruction reads, in order.
    ///
    /// For example, `list_store v0, 1, v2` reads `v0`, `1`, and `v2`.
    pub fn operands(&self) -> Vec<Operand> {
        match self {
            Inst::Copy { src, .. }
            | Inst::Neg { src, .. }
            | Inst::FloatNeg { src, .. }
            | Inst::FloatAbs { src, .. }
            | Inst::FloatSqrt { src, .. }
            | Inst::ReducePio2 { src, .. }
            | Inst::SinCos { src, .. }
            | Inst::Not { src, .. }
            | Inst::BitCount { src, .. }
            | Inst::IntToFloat { src, .. }
            | Inst::FloatToInt { src, .. }
            | Inst::StoreGlobal { src, .. }
            | Inst::Retain { src }
            | Inst::Release { src, .. }
            | Inst::ListUnique { src, .. } => vec![*src],
            Inst::FloatPair { op: None, lhs, .. } => lhs.to_vec(),
            Inst::FloatPair { lhs, rhs, .. } => vec![lhs[0], rhs[0], lhs[1], rhs[1]],
            Inst::IntSum { data, from, to, .. } => vec![*data, *from, *to],
            Inst::EnumTag { value, .. } | Inst::FieldGet { value, .. } => vec![*value],
            Inst::StackEnum { tag, .. } => vec![*tag],
            Inst::FieldInit { value, src, .. } => vec![*value, *src],
            Inst::VariantStatic { .. }
            | Inst::FunctionAddress { .. }
            | Inst::FunctionStatic { .. }
            | Inst::DepthCheck => vec![],
            Inst::Binary { lhs, rhs, .. }
            | Inst::FloatBinary { lhs, rhs, .. }
            | Inst::Compare { lhs, rhs, .. }
            | Inst::Never { lhs, rhs, .. } => vec![*lhs, *rhs],
            Inst::LoadGlobal { .. }
            | Inst::GpuMinLen { .. }
            | Inst::StrAddr { .. }
            | Inst::BytesAddr { .. } => vec![],
            Inst::ListLen { list, .. } | Inst::ListData { list, .. } => vec![*list],
            Inst::MinRowLen { list, count, .. } => vec![*list, *count],
            Inst::StrLen { text, .. } => vec![*text],
            Inst::StrByte { text, index, .. } => vec![*text, *index],
            Inst::Packed {
                kernel, out, len, ..
            } => {
                let mut operands = Vec::new();
                kernel.operands(&mut operands);
                operands.extend([*out, *len]);
                operands
            }
            Inst::ListLoad { list, index, .. }
            | Inst::ListGet { list, index, .. }
            | Inst::ElementSlot { list, index, .. }
            | Inst::DataGet {
                data: list, index, ..
            } => vec![*list, *index],
            Inst::ListStore {
                list, index, value, ..
            }
            | Inst::ListSet {
                list, index, value, ..
            }
            | Inst::DataSet {
                data: list,
                index,
                value,
                ..
            } => vec![*list, *index, *value],
            Inst::ListInit { list, value, .. } => vec![*list, *value],
            Inst::Trig { args, .. } => args.clone(),
            // the function a value calls is read after the arguments
            Inst::Call { args, callee, .. } => {
                let mut operands = args.clone();
                if let Callee::Value(function) = callee {
                    operands.push(*function);
                }
                operands
            }
        }
    }

    /// Returns the vregs this instruction reads.
    pub fn uses(&self) -> Vec<VReg> {
        regs(&self.operands())
    }

    /// Returns whether this instruction calls out, which clobbers every caller-saved register.
    pub fn is_call(&self) -> bool {
        matches!(self, Inst::Call { .. })
    }
}

/// How a block ends.
#[derive(Clone, Debug, PartialEq)]
pub enum Terminator {
    Jump(BlockId),
    /// Goes to `then` if `cond` is nonzero, else to `otherwise`.
    Branch {
        cond: Operand,
        then: BlockId,
        otherwise: BlockId,
    },
    /// Goes to `then` if the comparison holds, else to `otherwise`, comparing the way
    /// [`Inst::Compare`] does.
    CmpBranch {
        cond: Cond,
        float: bool,
        lhs: Operand,
        rhs: Operand,
        then: BlockId,
        otherwise: BlockId,
    },
    /// Goes to `then` if any bit of `mask` is set in the int `value`, else to `otherwise`, as in
    /// `br_test v1, 7 -> b2, b3`, which `x % 8 == 0` becomes with the ways swapped.
    TestBranch {
        value: Operand,
        mask: i64,
        then: BlockId,
        otherwise: BlockId,
    },
    /// Returns from the function with its values: one, or one for each value of a tuple, as in
    /// `ret v0, v1`.
    Return(Vec<Operand>),
    /// Stops the program with the runtime error `message`, as `fail "math domain error"`, after
    /// filling each `{}` in it with the next of the int values, as `stdlib::fill` does, as in
    /// `fail "list index out of range (index {}, length {})", v1, v2`.
    Fail(String, Vec<Operand>),
}

impl Terminator {
    /// Returns the operands the terminator reads.
    pub fn operands(&self) -> Vec<Operand> {
        match self {
            Terminator::Jump(_) => vec![],
            Terminator::Branch { cond, .. } => vec![*cond],
            Terminator::TestBranch { value, .. } => vec![*value],
            Terminator::CmpBranch { lhs, rhs, .. } => vec![*lhs, *rhs],
            Terminator::Return(values) | Terminator::Fail(_, values) => values.clone(),
        }
    }

    /// Returns the vregs the terminator reads.
    pub fn uses(&self) -> Vec<VReg> {
        regs(&self.operands())
    }

    /// Returns the blocks control can go to next.
    ///
    /// For example, `br v0 -> b1, b2` has successors `b1` and `b2`, and `ret` has none.
    pub fn successors(&self) -> Vec<BlockId> {
        match self {
            Terminator::Jump(target) => vec![*target],
            Terminator::Branch {
                then, otherwise, ..
            }
            | Terminator::CmpBranch {
                then, otherwise, ..
            }
            | Terminator::TestBranch {
                then, otherwise, ..
            } => vec![*then, *otherwise],
            Terminator::Return(_) | Terminator::Fail(..) => vec![],
        }
    }
}

/// Where an instruction came from: the span of the source it was lowered from, which a runtime
/// error at it points at, and the inlined call that copied it into its function, if one did.
///
/// For example, the division of `fn ratio(a: int, b: int) -> int: ret a / b` inlined into
/// `print(ratio(1, 0))` keeps the span of `a / b`, and its `inlined` names the call
/// `ratio(1, 0)`, so a runtime error there shows that call as a compiled program's caller would.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash)]
pub struct Origin {
    pub span: Span,
    /// 0 for an instruction of the function's own, else one more than the index in
    /// [`Function::inlined`] of the innermost inlined call it came from.
    pub inlined: u32,
}

impl From<Span> for Origin {
    fn from(span: Span) -> Self {
        Origin { span, inlined: 0 }
    }
}

/// A call that inlining replaced with a copy of the function it called, which a runtime error
/// in the copy shows as a call that led to it.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct InlinedCall {
    /// The call, as written.
    pub call: Span,
    /// The [`Origin::inlined`] of the call itself, for a call inside a copy of another.
    pub parent: u32,
}

/// A straight-line run of instructions ending in a terminator.
#[derive(Clone, Debug, PartialEq)]
pub struct Block {
    pub insts: Vec<Inst>,
    /// Where each instruction came from, by index.
    pub spans: Vec<Origin>,
    pub term: Terminator,
    /// Where the terminator came from.
    pub term_span: Origin,
    /// How many loops the block is nested in, which weights how costly spilling is.
    pub loop_depth: u32,
}

/// A stone function, or the synthesized `main` for top-level code when `name` is `None`.
#[derive(Clone, Debug, PartialEq)]
pub struct Function {
    pub name: Option<String>,
    /// The vregs that hold the parameters on entry, in order.
    pub params: Vec<VReg>,
    /// The blocks in layout order, starting with the entry block.
    pub blocks: Vec<Block>,
    /// How many vregs the function uses, numbered `v0` up to this.
    pub vreg_count: u32,
    /// Whether lowering made the function, rather than the program defining it, in which case
    /// `name` is its assembly label and calling it does not count toward the limit on nested
    /// calls.
    pub helper: bool,
    /// The calls inlining replaced with copies of what they called, which [`Origin::inlined`]
    /// indexes.
    pub inlined: Vec<InlinedCall>,
    /// The preconditions a caller may prove instead (see [`Precondition`]), in the order the
    /// function checks them, leaving out those it cannot.
    pub preconditions: Vec<Precondition>,
}

/// What a function's leading `assert` asks of its parameters, as instructions a caller can
/// follow with its own arguments: `insts` compute both sides from [`Function::params`], and the
/// assert holds when `lhs` compares with `rhs` as `cond`, as ints. A call whose facts prove every
/// one of a function's preconditions calls [`proven_label`]'s copy, which checks none of them.
///
/// For example, `assert n <= xs.len()` in `fn take(xs: list[int], n: int)` is `v2 = len v0`,
/// then `le v1, v2`.
#[derive(Clone, Debug, PartialEq)]
pub struct Precondition {
    pub insts: Vec<Inst>,
    pub cond: Cond,
    pub lhs: Operand,
    pub rhs: Operand,
    /// The block that ends in the check, as lowering laid the function out, which only the copy
    /// that lowering makes right then reads.
    pub check: BlockId,
}

/// What a [`Inst::Never`] that stands for a precondition every caller proved says it is about,
/// which the facts learn from, unlike the others (see [`Precondition`]).
pub const PROVEN_BY_CALLERS: &str = "callers";

/// Returns the label of the copy of the function labeled `label` that checks none of its
/// preconditions, which only a call that proves them all calls. The last segment starts with a
/// digit, as no type in a label and no stone name does.
///
/// For example, `take`'s copy is `take..0proven`.
pub fn proven_label(label: &str) -> String {
    format!("{label}..0proven")
}

/// Returns the label of the copy of the function labeled `label` that makes its values in the
/// running region, which the optimizer's `regions` pass writes for a call whose result lives no
/// longer than the statements around it.
///
/// For example, `make`'s copy is `make..0region`.
pub fn region_label(label: &str) -> String {
    format!("{label}..0region")
}

/// Returns the copy of `function` that [`proven_label`] names, if it has any preconditions:
/// each check's block goes straight on, after an [`Inst::Never`] of [`PROVEN_BY_CALLERS`] that
/// tells the optimizer the precondition holds there and, in a build that verifies facts, still
/// stops the program if it does not.
pub fn proven_copy(function: &Function) -> Option<Function> {
    let name = function.name.as_ref()?;
    if function.preconditions.is_empty() {
        return None;
    }
    let mut copy = function.clone();
    copy.name = Some(proven_label(name));
    for precondition in &function.preconditions {
        let block = copy.blocks.get_mut(precondition.check.0)?;
        let Terminator::CmpBranch {
            cond,
            float: false,
            lhs,
            rhs,
            then,
            ..
        } = block.term
        else {
            return None;
        };
        block.insts.push(Inst::Never {
            cond: cond.negate(),
            float: false,
            lhs,
            rhs,
            what: PROVEN_BY_CALLERS,
        });
        block.spans.push(block.term_span);
        block.term = Terminator::Jump(then);
    }
    Some(copy)
}

/// A return a function can take before making its frame, which [`Function::early_return`]
/// finds: when `lhs` and `rhs`, each a parameter or a constant, compare as `cond`, the function
/// returns `values`, each a parameter or a constant too.
#[derive(Clone, Debug, PartialEq)]
pub struct EarlyReturn {
    pub cond: Cond,
    pub lhs: Operand,
    pub rhs: Operand,
    pub values: Vec<Operand>,
}

impl Function {
    /// Returns the inlined calls an instruction from `origin` was copied in by, innermost first,
    /// which a runtime error there shows before the calls the program really made.
    pub fn inlined_calls(&self, origin: Origin) -> Vec<Span> {
        let mut calls = Vec::new();
        let mut at = origin.inlined;
        while let Some(call) = at.checked_sub(1).and_then(|i| self.inlined.get(i as usize)) {
            calls.push(call.call);
            at = call.parent;
        }
        calls
    }

    /// Returns how many bytes of its frame the values it makes there take (see
    /// [`Inst::StackEnum`]), a multiple of 16.
    ///
    /// For example, a function whose only such value is `v3 = stack_enum 1, 15, 2 @0` needs 48
    /// bytes: its header, count, tag, and kinds, then its two slots.
    pub fn stack_room(&self) -> usize {
        self.blocks
            .iter()
            .flat_map(|block| &block.insts)
            .filter_map(|inst| match inst {
                Inst::StackEnum { slots, at, .. } => Some(at + 32 + 8 * slots),
                _ => None,
            })
            .max()
            .map_or(0, |end| end.next_multiple_of(16))
    }

    /// Returns the return the function takes at once when its first block only tests its
    /// parameters and goes to a block that only returns parameters or constants, so that the
    /// backends can take it before saving registers, counting the call, or making a frame, none
    /// of which that way needs. `main` and helpers have none.
    ///
    /// For example, `fn fib(n: int) -> int` starting `if n < 2: ret n` has `n < 2` returning `n`.
    pub fn early_return(&self) -> Option<EarlyReturn> {
        if self.name.is_none() || self.helper {
            return None;
        }
        let entry = self.blocks.first()?;
        if !entry.insts.is_empty() {
            return None;
        }
        let (cond, lhs, rhs, then, otherwise) = match entry.term {
            Terminator::CmpBranch {
                cond,
                float: false,
                lhs,
                rhs,
                then,
                otherwise,
            } => (cond, lhs, rhs, then, otherwise),
            Terminator::Branch {
                cond,
                then,
                otherwise,
            } => (Cond::Ne, cond, Operand::Imm(0), then, otherwise),
            _ => return None,
        };
        let known = |operand: &Operand| match operand {
            Operand::Imm(_) => true,
            Operand::Reg(reg) => self.params.contains(reg),
        };
        let returns = |block: BlockId| {
            let block = &self.blocks[block.0];
            match &block.term {
                Terminator::Return(values)
                    if block.insts.is_empty() && values.iter().all(known) =>
                {
                    Some(values.clone())
                }
                _ => None,
            }
        };
        if !known(&lhs) || !known(&rhs) {
            return None;
        }
        let (cond, values) = match (returns(then), returns(otherwise)) {
            (Some(values), _) => (cond, values),
            (None, Some(values)) => (cond.negate(), values),
            (None, None) => return None,
        };
        Some(EarlyReturn {
            cond,
            lhs,
            rhs,
            values,
        })
    }
}

/// The lowered module: every function, then `main`, plus the names of every global.
#[derive(Clone, Debug, PartialEq, Default)]
pub struct Program {
    pub functions: Vec<Function>,
    pub globals: Vec<String>,
    /// Each piece of arithmetic on lists a GPU could compute, as lowering met it.
    pub device_kernels: Vec<DeviceKernel>,
    /// The table of methods of each type a trait value holds: its label, and the label of each
    /// entry, which the table jumps to, entries 8 bytes apart.
    pub tables: Vec<(String, Vec<String>)>,
}

/// Arithmetic on lists that a GPU could compute, one element per thread, which
/// [`gpu::kernels`](crate::codegen::gpu::kernels) turns into a kernel.
///
/// For example, `c = a * 2.0 + b` records `fadd(fmul([v1], 4611686018427387904), [v2])` at the
/// span of `a * 2.0 + b`, where `[v1]` is an element of the list in `v1`.
#[derive(Clone, Debug, PartialEq)]
pub struct DeviceKernel {
    pub span: Span,
    /// Whether the elements are floats, else ints.
    pub float: bool,
    /// What each element is, its lists' operands the lists themselves.
    pub kernel: Kernel,
}

fn regs(operands: &[Operand]) -> Vec<VReg> {
    operands
        .iter()
        .filter_map(|op| match op {
            Operand::Reg(reg) => Some(*reg),
            Operand::Imm(_) => None,
        })
        .collect()
}

impl fmt::Display for VReg {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "v{}", self.0)
    }
}

impl fmt::Display for BlockId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "b{}", self.0)
    }
}

impl fmt::Display for Operand {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Operand::Reg(reg) => write!(f, "{reg}"),
            Operand::Imm(n) => write!(f, "{n}"),
        }
    }
}

impl fmt::Display for Callee {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Callee::User(name) => write!(f, "{name}"),
            Callee::Runtime(label) => write!(f, "{label}"),
            Callee::Print(ty) => write!(f, "print[{ty}]"),
            Callee::Helper(label) => write!(f, "{label}"),
            Callee::Value(function) => write!(f, "value {function}"),
        }
    }
}

fn bin_name(op: BinOp) -> &'static str {
    match op {
        BinOp::Add => "add",
        BinOp::Sub => "sub",
        BinOp::Mul => "mul",
        BinOp::Div => "div",
        BinOp::Rem => "rem",
        BinOp::Pow => "pow",
        BinOp::DivUnchecked => "div_unchecked",
        BinOp::And => "and",
        BinOp::Or => "or",
        BinOp::Xor => "xor",
        BinOp::Shl => "shl",
        BinOp::Shr => "shr",
    }
}

/// Writes a slot's offset after its index, as in `list_get v0, v3 + 2`, or nothing for 0.
fn plus(offset: usize) -> String {
    match offset {
        0 => String::new(),
        n => format!(" + {n}"),
    }
}

fn list(operands: &[Operand]) -> String {
    operands
        .iter()
        .map(ToString::to_string)
        .collect::<Vec<_>>()
        .join(", ")
}

impl fmt::Display for Inst {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Inst::Copy { dst, src } => write!(f, "{dst} = copy {src}"),
            Inst::Binary { op, dst, lhs, rhs } => {
                write!(f, "{dst} = {} {lhs}, {rhs}", bin_name(*op))
            }
            Inst::FloatBinary { op, dst, lhs, rhs } => {
                write!(f, "{dst} = f{} {lhs}, {rhs}", bin_name(*op))
            }
            Inst::Neg { dst, src } => write!(f, "{dst} = neg {src}"),
            Inst::FloatNeg { dst, src } => write!(f, "{dst} = fneg {src}"),
            Inst::FloatAbs { dst, src } => write!(f, "{dst} = fabs {src}"),
            Inst::FloatSqrt { dst, src } => write!(f, "{dst} = fsqrt {src}"),
            Inst::IntSum {
                sum,
                done,
                data,
                from,
                to,
                bytes,
            } => {
                let name = if *bytes { "byte_sum" } else { "int_sum" };
                write!(f, "{sum}, {done} = {name} {data}, {from}, {to}")
            }
            Inst::FloatPair { op, dsts, lhs, rhs } => {
                let [a, b] = dsts;
                match op {
                    None => write!(f, "{a}, {b} = fsqrt2 [{}]", list(lhs)),
                    Some(op) => write!(
                        f,
                        "{a}, {b} = f{}2 [{}], [{}]",
                        bin_name(*op),
                        list(lhs),
                        list(rhs)
                    ),
                }
            }
            Inst::ReducePio2 { n, hi, lo, src } => write!(f, "{n}, {hi}, {lo} = reduce_pio2 {src}"),
            Inst::Trig { func, dst, args } => {
                write!(f, "{dst} = {} {}", func.name(), list(args))
            }
            Inst::SinCos { sin, cos, src } => write!(f, "{sin}, {cos} = sincos {src}"),
            Inst::Not { dst, src } => write!(f, "{dst} = not {src}"),
            Inst::BitCount { dst, src, leading } => {
                let op = if *leading {
                    "leading_zeros"
                } else {
                    "trailing_zeros"
                };
                write!(f, "{dst} = {op} {src}")
            }
            Inst::Compare {
                cond,
                float,
                dst,
                lhs,
                rhs,
            } => {
                let prefix = if *float { "f" } else { "" };
                write!(f, "{dst} = {prefix}{} {lhs}, {rhs}", cond.name())
            }
            Inst::LoadGlobal { dst, name, checked } => {
                let suffix = if *checked { "_checked" } else { "" };
                write!(f, "{dst} = load_global{suffix} {name}")
            }
            Inst::StoreGlobal { name, src } => write!(f, "store_global {name}, {src}"),
            Inst::GpuMinLen { dst, record } => write!(f, "{dst} = gpu_min_len {record}"),
            Inst::StrAddr { dst, text } => write!(f, "{dst} = str {text:?}"),
            Inst::BytesAddr { dst, bytes } => {
                write!(f, "{dst} = {}", crate::stdlib::repr_bytes(bytes))
            }
            Inst::ListLen { dst, list } => write!(f, "{dst} = len {list}"),
            Inst::MinRowLen { dst, list, count } => {
                write!(f, "{dst} = min_row_len {list}, {count}")
            }
            Inst::StrLen { dst, text } => write!(f, "{dst} = str_len {text}"),
            Inst::StrByte {
                dst,
                text,
                index,
                width: 1,
            } => write!(f, "{dst} = str_byte {text}, {index}"),
            Inst::StrByte {
                dst,
                text,
                index,
                width,
            } => write!(f, "{dst} = bytes_load{width} {text}, {index}"),
            Inst::ListLoad { dst, list, index } => {
                write!(f, "{dst} = list_load {list}, {index}")
            }
            Inst::ListStore {
                old,
                list,
                index,
                value,
            } => {
                if let Some(old) = old {
                    write!(f, "{old} = ")?;
                }
                write!(f, "list_store {list}, {index}, {value}")
            }
            Inst::ListGet {
                dst,
                list,
                index,
                offset,
            } => write!(f, "{dst} = list_get {list}, {index}{}", plus(*offset)),
            Inst::ListSet {
                list,
                index,
                value,
                offset,
            } => write!(f, "list_set {list}, {index}{}, {value}", plus(*offset)),
            Inst::ListData { dst, list } => write!(f, "{dst} = list_data {list}"),
            Inst::DataGet {
                dst,
                data,
                index,
                offset,
                bytes,
            } => {
                let name = if *bytes { "byte_get" } else { "data_get" };
                write!(f, "{dst} = {name} {data}, {index}{}", plus(*offset))
            }
            Inst::DataSet {
                data,
                index,
                value,
                offset,
                bytes,
            } => {
                let name = if *bytes { "byte_set" } else { "data_set" };
                write!(f, "{name} {data}, {index}{}, {value}", plus(*offset))
            }
            Inst::ElementSlot {
                dst,
                list,
                index,
                width,
            } => write!(f, "{dst} = element_slot {list}, {index}, {width}"),
            Inst::Packed {
                done,
                float,
                kernel,
                out,
                len,
            } => {
                write!(f, "{done} = packed {out}, {len}, ")?;
                kernel.show(*float, f)
            }
            Inst::ListUnique {
                dst,
                src,
                maybe_null,
            } => {
                let suffix = if *maybe_null { "_or_null" } else { "" };
                write!(f, "{dst} = list_unique{suffix} {src}")
            }
            Inst::ListInit { list, index, value } => {
                write!(f, "list_init {list}[{index}], {value}")
            }
            Inst::IntToFloat { dst, src } => write!(f, "{dst} = int_to_float {src}"),
            Inst::FloatToInt {
                dst,
                src,
                checked,
                rounding,
            } => {
                let name = match (checked, rounding) {
                    (true, Rounding::Zero) => "float_to_int",
                    (false, Rounding::Zero) => "float_trunc",
                    (true, Rounding::Down) => "float_floor_to_int",
                    (false, Rounding::Down) => "float_floor",
                };
                write!(f, "{dst} = {name} {src}")
            }
            Inst::EnumTag { dst, value } => write!(f, "{dst} = enum_tag {value}"),
            Inst::FieldGet { dst, value, slot } => write!(f, "{dst} = field_get {value}, {slot}"),
            Inst::FieldInit { value, slot, src } => {
                write!(f, "field_init {value}[{slot}], {src}")
            }
            Inst::StackEnum {
                dst,
                tag,
                kinds,
                slots,
                at,
            } => write!(f, "{dst} = stack_enum {tag}, {kinds}, {slots} @{at}"),
            Inst::VariantStatic { dst, tag } => write!(f, "{dst} = variant {tag}"),
            Inst::FunctionAddress { dst, label } => write!(f, "{dst} = fn_addr {label}"),
            Inst::FunctionStatic { dst, label } => write!(f, "{dst} = fn_static {label}"),
            Inst::DepthCheck => write!(f, "depth_check"),
            Inst::Never {
                cond,
                float,
                lhs,
                rhs,
                what,
            } => {
                let prefix = if *float { "f" } else { "" };
                write!(f, "{prefix}never_{} {lhs}, {rhs} {what:?}", cond.name())
            }
            Inst::Retain { src } => write!(f, "retain {src}"),
            Inst::Release { src, kind } => match kind {
                RcKind::Str => write!(f, "release_str {src}"),
                RcKind::List => write!(f, "release_list {src}"),
                RcKind::Enum => write!(f, "release_enum {src}"),
            },
            Inst::Call { dsts, callee, args } => {
                if !dsts.is_empty() {
                    let dsts: Vec<String> = dsts.iter().map(VReg::to_string).collect();
                    write!(f, "{} = ", dsts.join(", "))?;
                }
                write!(f, "call {callee}({})", list(args))
            }
        }
    }
}

impl fmt::Display for Terminator {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Terminator::Jump(target) => write!(f, "jmp {target}"),
            Terminator::Branch {
                cond,
                then,
                otherwise,
            } => write!(f, "br {cond} -> {then}, {otherwise}"),
            Terminator::CmpBranch {
                cond,
                float,
                lhs,
                rhs,
                then,
                otherwise,
            } => {
                let prefix = if *float { "f" } else { "" };
                write!(
                    f,
                    "{prefix}br_{} {lhs}, {rhs} -> {then}, {otherwise}",
                    cond.name()
                )
            }
            Terminator::TestBranch {
                value,
                mask,
                then,
                otherwise,
            } => write!(f, "br_test {value}, {mask} -> {then}, {otherwise}"),
            Terminator::Return(values) if values.is_empty() => write!(f, "ret"),
            Terminator::Return(values) => write!(f, "ret {}", list(values)),
            Terminator::Fail(message, values) if values.is_empty() => write!(f, "fail {message:?}"),
            Terminator::Fail(message, values) => write!(f, "fail {message:?}, {}", list(values)),
        }
    }
}

impl fmt::Display for Function {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let params = self
            .params
            .iter()
            .map(ToString::to_string)
            .collect::<Vec<_>>()
            .join(", ");
        writeln!(
            f,
            "fn {}({params}):",
            self.name.as_deref().unwrap_or("main")
        )?;
        for (i, block) in self.blocks.iter().enumerate() {
            writeln!(f, "b{i}:")?;
            for inst in &block.insts {
                writeln!(f, "  {inst}")?;
            }
            writeln!(f, "  {}", block.term)?;
        }
        Ok(())
    }
}
