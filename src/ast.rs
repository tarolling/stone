//! Abstract syntax tree node definitions, modeled on `docs/grammar/stone.asdl`.
//!
//! For example, `x = 42` parses into a [`Stmt::Assign`] whose value is an [`Expr::Constant`].

////////////////////////////////////////////////////////////////
// syntax tree node definitions
////////////////////////////////////////////////////////////////

////////////////////////////////////////////////////////////////
// built-in types from the asdl
////////////////////////////////////////////////////////////////

pub mod codec;

use std::{error::Error, fmt::Display};

use crate::span::Span;
use crate::stdlib::spec::FormatSpec;

type Identifier = String;
// `String` is built in

////////////////////////////////////////////////////////////////
// constant type definitions
////////////////////////////////////////////////////////////////

#[derive(Debug, Clone, PartialEq)]
pub enum Constant {
    /// A 64-bit signed integer, such as `42`, whose arithmetic wraps on overflow.
    Int(i64),
    // signed integers
    I8(i8),
    I16(i16),
    I32(i32),
    I64(i64),
    I128(i128),
    // unsigned integers
    U8(u8),
    U16(u16),
    U32(u32),
    U64(u64),
    U128(u128),
    // pointer-sized integers
    ISize(isize),
    USize(usize),
    // floating point numbers
    Float(f64),
    F32(f32),
    F64(f64),
    Decimal(f64),
    // boolean
    Bool(bool),
    // strings and characters
    Char(char),
    Str(String),
    /// A bytes literal, such as `b"a\x00"`.
    Bytes(Vec<u8>),
}

impl Constant {
    pub fn type_name(&self) -> &str {
        match self {
            Constant::Int(_) => "int",
            Constant::I8(_) => "i8",
            Constant::I16(_) => "i16",
            Constant::I32(_) => "i32",
            Constant::I64(_) => "i64",
            Constant::I128(_) => "i128",
            Constant::U8(_) => "u8",
            Constant::U16(_) => "u16",
            Constant::U32(_) => "u32",
            Constant::U64(_) => "u64",
            Constant::U128(_) => "u128",
            Constant::ISize(_) => "isize",
            Constant::USize(_) => "usize",
            Constant::Float(_) => "float",
            Constant::F32(_) => "f32",
            Constant::F64(_) => "f64",
            Constant::Decimal(_) => "decimal",
            Constant::Bool(_) => "bool",
            Constant::Char(_) => "char",
            Constant::Str(_) => "str",
            Constant::Bytes(_) => "bytes",
        }
    }
}

////////////////////////////////////////////////////////////////
// custom types from the asdl
////////////////////////////////////////////////////////////////

/// A function parameter, the span of its name, and its type, such as `a: int` in
/// `fn f(a: int):`.
#[derive(Debug, Clone, PartialEq)]
pub struct Arg {
    pub arg: Identifier,
    pub span: Span,
    /// The parameter's type, which the checker requires but the parser accepts without, so
    /// that a missing one is a type error and editor features keep working.
    pub annotation: Option<TypeExpr>,
}

/// A type parameter of a generic function, struct, or enum, and the span of its name, such as `T`
/// in `fn first[T](xs: list[T]) -> T:` or `enum Tree[T]:`.
#[derive(Debug, Clone, PartialEq)]
pub struct TypeParam {
    pub name: Identifier,
    pub span: Span,
    /// The traits after a colon that the parameter's types must implement, such as `Shape` in
    /// `fn total[T: Shape](xs: list[T]) -> float:`, empty for a parameter without bounds.
    pub bounds: Vec<TraitName>,
}

/// A trait named in a bound or an `impl` block, maybe through its module, and its span, such as
/// `Shape` in `fn f[T: Shape](x: T):` or `geo.Shape` in `impl geo.Shape for Circle:`, with the
/// type arguments of a generic trait, such as `int` in `impl from[int] for Celsius:`.
#[derive(Debug, Clone, PartialEq)]
pub struct TraitName {
    /// The name as written, with dots between a module's names and the trait's.
    pub name: Identifier,
    /// The span of the name alone, without its type arguments.
    pub span: Span,
    /// The types in brackets after the name, empty for a trait without type parameters.
    pub args: Vec<TypeExpr>,
}

/// The parameters of a function or lambda.
///
/// For a function linking made of a lambda that uses variables from outside it, the first
/// `captures` parameters take copies of those variables, as `limit` in the function made of
/// `|x| x > limit`; the parser always gives 0.
#[derive(Debug, Clone, PartialEq)]
pub struct Arguments {
    pub args: Vec<Arg>,
    pub captures: usize,
}

/// A comparison operator, such as `<` in `a < b`.
///
/// ```text
/// cmpop = Equal | NotEqual | LessThan | LessThanEqual | GreaterThan | GreaterThanEqual
///       | In | NotIn
/// ```
#[derive(Debug, Clone, PartialEq)]
pub enum CompOp {
    Equal,
    NotEqual,
    LessThan,
    LessThanEqual,
    GreaterThan,
    GreaterThanEqual,
    /// `in`, which tests whether a map has a key, a list an element equal to a value, or a
    /// string a piece of text: `2 in [1, 2]` and `"el" in "hello"` are `true`.
    In,
    /// `not in`, the opposite of `in`: `3 not in [1, 2]` is `true`.
    NotIn,
}

impl CompOp {
    /// Returns whether this is `in` or `not in`, which test membership rather than compare two
    /// values of one type, and never chain with other comparisons.
    pub fn is_membership(&self) -> bool {
        matches!(self, CompOp::In | CompOp::NotIn)
    }
}

/// A unary operator, such as `-` in `-x`.
///
/// ```text
/// unaryop = Not | UnaryAdd | UnarySub | Invert
/// ```
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum UnaryOp {
    Not,
    UnaryAdd,
    UnarySub,
    /// `~`, an int with every bit flipped: `~5` is `-6`.
    Invert,
}

/// A binary arithmetic operator, such as `+` in `a + b`.
///
/// ```text
/// operator = Add | Subtract | Multiply | Divide | Modulo | Power | BitAnd | BitOr | BitXor
///          | LShift | RShift
/// ```
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Operator {
    Add,
    Subtract,
    Multiply,
    Divide,
    /// `%`, the remainder of `/`, which takes the dividend's sign: `-7 % 2` is `-1`.
    Modulo,
    /// `**`, which raises an int or float base to an int exponent: `2 ** 10` is `1024`.
    Power,
    /// `&`, the bits set in both ints, or whether both bools are true: `6 & 3` is `2`.
    BitAnd,
    /// `|`, the bits set in either int, or whether either bool is true: `6 | 3` is `7`.
    BitOr,
    /// `^`, the bits set in exactly one int, or whether the bools differ: `6 ^ 3` is `5`.
    BitXor,
    /// `<<`, an int shifted left by a count from 0 to 63, failing if the result does not fit:
    /// `3 << 2` is `12`.
    LShift,
    /// `>>`, an int shifted right by a count from 0 to 63, rounding down: `-7 >> 1` is `-4`.
    RShift,
}

/// A boolean operator, such as `and` in `a and b`.
///
/// ```text
/// boolop = And | Or
/// ```
#[derive(Debug, Clone, PartialEq)]
pub enum BoolOp {
    And,
    Or,
}

/// How a name or subscript is used: `x` in `print(x)` is loaded, and `x` in `x = 1` is stored.
///
/// ```text
/// expr_context = Load | Store
/// ```
#[derive(Debug, Clone, PartialEq)]
pub enum ExprContext {
    Load,
    Store,
}

/// An expression and the span of source text it was parsed from.
///
/// For example, `a + 12` in `x = a + 12` is a [`ExprKind::BinOp`] spanning cols 5 to 11.
#[derive(Debug, Clone, PartialEq)]
pub struct Expr {
    pub kind: ExprKind,
    pub span: Span,
}

impl Expr {
    pub fn new(kind: ExprKind, span: Span) -> Self {
        Expr { kind, span }
    }

    /// Calls `f` on this expression and then on each expression inside it, outermost first and
    /// left to right.
    ///
    /// For example, `f(a + 1)` visits `f(a + 1)`, `f`, `a + 1`, `a`, and `1`.
    pub fn visit<'a>(&'a self, f: &mut impl FnMut(&'a Expr)) {
        f(self);
        for child in self.children() {
            child.visit(f);
        }
    }

    /// Returns the expression inside any `?`s this one is, such as `f(x)` for `f(x)?`, which is
    /// what a statement or an assignment calls when its value is `f(x)?`.
    pub fn without_try(&self) -> &Expr {
        match &self.kind {
            ExprKind::Try { value } => value.without_try(),
            _ => self,
        }
    }

    /// Returns whether this is the name of a prelude enum that linking wrote before a bare
    /// variant, as `option` in `option.some(1)` for `some(1)`, which names the enum even where a
    /// variable takes the same name. The parser never makes a name that covers no text.
    pub fn is_unwritten(&self) -> bool {
        matches!(self.kind, ExprKind::Name { .. }) && self.span.is_empty()
    }

    /// Returns the expressions directly inside this one, left to right, leaving out an unwritten
    /// enum name ([`Expr::is_unwritten`]), which reads no variable.
    ///
    /// For example, `f(a + 1, b)` gives `f`, `a + 1`, and `b`.
    pub fn children(&self) -> Vec<&Expr> {
        match &self.kind {
            ExprKind::Name { .. } | ExprKind::Constant { .. } => vec![],
            ExprKind::BoolOp { values, .. }
            | ExprKind::JoinedStr { values }
            | ExprKind::List { elts: values, .. }
            | ExprKind::Set { elts: values }
            | ExprKind::Tuple { elts: values, .. } => values.iter().collect(),
            ExprKind::BinOp { left, right, .. } => vec![left, right],
            ExprKind::UnaryOp { operand, .. }
            | ExprKind::Try { value: operand }
            | ExprKind::FormattedValue { value: operand, .. } => vec![operand],
            ExprKind::Compare {
                left, comparators, ..
            } => [&**left].into_iter().chain(comparators).collect(),
            ExprKind::Call {
                func,
                args,
                keywords,
            } => [&**func]
                .into_iter()
                .chain(args)
                .chain(keywords.iter().map(|keyword| &keyword.value))
                .collect(),
            ExprKind::Subscript { value, slice, .. } => vec![value, slice],
            ExprKind::Attribute { value, .. } if value.is_unwritten() => vec![],
            ExprKind::Attribute { value, .. } => vec![value],
            ExprKind::Dict { keys, values } => keys
                .iter()
                .zip(values)
                .flat_map(|(key, value)| [key, value])
                .collect(),
            ExprKind::Slice { lower, upper, step } => [lower, upper, step]
                .into_iter()
                .flatten()
                .map(|b| &**b)
                .collect(),
            ExprKind::Lambda { body, .. } => vec![body],
            ExprKind::Closure { captures, .. } => captures.iter().collect(),
        }
    }

    /// Returns the expressions directly inside this one, left to right, as
    /// [`Expr::children`] does, but changeable, and with every name, written or not.
    pub(crate) fn children_mut(&mut self) -> Vec<&mut Expr> {
        match &mut self.kind {
            ExprKind::Name { .. } | ExprKind::Constant { .. } => vec![],
            ExprKind::BoolOp { values, .. }
            | ExprKind::JoinedStr { values }
            | ExprKind::List { elts: values, .. }
            | ExprKind::Set { elts: values }
            | ExprKind::Tuple { elts: values, .. }
            | ExprKind::Closure {
                captures: values, ..
            } => values.iter_mut().collect(),
            ExprKind::BinOp { left, right, .. } => vec![left, right],
            ExprKind::UnaryOp { operand, .. }
            | ExprKind::Try { value: operand }
            | ExprKind::FormattedValue { value: operand, .. }
            | ExprKind::Attribute { value: operand, .. }
            | ExprKind::Lambda { body: operand, .. } => vec![operand],
            ExprKind::Compare {
                left, comparators, ..
            } => [&mut **left].into_iter().chain(comparators).collect(),
            ExprKind::Call {
                func,
                args,
                keywords,
            } => [&mut **func]
                .into_iter()
                .chain(args)
                .chain(keywords.iter_mut().map(|keyword| &mut keyword.value))
                .collect(),
            ExprKind::Subscript { value, slice, .. } => vec![value, slice],
            ExprKind::Dict { keys, values } => keys
                .iter_mut()
                .zip(values)
                .flat_map(|(key, value)| [key, value])
                .collect(),
            ExprKind::Slice { lower, upper, step } => [lower, upper, step]
                .into_iter()
                .flatten()
                .map(|b| &mut **b)
                .collect(),
        }
    }
}

/// Returns the tests of the `assert` statements a function's body starts with, which are its
/// preconditions: what must hold of its arguments for a call to go on.
///
/// For example, the body of
///
/// ```text
/// fn take(xs: list[int], n: int) -> list[int]:
///     assert n >= 0
///     assert n <= xs.len(), "too few"
///     print(n)
///     assert n > 1
/// ```
///
/// gives `n >= 0` and `n <= xs.len()`, but not `n > 1`, which comes after another statement.
pub fn preconditions(body: &[Stmt]) -> Vec<&Expr> {
    body.iter()
        .map_while(|stmt| match &stmt.kind {
            StmtKind::Assert { test, .. } => Some(&**test),
            _ => None,
        })
        .collect()
}

/// Returns the tests of the `assert` statements right before the `ret` a function's body ends
/// with, which are its postconditions: what holds of what it returns. An assert the function
/// starts with is a precondition instead.
///
/// For example, the body of
///
/// ```text
/// fn double(n: int) -> int:
///     assert n >= 0
///     m = n * 2
///     assert m >= n
///     ret m
/// ```
///
/// gives `m >= n`.
pub fn postconditions(body: &[Stmt]) -> Vec<&Expr> {
    let Some((last, before)) = body.split_last() else {
        return vec![];
    };
    if !matches!(last.kind, StmtKind::Return { .. }) {
        return vec![];
    }
    let leading = preconditions(body).len().min(before.len());
    let mut tests: Vec<&Expr> = before[leading..]
        .iter()
        .rev()
        .map_while(|stmt| match &stmt.kind {
            StmtKind::Assert { test, .. } => Some(&**test),
            _ => None,
        })
        .collect();
    tests.reverse();
    tests
}

/// Returns the name of the function linking makes of the lambda at `span`, such as
/// `lambda.2.14` for one starting at line 2, column 14, which no written name can be.
pub fn lambda_name(span: Span) -> String {
    format!("lambda.{}.{}", span.start.line, span.start.col)
}

/// Returns whether `name` is a function made of a lambda, as [`lambda_name`] names it, maybe
/// renamed for its module, as `util.lambda.2.14`.
///
/// For example, `lambda.2.14` and `util.lambda.2.14` are, while `lambda` and `util.f` are not.
pub fn is_lambda(name: &str) -> bool {
    let mut parts = name.rsplit('.');
    let number = |part: Option<&str>| part.is_some_and(|p| p.parse::<usize>().is_ok());
    number(parts.next()) && number(parts.next()) && parts.next() == Some("lambda")
}

/// Returns the name of the function a test block becomes, from the span of the block, which
/// starts at its `test`.
///
/// For example, a test whose `test` is at line 4, col 1 becomes `test.4.1`.
pub fn test_name(span: Span) -> String {
    format!("test.{}.{}", span.start.line, span.start.col)
}

/// Returns whether `name` is a function made of a test block, as [`test_name`] names it, maybe
/// renamed for its module, as `util.test.4.1`.
///
/// For example, `test.4.1` and `util.test.4.1` are, while `test` and `util.test` are not.
pub fn is_test(name: &str) -> bool {
    let mut parts = name.rsplit('.');
    let number = |part: Option<&str>| part.is_some_and(|p| p.parse::<usize>().is_ok());
    number(parts.next()) && number(parts.next()) && parts.next() == Some("test")
}

/// The kind of an [`Expr`], such as a call or a binary operation.
#[derive(Debug, Clone, PartialEq)]
pub enum ExprKind {
    /// A boolean operation, such as `a and b`.
    BoolOp { op: BoolOp, values: Vec<Expr> },
    /// A binary operation, such as `a + b`.
    BinOp {
        op: Operator,
        left: Box<Expr>,
        right: Box<Expr>,
    },
    /// A unary operation, such as `-x`.
    UnaryOp { op: UnaryOp, operand: Box<Expr> },
    Compare {
        left: Box<Expr>,
        ops: Vec<CompOp>,
        comparators: Vec<Expr>,
    },
    /// A call, such as `f(1, 2)`, with any named values after the others, such as `x=1.0` in
    /// `Point(x=1.0, y=2.0)`, which only a struct takes.
    Call {
        func: Box<Expr>,
        args: Vec<Expr>,
        keywords: Vec<Keyword>,
    },
    /// A string with values in it, such as `"x is {x}"`, as its pieces in order: each a
    /// [`Constant::Str`] of text between values, or a value, which is written as `print` writes
    /// it. A string with no values is a [`ExprKind::Constant`].
    JoinedStr { values: Vec<Expr> },
    /// A value of a [`ExprKind::JoinedStr`] with a format spec after it, such as `x:.2f` in
    /// `"{x:.2f}"`, which says how the value is written. It appears only among a string's
    /// values, and its span covers the value and the spec.
    FormattedValue {
        value: Box<Expr>,
        spec: Box<FormatSpec>,
    },
    /// A literal value, such as `42`, `"hi"`, or `true`.
    Constant {
        value: Box<Constant>,
        kind: Option<String>,
    },
    /// An index into a value, such as `a[0]`.
    Subscript {
        value: Box<Expr>,
        slice: Box<Expr>,
        ctx: ExprContext,
    },
    /// An attribute of a value: a struct's field, such as `p.x`, which an assignment can also
    /// change (ctx `Store`), or, as the function of a call, a method, such as `xs.len` in
    /// `xs.len()`.
    Attribute {
        value: Box<Expr>,
        attr: Identifier,
        ctx: ExprContext,
    },
    /// A `?` after a result or an option, such as `f()?`, which gives the value an `ok` or a
    /// `some` holds, and otherwise returns the `err` or `none` from the function it is in.
    Try { value: Box<Expr> },
    /// A variable reference, such as `x`.
    Name { id: Identifier, ctx: ExprContext },
    /// A list literal, such as `[1, 2, 3]`.
    List { elts: Vec<Expr>, ctx: ExprContext },
    /// A map literal, such as `{"a": 1, "b": 2}`, with each key and the value after it at the
    /// same position. `{}` is an empty map or set, which the checker tells by its use.
    Dict { keys: Vec<Expr>, values: Vec<Expr> },
    /// A set literal of one or more elements, such as `{1, 2, 3}`.
    Set { elts: Vec<Expr> },
    /// A tuple of two or more values, such as `(1, "a")`, or, as an assignment or `for` target,
    /// names to unpack a tuple into, such as `q, r` in `q, r = divide(7, 2)`.
    Tuple { elts: Vec<Expr>, ctx: ExprContext },
    /// The bounds of a slice, such as `1:` in `xs[1:]`, which can only be a
    /// [`ExprKind::Subscript`]'s `slice`. A missing bound is `None`.
    Slice {
        lower: Option<Box<Expr>>,
        upper: Option<Box<Expr>>,
        step: Option<Box<Expr>>,
    },
    /// A lambda, such as `|x| x * 2` or `|p: Point| p.x`, a function written where it is used,
    /// which may use its own parameters and the variables around it. Linking turns each into a
    /// function of its own ([`crate::lift::lift_lambdas`]), so only code that parses without
    /// linking ever sees one.
    Lambda { args: Arguments, body: Box<Expr> },
    /// A lambda that uses variables from outside it, which linking turns into a value of the
    /// function `function` it makes of the lambda ([`crate::lift::lift_lambdas`]) holding a copy
    /// of each variable in `captures`, each a name read where the lambda is written. For example,
    /// `|x| x > limit` becomes the value of `lambda.2.12` holding `limit`.
    Closure {
        function: Identifier,
        captures: Vec<Expr>,
    },
}

/// A named value in a call, such as `x=1.0` in `Point(x=1.0, y=2.0)`.
#[derive(Debug, Clone, PartialEq)]
pub struct Keyword {
    pub arg: Identifier,
    /// The span of the name before `=`.
    pub arg_span: Span,
    pub value: Expr,
}

/// Returns the value of `expr` if it is an int literal, possibly negated.
///
/// For example, `8` gives `Some(8)`, `-4` gives `Some(-4)`, and `x` or `2 + 2` gives `None`.
pub fn constant_int(expr: &Expr) -> Option<i64> {
    match &expr.kind {
        ExprKind::Constant { value, .. } => match **value {
            Constant::Int(n) => Some(n),
            _ => None,
        },
        ExprKind::UnaryOp {
            op: UnaryOp::UnarySub,
            operand,
        } => constant_int(operand).map(i64::wrapping_neg),
        _ => None,
    }
}

/// Pushes the names a target assigns, in order: the name itself, or each name of a tuple target,
/// at any depth.
///
/// For example, `a, (b, c)` in `a, (b, c) = t` gives `a`, `b`, and `c`, and a subscript target
/// such as `xs[0]` gives nothing.
pub fn target_names<'a>(target: &'a Expr, out: &mut Vec<&'a Expr>) {
    match &target.kind {
        ExprKind::Name { .. } => out.push(target),
        ExprKind::Tuple { elts, .. } => elts.iter().for_each(|elt| target_names(elt, out)),
        _ => {}
    }
}

/// A statement and the span of source text it was parsed from.
///
/// For example, `x = 1` spans cols 1 to 6, and a compound statement ends at the last token of its
/// block.
#[derive(Debug, Clone, PartialEq)]
pub struct Stmt {
    pub kind: StmtKind,
    pub span: Span,
}

impl Stmt {
    pub fn new(kind: StmtKind, span: Span) -> Self {
        Stmt { kind, span }
    }

    /// Returns the blocks of statements this statement holds, in source order: a function's or
    /// loop's body, an `if`'s body and `orelse`, each case's body, and an `impl` or `trait`
    /// block's functions.
    ///
    /// For example, `if x: a() else: b()` gives `[a()]` and `[b()]`, and `x = 1` gives none.
    pub fn blocks(&self) -> Vec<&[Stmt]> {
        match &self.kind {
            StmtKind::FunctionDef { body, .. }
            | StmtKind::Test { body, .. }
            | StmtKind::For { body, .. }
            | StmtKind::While { body, .. } => vec![body],
            StmtKind::If { body, orelse, .. } => vec![body, orelse],
            StmtKind::Match { cases, .. } => cases.iter().map(|case| &case.body[..]).collect(),
            StmtKind::ImplDef { methods, .. } | StmtKind::TraitDef { methods, .. } => {
                vec![methods]
            }
            StmtKind::Return { .. }
            | StmtKind::Assign { .. }
            | StmtKind::AugAssign { .. }
            | StmtKind::Expr { .. }
            | StmtKind::Use { .. }
            | StmtKind::EnumDef { .. }
            | StmtKind::StructDef { .. }
            | StmtKind::Assert { .. }
            | StmtKind::ConstDef { .. }
            | StmtKind::Break
            | StmtKind::Continue => vec![],
        }
    }

    /// Returns the expressions of this statement itself, in source order, leaving out those in
    /// the blocks it holds.
    ///
    /// For example, `xs[i] = f(x)` gives `xs[i]` and `f(x)`, and `while n > 0: n -= 1` gives
    /// only `n > 0`.
    pub fn exprs(&self) -> Vec<&Expr> {
        match &self.kind {
            StmtKind::Return { value } => value.iter().map(|value| &**value).collect(),
            StmtKind::Assign { targets, value } => targets.iter().chain([&**value]).collect(),
            StmtKind::AugAssign { target, value, .. } => vec![target, value],
            StmtKind::For { target, iter, .. } => vec![target, iter],
            StmtKind::While { test, .. } | StmtKind::If { test, .. } => vec![test],
            StmtKind::Expr { value } => vec![value],
            StmtKind::Match { subject, .. } => vec![subject],
            StmtKind::Assert { test, msg } => [&**test].into_iter().chain(msg.as_deref()).collect(),
            StmtKind::ConstDef { value, .. } => vec![value],
            StmtKind::FunctionDef { .. }
            | StmtKind::Test { .. }
            | StmtKind::Use { .. }
            | StmtKind::EnumDef { .. }
            | StmtKind::StructDef { .. }
            | StmtKind::ImplDef { .. }
            | StmtKind::TraitDef { .. }
            | StmtKind::Break
            | StmtKind::Continue => vec![],
        }
    }
}

/// The kind of a [`Stmt`], such as an assignment or a loop.
#[derive(Debug, Clone, PartialEq)]
pub enum StmtKind {
    /// A function definition, such as `fn add(a: int, b: int) -> int: ret a + b`.
    FunctionDef {
        name: Identifier,
        /// The span of the function's name, which editor features point at.
        name_span: Span,
        /// Whether the definition starts with `pub`, so other modules may use it.
        public: bool,
        /// The type parameters in brackets after the name, such as `T` in
        /// `fn first[T](xs: list[T]) -> T:`, empty for a function that is not generic.
        type_params: Vec<TypeParam>,
        args: Arguments,
        /// The type after `->`, if any; a function without one returns no value.
        returns: Option<TypeExpr>,
        body: Vec<Stmt>,
    },

    /// A return statement, such as `ret x`.
    Return { value: Option<Box<Expr>> },
    /// An assignment, such as `x = 1` or `a = b = 1`.
    Assign {
        targets: Vec<Expr>,
        value: Box<Expr>,
    },
    /// An augmented assignment, such as `x += 1` or `grid[i][j] *= 2`, which means
    /// `target = target op value` except that the target's indexes are evaluated once: first the
    /// indexes, then the target's old value, then `value`.
    AugAssign {
        target: Box<Expr>,
        op: Operator,
        value: Box<Expr>,
    },
    /// A `for` loop, such as `for i in range(10): print(i)`.
    For {
        target: Box<Expr>,
        iter: Box<Expr>,
        body: Vec<Stmt>,
    },
    /// A `while` loop, such as `while x > 0: x = x - 1`.
    While { test: Box<Expr>, body: Vec<Stmt> },
    /// An `if` statement, where `elif` and `else` branches are nested in `orelse`.
    If {
        test: Box<Expr>,
        body: Vec<Stmt>,
        orelse: Vec<Stmt>,
    },
    /// An expression used as a statement, such as `print(x)`.
    Expr { value: Box<Expr> },
    /// An import, such as `use geometry.shapes` or `use util.pad as lpad`, holding each dotted
    /// name and the optional name after `as`, each with its span.
    Use {
        path: Vec<(Identifier, Span)>,
        alias: Option<(Identifier, Span)>,
    },
    /// An enum definition, such as `enum Shape:` followed by an indented line for each variant,
    /// like `Circle(float)` or `Empty`.
    EnumDef {
        name: Identifier,
        /// The span of the enum's name, which editor features point at.
        name_span: Span,
        /// Whether the definition starts with `pub`, so other modules may use it.
        public: bool,
        /// The type parameters in brackets after the name, such as `T` in `enum Tree[T]:`, empty
        /// for an enum that is not generic.
        type_params: Vec<TypeParam>,
        variants: Vec<Variant>,
    },
    /// A struct definition, such as `struct Point:` followed by an indented line for each
    /// field, like `x: float`.
    StructDef {
        name: Identifier,
        /// The span of the struct's name, which editor features point at.
        name_span: Span,
        /// Whether the definition starts with `pub`, so other modules may use it.
        public: bool,
        /// The type parameters in brackets after the name, such as `A` and `B` in
        /// `struct Pair[A, B]:`, empty for a struct that is not generic.
        type_params: Vec<TypeParam>,
        fields: Vec<Field>,
    },
    /// An `impl` block, such as `impl Point:` followed by indented functions: methods, whose
    /// first parameter is `self` (`fn norm(self) -> float:`), called on a value as `p.norm()`,
    /// and associated functions without `self`, called on the struct as `Point.origin()`.
    ///
    /// `impl Shape for Circle:` implements the trait `Shape` for `Circle` instead, holding the
    /// trait's methods.
    ImplDef {
        name: Identifier,
        /// The span of the type's name, which editor features point at.
        name_span: Span,
        /// The trait before `for`, if the block implements one.
        trait_name: Option<TraitName>,
        /// The functions of the block, each a [`StmtKind::FunctionDef`].
        methods: Vec<Stmt>,
    },
    /// A trait definition, such as `trait Shape:` followed by indented functions: methods a type
    /// implements, written without a body (`fn area(self) -> float`), and default methods with
    /// one, which a type gets unless its `impl` block defines them again.
    TraitDef {
        name: Identifier,
        /// The span of the trait's name, which editor features point at.
        name_span: Span,
        /// Whether the definition starts with `pub`, so other modules may use it.
        public: bool,
        /// The type parameters in brackets after the name, such as `T` in `trait from[T]:`,
        /// which its methods' signatures may use, empty for a trait without them.
        type_params: Vec<TypeParam>,
        /// The functions of the trait, each a [`StmtKind::FunctionDef`] whose `body` is empty
        /// when it is written without one.
        methods: Vec<Stmt>,
    },
    /// A `match` statement, which runs the first case whose pattern matches `subject`, such as
    /// `match s:` followed by `case Shape.Circle(r): print(r)`.
    Match {
        subject: Box<Expr>,
        cases: Vec<MatchCase>,
    },
    /// An `assert` statement, such as `assert x > 0, "x is {x}"`, which stops the program with
    /// a runtime error at `test` unless it is true, evaluating `msg`, a `str`, only then.
    Assert {
        test: Box<Expr>,
        msg: Option<Box<Expr>>,
    },
    /// A test block, such as `test "adds one":` plus a block, which only the top level of a
    /// file holds. `name` is its description and `name_span` the literal's. Linking turns each
    /// into a function named [`test_name`] ([`crate::lift::lift_tests`]), so only code that
    /// parses without linking sees one.
    Test {
        name: String,
        name_span: Span,
        body: Vec<Stmt>,
    },
    /// A constant, such as `const port = 53` or `pub const pi2 = math.pi * 2.0`, which only the
    /// top level of a file holds. Its value is evaluated when the program is built
    /// ([`crate::constant::evaluate`]), and every read of `name` is that value.
    ConstDef {
        name: Identifier,
        /// The span of the constant's name, which editor features point at.
        name_span: Span,
        /// Whether the definition starts with `pub`, so other modules may use it.
        public: bool,
        value: Box<Expr>,
    },
    /// A `break` statement.
    Break,
    /// A `cont` statement, which continues to the next loop iteration.
    Continue,
}

/// One variant of an enum, such as `Rect(float, float)` or `Rect(w: float, h: float)`, with the
/// types of its values in order.
#[derive(Debug, Clone, PartialEq)]
pub struct Variant {
    pub name: Identifier,
    /// The span of the variant's name.
    pub span: Span,
    pub fields: Vec<TypeExpr>,
    /// The name of each value with its span, as `w` and `h` in `Rect(w: float, h: float)`, if the
    /// variant names them; a variant names all of its values or none.
    pub names: Option<Vec<(Identifier, Span)>>,
}

impl Variant {
    /// Returns whether the variant names its values, as `Rect(w: float, h: float)` does.
    pub fn is_named(&self) -> bool {
        self.names.is_some()
    }
}

/// One field of a struct, such as `x: float`.
#[derive(Debug, Clone, PartialEq)]
pub struct Field {
    pub name: Identifier,
    /// The span of the field's name.
    pub span: Span,
    pub annotation: TypeExpr,
}

/// One case of a `match` statement, such as `case some(x): print(x)`.
#[derive(Debug, Clone, PartialEq)]
pub struct MatchCase {
    pub pattern: Pattern,
    pub body: Vec<Stmt>,
}

/// A pattern after `case`, such as `Shape.Rect(w, _)`.
#[derive(Debug, Clone, PartialEq)]
pub struct Pattern {
    pub kind: PatternKind,
    pub span: Span,
}

/// The kind of a [`Pattern`].
#[derive(Debug, Clone, PartialEq)]
pub enum PatternKind {
    /// `_`, which matches anything and binds nothing.
    Wildcard,
    /// A name, which matches anything and binds it, such as `r` in `Shape.Circle(r)`.
    Name(Identifier),
    /// A variant and a pattern for each of its values: `path` is the variant's name with what
    /// qualifies it, such as `["Shape", "Circle"]` for `Shape.Circle(r)`, `["some"]` for
    /// `some(x)`, and `["none"]` for `none`. A field of a named variant may be matched by name,
    /// as `w=0.0` in `Shape.Rect(w=0.0, h)`.
    Variant {
        path: Vec<(Identifier, Span)>,
        fields: Vec<PatternField>,
    },
    /// A literal, which matches a value equal to it: an int (possibly negated), a string, or a
    /// bool, as `0`, `-1`, `"quit"`, or `true`.
    Literal(Constant),
    /// Alternatives, any of which may match, as `1 | 2` or `Shape.Circle(_) | Shape.Empty`. Each
    /// binds the same names.
    Or(Vec<Pattern>),
    /// A pattern that also binds the value it matches to `name`, as `Circle() as c`, which
    /// matches a trait value holding a circle and binds the circle.
    As {
        pattern: Box<Pattern>,
        name: Identifier,
        name_span: Span,
    },
}

/// One value of a variant pattern, such as `r` in `Shape.Circle(r)` or `w=0.0` in
/// `Shape.Rect(w=0.0)`: the pattern, and the field it names with its span, if it names one.
#[derive(Debug, Clone, PartialEq)]
pub struct PatternField {
    pub name: Option<(Identifier, Span)>,
    pub pattern: Pattern,
}

impl From<Pattern> for PatternField {
    /// Makes a value of a variant pattern that names no field, as `r` in `Shape.Circle(r)`.
    fn from(pattern: Pattern) -> Self {
        PatternField {
            name: None,
            pattern,
        }
    }
}

impl Display for PatternField {
    /// Writes the value as it is written in source, such as `w=0.0` or `r`.
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if let Some((name, _)) = &self.name {
            write!(f, "{name}=")?;
        }
        write!(f, "{}", self.pattern)
    }
}

impl Pattern {
    /// Pushes the names the pattern binds, with their spans, in order.
    ///
    /// For example, `Shape.Rect(w, _)` gives `w`, and `some(Tree.Node(a, b))` gives `a` and `b`.
    ///
    /// Every alternative of an or-pattern binds the same names, so only the first one's count.
    pub fn names<'a>(&'a self, out: &mut Vec<(&'a str, Span)>) {
        match &self.kind {
            PatternKind::Wildcard | PatternKind::Literal(_) => {}
            PatternKind::Name(name) => out.push((name, self.span)),
            PatternKind::Variant { fields, .. } => fields.iter().for_each(|f| f.pattern.names(out)),
            PatternKind::Or(alternatives) => {
                if let Some(first) = alternatives.first() {
                    first.names(out);
                }
            }
            PatternKind::As {
                pattern,
                name,
                name_span,
            } => {
                pattern.names(out);
                out.push((name, *name_span));
            }
        }
    }

    /// Pushes the names the pattern binds, with their spans, in every alternative of its
    /// or-patterns, where [`Pattern::names`] takes the first alone.
    ///
    /// For example, `some(x) | x` gives `x` twice, with each one's span.
    pub fn all_names<'a>(&'a self, out: &mut Vec<(&'a str, Span)>) {
        match &self.kind {
            PatternKind::Wildcard | PatternKind::Literal(_) => {}
            PatternKind::Name(name) => out.push((name, self.span)),
            PatternKind::Variant { fields, .. } => {
                fields.iter().for_each(|f| f.pattern.all_names(out))
            }
            PatternKind::Or(alternatives) => alternatives.iter().for_each(|a| a.all_names(out)),
            PatternKind::As {
                pattern,
                name,
                name_span,
            } => {
                pattern.all_names(out);
                out.push((name, *name_span));
            }
        }
    }

    /// Returns how many patterns without alternatives this one stands for, the product of its
    /// values' counts for a variant and the sum of its alternatives' for an or-pattern, which
    /// stops growing at `limit`.
    ///
    /// For example, `some(1 | 2) | none` stands for three: `some(1)`, `some(2)`, and `none`.
    pub fn alternatives(&self, limit: usize) -> usize {
        match &self.kind {
            PatternKind::Variant { fields, .. } => fields.iter().fold(1, |count, f| {
                count
                    .saturating_mul(f.pattern.alternatives(limit))
                    .min(limit)
            }),
            PatternKind::Or(alternatives) => alternatives.iter().fold(0, |count, a| {
                count.saturating_add(a.alternatives(limit)).min(limit)
            }),
            PatternKind::As { pattern, .. } => pattern.alternatives(limit),
            _ => 1,
        }
    }

    /// Returns the patterns without alternatives this one stands for, in order, as
    /// [`Pattern::alternatives`] counts them.
    ///
    /// For example, `some(1 | 2)` gives `some(1)` and `some(2)`.
    pub fn expand(&self) -> Vec<Pattern> {
        match &self.kind {
            PatternKind::Or(alternatives) => {
                alternatives.iter().flat_map(Pattern::expand).collect()
            }
            PatternKind::As {
                pattern,
                name,
                name_span,
            } => pattern
                .expand()
                .into_iter()
                .map(|alternative| Pattern {
                    kind: PatternKind::As {
                        pattern: Box::new(alternative),
                        name: name.clone(),
                        name_span: *name_span,
                    },
                    span: self.span,
                })
                .collect(),
            PatternKind::Variant { path, fields } => {
                let mut out: Vec<Vec<PatternField>> = vec![vec![]];
                for field in fields {
                    let options = field.pattern.expand();
                    out = out
                        .into_iter()
                        .flat_map(|done| {
                            options.iter().map(move |option| {
                                let mut next = done.clone();
                                next.push(PatternField {
                                    name: field.name.clone(),
                                    pattern: option.clone(),
                                });
                                next
                            })
                        })
                        .collect();
                }
                out.into_iter()
                    .map(|fields| Pattern {
                        kind: PatternKind::Variant {
                            path: path.clone(),
                            fields,
                        },
                        span: self.span,
                    })
                    .collect()
            }
            _ => vec![self.clone()],
        }
    }
}

/// Arranges the values of a variant pattern in the order of the variant's fields: the pattern
/// for each field, or `None` for a field the pattern leaves out, which matches anything.
/// `names` are the variant's field names if it names them; otherwise the values are already in
/// order. A value that names no field of a named variant is the shorthand `w` for `w=w`, a name
/// pattern binding the field's value.
///
/// For example, with fields `w` and `h`, `Rect(h=0.0)` gives `None` then `0.0`, and `Rect(h, w)`
/// gives `w` then `h`.
pub fn arrange_fields<'a, S: AsRef<str>>(
    fields: &'a [PatternField],
    names: Option<&[S]>,
) -> Vec<Option<&'a Pattern>> {
    let Some(names) = names else {
        return fields.iter().map(|f| Some(&f.pattern)).collect();
    };
    names
        .iter()
        .map(|name| {
            let name = name.as_ref();
            fields
                .iter()
                .find(|f| match &f.name {
                    Some((given, _)) => given == name,
                    None => matches!(&f.pattern.kind, PatternKind::Name(n) if n == name),
                })
                .map(|f| &f.pattern)
        })
        .collect()
}

impl Display for Pattern {
    /// Writes the pattern as it is written in source, such as `Shape.Rect(w, _)`.
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match &self.kind {
            PatternKind::Wildcard => write!(f, "_"),
            PatternKind::Name(name) => write!(f, "{name}"),
            PatternKind::Literal(Constant::Str(text)) => write!(f, "{text:?}"),
            PatternKind::Literal(Constant::Bool(b)) => write!(f, "{b}"),
            PatternKind::Literal(Constant::Int(n)) => write!(f, "{n}"),
            PatternKind::Literal(other) => write!(f, "{other:?}"),
            PatternKind::Or(alternatives) => {
                for (i, alternative) in alternatives.iter().enumerate() {
                    if i > 0 {
                        write!(f, " | ")?;
                    }
                    write!(f, "{alternative}")?;
                }
                Ok(())
            }
            PatternKind::As { pattern, name, .. } => write!(f, "{pattern} as {name}"),
            PatternKind::Variant { path, fields } => {
                let names: Vec<&str> = path.iter().map(|(name, _)| name.as_str()).collect();
                write!(f, "{}", names.join("."))?;
                // a type pattern such as `Circle()` keeps its parentheses
                if fields.is_empty() && names.len() == 1 && names[0] != "none" {
                    return write!(f, "()");
                }
                if !fields.is_empty() {
                    write!(f, "(")?;
                    for (i, field) in fields.iter().enumerate() {
                        if i > 0 {
                            write!(f, ", ")?;
                        }
                        write!(f, "{field}")?;
                    }
                    write!(f, ")")?;
                }
                Ok(())
            }
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum Mod {
    Module { body: Vec<Stmt> },
}

/// A call, subscript, or attribute that follows an atom, along with the span of its last token.
///
/// For example, `(1)` in `f(1)` is a `Call` whose span covers the `)`, and `.len` in `xs.len()` is
/// an `Attribute` whose span covers `len`.
pub enum PrimaryOp {
    Subscript(Box<Expr>, Span),
    Call(Vec<Expr>, Vec<Keyword>, Span),
    Attribute(Identifier, Span),
    /// A `?`, ending at its span.
    Try(Span),
}

/// A parser rule that failed, such as `parse_assignment`, and the token it failed at.
///
/// Rules fail all the time while the parser backtracks, so this holds nothing that costs an
/// allocation; the syntax error a user sees is built separately, by `Parser::syntax_error`.
#[derive(Debug, PartialEq)]
pub struct ParserError {
    pub method: &'static str,
    pub span: Span,
}

impl Display for ParserError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "{} failed on line {}, col {}",
            self.method, self.span.start.line, self.span.start.col
        )
    }
}

impl Error for ParserError {}

////////////////////////////////////////////////////////////////
// type annotations
////////////////////////////////////////////////////////////////

/// A type written in a function's signature, such as `list[int]` in `fn f(xs: list[int]):`.
#[derive(Debug, Clone, PartialEq)]
pub struct TypeExpr {
    pub kind: TypeExprKind,
    pub span: Span,
}

/// The kind of a [`TypeExpr`], one of the types the checker knows.
#[derive(Debug, Clone, PartialEq)]
pub enum TypeExprKind {
    Int,
    Float,
    Bool,
    Str,
    Bytes,
    /// A list of the given element type, such as `list[float]`.
    List(Box<TypeExpr>),
    /// A map from the first type to the second, such as `map[str, int]`.
    Map(Box<TypeExpr>, Box<TypeExpr>),
    /// A set of the given element type, such as `set[str]`.
    Set(Box<TypeExpr>),
    /// A tuple of two or more types, such as `tuple[int, str]`.
    Tuple(Vec<TypeExpr>),
    /// Any other type by name, with its type arguments: a struct or enum such as `Shape` or
    /// `shapes.Shape`, or `option[int]`.
    Named {
        name: String,
        args: Vec<TypeExpr>,
    },
    /// A function's type, with the types of its parameters and the type it returns, if it
    /// returns a value: `fn(int, str) -> bool`, or `fn(int)` for one that returns none.
    Function {
        params: Vec<TypeExpr>,
        ret: Option<Box<TypeExpr>>,
    },
}

impl Display for TypeExpr {
    /// Writes the type as it is written in source, such as `list[list[int]]`.
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match &self.kind {
            TypeExprKind::Int => write!(f, "int"),
            TypeExprKind::Float => write!(f, "float"),
            TypeExprKind::Bool => write!(f, "bool"),
            TypeExprKind::Str => write!(f, "str"),
            TypeExprKind::Bytes => write!(f, "bytes"),
            TypeExprKind::List(elem) => write!(f, "list[{elem}]"),
            TypeExprKind::Map(key, value) => write!(f, "map[{key}, {value}]"),
            TypeExprKind::Set(elem) => write!(f, "set[{elem}]"),
            TypeExprKind::Tuple(elts) => {
                write!(f, "tuple[")?;
                for (i, elt) in elts.iter().enumerate() {
                    if i > 0 {
                        write!(f, ", ")?;
                    }
                    write!(f, "{elt}")?;
                }
                write!(f, "]")
            }
            TypeExprKind::Named { name, args } => {
                write!(f, "{name}")?;
                if !args.is_empty() {
                    write!(f, "[")?;
                    for (i, arg) in args.iter().enumerate() {
                        if i > 0 {
                            write!(f, ", ")?;
                        }
                        write!(f, "{arg}")?;
                    }
                    write!(f, "]")?;
                }
                Ok(())
            }
            TypeExprKind::Function { params, ret } => {
                write!(f, "fn(")?;
                for (i, param) in params.iter().enumerate() {
                    if i > 0 {
                        write!(f, ", ")?;
                    }
                    write!(f, "{param}")?;
                }
                write!(f, ")")?;
                match ret {
                    Some(ret) => write!(f, " -> {ret}"),
                    None => Ok(()),
                }
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::driver::parse_program;
    use crate::span::{FileId, Pos};

    /// Returns the statements of `source`, which must parse, without the prelude's.
    fn body(source: &str) -> Vec<Stmt> {
        let Mod::Module { body } = parse_program(source).expect("test source should parse");
        body.into_iter()
            .filter(|stmt| stmt.span.file != FileId::PRELUDE)
            .collect()
    }

    #[test]
    fn postconditions_are_the_asserts_right_before_the_last_ret() {
        let body = body(
            "fn f(n: int) -> int:\n    assert n >= 0\n    m = n * 2\n    assert m >= n\n    \
             assert m >= 0, \"never\"\n    ret m\n\
             fn g(n: int) -> int:\n    assert n >= 0\n    ret n\n\
             fn h(n: int) -> int:\n    assert n >= 0\n    if n > 1:\n        ret 1\n    \
             assert n < 2\n    print(n)\n    ret n\n",
        );
        let posts: Vec<Vec<Pos>> = body
            .iter()
            .map(|stmt| match &stmt.kind {
                StmtKind::FunctionDef { body, .. } => postconditions(body)
                    .iter()
                    .map(|test| test.span.start)
                    .collect(),
                _ => panic!("only functions"),
            })
            .collect();
        // `g`'s assert is a precondition, and `h`'s is not right before its `ret`
        assert_eq!(
            posts,
            [vec![Pos::new(4, 12), Pos::new(5, 12)], vec![], vec![]]
        );
    }

    #[test]
    fn visit_goes_outermost_first_and_left_to_right() {
        let body = body("f(a + 1, xs[1:n])\n");
        let mut seen = vec![];
        body[0].exprs()[0].visit(&mut |expr| seen.push(expr.span.start.col));
        // f(...), f, a + 1, a, 1, xs[1:n], xs, 1:n, 1, n
        assert_eq!(seen, [1, 1, 3, 3, 7, 10, 10, 13, 13, 15]);
    }

    #[test]
    fn a_statement_s_own_expressions_leave_out_its_blocks() {
        let body = body("xs[i] = f(x)\nwhile n > 0:\n    n -= 1\nbreak\n");
        let cols =
            |stmt: &Stmt| -> Vec<usize> { stmt.exprs().iter().map(|e| e.span.start.col).collect() };
        assert_eq!(cols(&body[0]), [1, 9]);
        assert_eq!(cols(&body[1]), [7]);
        assert_eq!(cols(&body[2]), Vec::<usize>::new());
    }
}
