//! Type checker and name resolver that validates a stone AST before it runs.
//!
//! Function signatures are written, and every other type is inferred. Every expression gets one of
//! `int`, `float`, `bool`, `str`, `bytes`, `list[T]`, `map[K, V]`, `tuple[...]`, a struct, an enum
//! (`option[T]` and `result[T, E]` among them), a function type such as `fn(int) -> int`, a
//! type parameter, or a handle such as `socket`, and every variable keeps a single type for its
//! whole life. Each parameter and return type comes from the function's signature, so
//! `fn add(a: int, b: int) -> int` is `fn(int, int) -> int`, and a function without `->` returns no
//! value, so its call can only be a statement. A generic function's body is checked once, with
//! each type parameter opaque, and every call is checked against the signature.
//!
//! Scoping follows Python. Inside a function, parameters and every name the function assigns are
//! local, and other names refer to top-level variables or functions. Functions can only be
//! defined at the top level, and can be called before their definition.
//!
//! Lists are values: assigning one or passing it to a function behaves as a copy. So a change,
//! `xs[i] = v` or `xs.append(v)`, is a statement of its own that changes a variable or an element
//! of one, and a function changes only its own variables, never a global.
//!
//! The checker only accepts programs that the interpreter and the compiler run the same way. For
//! example, conditions must be `bool`, since no other value is truthy.

use std::collections::{BTreeSet, HashMap, HashSet};
use std::fmt::Display;
use std::sync::Arc;

use crate::ast::{
    Arguments, CompOp, Constant, Expr, ExprKind, Field, Keyword, MatchCase, Mod, Operator, Pattern,
    PatternField, PatternKind, Stmt, StmtKind, TraitName, TypeExpr, TypeExprKind, TypeParam,
    UnaryOp, Variant, constant_int, is_lambda, is_test, target_names,
};
use crate::constant::{self, ConstValue, Failure};
use crate::diagnostic::{Diagnostic, Severity, similar};
use crate::explain::{Code, Lint};
use crate::span::{FileId, Pos, Span};
use crate::stdlib::spec::{FormatSpec, Presentation};
use crate::stdlib::{
    BUILTINS, HANDLE_METHODS, MAX_ELEMENT_VALUES, METHODS, ORD_METHODS, OUTPUT, PRELUDE_CLAMP,
    SET_METHODS, STR_METHODS, changes_receiver, is_builtin, is_reserved, prelude_method,
};

pub mod facts;
mod tasks;
#[cfg(test)]
mod tests;

/// The type of a value or function, such as `int` or `fn(int) -> bool`.
#[derive(Debug, Clone, PartialEq)]
pub enum Type {
    Int,
    Float,
    Bool,
    Str,
    /// A byte string, which may hold any byte, such as `b"a\x00"`.
    Bytes,
    /// No value, which is what a function without `->` returns. No variable can hold it.
    Unit,
    List(Box<Type>),
    /// A map from keys of the first type to values of the second, such as `map[str, int]`.
    Map(Box<Type>, Box<Type>),
    /// A tuple of two or more fields, such as `tuple[int, str]`.
    Tuple(Vec<Type>),
    /// An enum by its linked name, with its type arguments: `Shape`, or `option[int]`, the
    /// prelude's enum [`OPTION`].
    Enum {
        name: String,
        args: Vec<Type>,
    },
    /// A struct by its linked name, with its type arguments: `Point`, `geometry.Point`, or
    /// `Pair[int, str]`, whose fields are in [`Analysis::structs`].
    Struct {
        name: String,
        args: Vec<Type>,
    },
    /// A type parameter of the generic function the type appears in, such as `T` in
    /// `fn first[T](xs: list[T]) -> T:`, which each call fills in with a type of its own.
    Param(String),
    Function {
        params: Vec<Type>,
        ret: Box<Type>,
    },
    /// A handle on something the system holds, such as a connection, which closes once nothing
    /// refers to it.
    Handle(Handle),
    /// A trait value by the trait's linked name, such as `Shape` in `list[Shape]`: a value of any
    /// type that implements the trait, whose methods are called through a table of that type's.
    Trait(String),
}

/// What a [`Type::Handle`] holds on to.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Handle {
    /// A TCP or Unix-socket connection, which `net.connect`, `net.connect_unix`, and
    /// `listener.accept()` make.
    Socket,
    /// A TCP port waiting for connections, which `net.listen` makes.
    Listener,
    /// A Win32 window, which `gui_sys.window_open` makes for the `gui` module on Windows. It has
    /// no methods: only `gui_sys`'s functions take it.
    Window,
    /// A function running on a thread of its own, which `thread_sys.spawn` starts for the
    /// `thread` module's `task[T]`. It has no methods: only `thread_sys`'s functions take it.
    Task,
}

impl Handle {
    /// Every kind of handle.
    pub const ALL: [Handle; 4] = [
        Handle::Socket,
        Handle::Listener,
        Handle::Window,
        Handle::Task,
    ];

    /// Returns the name a signature writes this type by, such as `socket`.
    pub fn name(self) -> &'static str {
        match self {
            Handle::Socket => "socket",
            Handle::Listener => "listener",
            Handle::Window => "native_window",
            Handle::Task => "native_task",
        }
    }

    /// Returns the handle type a signature names by `name`, if it names one.
    pub fn named(name: &str) -> Option<Handle> {
        Handle::ALL.into_iter().find(|h| h.name() == name)
    }
}

impl Type {
    /// Returns the values a value of this type is made of once nested tuples and structs, whose
    /// fields are in `structs`, are flattened, in order: the type itself unless it is a tuple or
    /// a struct.
    ///
    /// For example, `tuple[int, tuple[str, float]]` has the leaves `int`, `str`, and `float`, and
    /// `list[tuple[int, int]]` is one leaf.
    pub fn leaves(&self, structs: &Structs) -> Vec<Type> {
        match self {
            Type::Tuple(fields) => fields.iter().flat_map(|f| f.leaves(structs)).collect(),
            Type::Struct { .. } => self
                .struct_fields(structs)
                .iter()
                .flat_map(|(_, f)| f.leaves(structs))
                .collect(),
            other => vec![other.clone()],
        }
    }

    /// Returns whether this is a set, which is a map whose entries hold no value: an empty
    /// tuple, which no program can write.
    ///
    /// For example, `set[int]` is `Type::Map(Int, Tuple([]))`, while `map[int, str]` is no set.
    pub fn is_set(&self) -> bool {
        matches!(self, Type::Map(_, value) if matches!(&**value, Type::Tuple(fields) if fields.is_empty()))
    }

    /// Returns the type of a set of `elem`, a map whose entries hold no value.
    pub fn set_of(elem: Type) -> Type {
        Type::Map(Box::new(elem), Box::new(Type::Tuple(vec![])))
    }

    /// Returns whether a value of this type is flattened into [`Type::leaves`] of its own: a
    /// tuple or a struct.
    pub fn is_flat(&self) -> bool {
        matches!(self, Type::Tuple(_) | Type::Struct { .. })
    }

    /// Returns the fields of this struct type, in order, each with its type once the struct's
    /// type arguments are filled in, or nothing if it is not a struct.
    ///
    /// For example, `Pair[int, str]`, with fields `a: A` and `b: B`, has `a: int` and `b: str`.
    pub fn struct_fields(&self, structs: &Structs) -> Vec<(String, Type)> {
        let Type::Struct { name, args } = self else {
            return vec![];
        };
        let Some(info) = structs.get(name) else {
            return vec![];
        };
        let substitution = substitution(&info.params, args);
        info.fields
            .iter()
            .map(|(field, ty)| (field.clone(), ty.substitute(&substitution)))
            .collect()
    }

    /// Returns whether this type names a type parameter anywhere, as `list[T]` does.
    pub fn has_params(&self) -> bool {
        match self {
            Type::Param(_) => true,
            Type::List(elem) => elem.has_params(),
            Type::Map(key, value) => key.has_params() || value.has_params(),
            Type::Tuple(types)
            | Type::Enum { args: types, .. }
            | Type::Struct { args: types, .. } => types.iter().any(Type::has_params),
            Type::Function { params, ret } => {
                params.iter().any(Type::has_params) || ret.has_params()
            }
            _ => false,
        }
    }

    /// Returns this type with each type parameter that `substitution` names replaced by its
    /// type.
    ///
    /// For example, substituting `str` for `T` in `option[list[T]]` gives `option[list[str]]`.
    pub fn substitute(&self, substitution: &HashMap<String, Type>) -> Type {
        if substitution.is_empty() {
            return self.clone();
        }
        let each = |types: &[Type]| types.iter().map(|t| t.substitute(substitution)).collect();
        match self {
            Type::Param(name) => substitution
                .get(name)
                .cloned()
                .unwrap_or_else(|| self.clone()),
            Type::List(elem) => Type::List(Box::new(elem.substitute(substitution))),
            Type::Map(key, value) => Type::Map(
                Box::new(key.substitute(substitution)),
                Box::new(value.substitute(substitution)),
            ),
            Type::Tuple(fields) => Type::Tuple(each(fields)),
            Type::Enum { name, args } => Type::Enum {
                name: name.clone(),
                args: each(args),
            },
            Type::Struct { name, args } => Type::Struct {
                name: name.clone(),
                args: each(args),
            },
            Type::Function { params, ret } => Type::Function {
                params: each(params),
                ret: Box::new(ret.substitute(substitution)),
            },
            Type::Int
            | Type::Float
            | Type::Bool
            | Type::Str
            | Type::Bytes
            | Type::Unit
            | Type::Handle(_)
            | Type::Trait(_) => self.clone(),
        }
    }

    /// Returns the positions among [`Type::leaves`] of field `k` of this tuple type.
    ///
    /// For example, field 1 of `tuple[tuple[int, str], float, bool]` is leaf 2, and field 0 is
    /// leaves 0 and 1.
    pub fn field_leaves(&self, k: usize, structs: &Structs) -> std::ops::Range<usize> {
        let Type::Tuple(fields) = self else {
            return 0..1;
        };
        let start: usize = fields[..k].iter().map(|f| f.leaves(structs).len()).sum();
        start..start + fields[k].leaves(structs).len()
    }

    /// Returns the positions among [`Type::leaves`] of the field `name` of this struct type, and
    /// the field's type, or `None` if it has no such field.
    ///
    /// For example, `y` of `Point`, with fields `x: float` and `y: float`, is leaf 1, a `float`.
    pub fn struct_field(
        &self,
        name: &str,
        structs: &Structs,
    ) -> Option<(std::ops::Range<usize>, Type)> {
        let mut start = 0;
        for (field, ty) in self.struct_fields(structs) {
            let width = ty.leaves(structs).len();
            if field == name {
                return Some((start..start + width, ty));
            }
            start += width;
        }
        None
    }
}

impl Display for Type {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Type::Int => write!(f, "int"),
            Type::Float => write!(f, "float"),
            Type::Bool => write!(f, "bool"),
            Type::Str => write!(f, "str"),
            Type::Bytes => write!(f, "bytes"),
            Type::Unit => write!(f, "no value"),
            Type::List(elem) => write!(f, "list[{elem}]"),
            Type::Map(key, _) if self.is_set() => write!(f, "set[{key}]"),
            Type::Map(key, value) => write!(f, "map[{key}, {value}]"),
            Type::Tuple(fields) => {
                let fields: Vec<String> = fields.iter().map(Type::to_string).collect();
                write!(f, "tuple[{}]", fields.join(", "))
            }
            Type::Enum { name, args } if args.is_empty() => write!(f, "{name}"),
            Type::Enum { name, args } => {
                let args: Vec<String> = args.iter().map(Type::to_string).collect();
                write!(f, "{name}[{}]", args.join(", "))
            }
            Type::Struct { name, args } if args.is_empty() => write!(f, "{name}"),
            Type::Struct { name, args } => {
                let args: Vec<String> = args.iter().map(Type::to_string).collect();
                write!(f, "{name}[{}]", args.join(", "))
            }
            Type::Param(name) => write!(f, "{name}"),
            Type::Function { params, ret } => {
                let params: Vec<String> = params.iter().map(Type::to_string).collect();
                match **ret {
                    Type::Unit => write!(f, "fn({})", params.join(", ")),
                    _ => write!(f, "fn({}) -> {ret}", params.join(", ")),
                }
            }
            Type::Handle(handle) => write!(f, "{}", handle.name()),
            Type::Trait(name) => write!(f, "{name}"),
        }
    }
}

/// The name of the prelude's enum, whose values are `none` and `some(x)`, and which builtins such
/// as `find` and `os.env` return.
pub const OPTION: &str = "option";

/// The name of the prelude's enum whose values are `less`, `equal`, and `greater`, which `cmp`
/// returns.
pub const ORDERING: &str = "ordering";

/// The name of the prelude's enum whose values are `ok(x)` and `err(e)`, which a conversion that
/// may fail, such as `int(s)`, returns, and which `?` unwraps.
pub const RESULT: &str = "result";

/// The name of the prelude's trait of values `==` compares, which every type it compares part by
/// part implements, and a struct may implement itself.
pub const EQ: &str = "eq";

/// The name of the prelude's trait of ordered values, which `int`, `float`, and `str` implement,
/// and a struct may too.
pub const ORD: &str = "ord";

/// The name of the prelude's trait of values that `print`, `str`, and interpolation write as
/// text, which every type implements, and a struct may implement itself.
pub const DISPLAY: &str = "display";

/// The names of the prelude's traits that back `+`, `-`, `*`, `/`, `%`, `&`, `|`, `^`, `<<`, and
/// `>>`, each generic over the right operand's type and called with the left operand as `self`,
/// and of `neg` and `invert`, which back `-x` and `~x`.
pub const ADD: &str = "add";
pub const SUB: &str = "sub";
pub const MUL: &str = "mul";
pub const DIV: &str = "div";
pub const REM: &str = "rem";
pub const NEG: &str = "neg";
pub const BITAND: &str = "bitand";
pub const BITOR: &str = "bitor";
pub const BITXOR: &str = "bitxor";
pub const SHL: &str = "shl";
pub const SHR: &str = "shr";
pub const INVERT: &str = "invert";

/// Every trait of [`operator_trait`], each also the name of its one method.
pub const OPERATOR_TRAITS: &[&str] = &[
    ADD, SUB, MUL, DIV, REM, NEG, BITAND, BITOR, BITXOR, SHL, SHR, INVERT,
];

/// Returns the prelude trait an arithmetic operator calls on a value that is not a builtin
/// number or string, which is also the name of its method, or `None` for `**` and unary `+`,
/// which only numbers have.
///
/// For example, `operator_trait(Operator::Add, false)` is `Some("add")`, and
/// `operator_trait(Operator::Subtract, true)` (`-x`) is `Some("neg")`.
pub fn operator_trait(op: Operator, unary: bool) -> Option<&'static str> {
    Some(match (op, unary) {
        (Operator::Subtract, true) => NEG,
        (_, true) => return None,
        (Operator::Add, _) => ADD,
        (Operator::Subtract, _) => SUB,
        (Operator::Multiply, _) => MUL,
        (Operator::Divide, _) => DIV,
        (Operator::Modulo, _) => REM,
        (Operator::Power, _) => return None,
        (Operator::BitAnd, _) => BITAND,
        (Operator::BitOr, _) => BITOR,
        (Operator::BitXor, _) => BITXOR,
        (Operator::LShift, _) => SHL,
        (Operator::RShift, _) => SHR,
    })
}

/// Returns the prelude trait a unary operator calls on a value that is not a builtin number,
/// or `None` for `not` and `+`.
///
/// For example, `unary_trait(UnaryOp::Invert)` (`~x`) is `Some("invert")`.
pub fn unary_trait(op: UnaryOp) -> Option<&'static str> {
    match op {
        UnaryOp::UnarySub => Some(NEG),
        UnaryOp::Invert => Some(INVERT),
        UnaryOp::Not | UnaryOp::UnaryAdd => None,
    }
}

/// Returns the binary operator whose trait is `trait_`, the reverse of [`operator_trait`], or
/// `None` for `neg` and `invert`, which back unary `-` and `~`, and for any other trait.
///
/// For example, `trait_operator("mul")` is `Some(Operator::Multiply)`.
pub fn trait_operator(trait_: &str) -> Option<Operator> {
    Some(match trait_ {
        ADD => Operator::Add,
        SUB => Operator::Subtract,
        MUL => Operator::Multiply,
        DIV => Operator::Divide,
        REM => Operator::Modulo,
        BITAND => Operator::BitAnd,
        BITOR => Operator::BitOr,
        BITXOR => Operator::BitXor,
        SHL => Operator::LShift,
        SHR => Operator::RShift,
        _ => return None,
    })
}

/// Returns whether `trait_` is one of the operator traits of the bitwise operators, which only
/// `int` implements, and `bool` too for `&`, `|`, and `^`.
fn bitwise_trait(trait_: &str) -> bool {
    [BITAND, BITOR, BITXOR, SHL, SHR, INVERT].contains(&trait_)
}

/// Returns whether `ty` implements the operator trait `trait_` with the type arguments `args`
/// without a program's impl: `int` implements every one with its own type, `float` the
/// arithmetic ones, `bool` `bitand`, `bitor`, and `bitxor`, and `str` and `bytes` implement
/// `add` with theirs, which joins them.
///
/// For example, `builtin_operator(&Type::Str, "add", &[Type::Str])` is true, and
/// `builtin_operator(&Type::Int, "add", &[Type::Float])` and
/// `builtin_operator(&Type::Float, "shl", &[Type::Float])` are false.
pub fn builtin_operator(ty: &Type, trait_: &str, args: &[Type]) -> bool {
    let implements = match ty {
        Type::Int => OPERATOR_TRAITS.contains(&trait_),
        Type::Float => OPERATOR_TRAITS.contains(&trait_) && !bitwise_trait(trait_),
        Type::Bool => [BITAND, BITOR, BITXOR].contains(&trait_),
        Type::Str | Type::Bytes => trait_ == ADD,
        _ => false,
    };
    let own = match trait_ {
        NEG | INVERT => args.is_empty(),
        _ => matches!(args, [arg] if arg == ty),
    };
    implements && own
}

/// The name of the prelude's trait of conversions that cannot fail, which `Type(value)` calls.
pub const FROM: &str = "from";

/// The name of the prelude's trait of conversions that may fail, which `Type(value)` calls,
/// giving a result.
pub const TRY_FROM: &str = "try_from";

/// Returns whether the variants of the enum `name` are written and printed alone, as the
/// prelude's are: `some(1)`, not `option.some(1)`.
///
/// For example, `prints_bare("option")` is true and `prints_bare("Shape")` is false.
pub fn prints_bare(name: &str) -> bool {
    name == OPTION || name == ORDERING || name == RESULT
}

/// Returns whether `value`, the expression before a dot, may name an enum rather than a value:
/// any name but a written one of a prelude enum, which is always a variable, since the prelude's
/// variants are written alone and linking writes the enum's name before them
/// ([`Expr::is_unwritten`]).
///
/// For example, `Shape` in `Shape.Circle` may, and so may the unwritten `result` in
/// `result.ok(1)`, but a written `result` in `result.append(x)` is a variable.
pub fn may_name_enum(value: &Expr) -> bool {
    match &value.kind {
        ExprKind::Name { id, .. } if prints_bare(id) => value.is_unwritten(),
        ExprKind::Name { id, .. } => visible_type(id, value.span.file),
        _ => false,
    }
}

/// Returns whether `func`, the function of a call, may name a struct rather than a value: any
/// name of a type the code it is written in can see ([`visible_type`]).
///
/// For example, `Point` in `Point(x=1)` may, but in a library, `Point` in `Point(1)` is a
/// function value when `Point` is a struct of the entry file.
pub fn may_name_struct(func: &Expr) -> bool {
    match &func.kind {
        ExprKind::Name { id, .. } => visible_type(id, func.span.file),
        _ => false,
    }
}

/// Returns whether code in `file` can name the enum, struct, or trait `name`, a linked name: every
/// one but the entry file's, which only the entry file's own code can, since a library or the
/// prelude cannot see the entry file's names. Linking names a library's types and traits
/// `<module>.<Name>` everywhere, and the prelude's keep their names, which every file sees.
///
/// For example, with `struct keys:` in the entry file, the local `keys` in the prelude's
/// `sort_by_key` is a variable, since `visible_type("keys", FileId::PRELUDE)` is false, while
/// `visible_type("geo.Point", FileId::PRELUDE)` and `visible_type("option", FileId(1))` are true.
pub fn visible_type(name: &str, file: FileId) -> bool {
    file == FileId::ENTRY
        || name.contains('.')
        || prints_bare(name)
        || [OUTPUT, EQ, ORD, DISPLAY, FROM, TRY_FROM].contains(&name)
        || OPERATOR_TRAITS.contains(&name)
}

/// Maps each of `params`, a generic type's or function's type parameters, to the type at the
/// same position of `args`.
pub fn substitution(params: &[String], args: &[Type]) -> HashMap<String, Type> {
    params.iter().cloned().zip(args.iter().cloned()).collect()
}

/// An enum a program defines: its type parameters, such as `T` in `enum Tree[T]:`, and its
/// variants, each with the types of its values in order, as in `Circle` holding `float`, plus,
/// by tag, the names of a variant's values if it names them, as `w` and `h` of
/// `Rect(w: float, h: float)`.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct EnumDef {
    pub params: Vec<String>,
    pub variants: Vec<(String, Vec<Type>)>,
    pub names: Vec<Option<Vec<String>>>,
}

impl EnumDef {
    /// Returns the names of the values of the variant with the tag `tag`, if it names them.
    pub fn field_names(&self, tag: usize) -> Option<&[String]> {
        self.names.get(tag)?.as_deref()
    }
}

/// Every enum a program defines, keyed by linked name, including the prelude's `option`.
pub type Enums = HashMap<String, EnumDef>;

/// Returns the variants of the enum type `ty`, each with the types of its values once its type
/// arguments are filled in, in the order their tags number them, or nothing if `ty` is not an
/// enum.
///
/// For example, `option[int]` gives `none` with no values, then `some` with an `int`.
pub fn variants(enums: &Enums, ty: &Type) -> Vec<(String, Vec<Type>)> {
    match ty {
        Type::Enum { name, args } => {
            let Some(info) = enums.get(name) else {
                return vec![];
            };
            let substitution = substitution(&info.params, args);
            info.variants
                .iter()
                .map(|(variant, fields)| {
                    let fields = fields.iter().map(|f| f.substitute(&substitution)).collect();
                    (variant.clone(), fields)
                })
                .collect()
        }
        _ => vec![],
    }
}

/// Returns how a value of the enum type `ty`'s variant `name` prints before its values: the
/// enum's own name and the variant's, or the variant's alone for the prelude's `option`
/// ([`prints_bare`]).
///
/// For example, `Circle` of `geometry.Shape` prints as `Shape.Circle`, and `some` as `some`.
pub fn variant_display(ty: &Type, name: &str) -> String {
    match ty {
        Type::Enum {
            name: enum_name, ..
        } if !prints_bare(enum_name) => {
            let short = enum_name.rsplit('.').next().unwrap_or(enum_name);
            format!("{short}.{name}")
        }
        _ => name.to_string(),
    }
}

/// A struct a program defines: its type parameters, such as `A` and `B` in `struct Pair[A, B]:`,
/// and its fields, each with its type, in the order they are written, as in `Point` holding
/// `x: float` and `y: float`. [`Type::struct_fields`] fills in a struct type's arguments.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct StructDef {
    pub params: Vec<String>,
    pub fields: Vec<(String, Type)>,
}

/// Every struct a program defines, keyed by linked name.
pub type Structs = HashMap<String, StructDef>;

/// Returns how the struct `name` prints before its fields: its own name, without the module
/// it is in.
///
/// For example, `geometry.Point` prints as `Point`.
pub fn struct_display(name: &str) -> &str {
    name.rsplit('.').next().unwrap_or(name)
}

/// How a call of a function of an `impl` block was resolved, which [`Methods`] holds by the
/// call's span.
///
/// For example, `p.shift(1.0)` calls `Point.shift` with `p` as `self`, changing `p` if `shift`
/// changes `self`, and `Point.origin()` calls `Point.origin` without a receiver.
#[derive(Debug, Clone, PartialEq)]
pub struct Method {
    /// The function's linked name: its struct's linked name, a dot, and its own name, such as
    /// `geo.Point.shift`.
    pub function: String,
    /// Whether the call passes the value before the dot as `self`, rather than calling an
    /// associated function on the struct.
    pub receiver: bool,
    /// Whether the method changes `self`, and so the receiver, in place.
    pub changes: bool,
    /// For a call through a bound, as `x.area()` with `x` of type `T` in
    /// `fn f[T: Shape](x: T):`, the function each type that implements the trait calls, and
    /// `function` is the trait's method, such as `Shape.area`. A function named by its trait is
    /// the trait's default method, called with the type as `Self`. `None` for a call whose
    /// function is known.
    pub implementations: Option<Vec<Implementation>>,
    /// For a call through a bound of a generic trait, the bound's type arguments, which may
    /// name the calling function's type parameters, such as `int` for `[T: add[int]]`.
    pub trait_args: Vec<Type>,
}

/// The function a call through a bound calls for one type that implements the trait.
#[derive(Debug, Clone, PartialEq)]
pub struct Implementation {
    /// The type's key: a struct's linked name, or a builtin type's, such as `int`.
    pub ty: String,
    /// The names of the struct's type parameters, which `args` may name.
    pub params: Vec<String>,
    /// The type arguments its `impl` block gives a generic trait, empty for any other trait.
    pub args: Vec<Type>,
    pub function: String,
}

/// A conversion `Type(value)`, which an impl of the prelude's `from` or `try_from` makes, or a
/// builtin one, such as `float(1)`.
#[derive(Debug, Clone, PartialEq)]
pub struct Conversion {
    /// The type converted to, which may be a type parameter of the function the call is in.
    pub target: Type,
    /// The type of the value converted, which may be one too.
    pub source: Type,
    /// Whether it is a `try_from`, which gives a `result[target, str]`.
    pub fallible: bool,
    /// The function of the impl it calls, such as `Fahrenheit.from..Celsius`, whose type
    /// arguments are the call's instance, or `None` for a builtin one or one through a bound.
    pub function: Option<String>,
    /// For a conversion to a type parameter through its bound, the function each type that
    /// implements the bound's trait calls, as for a [`Method`].
    pub implementations: Option<Vec<Implementation>>,
}

/// What makes a conversion for its target and source types, once they are known.
#[derive(Debug, Clone, PartialEq)]
pub enum Converter {
    /// A builtin conversion, such as `int` from `str`, or any value to `str`.
    Builtin,
    /// The function of an impl, and the type arguments of its copy.
    Function(String, Vec<Type>),
}

impl Conversion {
    /// Returns what converts a `source` to a `target`, the conversion's types with those of
    /// the copy it runs in filled in: a builtin conversion, its own impl's function, or the
    /// impl the target's type has for its bound.
    ///
    /// For example, `T(s)` with `[T: try_from[str]]` is builtin for `int`, and calls
    /// `Celsius.try_from..str` for `Celsius`.
    pub fn resolve(&self, target: &Type, source: &Type) -> Option<Converter> {
        if builtin_conversion(target, source).is_some() {
            return Some(Converter::Builtin);
        }
        if let Some(function) = &self.function {
            return Some(Converter::Function(function.clone(), vec![]));
        }
        let (key, args) = match target {
            Type::Struct { name, args } => (name.as_str(), args.clone()),
            other => (type_key(other)?, vec![]),
        };
        let found = self.implementations.as_ref()?.iter().find(|i| {
            let substitution = i.params.iter().cloned().zip(args.iter().cloned()).collect();
            i.ty == key && i.args.len() == 1 && i.args[0].substitute(&substitution) == *source
        })?;
        Some(Converter::Function(found.function.clone(), args))
    }
}

/// Returns whether a value of `source` converts to `target` without a program's impl, and if
/// so whether that may fail: every type converts from itself, every value to `str`, and an
/// `int` to a `float`, while a `float` or a `str` may become an `int`, a `str` a `float`, and
/// a `list[int]` `bytes`.
///
/// For example, `builtin_conversion(&Type::Int, &Type::Str)` is `Some(true)`.
pub fn builtin_conversion(target: &Type, source: &Type) -> Option<bool> {
    match (target, source) {
        (Type::Str, _) => Some(false),
        (target, source) if target == source => Some(false),
        (Type::Float, Type::Int) => Some(false),
        (Type::Int, Type::Float | Type::Str) | (Type::Float, Type::Str) => Some(true),
        (Type::Bytes, Type::List(elem)) if **elem == Type::Int => Some(true),
        // a set from a list's elements, and a list from a set's
        (set @ Type::Map(key, _), Type::List(elem))
        | (Type::List(elem), set @ Type::Map(key, _))
            if set.is_set() && key == elem =>
        {
            Some(false)
        }
        _ => None,
    }
}

impl Method {
    /// Returns the function a call through a bound calls for a receiver of `ty`, the bound's
    /// type arguments being `trait_args`, and the type arguments of its copy: the struct's own
    /// for a method of its `impl` block, or `ty` for `Self` of the trait's default method, then
    /// `trait_args` for the trait's own type parameters. Returns `function` and no types for a
    /// call whose function is already known.
    ///
    /// For example, `x.area()` calls `Circle.area` for a `Circle`, and `Shape.half` with
    /// `Circle` for `Self` if `Circle` keeps the default of `half`.
    pub fn resolve(
        &self,
        ty: &Type,
        trait_args: &[Type],
        own: &[Type],
    ) -> Option<(String, Vec<Type>)> {
        let Some(implementations) = &self.implementations else {
            return Some((self.function.clone(), vec![]));
        };
        let (key, args) = match ty {
            Type::Struct { name, args } => (name.as_str(), args.clone()),
            other => (type_key(other)?, vec![]),
        };
        let found = implementations.iter().find(|i| {
            let substitution = i.params.iter().cloned().zip(args.iter().cloned()).collect();
            i.ty == key
                && i.args.len() == trait_args.len()
                && i.args
                    .iter()
                    .zip(trait_args)
                    .all(|(a, b)| a.substitute(&substitution) == *b)
        })?;
        let function = &found.function;
        let (owner, _) = self.function.rsplit_once('.')?;
        if function
            .rsplit_once('.')
            .is_some_and(|(trait_, _)| trait_ == owner)
        {
            let mut copy = vec![ty.clone()];
            copy.extend(trait_args.iter().cloned());
            copy.extend(own.iter().cloned());
            return Some((function.clone(), copy));
        }
        let mut copy = args;
        copy.extend(own.iter().cloned());
        Some((function.clone(), copy))
    }
}

/// Returns the name a builtin type is known by among the types that implement traits, such as
/// `int`, or `None` for a type that cannot implement one.
pub fn type_key(ty: &Type) -> Option<&'static str> {
    match ty {
        Type::Int => Some("int"),
        Type::Float => Some("float"),
        Type::Bool => Some("bool"),
        Type::Str => Some("str"),
        _ => None,
    }
}

/// Every call of a function of an `impl` block, keyed by the call's span.
pub type Methods = HashMap<Span, Method>;

/// A function named as a value: its linked name, and its type as `print` writes it
/// ([`type_text`]). In generic code, a type that names the code's type parameters is kept
/// too, as `ty`, so each copy can write it with its own types.
#[derive(Debug, Clone, PartialEq)]
pub struct FunctionValue {
    pub function: String,
    pub text: String,
    pub ty: Option<Type>,
}

/// What running a checked program needs from its check besides the program: how each call of a
/// function of an `impl` block was resolved, every function named as a value, and every call
/// of a value, each by its span.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct Calls {
    pub methods: Methods,
    pub function_values: HashMap<Span, Arc<FunctionValue>>,
    pub indirect_calls: HashSet<Span>,
    /// The type arguments of every call of a generic function, from [`Analysis::instances`],
    /// which the interpreter fills in from the calling function's own as it runs.
    pub instances: HashMap<Span, Instance>,
    /// The names of each generic function's type parameters, from [`Analysis::type_params`].
    pub type_params: HashMap<String, Vec<String>>,
    /// Every conversion, from [`Analysis::conversions`].
    pub conversions: HashMap<Span, Conversion>,
    /// Every value that becomes a trait value, from [`Analysis::coercions`].
    pub coercions: HashMap<Span, Coercion>,
    /// The type each pattern of a trait value tests for, from [`Analysis::type_patterns`].
    pub type_patterns: HashMap<Span, Type>,
    /// The value of every constant, from [`Analysis::constants`].
    pub constants: HashMap<String, ConstValue>,
}

/// Returns `ty` as source writes it, each struct and enum by its own name without its module,
/// which is how `print` writes a function value: by its type.
///
/// For example, `fn(geometry.Point) -> option[int]` is written `fn(Point) -> option[int]`.
pub fn type_text(ty: &Type) -> String {
    let all = |types: &[Type]| types.iter().map(type_text).collect::<Vec<_>>().join(", ");
    match ty {
        Type::List(elem) => format!("list[{}]", type_text(elem)),
        Type::Map(key, _) if ty.is_set() => format!("set[{}]", type_text(key)),
        Type::Map(key, value) => format!("map[{}, {}]", type_text(key), type_text(value)),
        Type::Tuple(fields) => format!("tuple[{}]", all(fields)),
        Type::Enum { name, args } | Type::Struct { name, args } if args.is_empty() => {
            struct_display(name).to_string()
        }
        Type::Enum { name, args } | Type::Struct { name, args } => {
            format!("{}[{}]", struct_display(name), all(args))
        }
        Type::Function { params, ret } => match **ret {
            Type::Unit => format!("fn({})", all(params)),
            _ => format!("fn({}) -> {}", all(params), type_text(ret)),
        },
        Type::Trait(name) => struct_display(name).to_string(),
        other => other.to_string(),
    }
}

/// Returns how an error names the function `name`: quoted, or as `this lambda` for a lambda's,
/// whose name is not written anywhere.
///
/// For example, `function_text("f")` is `'f'`, and `function_text("lambda.2.5")` is
/// `this lambda`.
fn function_text(name: &str) -> String {
    match is_lambda(name) {
        true => "this lambda".to_string(),
        false => format!("'{name}'"),
    }
}

/// The type arguments a call of a generic function fills its type parameters with, which
/// [`Analysis::instances`] holds by the call's span.
///
/// For example, `first(["a"])` calls `first` with `str` for `T`. Inside another generic
/// function, an argument may be that function's own type parameter, as `T` in `first(xs)`.
#[derive(Debug, Clone, PartialEq)]
pub struct Instance {
    /// The function's linked name, such as `util.first`.
    pub function: String,
    /// A type for each of its type parameters, in order.
    pub args: Vec<Type>,
}

/// What a [`Symbol`] names.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SymbolKind {
    Function,
    /// An enum, such as `Shape` in `enum Shape:`.
    Enum,
    /// A variant of an enum, such as `Circle`, whose [`Symbol::scope`] is the enum's name.
    Variant,
    /// A struct, such as `Point` in `struct Point:`.
    Struct,
    /// A field of a struct, such as `x` in `x: float`, whose [`Symbol::scope`] is the struct's
    /// name.
    Field,
    /// A function of an `impl` block, such as `norm` in `fn norm(self) -> float:`, whose
    /// [`Symbol::scope`] is the struct's name, or of a trait, whose scope is the trait's name.
    Method,
    /// A trait, such as `Shape` in `trait Shape:`.
    Trait,
    /// A type parameter of a generic function, such as `T` in `fn first[T](xs: list[T]) -> T:`,
    /// whose [`Symbol::scope`] is the function's name.
    TypeParam,
    Parameter,
    /// A variable assigned inside a function.
    Local,
    /// A variable assigned at the top level.
    Global,
    /// A constant, such as `port` in `const port = 53`.
    Constant,
}

/// A named thing a program defines, such as a function or a variable.
///
/// For example, `x = 1` at the top level defines a [`SymbolKind::Global`] named `x` of type `int`,
/// whose span is the `x` of its first assignment.
#[derive(Debug, Clone, PartialEq)]
pub struct Symbol {
    pub name: String,
    pub kind: SymbolKind,
    /// Where the symbol is defined: a function's name, a parameter, or a first assignment.
    pub span: Span,
    pub ty: Type,
    /// The function a parameter or local belongs to, or `None` for top-level symbols.
    pub scope: Option<String>,
}

/// One place a symbol's name appears, including where it is defined.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Reference {
    pub span: Span,
    /// The index of the symbol in [`Analysis::symbols`].
    pub symbol: usize,
}

/// What a function promises of what it returns, as written: the tests of the asserts right
/// before the `ret` its body ends with ([`crate::ast::postconditions`]), that `ret`'s span, and
/// whether other statements come between them and the function's preconditions.
///
/// For example, `fn half(n: int) -> int:` with `assert n >= 0`, `m = n / 2`, `assert m <= n`,
/// and `ret m` has `m <= n`, `ret m`, and statements between.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct Postconditions {
    pub tests: Vec<Span>,
    pub ret: Span,
    pub between: bool,
}

/// Everything the checker learned about a module.
#[derive(Debug, Default)]
pub struct Analysis {
    /// Problems found, sorted by file and position.
    pub diagnostics: Vec<Diagnostic>,
    /// The type of every expression, keyed by the expression's span.
    pub types: HashMap<Span, Type>,
    pub symbols: Vec<Symbol>,
    /// Every appearance of every symbol, sorted by file and position.
    pub references: Vec<Reference>,
    /// The span of each function's whole definition, from `fn` to the end of its body.
    pub functions: HashMap<String, Span>,
    /// The span of the test of each `assert` a function's body starts with, its preconditions
    /// ([`crate::ast::preconditions`]), by the function's linked name, for each function that has
    /// any. For example, `fn root(n: int) -> int:` followed by `assert n >= 0` has `n >= 0`'s.
    pub preconditions: HashMap<String, Vec<Span>>,
    /// The postconditions of each function that has any, by its linked name (see
    /// [`Postconditions`]).
    pub postconditions: HashMap<String, Postconditions>,
    /// The globals a task may read, sorted, each settled before any task starts, which compiled
    /// code marks as shared when it starts one.
    pub task_globals: Vec<String>,
    /// The variants of every enum the program defines.
    pub enums: Enums,
    /// The fields of every struct the program defines.
    pub structs: Structs,
    /// How every call of a function of an `impl` block was resolved.
    pub methods: Methods,
    /// The type arguments of every call of a generic function, by the call's span.
    pub instances: HashMap<Span, Instance>,
    /// The names of each generic function's type parameters, in order, by its linked name.
    pub type_params: HashMap<String, Vec<String>>,
    /// The traits that bound each type parameter that has bounds, by the index of its symbol
    /// in [`Analysis::symbols`], such as `Shape` for `T` in `fn total[T: Shape]`.
    pub bounds: HashMap<usize, Vec<String>>,
    /// The traits each type implements, by the type's linked name (`int` for a builtin type),
    /// sorted.
    pub implemented: HashMap<String, Vec<String>>,
    /// Every function named as a value rather than called, such as `double` in
    /// `xs.map(double)`, by the name's span, with the function's linked name. A generic one's
    /// type arguments are in [`Analysis::instances`] at the same span.
    pub function_values: HashMap<Span, String>,
    /// The span of every call of a function value rather than of a function by its name, such as
    /// `f(x)` with `f` a parameter of type `fn(int) -> int`.
    pub indirect_calls: HashSet<Span>,
    /// Every conversion `Type(value)`, by the call's span.
    pub conversions: HashMap<Span, Conversion>,
    /// The linked name of each method of an `impl` block of a generic trait, by its symbol's
    /// index, since it is not its struct's name, a dot, and its own, but `V.add..int`.
    pub method_functions: HashMap<usize, String>,
    /// The span of each shorthand field of a variant pattern, as `w` in `Shape.Rect(w)`, which
    /// stands for `w=w` and so refers to both the field and the variable it binds.
    pub shorthand_fields: Vec<Span>,
    /// Every type, with no type parameters, that the program holds inside another value, and
    /// how: a list's elements, a map entry's value, an enum (for its variants' values), or the
    /// copies a closure takes, a tuple of them. Each holds at most [`MAX_ELEMENT_VALUES`]
    /// values, which lowering keeps to when it lays out enums.
    pub held_types: Vec<(Type, Held)>,
    /// Every value that becomes a trait value, by the value's span, whose type in
    /// [`Analysis::types`] is the trait value's.
    pub coercions: HashMap<Span, Coercion>,
    /// The methods of every trait that is a type of values, in the order a table of a type's
    /// methods holds them, by the trait's linked name.
    pub trait_values: HashMap<String, Vec<TraitValueMethod>>,
    /// The type each pattern of a trait value tests for, by the pattern's span, such as `Circle`
    /// for `Circle(r)` against a `Shape`.
    pub type_patterns: HashMap<Span, Type>,
    /// The value of every constant with one, by its linked name, such as `net.dns_port`, which
    /// every read of the constant is. A constant whose value failed is left out.
    pub constants: HashMap<String, ConstValue>,
    /// What checking the bodies of each file [`TypeChecker::analyze_cached`] was asked to record
    /// added, its checked form, which a later check can take instead of checking them again.
    pub facts: HashMap<FileId, facts::BodyFacts>,
}

/// A value that becomes a trait value, such as `Circle(r=1.0)` given to a parameter of type
/// `Shape`: the trait, and the value's own type, which may name the type parameters of the
/// function it is in.
#[derive(Debug, Clone, PartialEq)]
pub struct Coercion {
    pub trait_: String,
    pub source: Type,
}

/// A method of a trait that is a type of values, as a call through a trait value's table calls
/// it: its name, its call through a bound (whose implementations give each type's function), and
/// the types of its parameters after `self` and of what it returns, which name no `Self`.
#[derive(Debug, Clone, PartialEq)]
pub struct TraitValueMethod {
    pub name: String,
    pub method: Method,
    pub params: Vec<Type>,
    pub ret: Type,
}

impl Analysis {
    /// Returns the linked name of the function of the method or trait method whose symbol is at
    /// index `symbol`, such as `Point.norm`, or `V.add..int` for a generic trait's.
    pub fn method_function(&self, symbol: usize) -> String {
        if let Some(function) = self.method_functions.get(&symbol) {
            return function.clone();
        }
        match self.symbols.get(symbol) {
            Some(Symbol {
                scope: Some(owner),
                name,
                ..
            }) => format!("{owner}.{name}"),
            Some(symbol) => symbol.name.clone(),
            None => String::new(),
        }
    }

    /// Returns what running the program needs from this analysis, as [`Calls`].
    pub fn calls(&self) -> Calls {
        let function_values = self
            .function_values
            .iter()
            .map(|(&span, function)| {
                let ty = self.types.get(&span);
                let text = ty.map(type_text).unwrap_or_default();
                let ty = ty.filter(|ty| ty.has_params()).cloned();
                let function = function.clone();
                (span, Arc::new(FunctionValue { function, text, ty }))
            })
            .collect();
        Calls {
            methods: self.methods.clone(),
            function_values,
            indirect_calls: self.indirect_calls.clone(),
            instances: self.instances.clone(),
            type_params: self.type_params.clone(),
            conversions: self.conversions.clone(),
            coercions: self.coercions.clone(),
            type_patterns: self.type_patterns.clone(),
            constants: self.constants.clone(),
        }
    }

    /// Returns the reference at `pos` in `file`, if the position is on a symbol's name.
    ///
    /// For example, in `x = add(1, 2)`, any position from the `a` of `add` to just past its `d`
    /// finds the reference to `add`.
    pub fn reference_at(&self, file: FileId, pos: Pos) -> Option<&Reference> {
        self.references
            .iter()
            .find(|r| r.span.file == file && r.span.contains(pos))
    }

    /// Returns every reference to the symbol at index `symbol`, including its definition, in
    /// source order.
    pub fn references_to(&self, symbol: usize) -> impl Iterator<Item = &Reference> {
        self.references.iter().filter(move |r| r.symbol == symbol)
    }

    /// Returns the symbols that code at `pos` in `file` can refer to by their own names: the
    /// file's top-level functions and globals, plus the parameters and locals of the function `pos`
    /// is inside.
    pub fn visible_at(&self, file: FileId, pos: Pos) -> impl Iterator<Item = &Symbol> {
        let function = self
            .functions
            .iter()
            .find(|(_, span)| span.file == file && span.contains(pos))
            .map(|(name, _)| name.as_str());
        self.symbols.iter().filter(move |s| match &s.scope {
            _ if matches!(
                s.kind,
                SymbolKind::Variant
                    | SymbolKind::Field
                    | SymbolKind::Method
                    | SymbolKind::TypeParam
            ) =>
            {
                false
            }
            None => s.span.file == file,
            Some(scope) => Some(scope.as_str()) == function,
        })
    }
}

pub struct TypeChecker;

impl Default for TypeChecker {
    fn default() -> Self {
        Self::new()
    }
}

impl TypeChecker {
    pub fn new() -> Self {
        Self
    }

    /// Returns every problem found in the module, or nothing if it is valid.
    pub fn check(&mut self, ast: &Mod) -> Vec<Diagnostic> {
        self.analyze(ast).diagnostics
    }

    /// Infers the types of the module and resolves its names, reporting any problems found.
    ///
    /// For example, analyzing `x = 1` gives a global symbol `x` of type `int` and no diagnostics.
    pub fn analyze(&mut self, ast: &Mod) -> Analysis {
        self.analyze_cached(ast, HashMap::new(), HashSet::new())
    }

    /// Analyzes the module as [`TypeChecker::analyze`] does, but takes the checked form of each
    /// file of `cached` rather than checking its functions' bodies, and records the checked form
    /// of each file of `recording` in [`Analysis::facts`].
    ///
    /// For example, analyzing a program with the facts a first analysis recorded for its library
    /// files gives what the first analysis gave, but for the references editors use.
    pub fn analyze_cached(
        &mut self,
        ast: &Mod,
        cached: HashMap<FileId, facts::BodyFacts>,
        recording: HashSet<FileId>,
    ) -> Analysis {
        let Mod::Module { body } = ast;
        let mut inference = Inference {
            cached: cached.into_iter().collect(),
            recording,
            ..Inference::default()
        };
        inference.check_module(body);
        let mut analysis = inference.finish();
        let (errors, task_globals) = tasks::check(body, &analysis);
        analysis.task_globals = task_globals;
        if !errors.is_empty() {
            analysis.diagnostics.extend(errors);
            analysis
                .diagnostics
                .sort_by_key(|d| (d.span.file, d.span.start));
        }
        analysis
    }
}

/// A type during inference, which may still contain unsolved type variables.
#[derive(Debug, Clone, PartialEq)]
enum Ty {
    Int,
    Float,
    Bool,
    Str,
    Bytes,
    Unit,
    List(Box<Ty>),
    Map(Box<Ty>, Box<Ty>),
    Tuple(Vec<Ty>),
    Enum(String, Vec<Ty>),
    /// A struct by its linked name, with its type arguments.
    Struct(String, Vec<Ty>),
    /// An unknown type, identified by its index in [`Inference::vars`].
    Var(usize),
    /// A type parameter of a generic function, identified by its index in
    /// [`Inference::type_params`]. Inside the function it is an opaque type that unifies only with
    /// itself, and each call replaces it with a fresh variable.
    Param(usize),
    /// A function's type: the types of its parameters, and the type it returns, which is
    /// [`Ty::Unit`] for one that returns no value.
    Fn(Vec<Ty>, Box<Ty>),
    Handle(Handle),
    /// A trait value by the trait's linked name, as [`Type::Trait`].
    Trait(String),
}

/// Returns the builtin type a trait's `impl` block names by `key`, such as `int`, if it is one.
fn builtin_key_type(key: &str) -> Option<Ty> {
    match key {
        "int" => Some(Ty::Int),
        "float" => Some(Ty::Float),
        "bool" => Some(Ty::Bool),
        "str" => Some(Ty::Str),
        _ => None,
    }
}

/// Returns the name a type is known by among the types that implement traits: a struct's linked
/// name, or a builtin type's, such as `int`.
fn ty_key(ty: &Ty) -> Option<String> {
    match ty {
        Ty::Struct(name, _) => Some(name.clone()),
        Ty::Int => Some("int".to_string()),
        Ty::Float => Some("float".to_string()),
        Ty::Bool => Some("bool".to_string()),
        Ty::Str => Some("str".to_string()),
        _ => None,
    }
}

/// Returns what the method `name` of a socket or listener takes and gives: the handle it is
/// called on (`None` for either), the types of its arguments, and the type it returns, or `None`
/// if `name` is not such a method.
///
/// For example, `send` is called on a `socket` with a `str` and returns `result[int, str]`.
fn handle_method(name: &str) -> Option<(Option<Handle>, Vec<Ty>, Ty)> {
    let result = |value| Ty::Enum(RESULT.to_string(), vec![value, Ty::Str]);
    let text = || result(Ty::Str);
    Some(match name {
        "send" => (Some(Handle::Socket), vec![Ty::Str], result(Ty::Int)),
        "read_line" => (
            Some(Handle::Socket),
            vec![],
            result(Ty::Enum(OPTION.to_string(), vec![Ty::Str])),
        ),
        "read" | "read_all" => (Some(Handle::Socket), vec![], text()),
        "accept" => (
            Some(Handle::Listener),
            vec![],
            result(Ty::Handle(Handle::Socket)),
        ),
        "port" => (Some(Handle::Listener), vec![], Ty::Int),
        "close" => (None, vec![], Ty::Unit),
        "set_timeout" => (None, vec![Ty::Float], Ty::Unit),
        "send_bytes" => (Some(Handle::Socket), vec![Ty::Bytes], result(Ty::Int)),
        "read_bytes" | "read_exact" => (Some(Handle::Socket), vec![Ty::Int], result(Ty::Bytes)),
        "read_all_bytes" => (Some(Handle::Socket), vec![], result(Ty::Bytes)),
        _ => return None,
    })
}

/// A requirement that a type turn out to be one of a few kinds, checked once inference is done
/// because the type may still be unknown when the requirement is found.
///
/// For example, `a + b` requires `int` or `str`, and `if x` requires `int` or `bool`.
struct Constraint {
    /// The kind of error reported if the type is not allowed.
    code: Code,
    ty: Ty,
    /// The allowed kinds of type, where the first is the default if the type is never pinned down.
    allowed: &'static [Kind],
    span: Span,
    /// The message, with `{}` standing for the type that was found.
    message: &'static str,
    /// Whether a type that implements `ord` is allowed too, as for `<`.
    ord: bool,
}

/// An arithmetic operation whose operands may be lists, checked once its operands are known to be
/// lists or not, since `xs * k` takes a list and a number while `a * b` takes two numbers.
///
/// For example, after `rows = []`, nothing is known about `rows[0]` in `y = rows[0] * 2.0` until
/// `rows.append([1.5])` is checked, which makes the result `list[float]`.
struct Arithmetic {
    op: ArithmeticOp,
    left: Ty,
    /// The right operand, or `None` for a unary operation.
    right: Option<Ty>,
    result: Ty,
    /// The whole expression.
    span: Span,
    /// The right operand, or the only one.
    operand_span: Span,
    /// Whether `left` or `right` is a list literal of one element multiplied, as in `[0] * n`,
    /// which Python reads as repeating it.
    literal_left: bool,
    literal_right: bool,
}

/// What an unknown operand of arithmetic can still turn out to be, which unification enforces so
/// that a wrong value is reported where it is first used rather than once the operand is known.
///
/// For example, after `xs = []`, `xs[0] * 2` makes the element an int or a list of ints, so a
/// later `xs.append("a")` is an error at `"a"`.
#[derive(Clone, Copy, Debug, PartialEq)]
enum Bound {
    /// The number, or a list of it, as `n` is in `n * 2`, where the number is `int` or `float`.
    NumberOrList(NumberTy),
    /// Any number or list of numbers, as `a` is in `a * b`, or also a string for `+`.
    Numeric { strings: bool },
    /// Any type but the value a set's entries hold, as the value of a map that is read is, or a
    /// type parameter's argument.
    Present,
}

/// A number type, for [`Bound::NumberOrList`].
#[derive(Clone, Copy, Debug, PartialEq)]
enum NumberTy {
    Int,
    Float,
}

impl NumberTy {
    fn of(ty: &Ty) -> Option<NumberTy> {
        match ty {
            Ty::Int => Some(NumberTy::Int),
            Ty::Float => Some(NumberTy::Float),
            _ => None,
        }
    }

    fn ty(self) -> Ty {
        match self {
            NumberTy::Int => Ty::Int,
            NumberTy::Float => Ty::Float,
        }
    }
}

impl Bound {
    /// Returns what both bounds allow, if anything.
    fn meet(self, other: Bound) -> Option<Bound> {
        match (self, other) {
            (Bound::Present, bound) | (bound, Bound::Present) => Some(bound),
            (Bound::NumberOrList(a), Bound::NumberOrList(b)) => (a == b).then_some(self),
            (bound @ Bound::NumberOrList(_), Bound::Numeric { .. })
            | (Bound::Numeric { .. }, bound @ Bound::NumberOrList(_)) => Some(bound),
            (Bound::Numeric { strings: a }, Bound::Numeric { strings: b }) => {
                Some(Bound::Numeric { strings: a && b })
            }
        }
    }

    /// The type an unknown with this bound is shown as and defaults to.
    fn default(self) -> Ty {
        match self {
            Bound::NumberOrList(number) => number.ty(),
            Bound::Numeric { .. } | Bound::Present => Ty::Int,
        }
    }
}

/// The operator of an [`Arithmetic`] operation.
#[derive(Clone, Copy, PartialEq)]
enum ArithmeticOp {
    Binary(Operator),
    Unary(UnaryOp),
}

impl ArithmeticOp {
    /// The operator as written, such as `"**"`.
    fn symbol(self) -> &'static str {
        match self {
            ArithmeticOp::Binary(Operator::Add) | ArithmeticOp::Unary(UnaryOp::UnaryAdd) => "+",
            ArithmeticOp::Binary(Operator::Subtract) | ArithmeticOp::Unary(UnaryOp::UnarySub) => {
                "-"
            }
            ArithmeticOp::Binary(Operator::Multiply) => "*",
            ArithmeticOp::Binary(Operator::Divide) => "/",
            ArithmeticOp::Binary(Operator::Modulo) => "%",
            ArithmeticOp::Binary(Operator::Power) => "**",
            ArithmeticOp::Binary(Operator::BitAnd) => "&",
            ArithmeticOp::Binary(Operator::BitOr) => "|",
            ArithmeticOp::Binary(Operator::BitXor) => "^",
            ArithmeticOp::Binary(Operator::LShift) => "<<",
            ArithmeticOp::Binary(Operator::RShift) => ">>",
            ArithmeticOp::Unary(UnaryOp::Invert) => "~",
            ArithmeticOp::Unary(UnaryOp::Not) => "not",
        }
    }
}

/// A kind of type, ignoring what a list or tuple holds, for [`Constraint`]s.
#[derive(Clone, Copy, PartialEq)]
enum Kind {
    Int,
    Float,
    Bool,
    Str,
    Bytes,
    Unit,
    List,
    Map,
    Tuple,
    Enum,
    Struct,
    /// A type parameter, which no constraint admits, since it may be any type.
    Param,
    Function,
    Handle,
    Trait,
}

impl Kind {
    fn of(ty: &Ty) -> Option<Kind> {
        match ty {
            Ty::Int => Some(Kind::Int),
            Ty::Float => Some(Kind::Float),
            Ty::Bool => Some(Kind::Bool),
            Ty::Str => Some(Kind::Str),
            Ty::Bytes => Some(Kind::Bytes),
            Ty::Unit => Some(Kind::Unit),
            Ty::List(_) => Some(Kind::List),
            Ty::Map(..) => Some(Kind::Map),
            Ty::Tuple(_) => Some(Kind::Tuple),
            Ty::Enum(..) => Some(Kind::Enum),
            Ty::Struct(..) => Some(Kind::Struct),
            Ty::Param(_) => Some(Kind::Param),
            Ty::Fn(..) => Some(Kind::Function),
            Ty::Handle(_) => Some(Kind::Handle),
            Ty::Trait(_) => Some(Kind::Trait),
            Ty::Var(_) => None,
        }
    }
}

/// The kinds arithmetic accepts, with `int` the default.
const NUMBERS: &[Kind] = &[Kind::Int, Kind::Float];
/// The kinds `<<`, `>>`, and `~` accept, and that the elements of a list must be for any bitwise
/// operator.
const INTS: &[Kind] = &[Kind::Int];
/// The kinds `&`, `|`, and `^` accept.
const BITS: &[Kind] = &[Kind::Int, Kind::Bool];

/// Returns the kinds two operands of the binary operator `op` (other than `**`) may be, and the
/// error for one that is not.
///
/// For example, `binary_operands(Operator::BitAnd)` gives `int` and `bool`.
fn binary_operands(op: Operator) -> (&'static [Kind], &'static str) {
    match op {
        Operator::Add => (
            &[Kind::Int, Kind::Float, Kind::Str, Kind::Bytes],
            "'+' needs int, float, str, or bytes operands, found {}",
        ),
        Operator::Subtract => (NUMBERS, "'-' needs int or float operands, found {}"),
        Operator::Multiply => (NUMBERS, "'*' needs int or float operands, found {}"),
        Operator::Divide => (NUMBERS, "'/' needs int or float operands, found {}"),
        Operator::Modulo => (NUMBERS, "'%' needs int or float operands, found {}"),
        Operator::Power => (NUMBERS, "'**' needs int or float operands, found {}"),
        Operator::BitAnd => (BITS, "'&' needs int or bool operands, found {}"),
        Operator::BitOr => (BITS, "'|' needs int or bool operands, found {}"),
        Operator::BitXor => (BITS, "'^' needs int or bool operands, found {}"),
        Operator::LShift => (INTS, "'<<' needs int operands, found {}"),
        Operator::RShift => (INTS, "'>>' needs int operands, found {}"),
    }
}

/// The kinds ordering comparisons accept: numbers, and strings and bytes, which compare byte by
/// byte.
const ORDERED: &[Kind] = &[Kind::Int, Kind::Float, Kind::Str, Kind::Bytes];
/// What `int` and `float` convert from.
/// What the `math` functions take.
const NUMERIC: &[Kind] = &[Kind::Int, Kind::Float];

/// The kinds a float's format type such as `.2f` takes, a float unless the value turns out to be
/// an int.
const FLOAT_FIRST: &[Kind] = &[Kind::Float, Kind::Int];
/// The names of the types built into the language, which no enum or struct may take.
const BUILTIN_TYPES: &[&str] = &[
    "int",
    "float",
    "bool",
    "str",
    "bytes",
    "list",
    "set",
    "tuple",
    OPTION,
    RESULT,
    "Self",
    "socket",
    "listener",
    "native_window",
];
/// The message for a map key of another kind.
const MAP_KEY: &str = "a map key must be int, str, or bool, found {}";

/// A function value, handle, or unbounded type parameter inside a type, which keeps `==` from
/// comparing it, and the innermost struct field that holds it, if any, as the struct's name and
/// the field's.
///
/// For example, in `tuple[int, Bag]`, where `Bag` has a field `run: fn(int)`, it is `fn(int)`
/// in `Bag.run`.
struct Uncomparable {
    ty: Ty,
    field: Option<(String, String)>,
}

/// An enum a program defines: its symbol, its type parameters, and its variants, each with its
/// symbol and the types of its values, which may hold the type parameters.
struct EnumInfo {
    symbol: usize,
    type_params: Vec<usize>,
    variants: Vec<VariantInfo>,
}

struct VariantInfo {
    name: String,
    symbol: usize,
    fields: Vec<Ty>,
    /// The name and symbol of each value, if the variant names them, as `w` and `h` in
    /// `Rect(w: float, h: float)`.
    names: Option<Vec<(String, usize)>>,
}

/// A struct a program defines: its symbol, its type parameters, and its fields, each with its
/// symbol and type, which may hold the type parameters.
struct StructInfo {
    symbol: usize,
    type_params: Vec<usize>,
    fields: Vec<FieldInfo>,
}

struct FieldInfo {
    name: String,
    symbol: usize,
    ty: Ty,
}

/// A function of an `impl` block, whose signature is in [`Inference::functions`] under its
/// struct's name, a dot, and its own name.
///
/// A trait's default method the type keeps is one too, whose function is the trait's.
struct MethodInfo {
    /// Its name as written, which is its key in [`Inference::struct_methods`] too, except for
    /// a generic trait's method, whose key is its name, `..`, and the trait's type arguments
    /// (`add..int`), since a type may implement the trait once for each set of them.
    name: String,
    /// The trait whose `impl` block it is in, or whose default it is, if any.
    trait_: Option<String>,
    /// The type arguments of the generic trait it is a method of, as its `impl` block writes
    /// them, with its struct's own type parameters, empty for any other method.
    trait_args: Vec<Ty>,
    symbol: usize,
    /// Whether its first parameter is `self`, so it is called on a value rather than the struct.
    has_self: bool,
    /// Whether it changes `self`, found by [`Inference::find_changing_methods`].
    changes: bool,
    /// The function it calls, such as `Point.norm`, or `Shape.half` for a default method.
    function: String,
    /// Whether it is a trait's default method, called with the type as `Self`.
    default: bool,
}

/// A trait a program defines: its symbol, its type parameter `Self`, the type that implements
/// it, and its methods, whose signatures are in [`Inference::functions`] under the trait's name,
/// a dot, and their own names.
struct TraitInfo {
    symbol: usize,
    self_param: usize,
    /// The type parameters it is written with, such as `T` in `trait from[T]:`, empty for a
    /// trait without them.
    params: Vec<usize>,
    methods: Vec<TraitMethodInfo>,
}

struct TraitMethodInfo {
    name: String,
    symbol: usize,
    /// Whether it takes `self`, which only the prelude's conversions do not.
    has_self: bool,
    /// Whether it has a default body, which a type gets unless it defines the method itself.
    has_body: bool,
    /// Whether it changes `self`: a default that does, found by
    /// [`Inference::find_changing_methods`]. A method without a body never does.
    changes: bool,
}

/// A `match` statement, kept so `finish` can check that its cases cover every value once the
/// subject's type is known.
struct PendingMatch {
    subject: Ty,
    subject_span: Span,
    patterns: Vec<Pattern>,
}

/// A function's inferred signature.
struct FunctionInfo {
    symbol: usize,
    /// The type parameters of a generic function, as indexes into [`Inference::type_params`],
    /// which `params` and `ret` hold as [`Ty::Param`].
    type_params: Vec<usize>,
    params: Vec<Ty>,
    ret: Ty,
    /// Whether the definition writes its return type, rather than returning no value by default.
    ret_written: bool,
    /// How many of the first `params` take copies of the variables a lambda captured, which its
    /// value takes no argument for.
    captures: usize,
    /// Where the function's name is written, for errors that point at its definition.
    name_span: Span,
    /// Where each parameter's type is written (its name, for one written without), in the
    /// order of `params`, for errors that say why an argument was expected to have a type.
    param_spans: Vec<Span>,
    /// Where the return type is written, if it is.
    ret_span: Option<Span>,
}

/// Returns where each of `args`' types is written (its name's span, for one written without) and
/// where `returns` is, for [`FunctionInfo`].
///
/// For example, `fn f(a: int, self) -> str` gives the spans of `int` and `self`, and of `str`.
fn written_spans(args: &Arguments, returns: Option<&TypeExpr>) -> (Vec<Span>, Option<Span>) {
    let params = args
        .args
        .iter()
        .map(|arg| arg.annotation.as_ref().map_or(arg.span, |ty| ty.span))
        .collect();
    (params, returns.map(|ty| ty.span))
}

/// The note on an error about a change a function cannot make, which explains the rule.
const VALUE_NOTE: &str = "values are copied when they are passed or assigned, so a function changes \
                          what its caller holds only by returning it, as in 'xs = f(xs)'";

/// Returns `span` if an error may label it: not in the prelude and not written by linking, since
/// the programmer wrote neither.
fn labelable(span: Span) -> Option<Span> {
    (span.file != FileId::PRELUDE && !span.is_empty()).then_some(span)
}

/// How a value is held inside another, for counting the values it takes up.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Held {
    /// An element of a list.
    Element,
    /// The value of a map's entry, stored after its key.
    Entry,
    /// A value of a generic enum, whose widest variant counts.
    Variants,
    /// The values a closure captures, a tuple of them.
    Captures,
    /// The value a trait value holds.
    TraitValue,
}

/// A call of a generic function and the type arguments it fills the type parameters with.
struct PendingInstance {
    span: Span,
    /// The function the call is in, or `None` at the top level.
    caller: Option<String>,
    /// The generic function called.
    function: String,
    args: Vec<Ty>,
}

/// A type parameter of a generic function, such as `T` in `fn first[T](xs: list[T]) -> T:`.
struct TypeParamInfo {
    name: String,
    symbol: usize,
    /// The traits its types implement, such as `Shape` in `[T: Shape]` or `add[int]` in
    /// `[T: add[int]]`.
    bounds: Vec<TraitBound>,
}

/// A trait a type parameter's types implement, by its linked name, with the types a generic
/// trait takes, such as `add` and `int` for `add[int]`, which may name type parameters.
#[derive(Debug, Clone, PartialEq)]
struct TraitBound {
    name: String,
    args: Vec<Ty>,
}

/// The function whose body is being checked.
struct FunctionScope {
    name: String,
    /// Parameters and locals, mapped to their symbols.
    locals: HashMap<String, usize>,
    ret: Ty,
    ret_written: bool,
    /// Whether this is a lambda's.
    lambda: bool,
    /// The names of the parameters that take copies of the variables a lambda captured, which
    /// it cannot change.
    captures: HashSet<String>,
    /// The file the function is written in, which decides the types it can name.
    file: FileId,
}

/// State for one run of type inference over a module.
#[derive(Default)]
struct Inference {
    /// The solution for each type variable, if known.
    vars: Vec<Option<Ty>>,
    /// Every type parameter of every generic function, which [`Ty::Param`] indexes.
    type_params: Vec<TypeParamInfo>,
    /// The type parameters of the generic function whose signature or body is being checked, by
    /// name.
    scope_params: HashMap<String, usize>,
    /// Every call of a generic function, which `finish` checks and gives lowering as
    /// [`Analysis::instances`].
    instances: Vec<PendingInstance>,
    /// Every function named as a value, with its span, its name as written, its linked name,
    /// and its type, which `finish` checks holds no type parameter.
    function_values: Vec<(Span, String, String, Ty)>,
    /// The span of every call of a function value, for [`Analysis::indirect_calls`].
    indirect_calls: HashSet<Span>,
    /// The parameters and body of each lambda's function not checked yet, with the span of its
    /// definition, by name. A lambda's body is checked where it is used, once that has given
    /// its parameters their types.
    lambdas: HashMap<String, (Arguments, Vec<Stmt>, Span)>,
    /// The lambdas named so far whose bodies are not checked yet, in order.
    pending_lambdas: Vec<String>,
    /// The scope of the code around each lambda being checked, innermost last, which is checked
    /// on once the lambda's body is.
    lambda_outer: Vec<Option<FunctionScope>>,
    /// The variable each copy a closure holds is of, by the lambda's function, in the order its
    /// parameters take them, so that its body's reads of them are that variable's.
    closure_captures: HashMap<String, Vec<Option<usize>>>,
    /// Every closure's span and the copies it holds, each with the span where its lambda reads
    /// it, its name, and its type, which `finish` checks a closure can hold.
    closure_values: Vec<(Span, Vec<Captured>)>,
    diagnostics: Vec<Diagnostic>,
    constraints: Vec<Constraint>,
    /// The type each `==` and `!=` compares (or `in` or `contains` compares a list's elements
    /// by), with the comparison's span and its operators as an error names them, such as
    /// `'==' and '!='`, checked once inference is done for a list or map anywhere inside it.
    equalities: Vec<(Ty, Span, &'static str)>,
    /// Arithmetic whose operands were not yet known to be lists or numbers when it was found.
    arithmetic: Vec<Arithmetic>,
    /// What each type variable that is an operand of such arithmetic can still be.
    bounds: HashMap<usize, Bound>,
    expr_types: Vec<(Span, Ty)>,
    symbols: Vec<Symbol>,
    /// The type of each symbol in `symbols`, resolved into [`Symbol::ty`] at the end.
    symbol_types: Vec<Ty>,
    references: Vec<Reference>,
    functions: HashMap<String, FunctionInfo>,
    /// Each parameter written without a type, with its span and the type inferred for it, which
    /// `finish` reports once inference can suggest a type.
    untyped_params: Vec<(String, Span, Ty)>,
    /// Each value returned by a function without a return type, with the function's name, which
    /// `finish` reports once inference can suggest a type.
    untyped_returns: Vec<(String, Span, Ty)>,
    globals: HashMap<String, usize>,
    /// The symbol of every constant, by its linked name.
    constants: HashMap<String, usize>,
    /// Every constant's linked name and value, in the order they are defined, which `finish`
    /// evaluates.
    constant_values: Vec<(String, Expr)>,
    function: Option<FunctionScope>,
    loop_depth: usize,
    function_spans: HashMap<String, Span>,
    /// The span of each precondition's test, by function (see [`Analysis::preconditions`]).
    preconditions: HashMap<String, Vec<Span>>,
    /// Each function's postconditions (see [`Analysis::postconditions`]).
    postconditions: HashMap<String, Postconditions>,
    /// The span of the call an expression statement makes, if it is one, which is the only place
    /// a method that changes its receiver may be called.
    statement_call: Option<Span>,
    /// The span of the call that is the whole value of an assignment, if it is one, where a call
    /// that changes its receiver may be whatever else the statement uses its receiver for.
    assigned_call: Option<Span>,
    /// The calls in the statement being checked that change their receiver, which
    /// [`Inference::check_stmt`] checks once it has seen them all.
    changing_calls: Vec<ChangingCall>,
    /// The span of every tuple that is indexed, such as `t` in `t[0]`, so that a change through
    /// one, such as `t[0].append(1)`, can be reported.
    indexed_tuples: HashSet<Span>,
    /// The span of every map that is indexed, such as `m` in `m[k]`, so that a change through an
    /// entry, such as `m[k].append(1)`, can be reported.
    indexed_maps: HashSet<Span>,
    /// Each map literal and the type of the map, whose entries `finish` checks are not too wide
    /// to store.
    map_literals: Vec<(Span, Ty)>,
    /// Each list literal and the type of the list, whose elements `finish` checks are not too
    /// wide to store.
    list_literals: Vec<(Span, Ty)>,
    /// Constant indexes into a global a function reads before the code assigning it is checked,
    /// which `finish` settles once the global is known to be a tuple or a list.
    deferred_indexes: Vec<DeferredIndex>,
    /// Tests of whether a container holds a value whose container was not yet known, which
    /// `finish` settles.
    deferred_memberships: Vec<Membership>,
    /// Every enum the program defines, by name.
    enums: HashMap<String, EnumInfo>,
    /// The span of every enum definition declared at the top level, so a nested one is reported.
    enum_spans: HashSet<Span>,
    /// Every struct the program defines, by name.
    structs: HashMap<String, StructInfo>,
    /// The span of every struct definition declared at the top level, so a nested one is
    /// reported.
    struct_spans: HashSet<Span>,
    /// The span of every `impl` block at the top level, so a nested one is reported.
    impl_spans: HashSet<Span>,
    /// The functions of every struct's `impl` blocks, and the methods of the traits it
    /// implements, by the type's linked name (`int` for a builtin type) and function name.
    struct_methods: HashMap<String, HashMap<String, MethodInfo>>,
    /// Every trait the program defines, by name.
    traits: HashMap<String, TraitInfo>,
    /// The span of every trait definition declared at the top level, so a nested one is
    /// reported.
    trait_spans: HashSet<Span>,
    /// The methods of every implementation of a trait, by the trait's and the type's linked
    /// names, each mapped to the function it calls.
    impls: HashMap<(String, String), HashMap<String, String>>,
    /// The type arguments of each `impl` block of a trait for a type, by the trait's linked name
    /// and the type's key, one list for each block, empty for a trait without type parameters.
    impl_args: HashMap<(String, String), Vec<Vec<Ty>>>,
    /// The linked name of each method of an `impl` block of a generic trait, by its symbol,
    /// since it is not its struct's name, a dot, and its own.
    method_functions: HashMap<usize, String>,
    /// The span of each shorthand field of a variant pattern, as `w` in `Shape.Rect(w)`.
    shorthand_fields: Vec<Span>,
    /// Every type with no type parameters held inside another value, for
    /// [`Analysis::held_types`].
    held_types: Vec<(Ty, Held)>,
    /// The type `Self` names in the `impl` block whose signatures are being read.
    self_type: Option<Ty>,
    /// How each call of a function of an `impl` block was resolved, by the call's span.
    methods: Methods,
    /// Methods called on a global a function reads before the code assigning it is checked,
    /// which `finish` settles once the global's type is known.
    deferred_methods: Vec<DeferredMethod>,
    deferred_overloads: Vec<DeferredOverload>,
    deferred_conversions: Vec<PendingConversion>,
    conversions: Vec<(Span, ConversionInfo)>,
    /// Fields read from a global a function reads before the code assigning it is checked,
    /// which `finish` settles once the global's type is known.
    deferred_fields: Vec<DeferredField>,
    /// Every `match`, whose cases `finish` checks.
    matches: Vec<PendingMatch>,
    /// Every trait written as a type of values, with its span, which `check_trait_types` checks
    /// once every trait is declared.
    trait_types: Vec<(Span, String)>,
    /// Every value that becomes a trait value, which `finish` checks it can hold and gives
    /// [`Analysis::coercions`].
    coercions: Vec<PendingCoercion>,
    /// The type the next expression inferred is expected to have, which a list, map, or set
    /// literal starts its elements from, so `[Circle(..), Square(..)]` given to a parameter of
    /// `list[Shape]` makes trait values.
    literal_hint: Option<Ty>,
    /// The span of the value of an assignment to one target, which may become a trait value
    /// if the target holds one.
    coercible: Option<Span>,
    /// Every trait that is a type of values somewhere, for [`Analysis::trait_values`].
    trait_values: BTreeSet<String>,
    /// The type each pattern of a trait value tests for, by the pattern's span, such as `Circle`
    /// for `Circle(r)`, for [`Analysis::type_patterns`].
    type_patterns: HashMap<Span, Ty>,
    /// How long each list was when checking bodies started ([`facts`]).
    marks: facts::Marks,
    /// The checked form of each file whose functions' bodies are not checked, until checking
    /// bodies starts.
    cached: Vec<(FileId, facts::BodyFacts)>,
    /// The files whose functions' bodies are not checked, their facts coming from `cached`.
    skipped: HashSet<FileId>,
    /// The facts of each skipped file, with the program's index of each type parameter they
    /// name, which finishing adds.
    ready: Vec<(FileId, facts::BodyFacts, Vec<usize>)>,
    /// The files whose checked form finishing records.
    recording: HashSet<FileId>,
    recorded: HashMap<FileId, facts::BodyFacts>,
}

/// A value that becomes a trait value: the value's span, the trait, and the value's own type.
struct PendingCoercion {
    span: Span,
    trait_: String,
    source: Ty,
}

/// `value[slice]`, with a constant `slice`, where `value` is a global not yet known to be a tuple
/// or a list, whose element or field is `result`.
struct DeferredIndex {
    value: Span,
    value_ty: Ty,
    slice: Expr,
    /// The type of the index, an int unless the global turns out to be a map.
    index_ty: Ty,
    result: Ty,
}

/// A test of whether a container holds a value, `needle in container` or
/// `container.contains(needle)`, whose container was not yet known to be a map, a list, or a
/// string when it was found, as a global a function reads before the code assigning it is
/// checked may not be.
struct Membership {
    /// The span of the whole test, where an error comparing a list's elements points.
    span: Span,
    container: Span,
    container_ty: Ty,
    needle: Span,
    needle_ty: Ty,
    /// The test as written: `in`, `not in`, or `contains`.
    name: &'static str,
}

/// `value.attr`, where `value` is a global not yet known to be a struct, whose field is
/// `result`.
struct DeferredField {
    value_ty: Ty,
    attr: String,
    attr_span: Span,
    result: Ty,
}

/// `receiver.name(args)`, where `receiver` is not yet known to be a struct, as a global a function
/// reads before the code assigning it is checked may not be, whose result is `result`.
/// A function a method call may call, when a type implements a generic trait for several sets
/// of type arguments, or a type parameter is bounded by it several times, which the arguments'
/// types pick.
#[derive(Clone)]
struct Candidate {
    function: String,
    type_args: Vec<Ty>,
    symbol: usize,
    changes: bool,
    /// The trait of a call through a bound, whose implementations the call may call.
    bound: Option<String>,
    trait_args: Vec<Ty>,
    /// The trait with its type arguments, for errors, such as `add[int]`.
    text: String,
}

/// A conversion `Type(value)`, settled once the value's type is known.
struct PendingConversion {
    call: Span,
    arg: Span,
    target: Ty,
    source: Ty,
    result: Ty,
}

/// A conversion that was settled, for [`Analysis::conversions`].
struct ConversionInfo {
    target: Ty,
    source: Ty,
    fallible: bool,
    function: Option<String>,
    /// The trait of a conversion to a type parameter through its bound.
    bound: Option<String>,
}

/// A call of a method that several [`Candidate`]s have, settled in `finish` once its
/// arguments' types are known.
struct DeferredOverload {
    call: Span,
    name: String,
    name_span: Span,
    /// The receiver's type as errors show it, such as `V`.
    owner: String,
    candidates: Vec<Candidate>,
    args: Vec<(Ty, Span)>,
    result: Ty,
}

/// A copy a closure holds: the span where its lambda reads it, the variable's name, and its type.
type Captured = (Span, String, Ty);

/// Which variable from outside the function being checked a change would change, which is an
/// error.
#[derive(Clone, Copy, PartialEq)]
enum Outside {
    Nothing,
    /// A global, which no function can change.
    Global,
    /// A copy a lambda captured, which it cannot change.
    Capture,
}

struct DeferredMethod {
    call: Span,
    receiver: Expr,
    /// Whether changing the receiver would change a variable from outside the function.
    outside: Outside,
    /// Whether the call is a statement of its own, or the whole value of an assignment, where a
    /// method that changes its receiver may be called.
    statement: bool,
    assigned: bool,
    value_ty: Ty,
    name: String,
    name_span: Span,
    /// The type and span of each argument.
    args: Vec<(Ty, Span)>,
    result: Ty,
    /// Whether its statement has been checked, filling in `conflict`.
    checked: bool,
    /// Where else its statement uses the receiver, which is an error if the method turns out to
    /// change it and the call is inside an expression.
    conflict: Option<Conflict>,
}

/// A call that changes its receiver, in the statement being checked.
struct ChangingCall {
    /// The name of the method, for errors.
    name: String,
    /// The span of the variable the receiver starts from, which another call that changes its
    /// receiver may share.
    root: Span,
    /// The variable the receiver starts from, then the fields after it up to the first index,
    /// such as `self` and `items` for `self.items[0]`, which is what the call may change.
    path: Vec<String>,
    /// Whether the call is inside an expression, rather than a statement of its own or the whole
    /// value of an assignment, so nothing else in the statement may use what it changes.
    inner: bool,
}

/// A use of what a call changes elsewhere in the same statement, such as `xs` in
/// `print(xs, xs.pop())`.
#[derive(Clone)]
struct Conflict {
    /// What the call changes, such as `xs` or `self.items`.
    changed: String,
    /// What the statement also uses, which overlaps it.
    used: String,
    span: Span,
}

/// What [`Inference::subscript_of`] indexed.
#[derive(Clone, Copy, PartialEq)]
enum Indexed {
    List,
    Str,
    Bytes,
    Tuple,
    Map,
}

/// What a name refers to where it is used.
enum Resolved {
    Variable(usize),
    /// A constant, by its symbol.
    Constant(usize),
    Function(String),
    Enum(String),
    Struct(String),
    Builtin,
    Undefined,
}

impl Inference {
    fn fresh(&mut self) -> Ty {
        self.vars.push(None);
        Ty::Var(self.vars.len() - 1)
    }

    fn error(&mut self, code: Code, span: Span, message: impl Into<String>) {
        self.diagnostics.push(code.error(span, message));
    }

    fn add_symbol(&mut self, name: &str, kind: SymbolKind, span: Span, ty: Ty) -> usize {
        let scope = match kind {
            SymbolKind::Parameter | SymbolKind::Local => {
                self.function.as_ref().map(|f| f.name.clone())
            }
            SymbolKind::Function
            | SymbolKind::Enum
            | SymbolKind::Struct
            | SymbolKind::Trait
            | SymbolKind::Global
            | SymbolKind::Constant => None,
            // set by the caller
            SymbolKind::Variant
            | SymbolKind::Field
            | SymbolKind::Method
            | SymbolKind::TypeParam => None,
        };
        self.symbols.push(Symbol {
            name: name.to_string(),
            kind,
            span,
            // placeholder until `finish` resolves `symbol_types`
            ty: Type::Unit,
            scope,
        });
        self.symbol_types.push(ty);
        self.add_reference(span, self.symbols.len() - 1);
        self.symbols.len() - 1
    }

    fn add_reference(&mut self, span: Span, symbol: usize) {
        // a name linking wrote, such as `option` in `some(1)`, has no text to find
        if span.start == span.end {
            return;
        }
        // the name in `x += 1` is read and assigned, but is one reference
        if self
            .references
            .last()
            .is_some_and(|last| last.span == span && last.symbol == symbol)
        {
            return;
        }
        self.references.push(Reference { span, symbol });
    }

    ////////////////////////////////////////////////////////////////
    // unification
    ////////////////////////////////////////////////////////////////

    /// Follows solved type variables until reaching a concrete type or an unsolved variable.
    fn shallow(&self, ty: &Ty) -> Ty {
        let mut ty = ty.clone();
        while let Ty::Var(v) = ty {
            match &self.vars[v] {
                Some(solved) => ty = solved.clone(),
                None => break,
            }
        }
        ty
    }

    /// Returns `ty` with every solved variable replaced by its solution.
    fn resolve(&self, ty: &Ty) -> Ty {
        match self.shallow(ty) {
            Ty::List(elem) => Ty::List(Box::new(self.resolve(&elem))),
            Ty::Map(key, value) => {
                Ty::Map(Box::new(self.resolve(&key)), Box::new(self.resolve(&value)))
            }
            Ty::Tuple(fields) => Ty::Tuple(fields.iter().map(|f| self.resolve(f)).collect()),
            Ty::Enum(name, args) => Ty::Enum(name, args.iter().map(|a| self.resolve(a)).collect()),
            Ty::Struct(name, args) => {
                Ty::Struct(name, args.iter().map(|a| self.resolve(a)).collect())
            }
            Ty::Fn(params, ret) => Ty::Fn(
                params.iter().map(|p| self.resolve(p)).collect(),
                Box::new(self.resolve(&ret)),
            ),
            other => other,
        }
    }

    fn occurs(&self, var: usize, ty: &Ty) -> bool {
        match self.shallow(ty) {
            Ty::Var(v) => v == var,
            Ty::List(elem) => self.occurs(var, &elem),
            Ty::Map(key, value) => self.occurs(var, &key) || self.occurs(var, &value),
            Ty::Tuple(fields) | Ty::Enum(_, fields) | Ty::Struct(_, fields) => {
                fields.iter().any(|f| self.occurs(var, f))
            }
            Ty::Fn(params, ret) => {
                params.iter().any(|p| self.occurs(var, p)) || self.occurs(var, &ret)
            }
            _ => false,
        }
    }

    /// Makes two types equal by solving type variables, or fails if they cannot be.
    ///
    /// For example, unifying `list[?1]` with `list[int]` solves `?1` as `int`, while unifying
    /// `int` with `str` fails.
    fn unify(&mut self, a: &Ty, b: &Ty) -> bool {
        match (self.shallow(a), self.shallow(b)) {
            (Ty::Var(x), Ty::Var(y)) if x == y => true,
            (Ty::Var(x), other) | (other, Ty::Var(x)) => {
                if self.occurs(x, &other) {
                    return false;
                }
                if let Some(bound) = self.bounds.get(&x).copied()
                    && !self.admits(bound, &other)
                {
                    return false;
                }
                self.vars[x] = Some(other);
                true
            }
            (Ty::List(x), Ty::List(y)) => self.unify(&x, &y),
            (Ty::Map(xk, xv), Ty::Map(yk, yv)) => {
                let keys = self.unify(&xk, &yk);
                self.unify(&xv, &yv) && keys
            }
            (Ty::Tuple(xs), Ty::Tuple(ys)) => {
                // unify every field, so each is as solved as it can be even if one differs
                xs.len() == ys.len()
                    && xs
                        .iter()
                        .zip(&ys)
                        .fold(true, |same, (x, y)| self.unify(x, y) && same)
            }
            (Ty::Enum(a, xs), Ty::Enum(b, ys)) | (Ty::Struct(a, xs), Ty::Struct(b, ys)) => {
                a == b
                    && xs.len() == ys.len()
                    && xs
                        .iter()
                        .zip(&ys)
                        .fold(true, |same, (x, y)| self.unify(x, y) && same)
            }
            (Ty::Fn(xs, x), Ty::Fn(ys, y)) => {
                let params = xs.len() == ys.len()
                    && xs
                        .iter()
                        .zip(&ys)
                        .fold(true, |same, (x, y)| self.unify(x, y) && same);
                self.unify(&x, &y) && params
            }
            (x, y) => x == y,
        }
    }

    /// Returns whether a type variable with `bound` can become `ty`, passing the bound on if `ty`
    /// is another variable.
    fn admits(&mut self, bound: Bound, ty: &Ty) -> bool {
        if bound == Bound::Present && !matches!(ty, Ty::Var(_)) {
            return !is_no_value(ty);
        }
        match ty {
            Ty::Var(y) => match self.bounds.get(y) {
                None => {
                    self.bounds.insert(*y, bound);
                    true
                }
                Some(other) => match bound.meet(*other) {
                    Some(met) => {
                        self.bounds.insert(*y, met);
                        true
                    }
                    None => false,
                },
            },
            Ty::List(elem) => match bound {
                Bound::NumberOrList(number) => self.unify(elem, &number.ty()),
                Bound::Numeric { .. } => {
                    matches!(self.shallow(elem), Ty::Int | Ty::Float | Ty::Var(_))
                }
                Bound::Present => true,
            },
            Ty::Str | Ty::Bytes => bound == Bound::Numeric { strings: true },
            ty => match bound {
                Bound::NumberOrList(number) => *ty == number.ty(),
                Bound::Numeric { .. } => NumberTy::of(ty).is_some(),
                Bound::Present => true,
            },
        }
    }

    /// Notes what the unknown `operand` of arithmetic can be, given the other operand, if any.
    fn bound_operand(&mut self, operand: &Ty, other: Option<&Ty>, strings: bool) {
        let Ty::Var(x) = self.shallow(operand) else {
            return;
        };
        let bound = match other.map(|other| self.shallow(other)) {
            Some(Ty::List(elem)) => match NumberTy::of(&self.shallow(&elem)) {
                Some(number) => Bound::NumberOrList(number),
                None => Bound::Numeric { strings: false },
            },
            Some(other) => match NumberTy::of(&other) {
                Some(number) => Bound::NumberOrList(number),
                None => Bound::Numeric { strings },
            },
            None => Bound::Numeric { strings },
        };
        let bound = match self.bounds.get(&x) {
            Some(old) => old.meet(bound).unwrap_or(*old),
            None => bound,
        };
        self.bounds.insert(x, bound);
    }

    /// Unifies the type that was found with the type that was expected, reporting
    /// `expected X, found Y` at `span` if they differ.
    fn expect(&mut self, expected: &Ty, found: &Ty, span: Span) {
        self.expect_because(expected, found, span, None);
    }

    /// Does what [`Inference::expect`] does, labeling `because`'s span with its text in the
    /// error, the place that says why the type was expected.
    ///
    /// For example, an argument of the wrong type labels the parameter's written type with
    /// `expected because of this parameter`.
    fn expect_because(
        &mut self,
        expected: &Ty,
        found: &Ty,
        span: Span,
        because: Option<(Span, &str)>,
    ) {
        if !self.unify(expected, found) {
            let message = format!(
                "expected {}, found {}",
                self.show(expected),
                self.show(found)
            );
            let mut diagnostic = Code::Mismatch.error(span, message);
            if let Some((at, text)) = because
                && let Some(at) = labelable(at)
            {
                diagnostic = diagnostic.with_label(at, text);
            }
            if let Some(help) = self.mismatch_help(expected, found) {
                diagnostic = diagnostic.with_help(help);
            }
            self.diagnostics.push(diagnostic);
        }
    }

    /// Does what [`Inference::expect_because`] does for a value at `span`, except that a value of
    /// a type that implements a trait becomes a trait value where one is expected.
    ///
    /// For example, `Circle(r=1.0)` given to a parameter of type `Shape` becomes a `Shape`.
    fn expect_value(
        &mut self,
        expected: &Ty,
        found: &Ty,
        span: Span,
        because: Option<(Span, &str)>,
    ) {
        if !self.coerce(expected, found, span) {
            self.expect_because(expected, found, span, because);
        }
    }

    /// Makes the value at `span`, of type `found`, a trait value if `expected` is one and the
    /// value is not one already, reporting a type that does not implement the trait, and
    /// returns whether it did. A value of unknown type is not made one, since unifying it with
    /// the trait value makes it one already.
    fn coerce(&mut self, expected: &Ty, found: &Ty, span: Span) -> bool {
        let Ty::Trait(name) = self.shallow(expected) else {
            return false;
        };
        let source = self.shallow(found);
        match &source {
            Ty::Var(_) => return false,
            Ty::Trait(other) if *other == name => return false,
            // no value was reported already
            Ty::Unit => return true,
            _ => {}
        }
        if self.satisfies(&source, &name) {
            self.coercions.push(PendingCoercion {
                span,
                trait_: name.clone(),
                source,
            });
        } else {
            let short = struct_display(&name);
            let message = format!(
                "'{}' does not implement '{short}', so it cannot be a {short}",
                self.show(&source)
            );
            self.error(Code::Bound, span, message);
        }
        self.expr_types.push((span, Ty::Trait(name)));
        true
    }

    /// Checks an element of a literal against the elements before it, as
    /// [`Inference::expect_value`] does, suggesting a trait value when two types that implement
    /// one meet.
    ///
    /// For example, `[Circle(r=1.0), Square(s=1.0)]` suggests `Shape(...)` around the first.
    fn expect_element(&mut self, elem: &Ty, found: &Ty, span: Span) {
        if self.coerce(elem, found, span) {
            return;
        }
        let (before, after) = (self.resolve(elem), self.resolve(found));
        if self.unify(elem, found) {
            return;
        }
        let message = format!(
            "expected {}, found {}",
            self.show(&before),
            self.show(&after)
        );
        let mut diagnostic = Code::Mismatch.error(span, message);
        if let Some(trait_) = self.common_trait(&before, &after) {
            diagnostic = diagnostic.with_help(format!(
                "to make a list of several types, write the trait around the first value, as \
                 '{}(...)'",
                struct_display(&trait_)
            ));
        }
        self.diagnostics.push(diagnostic);
    }

    /// Returns a trait of the program's that both types implement and that can be a type of
    /// values, the first by name, if there is one.
    fn common_trait(&self, a: &Ty, b: &Ty) -> Option<String> {
        let mut names: Vec<&String> = self
            .traits
            .keys()
            .filter(|name| {
                self.trait_value_error(name).is_none()
                    && self.satisfies(a, name)
                    && self.satisfies(b, name)
                    && !matches!(name.as_str(), DISPLAY)
            })
            .collect();
        names.sort();
        names.first().map(|name| name.to_string())
    }

    /// Infers `expr`, which is expected to be of type `expected` (written, so possibly naming
    /// type parameters), so that a list, map, or set literal holding trait values makes its
    /// elements trait values from the first.
    fn infer_expecting(&mut self, expr: &Expr, expected: Option<&Ty>) -> Ty {
        if let Some(expected) = expected
            && matches!(
                expr.kind,
                ExprKind::List { .. } | ExprKind::Dict { .. } | ExprKind::Set { .. }
            )
            && self.holds_trait(expected)
        {
            self.literal_hint = Some(expected.clone());
        }
        let ty = self.infer(expr);
        self.literal_hint = None;
        ty
    }

    /// Returns whether `ty` holds a trait value anywhere a literal could start from, inside lists
    /// and map values.
    fn holds_trait(&self, ty: &Ty) -> bool {
        match self.shallow(ty) {
            Ty::Trait(_) => true,
            Ty::List(elem) => self.holds_trait(&elem),
            Ty::Map(_, value) => self.holds_trait(&value),
            _ => false,
        }
    }

    /// Returns advice for a value of type `found` where `expected` was, for the mismatches with
    /// a usual fix: an int and a float, which never mix.
    fn mismatch_help(&self, expected: &Ty, found: &Ty) -> Option<&'static str> {
        match (self.resolve(expected), self.resolve(found)) {
            (Ty::Float, Ty::Int) => {
                Some("an int and a float never mix; convert the int with 'float(...)'")
            }
            (Ty::Int, Ty::Float) => Some(
                "an int and a float never mix; convert the int with 'float(...)', or round the \
                 float down with '.floor()'",
            ),
            _ => None,
        }
    }

    /// Checks each argument of a call of `function` against its parameter, the first `skip`
    /// parameters (`self`) having no argument, labeling the parameter's type in an error.
    fn expect_args(
        &mut self,
        function: Option<&str>,
        skip: usize,
        params: &[Ty],
        arg_types: &[Ty],
        args: &[Expr],
    ) {
        let spans: Vec<Span> = function
            .and_then(|f| self.functions.get(f))
            .map(|info| info.param_spans.iter().skip(skip).copied().collect())
            .unwrap_or_default();
        for (i, ((param, arg_ty), arg)) in params.iter().zip(arg_types).zip(args).enumerate() {
            let because = spans
                .get(i)
                .map(|&at| (at, "expected because of this parameter"));
            self.expect_value(param, arg_ty, arg.span, because);
        }
    }

    /// Formats a type for a message, showing unsolved variables as `unknown`.
    fn show(&self, ty: &Ty) -> String {
        match self.resolve(ty) {
            Ty::Int => "int".to_string(),
            Ty::Float => "float".to_string(),
            Ty::Bool => "bool".to_string(),
            Ty::Str => "str".to_string(),
            Ty::Bytes => "bytes".to_string(),
            Ty::Unit => "no value".to_string(),
            Ty::List(elem) => format!("list[{}]", self.show(&elem)),
            Ty::Map(key, value) if is_no_value(&self.resolve(&value)) => {
                format!("set[{}]", self.show(&key))
            }
            Ty::Map(key, value) => format!("map[{}, {}]", self.show(&key), self.show(&value)),
            Ty::Tuple(fields) => {
                let fields: Vec<String> = fields.iter().map(|f| self.show(f)).collect();
                format!("tuple[{}]", fields.join(", "))
            }
            Ty::Enum(name, args) if args.is_empty() => name,
            Ty::Enum(name, args) => {
                let args: Vec<String> = args.iter().map(|a| self.show(a)).collect();
                format!("{name}[{}]", args.join(", "))
            }
            Ty::Struct(name, args) if args.is_empty() => name,
            Ty::Struct(name, args) => {
                let args: Vec<String> = args.iter().map(|a| self.show(a)).collect();
                format!("{name}[{}]", args.join(", "))
            }
            Ty::Param(p) => self.type_params[p].name.clone(),
            Ty::Trait(name) => name,
            Ty::Fn(params, ret) => {
                let params: Vec<String> = params.iter().map(|p| self.show(p)).collect();
                match *ret {
                    Ty::Unit => format!("fn({})", params.join(", ")),
                    ret => format!("fn({}) -> {}", params.join(", "), self.show(&ret)),
                }
            }
            Ty::Var(x) => match self.bounds.get(&x) {
                Some(Bound::Present) | None => "unknown".to_string(),
                Some(bound) => self.show(&bound.default()),
            },
            Ty::Handle(handle) => handle.name().to_string(),
        }
    }

    /// Checks `op` now if its operands are known to be lists or numbers, and otherwise once they
    /// are, in [`Inference::finish`].
    fn arithmetic(&mut self, op: Arithmetic) {
        if self.solve_arithmetic(&op, false) {
            return;
        }
        // an operand beside a struct or type parameter may be anything its impl takes
        let picked = |ty: &Ty| matches!(ty, Ty::Struct(..) | Ty::Param(_));
        if picked(&self.shallow(&op.left))
            || op.right.as_ref().is_some_and(|r| picked(&self.shallow(r)))
        {
            self.arithmetic.push(op);
            return;
        }
        let strings = op.op == ArithmeticOp::Binary(Operator::Add);
        // two unknown operands of `&`, `|`, or `^` may both be bools, which no bound admits
        let bits = matches!(
            op.op,
            ArithmeticOp::Binary(Operator::BitAnd | Operator::BitOr | Operator::BitXor)
        );
        match &op.right {
            Some(_) if op.op == ArithmeticOp::Binary(Operator::Power) => {
                self.bound_operand(&op.left, None, false);
            }
            Some(right)
                if bits
                    && matches!(self.shallow(&op.left), Ty::Var(_))
                    && matches!(self.shallow(right), Ty::Var(_)) => {}
            Some(right) => {
                self.bound_operand(&op.left, Some(right), strings);
                self.bound_operand(right, Some(&op.left), strings);
            }
            None => self.bound_operand(&op.left, None, false),
        }
        self.arithmetic.push(op);
    }

    /// Checks the arithmetic `op` and gives its result a type, returning whether it could. Without
    /// `force`, it waits while an operand is unknown, since it could still turn out to be a list
    /// or a number. With `force`, an operand that is still unknown is a number: the other
    /// operand's element if that is a list, or else the same type as the other operand, unless the
    /// result is known to be a list.
    ///
    /// A list operand works element by element, so `[1, 2] * 2` is `list[int]` and `[1.5] + [2.5]`
    /// is `list[float]`, and its elements must be int or float.
    fn solve_arithmetic(&mut self, op: &Arithmetic, force: bool) -> bool {
        let symbol = op.op.symbol();
        let left = self.shallow(&op.left);
        let Some(right) = &op.right else {
            // `-v` negates a struct or type parameter through its `neg`, and `~v` its `invert`
            if let ArithmeticOp::Unary(unary) = op.op
                && let Some(trait_) = unary_trait(unary)
                && matches!(left, Ty::Struct(..) | Ty::Param(_))
            {
                return self.solve_operator(op, trait_, &left, None, force);
            }
            // `+x`, `-x`, or `~x`
            match &left {
                Ty::Var(_) if !force => return false,
                Ty::List(elem) => self.require_elements((**elem).clone(), symbol, op.operand_span),
                _ => {
                    let (allowed, message) = match symbol {
                        "+" => (NUMBERS, "'+' needs an int or float operand, found {}"),
                        "~" => (INTS, "'~' needs an int operand, found {}"),
                        _ => (NUMBERS, "'-' needs an int or float operand, found {}"),
                    };
                    self.require(
                        Code::WrongKind,
                        left.clone(),
                        allowed,
                        op.operand_span,
                        message,
                    );
                }
            }
            self.unify(&op.result, &left);
            return true;
        };
        let right = self.shallow(right);
        if op.op == ArithmeticOp::Binary(Operator::Power) {
            return self.solve_power(op, left, right, force);
        }
        let ArithmeticOp::Binary(operator) = op.op else {
            unreachable!("unary operations are handled above")
        };
        let trait_ = operator_trait(operator, false).expect("only '**' has no trait");
        // the left operand's type picks the impl of its operator's trait
        if matches!(left, Ty::Struct(..) | Ty::Param(_)) {
            return self.solve_operator(op, trait_, &left, Some(&right), force);
        }
        if matches!(left, Ty::Var(_)) && matches!(right, Ty::Struct(..) | Ty::Param(_)) {
            if !force {
                return false;
            }
            // most impls take their own type, as `add[V]` does
            self.unify(&left, &right);
            return self.solve_operator(op, trait_, &right, Some(&right), force);
        }
        if let Ty::Struct(owner, _) = &right
            && NumberTy::of(&left).is_some()
            && self.has_trait_impl(owner, trait_)
        {
            let message = format!(
                "the left operand's type picks the '{trait_}' that '{symbol}' calls, and {} has \
                 none that takes {}",
                self.show(&left),
                self.show(&right)
            );
            self.error(Code::Bound, op.span, message);
            self.unify(&op.result, &right);
            return true;
        }
        // a type parameter may be any type, so it is no operand, whatever the other one is
        if let Some(param) = [&left, &right]
            .into_iter()
            .find(|t| matches!(t, Ty::Param(_)))
        {
            let (allowed, message) = binary_operands(operator);
            self.require(Code::WrongKind, param.clone(), allowed, op.span, message);
            return true;
        }
        // a string, bool, or none is never a list, so an unknown other operand has its type
        let scalar = |ty: &Ty| {
            matches!(
                ty,
                Ty::Str
                    | Ty::Bytes
                    | Ty::Bool
                    | Ty::Unit
                    | Ty::Tuple(_)
                    | Ty::Enum(..)
                    | Ty::Struct(..)
                    | Ty::Param(_)
                    | Ty::Fn(..)
            )
        };
        match (&left, &right) {
            (Ty::Var(_), other) | (other, Ty::Var(_)) if !force && !scalar(other) => false,
            (Ty::List(_), Ty::List(_)) => {
                if self.unify(&left, &right) {
                    let Ty::List(elem) = &left else {
                        unreachable!()
                    };
                    self.require_elements((**elem).clone(), symbol, op.span);
                } else {
                    self.mismatch(&left, &right, op.operand_span);
                }
                self.unify(&op.result, &left);
                true
            }
            (Ty::List(elem), Ty::Var(_)) | (Ty::Var(_), Ty::List(elem)) => {
                // an unknown number for each element, whose type may still be unknown too, so
                // this settles here rather than solving again
                let (list, unknown) = match left {
                    Ty::List(_) => (&left, &right),
                    _ => (&right, &left),
                };
                self.unify(unknown, elem);
                self.require_elements((**elem).clone(), symbol, op.span);
                self.unify(&op.result, list);
                true
            }
            (Ty::List(elem), number) | (number, Ty::List(elem)) => {
                let list_on_left = matches!(left, Ty::List(_));
                let (expected, found) = match list_on_left {
                    true => ((**elem).clone(), number.clone()),
                    false => (number.clone(), (**elem).clone()),
                };
                if self.unify(&expected, &found) {
                    self.require_elements(expected, symbol, op.span);
                    let literal = match list_on_left {
                        true => op.literal_left,
                        false => op.literal_right,
                    };
                    if literal && self.shallow(number) == Ty::Int {
                        self.diagnostics.push(Lint::ListRepetition.warning(
                            op.span,
                            "'*' multiplies each element of a list, so this is a list of one \
                             element, not copies of it as in Python; build a longer list with \
                             'append' in a loop",
                        ));
                    }
                } else {
                    self.mismatch(&expected, &found, op.operand_span);
                }
                let list = if list_on_left { &left } else { &right };
                self.unify(&op.result, list);
                true
            }
            (Ty::Var(_), _) | (_, Ty::Var(_))
                if matches!(self.shallow(&op.result), Ty::List(_)) =>
            {
                // used as a list, so an unknown operand is the list, after which this solves
                // as arithmetic on a list
                let result = op.result.clone();
                for operand in [&left, &right] {
                    if matches!(operand, Ty::Var(_)) && !self.unify(operand, &result) {
                        self.mismatch(&result, operand, op.span);
                        return true;
                    }
                }
                self.solve_arithmetic(op, force)
            }
            _ => {
                // two numbers, or strings for `+`
                let ArithmeticOp::Binary(operator) = op.op else {
                    unreachable!("unary operations are handled above")
                };
                let (allowed, message) = binary_operands(operator);
                // a tuple, enum, struct, or function is never an operand, whatever the other one is
                if let Some(tuple) = [&left, &right].into_iter().find(|ty| {
                    matches!(
                        ty,
                        Ty::Tuple(_) | Ty::Enum(..) | Ty::Struct(..) | Ty::Fn(..)
                    )
                }) {
                    self.require(Code::WrongKind, tuple.clone(), allowed, op.span, message);
                    self.unify(&op.result, &left);
                    return true;
                }
                self.expect(&left, &right, op.operand_span);
                self.require(Code::WrongKind, left.clone(), allowed, op.span, message);
                self.unify(&op.result, &left);
                true
            }
        }
    }

    /// Checks the arithmetic `op` on `left`, a struct or a type parameter, as a call of the
    /// method of the operator's trait `trait_` with `left` as `self` and `right`, if any, as its
    /// argument, returning whether it could, as [`Inference::solve_arithmetic`] does. A struct's
    /// impls are picked by the right operand's type, which is waited for while several may fit,
    /// and a type parameter's by its bounds. The result is `Self`, `left`'s type.
    ///
    /// For example, with `impl mul[float] for V:` and `impl mul[V] for V:`, `v * 2.0` calls
    /// `V.mul..float`, and in `fn f[T: add[T]](a: T, b: T) -> T`, `a + b` calls `add.add` with
    /// `T` as `Self`.
    fn solve_operator(
        &mut self,
        op: &Arithmetic,
        trait_: &str,
        left: &Ty,
        right: Option<&Ty>,
        force: bool,
    ) -> bool {
        let symbol = op.op.symbol();
        let shown = self.show(left);
        let candidates = match left {
            Ty::Struct(owner, type_args) => {
                self.candidates_where(owner, type_args, |m| m.trait_.as_deref() == Some(trait_))
            }
            Ty::Param(param) => {
                let bounds: Vec<TraitBound> = self.type_params[*param]
                    .bounds
                    .iter()
                    .filter(|b| b.name == trait_)
                    .cloned()
                    .collect();
                bounds
                    .into_iter()
                    .map(|bound| {
                        let method = self.traits[trait_]
                            .methods
                            .iter()
                            .find(|m| m.name == trait_)
                            .expect("an operator trait has its method");
                        let mut type_args = vec![Ty::Param(*param)];
                        type_args.extend(bound.args.iter().cloned());
                        Candidate {
                            function: format!("{trait_}.{trait_}"),
                            type_args,
                            symbol: method.symbol,
                            changes: method.changes,
                            bound: Some(trait_.to_string()),
                            text: self.trait_text(trait_, &bound.args),
                            trait_args: bound.args,
                        }
                    })
                    .collect()
            }
            _ => unreachable!("only a struct or a type parameter picks an operator's impl"),
        };
        if candidates.is_empty() {
            let message = match (left, right) {
                (Ty::Param(_), _) => {
                    let bound = match right {
                        Some(_) => format!("{trait_}[{shown}]"),
                        None => trait_.to_string(),
                    };
                    format!(
                        "'{symbol}' needs '{shown}' to implement '{trait_}', since '{shown}' may \
                         be any type; bound it, as in '[{shown}: {bound}]'"
                    )
                }
                (_, None) => format!(
                    "'{symbol}' needs an int, a float, or a type that implements '{trait_}', \
                     found {shown}"
                ),
                (_, Some(_)) if trait_ == ADD => format!(
                    "'+' needs int, float, str, bytes, or a type that implements 'add', found \
                     {shown}"
                ),
                _ => format!(
                    "'{symbol}' needs int, float, or a type that implements '{trait_}', found \
                     {shown}"
                ),
            };
            self.error(Code::WrongKind, op.span, message);
            self.unify(&op.result, left);
            return true;
        }
        let arg_types: Vec<Ty> = right.into_iter().cloned().collect();
        let unknown = arg_types
            .iter()
            .any(|arg| matches!(self.shallow(arg), Ty::Var(_)));
        if candidates.len() > 1 && unknown && !force {
            return false;
        }
        let fits = match candidates.len() {
            1 => vec![0],
            _ => self.fitting(&candidates, &arg_types),
        };
        let candidate = match fits.as_slice() {
            [one] => candidates[*one].clone(),
            [] => {
                self.report_no_fit(op.operand_span, (trait_, &shown), &candidates, &arg_types);
                self.unify(&op.result, left);
                return true;
            }
            several => {
                let texts: Vec<String> = several
                    .iter()
                    .map(|&i| format!("'{}'", candidates[i].text))
                    .collect();
                self.error(
                    Code::Ambiguous,
                    op.span,
                    format!(
                        "this '{symbol}' could call the '{trait_}' of any of {}, since its right \
                         operand's type is not known",
                        texts.join(", ")
                    ),
                );
                self.unify(&op.result, left);
                return true;
            }
        };
        let params = self.candidate_params(&candidate);
        // no name is written, so the call refers to no symbol, and renaming leaves it be
        let unwritten = Span::empty(op.span.start).in_file(op.span.file);
        let ret = self.call_candidate(op.span, unwritten, candidate);
        for (param, arg) in params.iter().zip(&arg_types) {
            self.expect(param, arg, op.operand_span);
        }
        self.unify(&op.result, &ret);
        true
    }

    /// Returns whether the struct `owner` has an `impl` block of the trait `trait_`.
    fn has_trait_impl(&self, owner: &str, trait_: &str) -> bool {
        self.impl_args
            .contains_key(&(trait_.to_string(), owner.to_string()))
    }

    /// Checks `base ** exponent` for [`Inference::solve_arithmetic`]. The exponent is an int, or
    /// a list of ints, and the base an int or float, or a list of them, and the result is a list
    /// if either is. An exponent that is unknown when the operation is found is an int.
    fn solve_power(&mut self, op: &Arithmetic, base: Ty, exponent: Ty, force: bool) -> bool {
        // an unknown exponent, such as a parameter, becomes an int right away, so a mistaken
        // argument is reported where the function is called
        if matches!(exponent, Ty::Var(_)) && !matches!(self.shallow(&op.result), Ty::List(_)) {
            self.unify(&exponent, &Ty::Int);
        }
        let exponent = self.shallow(&exponent);
        if !force && matches!(base, Ty::Var(_)) {
            return false;
        }
        let exponent_list = match &exponent {
            Ty::List(elem) => {
                if !self.unify(elem, &Ty::Int) {
                    let message =
                        format!("'**' needs an int exponent, found {}", self.show(&exponent));
                    self.error(Code::WrongKind, op.operand_span, message);
                }
                true
            }
            Ty::Var(_) if matches!(self.shallow(&op.result), Ty::List(_)) && base == Ty::Int => {
                self.unify(&exponent, &Ty::List(Box::new(Ty::Int)));
                true
            }
            _ => {
                self.require(
                    Code::WrongKind,
                    exponent,
                    &[Kind::Int],
                    op.operand_span,
                    "'**' needs an int exponent, found {}",
                );
                false
            }
        };
        let base = match base {
            Ty::Var(_) if matches!(self.shallow(&op.result), Ty::List(_)) && !exponent_list => {
                self.unify(&base, &op.result);
                self.shallow(&base)
            }
            base => base,
        };
        match &base {
            Ty::List(elem) => {
                self.require_elements((**elem).clone(), "**", op.span);
                self.unify(&op.result, &base);
            }
            _ => {
                self.require(
                    Code::WrongKind,
                    base.clone(),
                    NUMBERS,
                    op.span,
                    "'**' needs an int or float base, found {}",
                );
                let result = match exponent_list {
                    true => Ty::List(Box::new(base)),
                    false => base,
                };
                self.unify(&op.result, &result);
            }
        }
        true
    }

    /// Requires the elements of a list that `symbol` works on element by element to be numbers.
    fn require_elements(&mut self, elem: Ty, symbol: &str, span: Span) {
        let (allowed, message) = match symbol {
            "+" => (
                NUMBERS,
                "'+' on lists needs int or float elements, found {}",
            ),
            "-" => (
                NUMBERS,
                "'-' on lists needs int or float elements, found {}",
            ),
            "*" => (
                NUMBERS,
                "'*' on lists needs int or float elements, found {}",
            ),
            "/" => (
                NUMBERS,
                "'/' on lists needs int or float elements, found {}",
            ),
            "%" => (
                NUMBERS,
                "'%' on lists needs int or float elements, found {}",
            ),
            "&" => (INTS, "'&' on lists needs int elements, found {}"),
            "|" => (INTS, "'|' on lists needs int elements, found {}"),
            "^" => (INTS, "'^' on lists needs int elements, found {}"),
            "<<" => (INTS, "'<<' on lists needs int elements, found {}"),
            ">>" => (INTS, "'>>' on lists needs int elements, found {}"),
            "~" => (INTS, "'~' on lists needs int elements, found {}"),
            _ => (
                NUMBERS,
                "'**' on lists needs int or float elements, found {}",
            ),
        };
        self.require(Code::WrongKind, elem, allowed, span, message);
    }

    /// Reports that `found` should have been `expected`, as [`Inference::expect`] does.
    fn mismatch(&mut self, expected: &Ty, found: &Ty, span: Span) {
        let message = format!(
            "expected {}, found {}",
            self.show(expected),
            self.show(found)
        );
        self.error(Code::Mismatch, span, message);
    }

    fn require(
        &mut self,
        code: Code,
        ty: Ty,
        allowed: &'static [Kind],
        span: Span,
        message: &'static str,
    ) {
        self.constraints.push(Constraint {
            code,
            ty,
            allowed,
            span,
            message,
            ord: false,
        });
    }

    /// Requires the value of type `ty` at `span` to be one that the format spec `spec` can
    /// write: an int for an int's type such as `x`, a number for a float's type such as `.2f`
    /// (an int is converted), a str for `s`, a number for a sign, `#`, `=`, or grouping, and a
    /// float or str for a precision with no type. A spec that only pads takes any value.
    fn require_spec(&mut self, ty: Ty, spec: &FormatSpec, span: Span) {
        if let Some(presentation) = spec.ty {
            let (allowed, message): (&'static [Kind], &'static str) = match presentation {
                Presentation::Decimal => (&[Kind::Int], "format type 'd' needs an int, found {}"),
                Presentation::Binary => (&[Kind::Int], "format type 'b' needs an int, found {}"),
                Presentation::Octal => (&[Kind::Int], "format type 'o' needs an int, found {}"),
                Presentation::Hex { upper: false } => {
                    (&[Kind::Int], "format type 'x' needs an int, found {}")
                }
                Presentation::Hex { upper: true } => {
                    (&[Kind::Int], "format type 'X' needs an int, found {}")
                }
                Presentation::Fixed { upper: false } => (
                    FLOAT_FIRST,
                    "format type 'f' needs an int or float, found {}",
                ),
                Presentation::Fixed { upper: true } => (
                    FLOAT_FIRST,
                    "format type 'F' needs an int or float, found {}",
                ),
                Presentation::Exponent { upper: false } => (
                    FLOAT_FIRST,
                    "format type 'e' needs an int or float, found {}",
                ),
                Presentation::Exponent { upper: true } => (
                    FLOAT_FIRST,
                    "format type 'E' needs an int or float, found {}",
                ),
                Presentation::General { upper: false } => (
                    FLOAT_FIRST,
                    "format type 'g' needs an int or float, found {}",
                ),
                Presentation::General { upper: true } => (
                    FLOAT_FIRST,
                    "format type 'G' needs an int or float, found {}",
                ),
                Presentation::Percent => (
                    FLOAT_FIRST,
                    "format type '%' needs an int or float, found {}",
                ),
                Presentation::Str => (&[Kind::Str], "format type 's' needs a str, found {}"),
            };
            self.require(Code::FormatSpec, ty, allowed, span, message);
            return;
        }
        if spec.needs_number() {
            self.require(
                Code::FormatSpec,
                ty.clone(),
                NUMERIC,
                span,
                "a sign, '#', '=', or grouping in a format spec needs an int or float, found {}",
            );
        }
        if spec.precision.is_some() {
            self.require(
                Code::FormatSpec,
                ty,
                &[Kind::Float, Kind::Str],
                span,
                "a precision in a format spec with no type needs a float or str, found {}",
            );
        }
    }

    /// Requires `ty` to be ordered, as `<` and `sort` need: `int`, `float`, `str`, or a type
    /// that implements `ord`.
    fn require_ordered(&mut self, ty: Ty, span: Span, message: &'static str) {
        self.constraints.push(Constraint {
            code: Code::Unordered,
            ty,
            allowed: ORDERED,
            span,
            message,
            ord: true,
        });
    }

    /// Requires `ty` to be `bool`, as conditions and the operands of `not`, `and`, and `or` must
    /// be, so `if 1 or 0:` is an error while `if n != 0:` is fine.
    fn require_condition(&mut self, ty: Ty, span: Span) {
        self.require(
            Code::Condition,
            ty,
            &[Kind::Bool],
            span,
            "a condition must be bool, found {}",
        );
    }

    ////////////////////////////////////////////////////////////////
    // declarations
    ////////////////////////////////////////////////////////////////

    fn check_module(&mut self, body: &[Stmt]) {
        // structs, enums, functions, and globals are visible everywhere, so declare them all
        // first, types before the signatures that name them
        self.declare_types(body);
        self.declare_traits(body);
        self.declare_methods(body);
        self.find_changing_methods(body);
        // lambdas last, since one in generic code shares its enclosing function's type
        // parameters
        for lambdas in [false, true] {
            for stmt in body {
                if let StmtKind::FunctionDef {
                    name,
                    name_span,
                    type_params,
                    args,
                    returns,
                    body,
                    ..
                } = &stmt.kind
                    && is_lambda(name) == lambdas
                {
                    self.declare_function(name, *name_span, type_params, args, returns.as_ref());
                    self.function_spans.entry(name.clone()).or_insert(stmt.span);
                    if lambdas {
                        let lambda = (args.clone(), body.clone(), *name_span);
                        self.lambdas.insert(name.clone(), lambda);
                    }
                }
            }
        }
        self.declare_constants(body);
        self.check_trait_types();
        let mut assigned = vec![];
        collect_assigned(body, &mut assigned);
        for (name, span) in assigned {
            if !self.globals.contains_key(&name)
                && !self.constants.contains_key(&name)
                && !self.functions.contains_key(&name)
                && !self.value_enum(&name)
                && !self.value_struct(&name)
                && !is_reserved(&name)
            {
                let ty = self.fresh();
                let symbol = self.add_symbol(&name, SymbolKind::Global, span, ty);
                self.globals.insert(name, symbol);
            }
        }
        self.check_constants();

        self.start_bodies();
        for stmt in body {
            self.check_stmt(stmt);
        }
        // one in code that was not checked, such as a nested function's, is checked alone
        let mut unchecked: Vec<String> = self.lambdas.keys().cloned().collect();
        unchecked.sort();
        self.pending_lambdas.extend(unchecked);
        self.check_lambdas_from(0);

        // top-level code must assign globals before reading them
        let globals = self.globals.keys().cloned().collect();
        AssignmentCheck::new(globals, &mut self.diagnostics).block(body, Some(HashSet::new()));
        let methods = body.iter().flat_map(|stmt| match &stmt.kind {
            StmtKind::ImplDef { methods, .. } => methods.as_slice(),
            _ => &[],
        });
        for stmt in body.iter().chain(methods) {
            if let StmtKind::FunctionDef { args, body, .. } = &stmt.kind
                && !self.skipped.contains(&stmt.span.file)
            {
                let params: HashSet<String> = args.args.iter().map(|a| a.arg.clone()).collect();
                let mut locals = params.clone();
                let mut assigned = vec![];
                collect_assigned(body, &mut assigned);
                locals.extend(assigned.into_iter().map(|(name, _)| name));
                AssignmentCheck::new(locals, &mut self.diagnostics).block(body, Some(params));
            }
        }
        self.check_tests(body);
    }

    /// Declares every constant of the top level `body`, with a type its value settles in
    /// [`Self::check_constants`], so code anywhere can read one before or after its line.
    fn declare_constants(&mut self, body: &[Stmt]) {
        for stmt in body {
            let StmtKind::ConstDef {
                name,
                name_span,
                value,
                ..
            } = &stmt.kind
            else {
                continue;
            };
            let taken = self.constants.contains_key(name)
                || self.functions.contains_key(name)
                || self.enums.contains_key(name)
                || self.structs.contains_key(name)
                || self.traits.contains_key(name);
            if taken {
                self.error(
                    Code::Duplicate,
                    *name_span,
                    format!("'{name}' is already defined"),
                );
                continue;
            }
            if is_reserved(name) {
                self.error(
                    Code::Reserved,
                    *name_span,
                    format!("'{name}' is a builtin, so a constant cannot take its name"),
                );
                continue;
            }
            let ty = self.fresh();
            let symbol = self.add_symbol(name, SymbolKind::Constant, *name_span, ty);
            self.constants.insert(name.clone(), symbol);
            self.constant_values.push((name.clone(), (**value).clone()));
        }
    }

    /// Infers each constant's type from its value, once every function is declared, so a call in
    /// one is reported as a call rather than an unknown name.
    fn check_constants(&mut self) {
        for (name, value) in self.constant_values.clone() {
            let found = self.infer(&value);
            let ty = self.symbol_types[self.constants[&name]].clone();
            self.expect(&ty, &found, value.span);
        }
    }

    /// Works out every constant's value, in the order each needs the others, reporting a value
    /// that is not constant, an operation that fails, and a constant defined in terms of itself.
    /// A constant whose value has a type error is left out silently.
    fn evaluate_constants(&mut self) -> HashMap<String, ConstValue> {
        let values = std::mem::take(&mut self.constant_values);
        let index: HashMap<&str, usize> = values
            .iter()
            .enumerate()
            .map(|(i, (name, _))| (name.as_str(), i))
            .collect();
        let has_error = |span: Span, diagnostics: &[Diagnostic]| {
            diagnostics.iter().any(|d| {
                d.severity == Severity::Error
                    && d.span.file == span.file
                    && d.span.start >= span.start
                    && d.span.end <= span.end
            })
        };
        let mut states: Vec<Option<Option<Result<ConstValue, ()>>>> = values
            .iter()
            .map(|(_, value)| has_error(value.span, &self.diagnostics).then_some(Some(Err(()))))
            .collect();
        let mut errors = vec![];
        for i in 0..values.len() {
            let _ = constant_value(i, &values, &index, &mut states, &mut errors);
        }
        self.diagnostics.extend(errors);
        values
            .into_iter()
            .zip(states)
            .filter_map(|((name, _), state)| match state {
                Some(Some(Ok(value))) => Some((name, value)),
                _ => None,
            })
            .collect()
    }

    /// Reports each test of the top level `body` that may read a global, itself or through a
    /// function it calls, since `stone test` runs a test without the top-level code that would
    /// assign it.
    ///
    /// For example, after `LIMIT = 10`, `test "limit": assert LIMIT == 10` is an error, and so is
    /// a test calling a function that reads `LIMIT`.
    fn check_tests(&mut self, body: &[Stmt]) {
        let tests: Vec<(&str, Span)> = body
            .iter()
            .filter_map(|stmt| match &stmt.kind {
                StmtKind::FunctionDef {
                    name, name_span, ..
                } if is_test(name) => Some((name.as_str(), *name_span)),
                _ => None,
            })
            .collect();
        if tests.is_empty() || self.globals.is_empty() {
            return;
        }
        let globals: HashSet<String> = self.globals.keys().cloned().collect();
        let reads = crate::last_use::global_reads(body, &globals);
        for (name, span) in tests {
            let Some(global) = reads.get(name).and_then(|read| read.iter().min()) else {
                continue;
            };
            let through = match reads.read_by(name, global) {
                Some(Some(function)) => format!(" (through '{function}')"),
                _ => String::new(),
            };
            self.error(
                Code::TestGlobal,
                span,
                format!(
                    "this test reads the global '{global}'{through}, but stone test runs no \
                     top-level code"
                ),
            );
        }
    }

    /// Declares a function with the types its signature writes, so calls anywhere in the program
    /// are checked against them.
    ///
    /// For example, `fn half(x: float) -> float:` declares `half` as `fn(float) -> float`. A
    /// parameter without a type gets an unknown one, so checking goes on, and is reported in
    /// `finish`; a function without `->` returns no value.
    fn declare_function(
        &mut self,
        name: &str,
        name_span: Span,
        type_params: &[TypeParam],
        args: &Arguments,
        returns: Option<&TypeExpr>,
    ) {
        if self.functions.contains_key(name) {
            self.error(
                Code::Duplicate,
                name_span,
                format!("function '{name}' is already defined"),
            );
            return;
        }
        if is_reserved(name) {
            self.error(
                Code::Reserved,
                name_span,
                format!("cannot redefine builtin '{name}'"),
            );
            return;
        }
        if self.value_enum(name) {
            self.error(
                Code::Duplicate,
                name_span,
                format!("'{name}' is already defined as an enum"),
            );
            return;
        }
        if self.structs.contains_key(name) {
            self.error(
                Code::Duplicate,
                name_span,
                format!("'{name}' is already defined as a struct"),
            );
            return;
        }
        // a trait's name appears only in bounds and `impl` blocks, so a function may share a
        // prelude trait's, as `fn add(a: int, b: int) -> int` does
        if let Some(info) = self.traits.get(name)
            && self.symbols[info.symbol].span.file != FileId::PRELUDE
        {
            self.error(
                Code::Duplicate,
                name_span,
                format!("'{name}' is already defined as a trait"),
            );
            return;
        }
        self.scope_params.clear();
        let lambda = is_lambda(name);
        // a lambda in generic code is generic over its enclosing function's type parameters,
        // which its written types may name
        let type_params = match self.enclosing_function(name_span).filter(|_| lambda) {
            Some(enclosing) => {
                let params = self.functions[&enclosing].type_params.clone();
                for &p in &params {
                    self.scope_params
                        .insert(self.type_params[p].name.clone(), p);
                }
                params
            }
            None => self.declare_type_params(name, type_params, true),
        };
        let untyped = self.untyped_params.len();
        let (params, mut ret) = self.signature(args, returns, None);
        if lambda {
            // a lambda's types are inferred where it is used
            self.untyped_params.truncate(untyped);
            ret = self.fresh();
        }
        self.scope_params.clear();
        // the symbol's type is rebuilt from `params` and `ret` in `finish`
        let symbol = self.add_symbol(name, SymbolKind::Function, name_span, Ty::Unit);
        let (param_spans, ret_span) = written_spans(args, returns);
        self.functions.insert(
            name.to_string(),
            FunctionInfo {
                symbol,
                type_params,
                params,
                ret,
                ret_written: returns.is_some() || lambda,
                captures: args.captures,
                name_span,
                param_spans,
                ret_span,
            },
        );
    }

    /// Returns the function, not a lambda, whose definition holds the code at `span`, such as
    /// a lambda written in it, if it is declared.
    fn enclosing_function(&self, span: Span) -> Option<String> {
        self.function_spans
            .iter()
            .filter(|(name, def)| !is_lambda(name) && def.encloses(span))
            .map(|(name, _)| name)
            .find(|name| self.functions.contains_key(*name))
            .cloned()
    }

    /// Declares the type parameters of `owner`, a generic function, struct, or enum, adding them
    /// to [`Inference::scope_params`] for the types it writes, and returns their indexes into
    /// [`Inference::type_params`]. A name that is already a type, or already a type parameter in
    /// scope, is reported and left out.
    ///
    /// For example, `[T]` in `fn first[T](xs: list[T]) -> T:` declares one parameter `T`. Only
    /// a function's parameters may have bounds (`bounded`), each of which must be a trait.
    fn declare_type_params(
        &mut self,
        owner: &str,
        params: &[TypeParam],
        bounded: bool,
    ) -> Vec<usize> {
        let mut declared = vec![];
        for param in params {
            let name = &param.name;
            // the prelude's parameters cannot clash with a program's types, which it never sees
            if param.span.file != FileId::PRELUDE
                && (BUILTIN_TYPES.contains(&name.as_str())
                    || name == "map"
                    || ((self.enums.contains_key(name) || self.structs.contains_key(name))
                        && visible_type(name, param.span.file)))
            {
                self.error(
                    Code::Duplicate,
                    param.span,
                    format!("'{name}' is already a type"),
                );
                continue;
            }
            if let Some(&outer) = self.scope_params.get(name) {
                // a method's own parameters come after its struct's
                let outer = &self.symbols[self.type_params[outer].symbol].scope;
                let message = match outer.as_deref() {
                    Some(outer) if outer != owner => format!(
                        "'{name}' is already a type parameter of '{}'",
                        struct_display(outer)
                    ),
                    _ => format!("'{owner}' already has a type parameter '{name}'"),
                };
                self.error(Code::Duplicate, param.span, message);
                continue;
            }
            let symbol = self.add_symbol(name, SymbolKind::TypeParam, param.span, Ty::Unit);
            self.symbols[symbol].scope = Some(owner.to_string());
            self.type_params.push(TypeParamInfo {
                name: name.clone(),
                symbol,
                bounds: vec![],
            });
            let index = self.type_params.len() - 1;
            self.symbol_types[symbol] = Ty::Param(index);
            self.scope_params.insert(name.clone(), index);
            declared.push((index, param));
        }
        // once every parameter is in scope, since a bound's arguments may name any of them
        for &(index, param) in &declared {
            self.type_params[index].bounds = self.bounds(&param.bounds, bounded);
        }
        declared.into_iter().map(|(index, _)| index).collect()
    }

    /// Returns the traits `bounds` name, with their type arguments, reporting any that is no
    /// trait, and every one unless they bound a function's type parameter (`bounded`).
    fn bounds(&mut self, bounds: &[TraitName], bounded: bool) -> Vec<TraitBound> {
        let mut traits = vec![];
        for bound in bounds {
            let name = &bound.name;
            let short = struct_display(name);
            if !bounded {
                self.error(
                    Code::TypeParameter,
                    bound.span,
                    "only a function's type parameters can have bounds for now",
                );
                continue;
            }
            let visible = visible_type(name, bound.span.file);
            match self.traits.get(name).filter(|_| visible) {
                Some(info) => {
                    self.add_reference(bound.span, info.symbol);
                    let Some(args) = self.trait_args(bound) else {
                        continue;
                    };
                    let bound = TraitBound {
                        name: name.clone(),
                        args,
                    };
                    if !traits.contains(&bound) {
                        traits.push(bound);
                    }
                }
                None if visible && self.structs.contains_key(name) => {
                    self.error(
                        Code::Undefined,
                        bound.span,
                        format!("'{short}' is a struct, not a trait"),
                    );
                }
                None if visible && self.enums.contains_key(name) => {
                    self.error(
                        Code::Undefined,
                        bound.span,
                        format!("'{short}' is an enum, not a trait"),
                    );
                }
                None => self.error(
                    Code::Undefined,
                    bound.span,
                    format!("there is no trait '{short}'"),
                ),
            }
        }
        traits
    }

    /// Returns the types `name`, a trait's, gives its type parameters, or `None` after
    /// reporting that it gives a different number of them than the trait has.
    ///
    /// For example, `from[int]` gives `[int]`, and `from` alone is an error.
    fn trait_args(&mut self, name: &TraitName) -> Option<Vec<Ty>> {
        let count = self.traits.get(&name.name)?.params.len();
        if name.args.len() != count {
            let short = struct_display(&name.name);
            let message = match count {
                0 => format!("'{short}' takes no type arguments"),
                _ => format!(
                    "'{short}' takes {count} type argument{}, as in '{short}[{}]'",
                    if count == 1 { "" } else { "s" },
                    vec!["int"; count].join(", ")
                ),
            };
            self.error(Code::Arity, name.span, message);
            return None;
        }
        Some(name.args.iter().map(|arg| self.written(arg)).collect())
    }

    /// Returns how `name`, a trait, is written with the type arguments `args`, such as
    /// `add[int]`, or its name alone for a trait without type parameters.
    fn trait_text(&self, name: &str, args: &[Ty]) -> String {
        let short = struct_display(name);
        match args {
            [] => short.to_string(),
            _ => {
                let args: Vec<String> = args.iter().map(|a| self.show(a)).collect();
                format!("{short}[{}]", args.join(", "))
            }
        }
    }

    /// Returns `ty` with each of the type parameters `params` replaced by the type at the same
    /// position of `args`.
    ///
    /// For example, substituting `int` for `T` in `list[T]` gives `list[int]`.
    fn substitute(ty: &Ty, params: &[usize], args: &[Ty]) -> Ty {
        let each = |tys: &[Ty]| {
            tys.iter()
                .map(|t| Self::substitute(t, params, args))
                .collect()
        };
        match ty {
            Ty::Param(p) => match params.iter().position(|q| q == p) {
                Some(i) => args.get(i).cloned().unwrap_or_else(|| ty.clone()),
                None => ty.clone(),
            },
            Ty::List(elem) => Ty::List(Box::new(Self::substitute(elem, params, args))),
            Ty::Map(key, value) => Ty::Map(
                Box::new(Self::substitute(key, params, args)),
                Box::new(Self::substitute(value, params, args)),
            ),
            Ty::Tuple(fields) => Ty::Tuple(each(fields)),
            Ty::Enum(name, fields) => Ty::Enum(name.clone(), each(fields)),
            Ty::Struct(name, fields) => Ty::Struct(name.clone(), each(fields)),
            Ty::Fn(takes, ret) => {
                Ty::Fn(each(takes), Box::new(Self::substitute(ret, params, args)))
            }
            other => other.clone(),
        }
    }

    /// Returns the parameter types and result type of the function `function` for the call at
    /// `call`, with its type parameters, if it is generic or a method of a generic struct,
    /// filled in by `type_args`, which the call records for lowering.
    ///
    /// For example, `first` of `fn first[T](xs: list[T]) -> T:` with `str` for `T` takes a
    /// `list[str]` and gives a `str`.
    fn instantiate(&mut self, call: Span, function: &str, type_args: Vec<Ty>) -> (Vec<Ty>, Ty) {
        let type_args = self.complete_type_args(function, type_args);
        let info = &self.functions[function];
        let (params, ret) = (info.params.clone(), info.ret.clone());
        let type_params = info.type_params.clone();
        if type_params.is_empty() {
            return (params, ret);
        }
        // no type parameter stands for the value a set's entries hold
        for arg in &type_args {
            self.bound_present(arg);
        }
        let params = params
            .iter()
            .map(|p| Self::substitute(p, &type_params, &type_args))
            .collect();
        let ret = Self::substitute(&ret, &type_params, &type_args);
        self.instances.push(PendingInstance {
            span: call,
            caller: self.function.as_ref().map(|f| f.name.clone()),
            function: function.to_string(),
            args: type_args,
        });
        (params, ret)
    }

    /// Returns `type_args`, the leading type arguments of a call of `function` (a method's
    /// struct's, or a trait method's `Self` and trait arguments), with a fresh variable for each
    /// of its type parameters after them, the method's own, which its arguments decide.
    ///
    /// For example, `map` of `impl Box: fn map[U](self, f: fn(T) -> U) -> Box[U]` called on a
    /// `Box[int]` gets `[int, ?1]`.
    fn complete_type_args(&mut self, function: &str, mut type_args: Vec<Ty>) -> Vec<Ty> {
        let count = self
            .functions
            .get(function)
            .map_or(0, |info| info.type_params.len());
        while type_args.len() < count {
            let fresh = self.fresh();
            self.bound_present(&fresh);
            type_args.push(fresh);
        }
        type_args
    }

    /// Returns `candidates` with their type arguments completed by
    /// [`Inference::complete_type_args`].
    fn complete_candidates(&mut self, mut candidates: Vec<Candidate>) -> Vec<Candidate> {
        for candidate in &mut candidates {
            let args = std::mem::take(&mut candidate.type_args);
            candidate.type_args = self.complete_type_args(&candidate.function, args);
        }
        candidates
    }

    /// Returns the parameter types and return type a signature writes. In a function of the
    /// `impl` block of a struct of type `this`, a first parameter `self` is that struct.
    ///
    /// For example, `(x: float) -> float` gives `[float]` and `float`. A parameter without a type
    /// gets an unknown one, so checking goes on, and is reported in `finish`.
    fn signature(
        &mut self,
        args: &Arguments,
        returns: Option<&TypeExpr>,
        this: Option<&Ty>,
    ) -> (Vec<Ty>, Ty) {
        let mut params = vec![];
        for (i, arg) in args.args.iter().enumerate() {
            let ty = match (&arg.annotation, this) {
                (annotation, Some(this)) if arg.arg == "self" && i == 0 => {
                    if annotation.is_some() {
                        let name = match this {
                            Ty::Struct(name, _) => struct_display(name).to_string(),
                            _ => String::new(),
                        };
                        self.error(
                            Code::SelfParam,
                            arg.span,
                            format!(
                                "'self' needs no type, since it is the '{name}' the method is \
                                 called on"
                            ),
                        );
                    }
                    this.clone()
                }
                // a lambda's copy of a method's `self`
                (None, _) if i < args.captures => self.fresh(),
                (annotation, _) if arg.arg == "self" => {
                    self.error(
                        Code::SelfParam,
                        arg.span,
                        "'self' can only be the first parameter of a method",
                    );
                    match annotation {
                        Some(annotation) => self.written(annotation),
                        None => self.fresh(),
                    }
                }
                (Some(annotation), _) => self.written(annotation),
                (None, _) => {
                    let ty = self.fresh();
                    self.untyped_params
                        .push((arg.arg.clone(), arg.span, ty.clone()));
                    ty
                }
            };
            params.push(ty);
        }
        let ret = returns.map_or(Ty::Unit, |returns| self.written(returns));
        let written = args.args.iter().filter_map(|arg| arg.annotation.as_ref());
        for annotation in written.chain(returns) {
            self.check_written_width(annotation);
        }
        (params, ret)
    }

    /// Declares the functions of every `impl` block at the top level of `body`, each under its
    /// struct's name, a dot, and its own name, so calls anywhere in the program are checked
    /// against them.
    ///
    /// For example, `impl Point:` holding `fn norm(self) -> float:` declares `Point.norm` as
    /// `fn(Point) -> float`, called as `p.norm()`. An `impl` block of a trait declares its
    /// functions the same way, checks them against the trait's, and gives the type the trait's
    /// default methods it does not define.
    fn declare_methods(&mut self, body: &[Stmt]) {
        // every block's own functions first, so a default never takes the name of one
        let mut implemented = vec![];
        for stmt in body {
            let StmtKind::ImplDef {
                name: owner,
                name_span,
                trait_name,
                methods,
            } = &stmt.kind
            else {
                continue;
            };
            self.impl_spans.insert(stmt.span);
            // the linker reports an impl block for anything but a struct of its file, or a
            // builtin type in a trait's
            let Some(this) = self.impl_type(owner, trait_name.is_some()) else {
                continue;
            };
            let trait_ = match trait_name {
                Some(trait_name) => match self.impl_trait(owner, *name_span, trait_name) {
                    Some(trait_) => Some(trait_),
                    None => continue,
                },
                None => None,
            };
            let mut declared = HashMap::new();
            for method in methods {
                let implemented = trait_
                    .as_ref()
                    .map(|(t, args)| (t.as_str(), args.as_slice()));
                if let Some(key) = self.declare_method(owner, &this, method, implemented) {
                    declared.insert(key.clone(), format!("{owner}.{key}"));
                }
            }
            if let Some((trait_, args)) = trait_ {
                let suffix = self.method_suffix(&args);
                self.report_missing_methods(owner, *name_span, (&trait_, &args), &declared);
                implemented.push((trait_, args, suffix, owner.clone(), *name_span, declared));
            }
        }
        for (trait_, args, suffix, owner, span, mut declared) in implemented {
            let defaults: Vec<(String, usize)> = self.traits[&trait_]
                .methods
                .iter()
                .filter(|m| m.has_body && !declared.contains_key(&format!("{}{suffix}", m.name)))
                .map(|m| (m.name.clone(), m.symbol))
                .collect();
            for (name, symbol) in defaults {
                let key = format!("{name}{suffix}");
                if self
                    .struct_methods
                    .get(&owner)
                    .is_some_and(|methods| methods.contains_key(&key))
                    || (suffix.is_empty() && self.has_struct_method(&owner, &name))
                    || self.struct_field_ty(&owner, &name).is_some()
                {
                    self.error(
                        Code::Duplicate,
                        span,
                        format!(
                            "'{}' already has a method or field '{name}', so it cannot get the \
                             default of '{}'",
                            struct_display(&owner),
                            struct_display(&trait_)
                        ),
                    );
                    continue;
                }
                let function = format!("{trait_}.{name}");
                self.struct_methods
                    .entry(owner.clone())
                    .or_default()
                    .insert(
                        key.clone(),
                        MethodInfo {
                            name,
                            trait_: Some(trait_.clone()),
                            trait_args: args.clone(),
                            symbol,
                            has_self: true,
                            changes: false,
                            function: function.clone(),
                            default: true,
                        },
                    );
                declared.insert(key, function);
            }
            self.impls
                .entry((trait_, owner))
                .or_default()
                .extend(declared);
        }
    }

    /// Returns what follows a method's name in its key, and its function's linked name, for a
    /// method of an `impl` block of a generic trait with the type arguments `args`: `..` and
    /// the arguments as labels write types, or nothing for a trait without type parameters.
    ///
    /// For example, `impl add[int] for V:` gives `..int`, so its `add` is `V.add..int`.
    fn method_suffix(&self, args: &[Ty]) -> String {
        match args {
            [] => String::new(),
            _ => {
                let args: Vec<String> = args.iter().map(|a| self.mangle(a)).collect();
                format!("..{}", args.join("_"))
            }
        }
    }

    /// Returns `ty` as a label writes it, as lowering names the copies of generic functions.
    ///
    /// For example, `list[int]` is `list_int`, and `Pair[int, str]` is `Pair.int_str`.
    fn mangle(&self, ty: &Ty) -> String {
        let all = |tys: &[Ty]| tys.iter().map(|t| self.mangle(t)).collect::<Vec<_>>();
        match self.resolve(ty) {
            Ty::List(elem) => format!("list_{}", self.mangle(&elem)),
            Ty::Map(key, value) if is_no_value(&self.resolve(&value)) => {
                format!("set_{}", self.mangle(&key))
            }
            Ty::Map(key, value) => format!("map_{}_{}", self.mangle(&key), self.mangle(&value)),
            Ty::Tuple(fields) => format!("tuple{}_{}", fields.len(), all(&fields).join("_")),
            Ty::Enum(name, args) | Ty::Struct(name, args) if args.is_empty() => name,
            Ty::Enum(name, args) | Ty::Struct(name, args) => {
                format!("{name}.{}", all(&args).join("_"))
            }
            Ty::Fn(params, ret) => {
                let ret = match *ret {
                    Ty::Unit => "unit".to_string(),
                    ret => self.mangle(&ret),
                };
                format!("fn{}_{}_{ret}", params.len(), all(&params).join("_"))
            }
            Ty::Param(p) => self.type_params[p].name.clone(),
            other => self.show(&other),
        }
    }

    /// Returns whether the struct or builtin type `owner` has a method `name`, its own or, for
    /// a generic trait, of any of its `impl` blocks.
    fn has_struct_method(&self, owner: &str, name: &str) -> bool {
        self.struct_methods
            .get(owner)
            .is_some_and(|methods| methods.values().any(|m| m.name == name))
    }

    /// Returns a method `name` of `owner`: its own, or one of a generic trait's `impl` blocks,
    /// all of which agree on whether they change `self`.
    fn struct_method(&self, owner: &str, name: &str) -> Option<&MethodInfo> {
        let methods = self.struct_methods.get(owner)?;
        methods
            .get(name)
            .or_else(|| methods.values().find(|m| m.name == name))
    }

    /// Returns the type `Self` is in an `impl` block for `owner`: the struct with its type
    /// parameters as its type arguments, or a builtin type, which only a trait's block may be
    /// for. Returns `None` for anything else, which the linker reported.
    fn impl_type(&self, owner: &str, of_trait: bool) -> Option<Ty> {
        if self.structs.contains_key(owner) {
            return Some(self.own_type(owner));
        }
        if !of_trait {
            return None;
        }
        builtin_key_type(owner)
    }

    /// Finds the trait an `impl` block for `owner` names, and the type arguments it gives a
    /// generic one, reporting a name that is no trait and a second block implementing the same
    /// trait for the same type with arguments that may be the same.
    fn impl_trait(
        &mut self,
        owner: &str,
        owner_span: Span,
        trait_name: &TraitName,
    ) -> Option<(String, Vec<Ty>)> {
        let name = &trait_name.name;
        let visible = visible_type(name, trait_name.span.file);
        let Some(info) = self.traits.get(name).filter(|_| visible) else {
            let short = struct_display(name);
            let message = if visible && self.structs.contains_key(name) {
                format!("'{short}' is a struct, not a trait")
            } else if visible && self.enums.contains_key(name) {
                format!("'{short}' is an enum, not a trait")
            } else {
                format!("there is no trait '{short}'")
            };
            self.error(Code::Undefined, trait_name.span, message);
            return None;
        };
        self.add_reference(trait_name.span, info.symbol);
        if (name == EQ || name == ORD || name == DISPLAY) && !self.structs.contains_key(owner) {
            self.error(
                Code::ImplNotAllowed,
                owner_span,
                format!("{owner} already implements '{name}'"),
            );
            return None;
        }
        if OPERATOR_TRAITS.contains(&name.as_str()) && !self.structs.contains_key(owner) {
            self.error(
                Code::ImplNotAllowed,
                owner_span,
                format!("{owner}'s operators are builtin, so it cannot implement '{name}'"),
            );
            return None;
        }
        // the arguments may name the struct's type parameters
        self.scope_params = self
            .structs
            .get(owner)
            .map(|info| info.type_params.clone())
            .unwrap_or_default()
            .into_iter()
            .map(|p| (self.type_params[p].name.clone(), p))
            .collect();
        let args = self.trait_args(trait_name);
        self.scope_params.clear();
        let args = args?;
        if let Some(message) = self.conversion_conflict(owner, name, &args) {
            self.error(Code::ImplNotAllowed, owner_span, message);
            return None;
        }
        // linking leaves a builtin type's conversions to this check, which needs a struct of
        // the block's own file among the trait's arguments
        if [FROM, TRY_FROM].contains(&name.as_str())
            && builtin_key_type(owner).is_some()
            && !args
                .iter()
                .any(|arg| self.names_struct_of(arg, owner_span.file))
        {
            self.error(
                Code::ImplNotAllowed,
                owner_span,
                format!(
                    "an impl of '{name}' for {owner} needs a struct of this file among its type \
                     arguments, as in 'impl {name}[Celsius] for {owner}:'"
                ),
            );
            return None;
        }
        let key = (name.clone(), owner.to_string());
        let earlier = self.impl_args.get(&key).cloned().unwrap_or_default();
        if let Some(other) = earlier.iter().find(|other| self.args_overlap(other, &args)) {
            let short = struct_display(owner);
            let text = self.trait_text(name, other);
            let message = match *other == args {
                true => format!("'{short}' already implements '{text}'"),
                false => format!(
                    "'{short}' already implements '{text}', which overlaps '{}'",
                    self.trait_text(name, &args)
                ),
            };
            self.error(Code::ImplNotAllowed, owner_span, message);
            return None;
        }
        self.impl_args.entry(key).or_default().push(args.clone());
        Some((name.clone(), args))
    }

    /// Returns whether `ty` names, anywhere in it, a struct defined in `file`.
    fn names_struct_of(&self, ty: &Ty, file: FileId) -> bool {
        let all = |tys: &[Ty]| tys.iter().any(|t| self.names_struct_of(t, file));
        match self.shallow(ty) {
            Ty::Struct(name, args) => {
                self.structs
                    .get(&name)
                    .is_some_and(|info| self.symbols[info.symbol].span.file == file)
                    || all(&args)
            }
            Ty::List(elem) => self.names_struct_of(&elem, file),
            Ty::Map(key, value) => {
                self.names_struct_of(&key, file) || self.names_struct_of(&value, file)
            }
            Ty::Tuple(tys) | Ty::Enum(_, tys) => all(&tys),
            Ty::Fn(params, ret) => all(&params) || self.names_struct_of(&ret, file),
            _ => false,
        }
    }

    /// Returns why an `impl` block of `trait_` with the type arguments `args` for `owner`
    /// cannot be, if it is a conversion that `owner` already has: a builtin one, or one of the
    /// other conversion trait for the same type.
    fn conversion_conflict(&self, owner: &str, trait_: &str, args: &[Ty]) -> Option<String> {
        if ![FROM, TRY_FROM].contains(&trait_) {
            return None;
        }
        let [source] = args else {
            return None;
        };
        let target = self.impl_type(owner, true)?;
        let shown = match builtin_key_type(owner) {
            Some(_) => owner.to_string(),
            None => format!("'{}'", struct_display(owner)),
        };
        if target == Ty::Str {
            return Some(format!(
                "every value converts to str through 'display', so implement 'display' for \
                 '{}' instead",
                self.show(source)
            ));
        }
        let source_type = self.finalize(source);
        if let Some(fallible) = builtin_conversion(&self.finalize(&target), &source_type)
            .or_else(|| (target == *source).then_some(false))
        {
            let builtin = if fallible { TRY_FROM } else { FROM };
            return Some(format!(
                "{shown} already implements '{}'",
                self.trait_text(builtin, args)
            ));
        }
        let other = if trait_ == FROM { TRY_FROM } else { FROM };
        let earlier = self
            .impl_args
            .get(&(other.to_string(), owner.to_string()))?;
        earlier
            .iter()
            .find(|e| self.args_overlap(e, args))
            .map(|e| {
                format!(
                    "{shown} already implements '{}', so it cannot implement '{}' too",
                    self.trait_text(other, e),
                    self.trait_text(trait_, args)
                )
            })
    }

    /// Returns whether two `impl` blocks of a generic trait for one type, with the type
    /// arguments `a` and `b`, could be for the same arguments, a type parameter of the struct
    /// standing for any type.
    ///
    /// For example, `add[T]` overlaps `add[int]`, but `add[int]` does not overlap `add[str]`.
    fn args_overlap(&self, a: &[Ty], b: &[Ty]) -> bool {
        a.len() == b.len() && a.iter().zip(b).all(|(a, b)| self.may_match(a, b, true))
    }

    /// Returns whether `a` and `b` could be the same type without solving anything: an
    /// unknown type matches any, and so does a type parameter if `params_match`, as in an
    /// `impl` block's type arguments. Otherwise a type parameter matches only itself.
    ///
    /// For example, `list[?1]` may match `list[int]`, while `int` never matches `str`.
    fn may_match(&self, a: &Ty, b: &Ty, params_match: bool) -> bool {
        let all = |a: &[Ty], b: &[Ty]| {
            a.len() == b.len()
                && a.iter()
                    .zip(b)
                    .all(|(a, b)| self.may_match(a, b, params_match))
        };
        match (self.shallow(a), self.shallow(b)) {
            (Ty::Var(_), _) | (_, Ty::Var(_)) => true,
            (Ty::Param(_), _) | (_, Ty::Param(_)) if params_match => true,
            (Ty::List(a), Ty::List(b)) => self.may_match(&a, &b, params_match),
            (Ty::Map(ak, av), Ty::Map(bk, bv)) => {
                self.may_match(&ak, &bk, params_match) && self.may_match(&av, &bv, params_match)
            }
            (Ty::Tuple(a), Ty::Tuple(b)) => all(&a, &b),
            (Ty::Enum(an, a), Ty::Enum(bn, b)) | (Ty::Struct(an, a), Ty::Struct(bn, b)) => {
                an == bn && all(&a, &b)
            }
            (Ty::Fn(ap, ar), Ty::Fn(bp, br)) => {
                all(&ap, &bp) && self.may_match(&ar, &br, params_match)
            }
            (a, b) => a == b,
        }
    }

    /// Declares `method`, a function of an `impl` block for `owner`, whose `self` is `this`,
    /// returning its key in [`Inference::struct_methods`], or reports why it cannot be
    /// declared. In a block implementing `trait_` with the type arguments `trait_args`, it must
    /// be one of the trait's methods, with the same signature.
    fn declare_method(
        &mut self,
        owner: &str,
        this: &Ty,
        method: &Stmt,
        implemented: Option<(&str, &[Ty])>,
    ) -> Option<String> {
        let trait_ = implemented.map(|(t, _)| t);
        let trait_args = implemented.map_or(vec![], |(_, args)| args.to_vec());
        let StmtKind::FunctionDef {
            name: key,
            name_span,
            type_params,
            args,
            returns,
            ..
        } = &method.kind
        else {
            return None;
        };
        // linking names a generic trait's methods by its arguments, as `add..int`
        let (name, suffix) = match key.split_once("..") {
            Some((name, _)) => (&name.to_string(), &key[name.len()..]),
            None => (key, ""),
        };
        // a generic struct's type parameters are its methods' too
        let struct_params = self
            .structs
            .get(owner)
            .map(|info| info.type_params.clone())
            .unwrap_or_default();
        self.scope_params = struct_params
            .iter()
            .map(|&p| (self.type_params[p].name.clone(), p))
            .collect();
        // and its own follow them, bounded as a function's may be
        let own_params = self.declare_type_params(&format!("{owner}.{key}"), type_params, true);
        let short = struct_display(owner);
        let trait_method =
            trait_.map(|trait_| self.traits[trait_].methods.iter().any(|m| &m.name == name));
        let builtin_trait = match name.as_str() {
            "eq" => Some(EQ),
            "cmp" => Some(ORD),
            "display" => Some(DISPLAY),
            _ => None,
        };
        let error = if let Some(builtin) = builtin_trait
            && trait_.is_none()
        {
            Some((
                Code::TraitSignature,
                format!(
                    "'{name}' is the method of the trait '{builtin}', so it goes in an \
                 'impl {builtin} for {short}:' block"
                ),
            ))
        } else if trait_method == Some(false) {
            let trait_ = struct_display(trait_.unwrap_or_default());
            Some((
                Code::TraitSignature,
                match self.structs.contains_key(owner) {
                    true => format!(
                        "'{name}' is not a method of '{trait_}', so it goes in an 'impl {short}:' block"
                    ),
                    false => format!("'{name}' is not a method of '{trait_}'"),
                },
            ))
        } else if self.struct_methods.get(owner).is_some_and(|methods| {
            // a generic trait's blocks each have the method, but nothing else shares its name
            methods
                .values()
                .any(|m| m.name == *name && (suffix.is_empty() || m.trait_.as_deref() != trait_))
                || methods.contains_key(key)
        }) {
            Some((
                Code::Duplicate,
                format!("'{short}' already has a method '{name}'"),
            ))
        } else if self.struct_field_ty(owner, name).is_some() {
            Some((
                Code::Duplicate,
                format!("'{name}' is a field of '{short}', so a method cannot have its name"),
            ))
        } else if !self.structs.contains_key(owner)
            && METHODS.contains(&name.as_str())
            // a builtin type that can have methods is never a set
            && !SET_METHODS.contains(&name.as_str())
        {
            Some((
                Code::Reserved,
                format!("'{name}' is a builtin method, so a method cannot have its name"),
            ))
        } else {
            None
        };
        if let Some((code, message)) = error {
            self.error(code, *name_span, message);
            self.scope_params.clear();
            return None;
        }
        self.self_type = Some(this.clone());
        let (params, ret) = self.signature(args, returns.as_ref(), Some(this));
        self.self_type = None;
        self.scope_params.clear();
        if let Some(trait_) = trait_ {
            self.check_implemented_signature(
                (trait_, &trait_args),
                name,
                *name_span,
                this,
                (&params, &ret, &own_params),
            );
        }
        let has_self = args.args.first().is_some_and(|arg| arg.arg == "self");
        // the symbol's type is rebuilt from `params` and `ret` in `finish`
        let symbol = self.add_symbol(name, SymbolKind::Method, *name_span, Ty::Unit);
        self.symbols[symbol].scope = Some(owner.to_string());
        let function = format!("{owner}.{key}");
        let (param_spans, ret_span) = written_spans(args, returns.as_ref());
        self.functions.insert(
            function.clone(),
            FunctionInfo {
                symbol,
                type_params: [struct_params, own_params].concat(),
                params,
                ret,
                ret_written: returns.is_some(),
                captures: 0,
                name_span: *name_span,
                param_spans,
                ret_span,
            },
        );
        self.function_spans.insert(function.clone(), method.span);
        if !suffix.is_empty() {
            self.method_functions.insert(symbol, function.clone());
        }
        self.struct_methods
            .entry(owner.to_string())
            .or_default()
            .insert(
                key.to_string(),
                MethodInfo {
                    name: name.clone(),
                    trait_: trait_.map(str::to_string),
                    trait_args,
                    symbol,
                    has_self,
                    changes: false,
                    function,
                    default: false,
                },
            );
        Some(key.to_string())
    }

    /// Reports a function of an `impl` block of `trait_` whose signature differs from the
    /// trait's method of the same name, with `this` for `Self`.
    fn check_implemented_signature(
        &mut self,
        (trait_, trait_args): (&str, &[Ty]),
        name: &str,
        name_span: Span,
        this: &Ty,
        (params, ret, own): (&[Ty], &Ty, &[usize]),
    ) {
        let info = &self.functions[&format!("{trait_}.{name}")];
        let (expected, expected_ret) = (info.params.clone(), info.ret.clone());
        let mut type_params = vec![self.traits[trait_].self_param];
        type_params.extend(&self.traits[trait_].params);
        // the trait method's own type parameters, which the impl's stand for in turn
        let trait_own = info.type_params[type_params.len()..].to_vec();
        let mut type_args = vec![this.clone()];
        type_args.extend(trait_args.iter().cloned());
        let same_count = trait_own.len() == own.len();
        if same_count {
            type_params.extend(&trait_own);
            type_args.extend(own.iter().map(|&p| Ty::Param(p)));
        }
        let fill = |ty: &Ty| Self::substitute(ty, &type_params, &type_args);
        let same = |a: &Ty, b: &Ty| a == b || matches!(b, Ty::Var(_));
        let same_bounds = trait_own.iter().zip(own).all(|(&t, &i)| {
            let filled = |bound: &TraitBound| TraitBound {
                name: bound.name.clone(),
                args: bound.args.iter().map(fill).collect(),
            };
            let expected: Vec<TraitBound> = self.type_params[t].bounds.iter().map(filled).collect();
            let written = &self.type_params[i].bounds;
            expected.len() == written.len() && expected.iter().all(|b| written.contains(b))
        });
        let matches = same_count
            && same_bounds
            && expected.len() == params.len()
            && expected.iter().zip(params).all(|(e, p)| same(&fill(e), p))
            && same(&fill(&expected_ret), ret);
        if matches {
            return;
        }
        // the trait's bounds, under the impl's names when it has as many parameters
        let names: Vec<String> = match same_count {
            true => own
                .iter()
                .map(|&p| self.type_params[p].name.clone())
                .collect(),
            false => trait_own
                .iter()
                .map(|&p| self.type_params[p].name.clone())
                .collect(),
        };
        let bounds: Vec<Vec<TraitBound>> = trait_own
            .iter()
            .map(|&t| {
                let bounds = &self.type_params[t].bounds;
                let filled = |b: &TraitBound| TraitBound {
                    name: b.name.clone(),
                    args: b.args.iter().map(fill).collect(),
                };
                bounds.iter().map(filled).collect()
            })
            .collect();
        let own_text = self.type_params_text(&names, &bounds);
        let has_self = self.traits[trait_]
            .methods
            .iter()
            .any(|m| m.name == name && m.has_self);
        let rendered: Vec<String> = expected
            .iter()
            .enumerate()
            .map(|(i, ty)| match i {
                0 if has_self => "self".to_string(),
                _ => self.show(&fill(ty)),
            })
            .collect();
        let returns = match expected_ret {
            Ty::Unit => String::new(),
            ty => format!(" -> {}", self.show(&fill(&ty))),
        };
        self.error(
            Code::TraitSignature,
            name_span,
            format!(
                "'{name}' must take and return what '{}' says, as in \
                 'fn {name}{own_text}({}){returns}'",
                self.trait_text(trait_, trait_args),
                rendered.join(", ")
            ),
        );
    }

    /// Returns how a definition writes type parameters named `names` with the `bounds` of
    /// each after its name, or nothing if there are none.
    ///
    /// For example, `U` bounded by `ord` and `V` give `[U: ord, V]`.
    fn type_params_text(&self, names: &[String], bounds: &[Vec<TraitBound>]) -> String {
        if names.is_empty() {
            return String::new();
        }
        let texts: Vec<String> = names
            .iter()
            .zip(bounds)
            .map(|(name, bounds)| {
                let bounds: Vec<String> = bounds
                    .iter()
                    .map(|b| self.trait_text(&b.name, &b.args))
                    .collect();
                match bounds.is_empty() {
                    true => name.clone(),
                    false => format!("{name}: {}", bounds.join(" + ")),
                }
            })
            .collect();
        format!("[{}]", texts.join(", "))
    }

    /// Reports each method of `trait_` without a default that the `impl` block for `owner`
    /// does not define.
    fn report_missing_methods(
        &mut self,
        owner: &str,
        span: Span,
        (trait_, args): (&str, &[Ty]),
        declared: &HashMap<String, String>,
    ) {
        let suffix = self.method_suffix(args);
        let missing: Vec<String> = self.traits[trait_]
            .methods
            .iter()
            .filter(|m| !m.has_body && !declared.contains_key(&format!("{}{suffix}", m.name)))
            .map(|m| format!("'{}'", m.name))
            .collect();
        let list = match missing.as_slice() {
            [] => return,
            [one] => one.clone(),
            [rest @ .., last] => format!("{} and {last}", rest.join(", ")),
        };
        self.error(
            Code::MissingMethods,
            span,
            format!(
                "'{}' does not implement {list} of '{}'",
                struct_display(owner),
                self.trait_text(trait_, args)
            ),
        );
    }

    /// Declares the methods of every trait defined at the top level of `body`, each under the
    /// trait's name, a dot, and its own name, as a function generic over the trait's `Self`.
    ///
    /// For example, `trait Shape:` holding `fn area(self) -> float` declares `Shape.area` as
    /// `fn[Self](Self) -> float`.
    fn declare_traits(&mut self, body: &[Stmt]) {
        for stmt in body {
            let StmtKind::TraitDef {
                name: owner,
                name_span,
                methods,
                ..
            } = &stmt.kind
            else {
                continue;
            };
            let Some(info) = self.traits.get(owner) else {
                continue;
            };
            // a trait defined twice was reported, and only its first definition counts
            if self.symbols[info.symbol].span != *name_span {
                continue;
            }
            let self_param = info.self_param;
            let trait_params = info.params.clone();
            let mut scope = HashMap::from([("Self".to_string(), self_param)]);
            for &p in &trait_params {
                scope.insert(self.type_params[p].name.clone(), p);
            }
            let mut infos: Vec<TraitMethodInfo> = vec![];
            for method in methods {
                let StmtKind::FunctionDef {
                    name,
                    name_span,
                    type_params,
                    args,
                    returns,
                    body,
                    ..
                } = &method.kind
                else {
                    continue;
                };
                if infos.iter().any(|m| &m.name == name) {
                    self.error(
                        Code::Duplicate,
                        *name_span,
                        format!("'{}' already has a method '{name}'", struct_display(owner)),
                    );
                    continue;
                }
                let has_self = args.args.first().is_some_and(|arg| arg.arg == "self");
                // a conversion makes a value, so it has none to be called on
                let conversion =
                    [FROM, TRY_FROM].contains(&owner.as_str()) && name_span.file == FileId::PRELUDE;
                if !has_self && !conversion {
                    self.error(
                        Code::TraitSignature,
                        *name_span,
                        format!(
                            "a trait's method takes 'self' first, as in 'fn {name}(self)', since \
                             it is called on a value"
                        ),
                    );
                    continue;
                }
                let function = format!("{owner}.{name}");
                self.scope_params = scope.clone();
                // a method's own type parameters come after `Self` and the trait's
                let own_params = self.declare_type_params(&function, type_params, true);
                let (params, ret) =
                    self.signature(args, returns.as_ref(), Some(&Ty::Param(self_param)));
                self.scope_params.clear();
                let symbol = self.add_symbol(name, SymbolKind::Method, *name_span, Ty::Unit);
                self.symbols[symbol].scope = Some(owner.clone());
                // a default's parameters are declared with its body, and the others' here, for
                // editors to name
                if body.is_empty() {
                    for (arg, ty) in args.args.iter().zip(&params) {
                        let param =
                            self.add_symbol(&arg.arg, SymbolKind::Parameter, arg.span, ty.clone());
                        self.symbols[param].scope = Some(function.clone());
                    }
                }
                let (param_spans, ret_span) = written_spans(args, returns.as_ref());
                self.functions.insert(
                    function.clone(),
                    FunctionInfo {
                        symbol,
                        type_params: [vec![self_param], trait_params.clone(), own_params].concat(),
                        params,
                        ret,
                        ret_written: returns.is_some(),
                        captures: 0,
                        name_span: *name_span,
                        param_spans,
                        ret_span,
                    },
                );
                if !body.is_empty() {
                    self.function_spans.insert(function, method.span);
                }
                infos.push(TraitMethodInfo {
                    name: name.clone(),
                    symbol,
                    has_self,
                    has_body: !body.is_empty(),
                    changes: false,
                });
            }
            if let Some(info) = self.traits.get_mut(owner) {
                info.methods = infos;
            }
        }
    }

    /// Declares the name of every trait defined at the top level of `body`, with its type
    /// parameter `Self`, which is bounded by the trait itself.
    fn declare_trait_names(&mut self, body: &[Stmt]) {
        for stmt in body {
            let StmtKind::TraitDef {
                name,
                name_span,
                type_params,
                ..
            } = &stmt.kind
            else {
                continue;
            };
            self.trait_spans.insert(stmt.span);
            let error = if let Some(info) = self.traits.get(name) {
                Some(match self.symbols[info.symbol].span.file {
                    FileId::PRELUDE => format!("trait '{name}' is already defined by the prelude"),
                    _ => format!("trait '{name}' is already defined"),
                })
            } else if self.enums.contains_key(name) {
                Some(format!("'{name}' is already defined as an enum"))
            } else if self.structs.contains_key(name) {
                Some(format!("'{name}' is already defined as a struct"))
            } else if name_span.file != FileId::PRELUDE
                && (is_reserved(name) || BUILTIN_TYPES.contains(&name.as_str()))
            {
                Some(format!("cannot redefine builtin '{name}'"))
            } else {
                None
            };
            if let Some(message) = error {
                let code = match message.starts_with("cannot redefine") {
                    true => Code::Reserved,
                    false => Code::Duplicate,
                };
                self.error(code, *name_span, message);
                continue;
            }
            let symbol = self.add_symbol(name, SymbolKind::Trait, *name_span, Ty::Unit);
            // `Self` refers to the trait wherever it is written
            self.type_params.push(TypeParamInfo {
                name: "Self".to_string(),
                symbol,
                bounds: vec![],
            });
            let self_param = self.type_params.len() - 1;
            self.traits.insert(
                name.clone(),
                TraitInfo {
                    symbol,
                    self_param,
                    params: vec![],
                    methods: vec![],
                },
            );
            let params = self.declare_type_params(name, type_params, false);
            self.scope_params.clear();
            self.type_params[self_param].bounds = vec![TraitBound {
                name: name.clone(),
                args: params.iter().map(|&p| Ty::Param(p)).collect(),
            }];
            if let Some(info) = self.traits.get_mut(name) {
                info.params = params;
            }
        }
    }

    /// Finds which methods change `self`: those that assign it or a place in it, call a builtin
    /// method that changes such a place, as `self.items.append(x)` does, or call a method that
    /// changes `self` on such a place. Repeats until no more are found, since methods can call
    /// each other in any order. The type of a place in `self` comes from the fields' written
    /// types alone, so this needs nothing inferred.
    ///
    /// For example, in `fn push(self, x: int): self.items.append(x)`, `push` changes `self`, and
    /// so does `fn twice(self): self.push(1): self.push(2)`.
    fn find_changing_methods(&mut self, body: &[Stmt]) {
        let mut methods = vec![];
        let mut defaults = vec![];
        for stmt in body {
            match &stmt.kind {
                StmtKind::ImplDef {
                    name: owner,
                    methods: defs,
                    ..
                } => {
                    for def in defs {
                        // a method defined twice was reported, and only its first definition
                        // counts
                        // linking names a generic trait's methods by their keys
                        if let StmtKind::FunctionDef {
                            name,
                            name_span,
                            body,
                            ..
                        } = &def.kind
                            && let Some(info) =
                                self.struct_methods.get(owner).and_then(|m| m.get(name))
                            && self.symbols[info.symbol].span == *name_span
                            && info.has_self
                        {
                            methods.push((owner, name.clone(), body));
                        }
                    }
                }
                StmtKind::TraitDef {
                    name: owner,
                    methods: defs,
                    ..
                } => {
                    for def in defs {
                        if let StmtKind::FunctionDef {
                            name,
                            name_span,
                            body,
                            ..
                        } = &def.kind
                            && let Some(info) = self.traits.get(owner)
                            && let Some(i) = info.methods.iter().position(|m| {
                                m.name == *name && self.symbols[m.symbol].span == *name_span
                            })
                            && info.methods[i].has_body
                        {
                            defaults.push((owner, i, body));
                        }
                    }
                }
                _ => {}
            }
        }
        loop {
            let mut found = false;
            for (owner, name, body) in &methods {
                if !self.struct_methods[*owner][name].changes && self.changes_self(owner, body) {
                    if let Some(info) = self
                        .struct_methods
                        .get_mut(*owner)
                        .and_then(|methods| methods.get_mut(name))
                    {
                        info.changes = true;
                    }
                    found = true;
                }
            }
            for &(owner, i, body) in &defaults {
                if !self.traits[owner].methods[i].changes && self.changes_self(owner, body) {
                    if let Some(info) = self.traits.get_mut(owner) {
                        info.methods[i].changes = true;
                    }
                    found = true;
                }
            }
            // a type's method changes `self` wherever its trait's does, so calls through a
            // bound and on the type itself agree
            let forced: Vec<(String, String)> = self
                .impls
                .iter()
                .flat_map(|((trait_, owner), implemented)| {
                    let info = &self.traits[trait_];
                    let methods = &self.struct_methods;
                    implemented.keys().filter_map(move |key| {
                        let name = methods.get(owner)?.get(key)?.name.as_str();
                        let changes = info.methods.iter().any(|m| m.name == name && m.changes);
                        changes.then(|| (owner.clone(), key.clone()))
                    })
                })
                .collect();
            for (owner, name) in forced {
                if let Some(info) = self
                    .struct_methods
                    .get_mut(&owner)
                    .and_then(|methods| methods.get_mut(&name))
                    && !info.changes
                {
                    info.changes = true;
                    found = true;
                }
            }
            if !found {
                break;
            }
        }
        // a method that changes `self` where the trait's does not would change a receiver
        // that code calling it through a bound only borrows
        let mut reported = vec![];
        for ((trait_, owner), implemented) in &self.impls {
            for key in implemented.keys() {
                let Some(info) = self.struct_methods.get(owner).and_then(|m| m.get(key)) else {
                    continue;
                };
                let name = &info.name;
                let changes = self.traits[trait_]
                    .methods
                    .iter()
                    .any(|m| &m.name == name && m.changes);
                if info.changes && !info.default && !changes {
                    reported.push((
                        self.symbols[info.symbol].span,
                        format!(
                            "'{name}' cannot change 'self', since '{name}' of '{}' does not",
                            struct_display(trait_)
                        ),
                    ));
                }
            }
        }
        reported.sort_by_key(|(span, _)| (span.file, span.start));
        for (span, message) in reported {
            self.error(Code::TraitSignature, span, message);
        }
    }

    /// Returns whether `body`, a method of the struct `owner`, changes `self`, given the methods
    /// found to change it so far.
    fn changes_self(&self, owner: &str, body: &[Stmt]) -> bool {
        let mut assigned = vec![];
        collect_assigned(body, &mut assigned);
        if assigned.iter().any(|(name, _)| name == "self") {
            return true;
        }
        self.block_changes_self(owner, body)
    }

    fn block_changes_self(&self, owner: &str, body: &[Stmt]) -> bool {
        let in_self = |place_expr: &Expr| place(place_expr).is_some_and(|(root, _)| root == "self");
        body.iter().any(|stmt| {
            // a call that changes its receiver may be anywhere in the statement's own expressions
            let mut calls = false;
            for expr in stmt.exprs() {
                expr.visit(&mut |expr| calls |= self.call_changes_self(owner, expr));
            }
            calls
                || match &stmt.kind {
                    StmtKind::Assign { targets, .. } => targets.iter().any(|target| {
                        matches!(
                            target.kind,
                            ExprKind::Subscript { .. } | ExprKind::Attribute { .. }
                        ) && in_self(target)
                    }),
                    StmtKind::AugAssign { target, .. } => {
                        matches!(
                            target.kind,
                            ExprKind::Subscript { .. } | ExprKind::Attribute { .. }
                        ) && in_self(target)
                    }
                    StmtKind::For { body, .. } | StmtKind::While { body, .. } => {
                        self.block_changes_self(owner, body)
                    }
                    StmtKind::If { body, orelse, .. } => {
                        self.block_changes_self(owner, body)
                            || self.block_changes_self(owner, orelse)
                    }
                    StmtKind::Match { cases, .. } => cases
                        .iter()
                        .any(|case| self.block_changes_self(owner, &case.body)),
                    _ => false,
                }
        })
    }

    /// Returns whether `expr`, in a method of the struct `owner`, calls a method that changes
    /// its receiver on `self` or a place in it.
    fn call_changes_self(&self, owner: &str, expr: &Expr) -> bool {
        let ExprKind::Call { func, .. } = &expr.kind else {
            return false;
        };
        let ExprKind::Attribute { value, attr, .. } = &func.kind else {
            return false;
        };
        let Some(("self", steps)) = place(value) else {
            return false;
        };
        // the place's type, from the fields' written types
        let mut ty = Some(match self.traits.get(owner) {
            Some(info) => Ty::Param(info.self_param),
            None => builtin_key_type(owner).unwrap_or_else(|| self.own_type(owner)),
        });
        for step in steps {
            ty = match (step, ty) {
                (Step::Field(field), Some(Ty::Struct(name, args))) => {
                    self.field_type(&name, &args, field)
                }
                (Step::Index(_), Some(Ty::List(elem))) => Some(*elem),
                _ => None,
            };
        }
        match ty {
            Some(Ty::Param(param)) => self.type_params[param].bounds.iter().any(|bound| {
                self.traits[&bound.name]
                    .methods
                    .iter()
                    .any(|m| m.name == *attr && m.changes)
            }),
            Some(ty)
                if let Some(method) =
                    ty_key(&ty).and_then(|key| self.struct_method(&key, attr.as_str())) =>
            {
                method.changes
            }
            Some(Ty::Struct(..)) => false,
            _ => changes_receiver(attr),
        }
    }

    /// Declares every enum and struct defined at the top level of `body`: first their names, so
    /// variants and fields can hold any of them, including their own, then their variants and
    /// fields.
    ///
    /// For example, `enum Tree:` with variants `Leaf(int)` and `Node(Tree, Tree)` declares `Tree`
    /// with a variant `Node` that holds two `Tree`s.
    fn declare_types(&mut self, body: &[Stmt]) {
        let enums = self.declare_enum_names(body);
        let structs = self.declare_struct_names(body);
        self.declare_trait_names(body);
        // after every name, so a type parameter named like a type is reported
        for (name, params, _) in &enums {
            let declared = self.declare_type_params(name, params, false);
            self.scope_params.clear();
            let ty = Ty::Enum(
                name.to_string(),
                declared.iter().map(|&p| Ty::Param(p)).collect(),
            );
            if let Some(info) = self.enums.get_mut(*name) {
                self.symbol_types[info.symbol] = ty;
                info.type_params = declared;
            }
        }
        for (name, params, _) in &structs {
            let declared = self.declare_type_params(name, params, false);
            self.scope_params.clear();
            let ty = Ty::Struct(
                name.to_string(),
                declared.iter().map(|&p| Ty::Param(p)).collect(),
            );
            if let Some(info) = self.structs.get_mut(*name) {
                self.symbol_types[info.symbol] = ty;
                info.type_params = declared;
            }
        }
        self.declare_variants(enums);
        self.declare_fields(structs);
        self.check_growing_types();
    }

    /// Reports a generic struct or enum that holds itself, directly or through other types,
    /// with type arguments that nest its own type parameter, as `X(Bad[list[T]])` does in
    /// `enum Bad[T]:`, since a value of `Bad[int]` could then hold a `Bad[list[int]]`, which
    /// could hold a `Bad[list[list[int]]]`, and so on, so its types would never end.
    fn check_growing_types(&mut self) {
        // each type parameter is given to the ones its fields and variants fill in
        let mut edges: Vec<(usize, usize, bool, Span)> = vec![];
        let mut defs: Vec<(Vec<(Ty, Span)>, String)> = vec![];
        for (name, info) in &self.structs {
            let fields = info
                .fields
                .iter()
                .map(|f| (f.ty.clone(), self.symbols[f.symbol].span))
                .collect();
            defs.push((fields, name.clone()));
        }
        for (name, info) in &self.enums {
            let fields = info
                .variants
                .iter()
                .flat_map(|v| {
                    let span = self.symbols[v.symbol].span;
                    v.fields.iter().map(move |f| (f.clone(), span))
                })
                .collect();
            defs.push((fields, name.clone()));
        }
        for (fields, _) in &defs {
            for (ty, span) in fields {
                let mut stack = vec![ty.clone()];
                while let Some(ty) = stack.pop() {
                    match ty {
                        Ty::Struct(name, args) | Ty::Enum(name, args) => {
                            let params = self
                                .structs
                                .get(&name)
                                .map(|info| info.type_params.clone())
                                .or_else(|| self.enums.get(&name).map(|i| i.type_params.clone()))
                                .unwrap_or_default();
                            for (&q, arg) in params.iter().zip(&args) {
                                let mut found = vec![];
                                self.params_in(arg, &mut found);
                                for p in found {
                                    edges.push((p, q, *arg != Ty::Param(p), *span));
                                }
                            }
                            stack.extend(args);
                        }
                        Ty::List(elem) => stack.push(*elem),
                        Ty::Map(key, value) => {
                            stack.push(*key);
                            stack.push(*value);
                        }
                        Ty::Tuple(fields) => stack.extend(fields),
                        Ty::Fn(params, ret) => {
                            stack.extend(params);
                            stack.push(*ret);
                        }
                        _ => {}
                    }
                }
            }
        }
        let reaches = |from: usize, to: usize| {
            let mut seen = HashSet::from([from]);
            let mut stack = vec![from];
            while let Some(p) = stack.pop() {
                if p == to {
                    return true;
                }
                for &(a, b, _, _) in &edges {
                    if a == p && seen.insert(b) {
                        stack.push(b);
                    }
                }
            }
            false
        };
        let mut reported = vec![];
        for &(p, q, grows, span) in &edges {
            if grows && reaches(q, p) && !reported.contains(&span) {
                reported.push(span);
                let owner = self.symbols[self.type_params[q].symbol]
                    .scope
                    .clone()
                    .unwrap_or_default();
                let param = self.type_params[q].name.clone();
                self.error(
                    Code::InfiniteType,
                    span,
                    format!(
                        "this gives '{owner}' a type that nests '{}' for '{param}', so its values \
                         could hold ever larger types",
                        self.type_params[p].name
                    ),
                );
            }
        }
    }

    /// Puts the type parameters of the generic struct or enum `name` in
    /// [`Inference::scope_params`], for the types its fields or variants write.
    fn enter_type_params(&mut self, params: &[usize]) {
        self.scope_params = params
            .iter()
            .map(|&p| (self.type_params[p].name.clone(), p))
            .collect();
    }

    /// Returns the type the struct or enum `name` has inside its own definition and `impl`
    /// blocks: itself with its type parameters as its type arguments, such as `Pair[A, B]`.
    fn own_type(&self, name: &str) -> Ty {
        if let Some(info) = self.structs.get(name) {
            return Ty::Struct(
                name.to_string(),
                info.type_params.iter().map(|&p| Ty::Param(p)).collect(),
            );
        }
        let params = self
            .enums
            .get(name)
            .map(|info| info.type_params.iter().map(|&p| Ty::Param(p)).collect())
            .unwrap_or_default();
        Ty::Enum(name.to_string(), params)
    }

    /// Returns the type of field `field` of the struct type `name[args]`, with its type
    /// arguments filled in, if it has the field.
    ///
    /// For example, field `a` of `Pair[int, str]`, written `a: A`, is an `int`.
    fn field_type(&self, name: &str, args: &[Ty], field: &str) -> Option<Ty> {
        let info = self.structs.get(name)?;
        let ty = &info.fields.iter().find(|f| f.name == field)?.ty;
        Some(Self::substitute(ty, &info.type_params, args))
    }

    /// Returns the types of every field of the struct type `name[args]`, in order, with its
    /// type arguments filled in.
    fn field_types(&self, name: &str, args: &[Ty]) -> Vec<Ty> {
        self.structs.get(name).map_or_else(Vec::new, |info| {
            info.fields
                .iter()
                .map(|f| Self::substitute(&f.ty, &info.type_params, args))
                .collect()
        })
    }

    /// Returns a fresh type variable for each type parameter of the struct or enum `name`, which
    /// a value of it whose type arguments are not known yet has.
    fn fresh_args(&mut self, name: &str) -> Vec<Ty> {
        let count = match self.structs.get(name) {
            Some(info) => info.type_params.len(),
            None => self
                .enums
                .get(name)
                .map_or(0, |info| info.type_params.len()),
        };
        let args: Vec<Ty> = (0..count).map(|_| self.fresh()).collect();
        for arg in &args {
            self.bound_present(arg);
        }
        args
    }

    /// Declares the name of every enum defined at the top level of `body`, returning each with
    /// its type parameters and variants.
    #[allow(clippy::type_complexity)]
    fn declare_enum_names<'a>(
        &mut self,
        body: &'a [Stmt],
    ) -> Vec<(&'a String, &'a Vec<TypeParam>, &'a Vec<Variant>)> {
        let mut declared = vec![];
        for stmt in body {
            let StmtKind::EnumDef {
                name,
                name_span,
                type_params,
                variants,
                ..
            } = &stmt.kind
            else {
                continue;
            };
            self.enum_spans.insert(stmt.span);
            if name_span.file != FileId::PRELUDE
                && (is_reserved(name) || BUILTIN_TYPES.contains(&name.as_str()))
            {
                self.error(
                    Code::Reserved,
                    *name_span,
                    format!("cannot redefine builtin '{name}'"),
                );
                continue;
            }
            if self.enums.contains_key(name) {
                self.error(
                    Code::Duplicate,
                    *name_span,
                    format!("enum '{name}' is already defined"),
                );
                continue;
            }
            let ty = Ty::Enum(name.clone(), vec![]);
            let symbol = self.add_symbol(name, SymbolKind::Enum, *name_span, ty);
            self.enums.insert(
                name.clone(),
                EnumInfo {
                    symbol,
                    type_params: vec![],
                    variants: vec![],
                },
            );
            declared.push((name, type_params, variants));
        }
        declared
    }

    /// Declares the variants of each enum in `declared`, from [`Inference::declare_enum_names`].
    fn declare_variants(&mut self, declared: Vec<(&String, &Vec<TypeParam>, &Vec<Variant>)>) {
        for (name, _, variants) in declared {
            let params = self.enums[name].type_params.clone();
            self.enter_type_params(&params);
            let own = self.own_type(name);
            let mut infos: Vec<VariantInfo> = vec![];
            for variant in variants {
                if infos.iter().any(|info| info.name == variant.name) {
                    self.error(
                        Code::Duplicate,
                        variant.span,
                        format!("'{name}' already has a variant '{}'", variant.name),
                    );
                    continue;
                }
                let fields: Vec<Ty> = variant.fields.iter().map(|f| self.written(f)).collect();
                for field in &variant.fields {
                    self.check_written_width(field);
                }
                self.check_variant_width(name, variant, &fields);
                let symbol = self.add_symbol(
                    &variant.name,
                    SymbolKind::Variant,
                    variant.span,
                    own.clone(),
                );
                self.symbols[symbol].scope = Some(name.clone());
                let names = variant.names.as_ref().map(|names| {
                    let mut declared: Vec<(String, usize)> = vec![];
                    for ((field, span), ty) in names.iter().zip(&fields) {
                        if declared.iter().any(|(other, _)| other == field) {
                            self.error(
                                Code::Duplicate,
                                *span,
                                format!("'{name}.{}' already has a field '{field}'", variant.name),
                            );
                            continue;
                        }
                        let symbol = self.add_symbol(field, SymbolKind::Field, *span, ty.clone());
                        self.symbols[symbol].scope = Some(format!("{name}.{}", variant.name));
                        declared.push((field.clone(), symbol));
                    }
                    declared
                });
                // a variant whose names repeat keeps its values unnamed from here on
                let names = names.filter(|names| names.len() == fields.len());
                infos.push(VariantInfo {
                    name: variant.name.clone(),
                    symbol,
                    fields,
                    names,
                });
            }
            if let Some(info) = self.enums.get_mut(name) {
                info.variants = infos;
            }
            self.scope_params.clear();
        }
    }

    /// Declares the name of every struct defined at the top level of `body`, returning each with
    /// its type parameters and fields.
    #[allow(clippy::type_complexity)]
    fn declare_struct_names<'a>(
        &mut self,
        body: &'a [Stmt],
    ) -> Vec<(&'a String, &'a Vec<TypeParam>, &'a Vec<Field>)> {
        let mut declared = vec![];
        for stmt in body {
            let StmtKind::StructDef {
                name,
                name_span,
                type_params,
                fields,
                ..
            } = &stmt.kind
            else {
                continue;
            };
            self.struct_spans.insert(stmt.span);
            if self.structs.contains_key(name) {
                self.error(
                    Code::Duplicate,
                    *name_span,
                    format!("struct '{name}' is already defined"),
                );
                continue;
            }
            if self.enums.contains_key(name) {
                self.error(
                    Code::Duplicate,
                    *name_span,
                    format!("'{name}' is already defined as an enum"),
                );
                continue;
            }
            if is_reserved(name) || BUILTIN_TYPES.contains(&name.as_str()) {
                self.error(
                    Code::Reserved,
                    *name_span,
                    format!("cannot redefine builtin '{name}'"),
                );
                continue;
            }
            let ty = Ty::Struct(name.clone(), vec![]);
            let symbol = self.add_symbol(name, SymbolKind::Struct, *name_span, ty);
            self.structs.insert(
                name.clone(),
                StructInfo {
                    symbol,
                    type_params: vec![],
                    fields: vec![],
                },
            );
            declared.push((name, type_params, fields));
        }
        declared
    }

    /// Declares the fields of each struct in `declared`, from
    /// [`Inference::declare_struct_names`], then reports any struct that holds itself without a
    /// list, option, or enum in between, since such a value would never end.
    fn declare_fields(&mut self, declared: Vec<(&String, &Vec<TypeParam>, &Vec<Field>)>) {
        for (name, _, fields) in &declared {
            let params = self.structs[*name].type_params.clone();
            self.enter_type_params(&params);
            let mut infos: Vec<FieldInfo> = vec![];
            for field in fields.iter() {
                if infos.iter().any(|info| info.name == field.name) {
                    self.error(
                        Code::Duplicate,
                        field.span,
                        format!("'{name}' already has a field '{}'", field.name),
                    );
                    continue;
                }
                let ty = self.written(&field.annotation);
                self.check_written_width(&field.annotation);
                let symbol =
                    self.add_symbol(&field.name, SymbolKind::Field, field.span, ty.clone());
                self.symbols[symbol].scope = Some(name.to_string());
                infos.push(FieldInfo {
                    name: field.name.clone(),
                    symbol,
                    ty,
                });
            }
            if let Some(info) = self.structs.get_mut(*name) {
                info.fields = infos;
            }
            self.scope_params.clear();
        }
        for (name, _, fields) in declared {
            for field in fields {
                let Some(ty) = self.struct_field_ty(name, &field.name) else {
                    continue;
                };
                if !self.reaches(&ty, name, &mut HashSet::new(), 0) {
                    continue;
                }
                self.error(
                    Code::InfiniteType,
                    field.span,
                    format!(
                        "'{name}' holds itself through '{}', so a value of it would never end; \
                         hold it in a list or an option, as in '{}: option[{name}]'",
                        field.name, field.name
                    ),
                );
                // so nothing that follows the struct's fields goes around forever
                let unknown = self.fresh();
                if let Some(info) = self.structs.get_mut(name)
                    && let Some(field) = info.fields.iter_mut().find(|f| f.name == field.name)
                {
                    field.ty = unknown;
                }
            }
        }
    }

    /// Returns the type of field `field` of the struct `name`, if it has one.
    fn struct_field_ty(&self, name: &str, field: &str) -> Option<Ty> {
        let info = self.structs.get(name)?;
        let field = info.fields.iter().find(|f| f.name == field)?;
        Some(field.ty.clone())
    }

    /// Returns whether a value of type `ty` holds a value of the struct `target` directly, as a
    /// field of its own or of the tuples and structs it holds, rather than in a list or an enum.
    /// `seen` holds the struct types already looked through, and `depth` how many, so a type
    /// that grows with every step, which `check_growing_types` reports, ends too.
    ///
    /// For example, with `struct Wrap[T]:` holding `x: T`, a `Wrap[S]` reaches `S`.
    fn reaches(&self, ty: &Ty, target: &str, seen: &mut HashSet<String>, depth: usize) -> bool {
        match self.shallow(ty) {
            Ty::Struct(name, _) if name == target => true,
            Ty::Struct(name, args) => {
                let shown = self.show(&Ty::Struct(name.clone(), args.clone()));
                if depth > MAX_ELEMENT_VALUES || !seen.insert(shown) {
                    return false;
                }
                let fields = self.field_types(&name, &args);
                fields
                    .iter()
                    .any(|f| self.reaches(f, target, seen, depth + 1))
            }
            Ty::Tuple(fields) => fields
                .iter()
                .any(|f| self.reaches(f, target, seen, depth + 1)),
            _ => false,
        }
    }

    /// Reports a variant whose values, counting each value of its tuples, are more than an enum
    /// value can hold.
    fn check_variant_width(&mut self, name: &str, variant: &Variant, fields: &[Ty]) {
        let count: usize = fields.iter().map(|f| self.values(f)).sum();
        if count > MAX_ELEMENT_VALUES {
            self.error(
                Code::TooManyValues,
                variant.span,
                format!(
                    "a variant can hold at most {MAX_ELEMENT_VALUES} values, but '{name}.{}' \
                     holds {count}",
                    variant.name
                ),
            );
        }
    }

    /// Counts the values a value of type `ty` is made of, counting each value of its tuples and
    /// structs.
    fn values(&self, ty: &Ty) -> usize {
        match self.shallow(ty) {
            Ty::Tuple(fields) => fields.iter().map(|f| self.values(f)).sum(),
            Ty::Struct(name, args) if self.structs.contains_key(&name) => self
                .field_types(&name, &args)
                .iter()
                .map(|f| self.values(f))
                .sum(),
            _ => 1,
        }
    }

    /// Reports a list type written in `annotation` whose elements hold too many values to store.
    fn check_written_width(&mut self, annotation: &TypeExpr) {
        match &annotation.kind {
            TypeExprKind::List(elem) => {
                let elem_ty = self.written_type(elem, &mut vec![]);
                self.check_element_width(&elem_ty, annotation.span);
                self.check_written_width(elem);
            }
            TypeExprKind::Tuple(fields) => fields.iter().for_each(|f| self.check_written_width(f)),
            TypeExprKind::Map(key, value) => {
                let value_ty = self.written_type(value, &mut vec![]);
                self.check_entry_width(&value_ty, annotation.span);
                self.check_written_width(key);
                self.check_written_width(value);
            }
            TypeExprKind::Set(elem) => self.check_written_width(elem),
            TypeExprKind::Named { args, .. } => {
                args.iter().for_each(|a| self.check_written_width(a))
            }
            TypeExprKind::Function { params, ret } => {
                params.iter().for_each(|p| self.check_written_width(p));
                if let Some(ret) = ret {
                    self.check_written_width(ret);
                }
            }
            _ => {}
        }
    }

    /// Reports at `span` if an entry of a map whose values are of type `value` holds more values
    /// than [`MAX_ELEMENT_VALUES`], counting its key and each field of its tuples and structs.
    fn check_entry_width(&mut self, value: &Ty, span: Span) {
        let count = 1 + self.values(value);
        if count > MAX_ELEMENT_VALUES {
            let message = format!(
                "a map entry can hold at most {MAX_ELEMENT_VALUES} values, but a key and {} hold \
                 {count}",
                self.show(value)
            );
            self.error(Code::TooManyValues, span, message);
        }
    }

    /// Reports at `span` if a list element of type `elem` holds more values than
    /// [`MAX_ELEMENT_VALUES`], counting each field of its tuples and structs.
    fn check_element_width(&mut self, elem: &Ty, span: Span) {
        let count = self.values(elem);
        if count > MAX_ELEMENT_VALUES {
            let message = format!(
                "a list element can hold at most {MAX_ELEMENT_VALUES} values, but {} holds {count}",
                self.show(elem)
            );
            self.error(Code::TooManyValues, span, message);
        }
    }

    ////////////////////////////////////////////////////////////////
    // statements
    ////////////////////////////////////////////////////////////////

    /// Converts a type written in a signature to an inference type, reporting a name that is not
    /// a type.
    ///
    /// For example, `list[float]` becomes `Ty::List(Box::new(Ty::Float))`.
    fn written(&mut self, annotation: &TypeExpr) -> Ty {
        let mut errors = vec![];
        let ty = self.written_type(annotation, &mut errors);
        for (code, span, message) in errors {
            self.error(code, span, message);
        }
        ty
    }

    /// Converts a type written in a signature as [`Inference::written`] does, pushing its errors
    /// to `errors`. A name that is not a type becomes an unknown type, so checking goes on.
    fn written_type(
        &mut self,
        annotation: &TypeExpr,
        errors: &mut Vec<(Code, Span, String)>,
    ) -> Ty {
        match &annotation.kind {
            TypeExprKind::Int => Ty::Int,
            TypeExprKind::Float => Ty::Float,
            TypeExprKind::Bool => Ty::Bool,
            TypeExprKind::Str => Ty::Str,
            TypeExprKind::Bytes => Ty::Bytes,
            TypeExprKind::List(elem) => Ty::List(Box::new(self.written_type(elem, errors))),
            TypeExprKind::Map(key, value) => {
                let key_ty = self.written_type(key, errors);
                self.require(Code::MapKey, key_ty.clone(), MAP_KEYS, key.span, MAP_KEY);
                Ty::Map(Box::new(key_ty), Box::new(self.written_type(value, errors)))
            }
            TypeExprKind::Set(elem) => {
                let elem_ty = self.written_type(elem, errors);
                self.require(
                    Code::MapKey,
                    elem_ty.clone(),
                    MAP_KEYS,
                    elem.span,
                    SET_ELEMENT,
                );
                set_of(elem_ty)
            }
            TypeExprKind::Tuple(fields) => Ty::Tuple(
                fields
                    .iter()
                    .map(|f| self.written_type(f, errors))
                    .collect(),
            ),
            TypeExprKind::Function { params, ret } => {
                let params = params
                    .iter()
                    .map(|p| self.written_type(p, errors))
                    .collect();
                let ret = match ret {
                    Some(ret) => self.written_type(ret, errors),
                    None => Ty::Unit,
                };
                Ty::Fn(params, Box::new(ret))
            }
            TypeExprKind::Named { name, args } => {
                let args: Vec<Ty> = args.iter().map(|a| self.written_type(a, errors)).collect();
                if let Some(&param) = self.scope_params.get(name) {
                    self.add_reference(annotation.span, self.type_params[param].symbol);
                    if !args.is_empty() {
                        errors.push((
                            Code::Arity,
                            annotation.span,
                            format!("'{name}' takes no types"),
                        ));
                        return self.fresh();
                    }
                    return Ty::Param(param);
                }
                if name == "Self" {
                    return match self.self_type.clone() {
                        Some(ty) if args.is_empty() => ty,
                        Some(_) => {
                            errors.push((
                                Code::Arity,
                                annotation.span,
                                "'Self' takes no types".to_string(),
                            ));
                            self.fresh()
                        }
                        None => {
                            errors.push((
                                Code::SelfParam,
                                annotation.span,
                                "'Self' is only a type in a trait or an impl block".to_string(),
                            ));
                            self.fresh()
                        }
                    };
                }
                if let Some(handle) = Handle::named(name) {
                    if !args.is_empty() {
                        errors.push((
                            Code::Arity,
                            annotation.span,
                            format!("'{name}' takes no types"),
                        ));
                    }
                    return Ty::Handle(handle);
                }
                if let Some(info) = self.traits.get(name)
                    && visible_type(name, annotation.span.file)
                {
                    let symbol = info.symbol;
                    let generic = !info.params.is_empty();
                    self.add_reference(annotation.span, symbol);
                    let short = struct_display(name);
                    if generic {
                        errors.push((
                            Code::TraitValue,
                            annotation.span,
                            format!(
                                "a trait with type parameters, as '{short}', cannot be a type of \
                                 values yet"
                            ),
                        ));
                        return self.fresh();
                    }
                    if !args.is_empty() {
                        errors.push((
                            Code::Arity,
                            annotation.span,
                            format!("'{short}' takes no types"),
                        ));
                        return self.fresh();
                    }
                    // whether its methods allow it is known once every trait is declared
                    self.trait_types.push((annotation.span, name.clone()));
                    self.trait_values.insert(name.clone());
                    return Ty::Trait(name.clone());
                }
                let found = if !visible_type(name, annotation.span.file) {
                    None
                } else if let Some(info) = self.enums.get(name) {
                    Some((Some(info.symbol), info.type_params.len(), false))
                } else {
                    self.structs
                        .get(name)
                        .map(|info| (Some(info.symbol), info.type_params.len(), true))
                };
                let Some((symbol, takes, is_struct)) = found else {
                    errors.push((
                        Code::Undefined,
                        annotation.span,
                        format!("there is no type '{name}'"),
                    ));
                    return self.fresh();
                };
                if let Some(symbol) = symbol {
                    self.add_reference(annotation.span, symbol);
                }
                if args.len() != takes {
                    // a type that takes no types is only its name
                    let message = match takes {
                        0 => format!("'{name}' takes no types"),
                        1 => format!("'{name}' takes one type, as in '{name}[int]'"),
                        n => {
                            let example = vec!["int"; n].join(", ");
                            format!("'{name}' takes {n} types, as in '{name}[{example}]'")
                        }
                    };
                    errors.push((Code::Arity, annotation.span, message));
                    return self.fresh();
                }
                match is_struct {
                    true => Ty::Struct(name.clone(), args),
                    false => Ty::Enum(name.clone(), args),
                }
            }
        }
    }

    fn check_block(&mut self, body: &[Stmt]) {
        for stmt in body {
            self.check_stmt(stmt);
        }
    }

    /// Checks `stmt`, then that a call inside one of its expressions that changes its receiver,
    /// such as `xs.pop()` in `print(xs.pop())`, is the statement's only use of what it changes,
    /// since a borrowed copy of it elsewhere in the statement could see the change.
    fn check_stmt(&mut self, stmt: &Stmt) {
        let outer = std::mem::take(&mut self.changing_calls);
        let deferred = self.deferred_methods.len();
        let lambdas = self.pending_lambdas.len();
        self.check_stmt_kind(stmt);
        // what the statement gives a lambda's parameters is known by its end
        self.check_lambdas_from(lambdas);
        // the statements of a nested block checked their own calls
        let calls = std::mem::replace(&mut self.changing_calls, outer);
        let mut mentions = vec![];
        for expr in stmt.exprs() {
            place_mentions(expr, &mut mentions);
        }
        let exempt: HashSet<Span> = calls.iter().map(|call| call.root).collect();
        let mut reported = HashSet::new();
        for call in calls.iter().filter(|call| call.inner) {
            if let Some(conflict) = first_conflict(&mentions, &call.path, &exempt)
                && reported.insert(conflict.span)
            {
                self.error(
                    Code::ChangeConflict,
                    conflict.span,
                    conflict_message(&call.name, &conflict),
                );
            }
        }
        for method in &mut self.deferred_methods[deferred..] {
            if method.checked {
                continue;
            }
            method.checked = true;
            if let Some((root, path)) = changed_path(&method.receiver) {
                let mut exempt = exempt.clone();
                exempt.insert(root);
                method.conflict = first_conflict(&mentions, &path, &exempt);
            }
        }
    }

    fn check_stmt_kind(&mut self, stmt: &Stmt) {
        match &stmt.kind {
            StmtKind::FunctionDef {
                name,
                name_span,
                args,
                body,
                ..
            } => {
                // checked where it is used
                if is_lambda(name) {
                    return;
                }
                if self.function.is_some() || self.loop_depth > 0 {
                    self.error(
                        Code::Placement,
                        *name_span,
                        "functions can only be defined at the top level",
                    );
                    return;
                }
                self.check_function(name, *name_span, args, body);
            }
            StmtKind::Return { value } => {
                let expected = self.function.as_ref().map(|f| f.ret.clone());
                let found = match value {
                    Some(value) => self.infer_expecting(value, expected.as_ref()),
                    None => Ty::Unit,
                };
                if let Some(function) = &self.function {
                    let (name, ret) = (function.name.clone(), function.ret.clone());
                    let ret_written = function.ret_written;
                    let coerced = value
                        .as_ref()
                        .is_some_and(|value| self.coerce(&ret, &found, value.span));
                    if !coerced && !self.unify(&ret, &found) {
                        let span = value.as_ref().map_or(stmt.span, |v| v.span);
                        if value.is_none() {
                            let message = format!(
                                "'{name}' returns {}, so 'ret' needs a value",
                                self.show(&ret)
                            );
                            self.error(Code::ReturnType, span, message);
                        } else if ret_written {
                            let message = format!(
                                "{} returns {}, but this is {}",
                                function_text(&name),
                                self.show(&ret),
                                self.show(&found)
                            );
                            let mut diagnostic = Code::ReturnType.error(span, message);
                            if let Some(at) = self
                                .functions
                                .get(&name)
                                .and_then(|info| info.ret_span)
                                .and_then(labelable)
                            {
                                diagnostic = diagnostic
                                    .with_label(at, "expected because of this return type");
                            }
                            self.diagnostics.push(diagnostic);
                        } else {
                            self.untyped_returns.push((name, span, found));
                        }
                    }
                }
            }
            StmtKind::Assign { targets, value } => {
                self.assigned_call = Some(value.without_try().span);
                let found = self.infer(value);
                self.assigned_call = None;
                // one value can become a trait value for one target, never part of a tuple
                if let [target] = targets.as_slice()
                    && !matches!(target.kind, ExprKind::Tuple { .. })
                {
                    self.coercible = Some(value.span);
                }
                for target in targets {
                    self.check_target(target, &found, value.span);
                }
                self.coercible = None;
            }
            StmtKind::AugAssign { target, op, value } => {
                // the old value comes first, then the value, as `target = target op value`
                // reads them, but a subscript's indexes are inferred once
                let old = match &target.kind {
                    ExprKind::Name { id, .. }
                        if !matches!(self.resolve_name(id), Resolved::Variable(_)) =>
                    {
                        // a function or builtin, which `check_target` reports once
                        let found = self.infer(value);
                        self.check_target(target, &found, value.span);
                        return;
                    }
                    ExprKind::Name { .. } => self.infer(target),
                    ExprKind::Subscript {
                        value: list, slice, ..
                    } => {
                        let (elem, indexed) = self.subscript_of(list, slice);
                        if let Some(message) = indexed.change_error() {
                            self.error(Code::Unchangeable, target.span, message);
                            return;
                        }
                        if matches!(slice.kind, ExprKind::Slice { .. }) {
                            self.error(Code::Unchangeable, target.span, SLICE_CHANGE);
                            return;
                        }
                        self.expr_types.push((target.span, elem.clone()));
                        elem
                    }
                    ExprKind::Attribute {
                        value: base, attr, ..
                    } => {
                        let field = self.field_of(target, base, attr);
                        self.expr_types.push((target.span, field.clone()));
                        field
                    }
                    _ => {
                        self.error(
                            Code::AssignTarget,
                            target.span,
                            "cannot assign to this expression",
                        );
                        return;
                    }
                };
                let found = self.infer(value);
                let result = self.fresh();
                // the operation's type, which no expression spans, for lowering
                self.expr_types.push((stmt.span, result.clone()));
                self.arithmetic(Arithmetic {
                    op: ArithmeticOp::Binary(*op),
                    left: old.clone(),
                    right: Some(found),
                    result: result.clone(),
                    span: stmt.span,
                    operand_span: value.span,
                    literal_left: false,
                    literal_right: false,
                });
                match &target.kind {
                    ExprKind::Subscript { value: list, .. } => {
                        self.expect(&old, &result, value.span);
                        self.check_change(list);
                    }
                    ExprKind::Attribute { .. } => {
                        self.expect(&old, &result, value.span);
                        self.check_change(target);
                    }
                    _ => self.check_target(target, &result, value.span),
                }
            }
            StmtKind::For { target, iter, body } => {
                let elem = match range_args(iter) {
                    Some(args) => self.check_range(iter, args),
                    None => {
                        let iter_ty = self.infer(iter);
                        // a string gives its characters, bytes their values, and anything else
                        // must be a list
                        if self.shallow(&iter_ty) == Ty::Str {
                            Ty::Str
                        } else if self.shallow(&iter_ty) == Ty::Bytes {
                            Ty::Int
                        } else if let Ty::Tuple(_) = self.shallow(&iter_ty) {
                            self.error(
                                Code::Tuple,
                                iter.span,
                                "a tuple cannot be iterated; unpack it, or use a list",
                            );
                            self.fresh()
                        } else if let Ty::Map(key, _) = self.shallow(&iter_ty) {
                            if matches!(target.kind, ExprKind::Tuple { .. }) {
                                self.error(Code::WrongKind, target.span, MAP_PAIRS);
                                // still declare each name, so the error does not lead to others
                                let mut names = Vec::new();
                                target_names(target, &mut names);
                                for name in names {
                                    let unknown = self.fresh();
                                    self.check_target(name, &unknown, target.span);
                                }
                                self.check_loop_body(body);
                                return;
                            }
                            *key
                        } else {
                            let elem = self.fresh();
                            self.expect(&Ty::List(Box::new(elem.clone())), &iter_ty, iter.span);
                            elem
                        }
                    }
                };
                if matches!(target.kind, ExprKind::Name { .. } | ExprKind::Tuple { .. }) {
                    self.check_target(target, &elem, target.span);
                } else {
                    self.error(
                        Code::AssignTarget,
                        target.span,
                        "a 'for' loop's variable must be a name, or names to unpack each element \
                         into, as in 'for a, b in pairs'",
                    );
                }
                self.check_loop_body(body);
            }
            StmtKind::While { test, body } => {
                let ty = self.infer(test);
                self.require_condition(ty, test.span);
                self.check_loop_body(body);
            }
            StmtKind::If { test, body, orelse } => {
                let ty = self.infer(test);
                self.require_condition(ty, test.span);
                self.check_block(body);
                self.check_block(orelse);
            }
            StmtKind::Assert { test, msg } => {
                let ty = self.infer(test);
                self.require_condition(ty, test.span);
                if let Some(msg) = msg {
                    let ty = self.infer(msg);
                    if !self.unify(&Ty::Str, &ty) {
                        let message = format!(
                            "an assert's message must be a str, found {}; write the value into \
                             one, as in \"{{x}}\"",
                            self.show(&ty)
                        );
                        self.error(Code::WrongKind, msg.span, message);
                    }
                }
            }
            StmtKind::Expr { value } => {
                self.statement_call = Some(value.without_try().span);
                // the one place a call that returns no value can be
                let ty = self.infer_kind(value);
                self.expr_types.push((value.span, ty));
                self.statement_call = None;
            }
            StmtKind::EnumDef { name_span, .. } => {
                if !self.enum_spans.contains(&stmt.span) {
                    self.error(
                        Code::Placement,
                        *name_span,
                        "enums can only be defined at the top level",
                    );
                }
            }
            StmtKind::StructDef { name_span, .. } => {
                if !self.struct_spans.contains(&stmt.span) {
                    self.error(
                        Code::Placement,
                        *name_span,
                        "structs can only be defined at the top level",
                    );
                }
            }
            StmtKind::ImplDef {
                name,
                name_span,
                methods,
                ..
            } => {
                if !self.impl_spans.contains(&stmt.span) {
                    self.error(
                        Code::Placement,
                        *name_span,
                        "impl blocks can only be at the top level",
                    );
                    return;
                }
                for method in methods {
                    if let StmtKind::FunctionDef {
                        name: method,
                        name_span,
                        args,
                        body,
                        ..
                    } = &method.kind
                    {
                        self.check_function(&format!("{name}.{method}"), *name_span, args, body);
                    }
                }
            }
            StmtKind::TraitDef {
                name,
                name_span,
                methods,
                ..
            } => {
                if !self.trait_spans.contains(&stmt.span) {
                    self.error(
                        Code::Placement,
                        *name_span,
                        "traits can only be defined at the top level",
                    );
                    return;
                }
                for method in methods {
                    if let StmtKind::FunctionDef {
                        name: method,
                        name_span,
                        args,
                        body,
                        ..
                    } = &method.kind
                        && !body.is_empty()
                    {
                        self.check_function(&format!("{name}.{method}"), *name_span, args, body);
                    }
                }
            }
            StmtKind::Match { subject, cases } => self.check_match(subject, cases),
            // linking makes each test a function, so this is code that was never linked
            StmtKind::Test { .. } => {}
            // checked with every constant before any function (`declare_constants`)
            StmtKind::ConstDef { .. } => {}
            StmtKind::Break => {
                if self.loop_depth == 0 {
                    self.error(Code::Placement, stmt.span, "'break' outside a loop");
                }
            }
            StmtKind::Continue => {
                if self.loop_depth == 0 {
                    self.error(Code::Placement, stmt.span, "'cont' outside a loop");
                }
            }
            // the linker removes every top-level `use`, so any left over is nested
            StmtKind::Use { .. } => {
                self.error(
                    Code::Placement,
                    stmt.span,
                    "use is only allowed at the top level of a file",
                );
            }
        }
    }

    /// Checks the `range(...)` of a `for` loop, whose one or two bounds must be ints, and returns
    /// the type of the loop variable.
    fn check_range(&mut self, iter: &Expr, args: &[Expr]) -> Ty {
        if let ExprKind::Call { func, .. } = &iter.kind {
            self.expr_types.push((func.span, Ty::Unit));
        }
        for arg in args {
            let ty = self.infer(arg);
            self.expect(&Ty::Int, &ty, arg.span);
        }
        if !(1..=2).contains(&args.len()) {
            let verb = if args.len() == 1 { "was" } else { "were" };
            self.error(
                Code::Arity,
                iter.span,
                format!(
                    "'range' takes 1 or 2 arguments, but {} {verb} given",
                    args.len()
                ),
            );
        }
        Ty::Int
    }

    fn check_loop_body(&mut self, body: &[Stmt]) {
        self.loop_depth += 1;
        self.check_block(body);
        self.loop_depth -= 1;
    }

    fn check_function(
        &mut self,
        name: &str,
        name_span: Span,
        args: &crate::ast::Arguments,
        body: &[Stmt],
    ) {
        // a cached file's facts stand for its bodies, added as checking finishes
        if self.skipped.contains(&name_span.file) {
            return;
        }
        let Some(info) = self.functions.get(name) else {
            return;
        };
        // a redefinition was already reported, so skip its body rather than check it twice
        if self.symbols[info.symbol].span != name_span {
            return;
        }
        let (params, ret) = (info.params.clone(), info.ret.clone());
        let ret_written = info.ret_written;
        let captures = &args.args[..args.captures.min(args.args.len())];
        let tests: Vec<Span> = crate::ast::preconditions(body)
            .iter()
            .map(|test| test.span)
            .collect();
        let posts = crate::ast::postconditions(body);
        if !posts.is_empty() && !is_lambda(name) {
            let between = body.len() > tests.len() + posts.len() + 1;
            let ret = body.last().map_or(Span::default(), |stmt| stmt.span);
            let tests = posts.iter().map(|test| test.span).collect();
            self.postconditions.insert(
                name.to_string(),
                Postconditions {
                    tests,
                    ret,
                    between,
                },
            );
        }
        if !tests.is_empty() && !is_lambda(name) {
            self.preconditions.insert(name.to_string(), tests);
        }

        self.function = Some(FunctionScope {
            name: name.to_string(),
            locals: HashMap::new(),
            ret: ret.clone(),
            ret_written,
            lambda: is_lambda(name),
            captures: captures.iter().map(|arg| arg.arg.clone()).collect(),
            file: name_span.file,
        });
        // a lambda's copy of a variable is that variable for editors, as written
        let outer = self.closure_captures.get(name).cloned().unwrap_or_default();
        for (k, (arg, ty)) in args.args.iter().zip(params).enumerate() {
            if let Some(&Some(symbol)) = outer.get(k).filter(|_| k < captures.len()) {
                self.set_local(&arg.arg, symbol);
                continue;
            }
            if self.local(&arg.arg).is_some() {
                self.error(
                    Code::Duplicate,
                    arg.span,
                    format!("duplicate parameter '{}'", arg.arg),
                );
                continue;
            }
            let symbol = self.add_symbol(&arg.arg, SymbolKind::Parameter, arg.span, ty);
            self.set_local(&arg.arg, symbol);
        }
        let mut assigned = vec![];
        collect_assigned(body, &mut assigned);
        for (local, span) in assigned {
            // assigning an enum's or struct's name is reported where it happens
            if self.local(&local).is_none()
                && !self.value_enum(&local)
                && !self.value_struct(&local)
            {
                let ty = self.fresh();
                let symbol = self.add_symbol(&local, SymbolKind::Local, span, ty);
                self.set_local(&local, symbol);
            }
        }

        let saved_loops = std::mem::take(&mut self.loop_depth);
        self.check_block(body);
        self.loop_depth = saved_loops;

        // a method's changes to `self` are its receiver's, and a lambda cannot change its copies
        let own = &args.args[captures.len()..];
        for arg in own.iter().filter(|arg| arg.arg != "self") {
            if let Some(span) = lost_change(body, &arg.arg, &self.methods) {
                let param = &arg.arg;
                let message = match is_lambda(name) {
                    true => format!(
                        "changes to '{param}' are lost when this lambda returns, since parameters \
                         are copies"
                    ),
                    false => format!(
                        "changes to '{param}' are lost when '{name}' returns, since parameters \
                         are copies; return it and assign the result where '{name}' is called"
                    ),
                };
                let mut diagnostic = Lint::LostChange.warning(span, message);
                if let Some(at) = labelable(arg.span) {
                    let label = format!("'{param}' is a copy of the value it is called with");
                    diagnostic = diagnostic.with_label(at, label);
                }
                self.diagnostics.push(diagnostic.with_note(VALUE_NOTE));
            }
        }

        // falling off the end returns no value, which must agree with every `ret`
        if !always_exits(body) && !self.unify(&ret, &Ty::Unit) {
            self.error(
                Code::ReturnType,
                name_span,
                format!("'{name}' does not return a value on every path"),
            );
        }
        self.function = None;
    }

    fn local(&self, name: &str) -> Option<usize> {
        self.function.as_ref()?.locals.get(name).copied()
    }

    /// Returns the file of the code being checked: the function's, or the entry file's for
    /// top-level code, which only it has.
    fn current_file(&self) -> FileId {
        self.function.as_ref().map_or(FileId::ENTRY, |f| f.file)
    }

    /// Returns whether the code being checked can name the enum or struct `name`
    /// ([`visible_type`]).
    fn sees_type(&self, name: &str) -> bool {
        visible_type(name, self.current_file())
    }

    fn set_local(&mut self, name: &str, symbol: usize) {
        if let Some(function) = &mut self.function {
            function.locals.insert(name.to_string(), symbol);
        }
    }

    /// Checks one assignment target against the type of the value assigned to it.
    fn check_target(&mut self, target: &Expr, found: &Ty, value_span: Span) {
        match &target.kind {
            ExprKind::Name { id, .. } => {
                let symbol = match self.resolve_name(id) {
                    Resolved::Variable(symbol) => symbol,
                    Resolved::Constant(symbol) => {
                        self.add_reference(target.span, symbol);
                        self.error(
                            Code::Constant,
                            target.span,
                            format!("'{id}' is a constant, so it cannot be assigned"),
                        );
                        return;
                    }
                    Resolved::Function(_) => {
                        self.error(
                            Code::AssignTarget,
                            target.span,
                            format!("cannot assign to function '{id}'"),
                        );
                        return;
                    }
                    Resolved::Builtin => {
                        self.error(
                            Code::AssignTarget,
                            target.span,
                            format!("cannot assign to builtin '{id}'"),
                        );
                        return;
                    }
                    Resolved::Enum(_) => {
                        self.error(
                            Code::AssignTarget,
                            target.span,
                            format!("cannot assign to enum '{id}'"),
                        );
                        return;
                    }
                    Resolved::Struct(_) => {
                        self.error(
                            Code::AssignTarget,
                            target.span,
                            format!("cannot assign to struct '{id}'"),
                        );
                        return;
                    }
                    // unreachable, since every assigned name is declared up front
                    Resolved::Undefined => return,
                };
                if self.symbols[symbol].span != target.span {
                    self.add_reference(target.span, symbol);
                }
                let expected = self.symbol_types[symbol].clone();
                self.expr_types.push((target.span, expected.clone()));
                if self.coercible == Some(value_span) && self.coerce(&expected, found, value_span) {
                    return;
                }
                if !self.unify(&expected, found) {
                    let message = format!(
                        "cannot assign {} to '{id}', which is {}",
                        self.show(found),
                        self.show(&expected)
                    );
                    let mut diagnostic = Code::Mismatch.error(value_span, message);
                    let first = &self.symbols[symbol];
                    let label = match first.kind {
                        SymbolKind::Parameter => Some(format!("'{id}' is a parameter")),
                        SymbolKind::Local | SymbolKind::Global => {
                            Some(format!("'{id}' is first assigned here"))
                        }
                        _ => None,
                    };
                    if let Some(label) = label
                        && first.span != target.span
                        && let Some(at) = labelable(first.span)
                    {
                        diagnostic = diagnostic.with_label(at, label);
                    }
                    self.diagnostics.push(diagnostic);
                }
            }
            ExprKind::Subscript { value, slice, .. } => {
                let (elem, indexed) = self.subscript_of(value, slice);
                if let Some(message) = indexed.change_error() {
                    self.error(Code::Unchangeable, target.span, message);
                    return;
                }
                if matches!(slice.kind, ExprKind::Slice { .. }) {
                    self.error(Code::Unchangeable, target.span, SLICE_CHANGE);
                    return;
                }
                if self.coercible != Some(value_span) || !self.coerce(&elem, found, value_span) {
                    self.expect(&elem, found, value_span);
                }
                self.check_change(value);
            }
            ExprKind::Attribute { value, attr, .. } => {
                let field = self.field_of(target, value, attr);
                self.expr_types.push((target.span, field.clone()));
                if self.coercible != Some(value_span) || !self.coerce(&field, found, value_span) {
                    self.expect(&field, found, value_span);
                }
                self.check_change(target);
            }
            ExprKind::Tuple { .. } => {
                if self.check_unpacking_names(target) {
                    self.unpack(target, found, value_span);
                } else {
                    // still declare each name, so the error does not lead to others
                    let mut names = Vec::new();
                    target_names(target, &mut names);
                    for name in names {
                        let unknown = self.fresh();
                        self.check_target(name, &unknown, value_span);
                    }
                }
            }
            _ => self.error(
                Code::AssignTarget,
                target.span,
                "cannot assign to this expression",
            ),
        }
    }

    /// Checks that the tuple target `target` holds only names and nested tuples of names, each
    /// name once, reporting the first that does not and returning whether all do.
    ///
    /// For example, `a, (b, c)` is fine, while `a, xs[0]` and `a, a` are errors.
    fn check_unpacking_names(&mut self, target: &Expr) -> bool {
        fn first_other(target: &Expr) -> Option<&Expr> {
            match &target.kind {
                ExprKind::Name { .. } => None,
                ExprKind::Tuple { elts, .. } => elts.iter().find_map(first_other),
                _ => Some(target),
            }
        }
        if let Some(other) = first_other(target) {
            self.error(
                Code::AssignTarget,
                other.span,
                "only names can be unpacked into, as in 'a, b = t'; assign an element on a line of \
                 its own",
            );
            return false;
        }
        let mut names = Vec::new();
        target_names(target, &mut names);
        for (i, name) in names.iter().enumerate() {
            let ExprKind::Name { id, .. } = &name.kind else {
                continue;
            };
            let repeated = names[..i].iter().any(
                |earlier| matches!(&earlier.kind, ExprKind::Name { id: other, .. } if other == id),
            );
            if repeated {
                self.error(
                    Code::Duplicate,
                    name.span,
                    format!("'{id}' is unpacked into more than once"),
                );
                return false;
            }
        }
        true
    }

    /// Assigns the fields of `found` to the names of the tuple target `target`, at any depth.
    ///
    /// For example, `q, r = (7, "x")` makes `q` an `int` and `r` a `str`, and unpacking a value not
    /// yet known, such as `xs.pop()` of an empty list, makes it a tuple.
    fn unpack(&mut self, target: &Expr, found: &Ty, value_span: Span) {
        let ExprKind::Tuple { elts, .. } = &target.kind else {
            self.check_target(target, found, value_span);
            return;
        };
        // lowering sizes each nested target from its type
        self.expr_types.push((target.span, found.clone()));
        let fields: Vec<Ty> = elts.iter().map(|_| self.fresh()).collect();
        let fits = match self.shallow(found) {
            Ty::Tuple(have) if have.len() != elts.len() => {
                let message = format!(
                    "cannot unpack {} into {} names; it has {} values",
                    self.show(found),
                    elts.len(),
                    have.len()
                );
                self.error(Code::Tuple, target.span, message);
                false
            }
            Ty::Tuple(_) | Ty::Var(_) => self.unify(&Ty::Tuple(fields.clone()), found),
            _ => {
                let message = format!(
                    "cannot unpack {}; only a tuple can be unpacked, as in 'a, b = (1, 2)'",
                    self.show(found)
                );
                self.error(Code::Tuple, target.span, message);
                false
            }
        };
        for (elt, field) in elts.iter().zip(fields) {
            // after an error, each name is still declared, with a type nothing pins down
            let field = if fits { field } else { self.fresh() };
            self.unpack(elt, &field, value_span);
        }
    }

    /// Checks that `list`, which a statement changes, is a variable, an element of one, or a
    /// field of one, since a change to any other value would be lost, and that a function changes
    /// only its own variables.
    ///
    /// For example, `f().append(1)` and a function's `names.append(x)` for a global `names` are
    /// errors, while `grid[0].append(1)` and `p.items.append(1)` are fine.
    fn check_change(&mut self, list: &Expr) {
        self.check_change_of(list, false);
    }

    /// Checks a change like [`Inference::check_change`] does, to a struct if `is_struct`, which
    /// errors call a value rather than a list.
    fn check_change_of(&mut self, list: &Expr, is_struct: bool) {
        let outside = self.changes_outside(list);
        self.check_change_with(list, is_struct, outside);
    }

    /// Returns whether a change to `list` would change a variable from outside the function
    /// being checked: a global, or a copy the lambda being checked captured.
    fn changes_outside(&self, list: &Expr) -> Outside {
        let ExprKind::Name { id, .. } = &place_root(list).kind else {
            return Outside::Nothing;
        };
        let Some(function) = &self.function else {
            return Outside::Nothing;
        };
        if function.captures.contains(id) {
            return Outside::Capture;
        }
        match self.local(id).is_none() && self.globals.contains_key(id) {
            true => Outside::Global,
            false => Outside::Nothing,
        }
    }

    /// Checks a change like [`Inference::check_change_of`] does, given whether it changes a
    /// variable from outside the function, `outside`, which `finish` cannot find out itself.
    fn check_change_with(&mut self, list: &Expr, is_struct: bool, outside: Outside) {
        if has_slice(list) {
            self.error(Code::Unchangeable, list.span, SLICE_CHANGE);
            return;
        }
        // a value inside a tuple, as in `t[0].append(1)`, cannot change
        let mut node = list;
        let mut field = is_struct;
        loop {
            match &node.kind {
                ExprKind::Subscript { value, .. } => {
                    if self.indexed_tuples.contains(&value.span) {
                        self.error(Code::Unchangeable, node.span, TUPLE_CHANGE);
                        return;
                    }
                    node = value;
                }
                ExprKind::Attribute { value, .. } => {
                    field = true;
                    node = value;
                }
                _ => break,
            }
        }
        let root = place_root(list);
        let ExprKind::Name { id, .. } = &root.kind else {
            let message = match field {
                true => "this value is not stored in a variable, so changing it has no effect",
                false => "this list is not stored in a variable, so changing it has no effect",
            };
            self.error(Code::Unchangeable, root.span, message);
            return;
        };
        match outside {
            Outside::Nothing => {}
            Outside::Global => self.diagnostics.push(
                Code::ChangeOutside.error(
                    root.span,
                    format!(
                        "a function cannot change the global '{id}'; pass it as an argument and \
                         return the changed value"
                    ),
                )
                .with_note(VALUE_NOTE),
            ),
            Outside::Capture => self.error(Code::ChangeOutside,
                root.span,
                format!(
                    "a lambda cannot change '{id}', since it holds a copy of the variable from \
                     outside it; write a function that takes '{id}' and returns the changed value"
                ),
            ),
        }
    }

    /// Finds what `name` refers to from the current scope.
    fn resolve_name(&self, name: &str) -> Resolved {
        if let Some(symbol) = self.local(name) {
            return Resolved::Variable(symbol);
        }
        if let Some(&symbol) = self.globals.get(name) {
            return Resolved::Variable(symbol);
        }
        if let Some(&symbol) = self.constants.get(name) {
            return Resolved::Constant(symbol);
        }
        if self.functions.contains_key(name) {
            return Resolved::Function(name.to_string());
        }
        if self.enums.contains_key(name) && self.sees_type(name) {
            return Resolved::Enum(name.to_string());
        }
        if self.structs.contains_key(name) && self.sees_type(name) {
            return Resolved::Struct(name.to_string());
        }
        // a prelude variant is only ever read as `option.some`, but no variable may take its name
        if is_builtin(name) || is_reserved(name) {
            return Resolved::Builtin;
        }
        Resolved::Undefined
    }

    ////////////////////////////////////////////////////////////////
    // expressions
    ////////////////////////////////////////////////////////////////

    /// Infers the type of an expression used as a value, recording it by span. A call that
    /// returns no value is reported, since only a statement can be one.
    fn infer(&mut self, expr: &Expr) -> Ty {
        let ty = self.infer_kind(expr);
        self.expr_types.push((expr.span, ty.clone()));
        if self.shallow(&ty) == Ty::Unit {
            if changed_receiver(expr, &self.methods).is_some() {
                // a method that changes a list already said it can only be a statement
                return self.fresh();
            }
            let called = match &expr.kind {
                ExprKind::Call { func, .. } => match &func.kind {
                    ExprKind::Name { id, .. } => Some(id.as_str()),
                    ExprKind::Attribute { attr, .. } => Some(attr.as_str()),
                    _ => None,
                },
                _ => None,
            };
            let message = match called {
                Some(name) => format!(
                    "'{name}' returns no value, so it can only be called as a statement of its \
                     own"
                ),
                None => "this has no value".to_string(),
            };
            self.error(Code::NoValue, expr.span, message);
            return self.fresh();
        }
        ty
    }

    /// Returns the span of the name `attr` at the end of `func`, the attribute `value.attr`.
    fn attr_span(func: &Expr, attr: &str) -> Span {
        let end = func.span.end;
        let start = Pos::new(end.line, end.col.saturating_sub(attr.chars().count()));
        Span::new(start, end).in_file(func.span.file)
    }

    /// Reports a use of the enum `id` as a value, which only its variants are.
    fn enum_as_value(&mut self, span: Span, id: &str) {
        let example = self
            .enums
            .get(id)
            .and_then(|info| info.variants.first())
            .map_or_else(String::new, |v| format!(", as in '{id}.{}'", v.name));
        if let Some(info) = self.enums.get(id) {
            let symbol = info.symbol;
            self.add_reference(span, symbol);
        }
        self.error(
            Code::NotAValue,
            span,
            format!("'{id}' is an enum, so a value of it is one of its variants{example}"),
        );
    }

    /// Reports a use of the struct `id` as a value, which only a call of it makes.
    fn struct_as_value(&mut self, span: Span, id: &str) {
        if let Some(info) = self.structs.get(id) {
            let symbol = info.symbol;
            self.add_reference(span, symbol);
        }
        let example = self.struct_example(id);
        self.error(
            Code::NotAValue,
            span,
            format!("'{id}' is a struct, so a value of it is made with a call, as in '{example}'"),
        );
    }

    /// Writes a call that makes a value of the struct `id`, naming each field, such as
    /// `Point(x=..., y=...)`.
    fn struct_example(&self, id: &str) -> String {
        let fields: Vec<String> = self.structs.get(id).map_or_else(Vec::new, |info| {
            info.fields
                .iter()
                .map(|f| format!("{}=...", f.name))
                .collect()
        });
        format!("{id}({})", fields.join(", "))
    }

    /// Infers `Name(field=value, ...)`, which makes a value of the struct `name` from a value for
    /// each of its fields, given in any order, and returns the struct's type. Each value is
    /// inferred in the order it is written, which is the order both backends evaluate them in.
    ///
    /// For example, `Point(y=2.0, x=1.0)` is a `Point` if both of its fields are floats.
    /// Returns the type a call of `id` at `span` with `count` positional values and no named
    /// ones converts to, if it is a conversion: a builtin type's name, a struct's with one
    /// value, or a type parameter's of the function being checked.
    fn conversion_target(&mut self, span: Span, id: &str, count: usize) -> Option<Ty> {
        let builtin = match id {
            "int" => Some(Ty::Int),
            "float" => Some(Ty::Float),
            "str" => Some(Ty::Str),
            "bytes" => Some(Ty::Bytes),
            "bool" => Some(Ty::Bool),
            "list" => Some(Ty::List(Box::new(self.fresh()))),
            "set" => {
                let elem = self.fresh();
                self.require(Code::MapKey, elem.clone(), MAP_KEYS, span, SET_ELEMENT);
                Some(set_of(elem))
            }
            _ => None,
        };
        let resolved = self.resolve_name(id);
        if let Some(ty) = builtin
            && matches!(resolved, Resolved::Builtin | Resolved::Undefined)
        {
            return Some(ty);
        }
        match resolved {
            Resolved::Struct(name) if count == 1 => {
                self.add_reference(span, self.structs[&name].symbol);
                let args = self.fresh_args(&name);
                Some(Ty::Struct(name, args))
            }
            // a trait makes a trait value of any value of a type that implements it
            Resolved::Undefined
                if count == 1 && self.traits.contains_key(id) && visible_type(id, span.file) =>
            {
                self.add_reference(span, self.traits[id].symbol);
                self.trait_types.push((span, id.to_string()));
                self.trait_values.insert(id.to_string());
                Some(Ty::Trait(id.to_string()))
            }
            Resolved::Undefined => {
                let function = self.function.as_ref()?.name.clone();
                let param = self
                    .functions
                    .get(&function)?
                    .type_params
                    .iter()
                    .copied()
                    .find(|&p| self.type_params[p].name == id)?;
                self.add_reference(span, self.type_params[param].symbol);
                Some(Ty::Param(param))
            }
            _ => None,
        }
    }

    /// Infers the conversion `id(value)` to `target`, through the prelude's `from` or
    /// `try_from`, which gives a `target` or a `result[target, str]`.
    fn infer_conversion(&mut self, call: &Expr, id: &str, target: Ty, args: &[Expr]) -> Ty {
        let arg_types: Vec<Ty> = args.iter().map(|arg| self.infer(arg)).collect();
        let ([arg], [source]) = (args, arg_types.as_slice()) else {
            self.arity_error(call.span, id, "1", args.len());
            return self.fresh();
        };
        if let Ty::Trait(_) = target {
            // the value becomes a trait value, which converts to itself
            if !self.coerce(&target, source, arg.span) {
                self.expect(&target, source, arg.span);
            }
            self.conversions.push((
                call.span,
                ConversionInfo {
                    target: target.clone(),
                    source: target.clone(),
                    fallible: false,
                    function: None,
                    bound: None,
                },
            ));
            return target;
        }
        let result = self.fresh();
        let pending = PendingConversion {
            call: call.span,
            arg: arg.span,
            target,
            source: source.clone(),
            result: result.clone(),
        };
        if let Some(pending) = self.settle_conversion(pending, false) {
            self.deferred_conversions.push(pending);
        }
        result
    }

    /// Settles a conversion, reporting it if it has no impl, or gives it back if the value's
    /// type is not known yet and this is not the `last` chance.
    fn settle_conversion(
        &mut self,
        pending: PendingConversion,
        last: bool,
    ) -> Option<PendingConversion> {
        let target = self.shallow(&pending.target);
        let source = self.shallow(&pending.source);
        if target != Ty::Str && matches!(source, Ty::Var(_)) {
            if !last {
                return Some(pending);
            }
            self.error(
                Code::UnknownType,
                pending.arg,
                "the type of this value must be known before it is converted",
            );
            return None;
        }
        let found = match self.builtin_conversion(&target, &source) {
            Some(fallible) => Ok(ConversionInfo {
                target: target.clone(),
                source: source.clone(),
                fallible,
                function: None,
                bound: None,
            }),
            None => self.impl_conversion(pending.call, &target, &source),
        };
        match found {
            Ok(info) => {
                let ty = match info.fallible {
                    true => Ty::Enum(RESULT.to_string(), vec![target, Ty::Str]),
                    false => target,
                };
                self.unify(&pending.result, &ty);
                self.conversions.push((pending.call, info));
            }
            Err(message) => self.error(Code::Conversion, pending.arg, message),
        }
        None
    }

    /// Returns whether a value of `source` converts to `target`, both known, as
    /// [`builtin_conversion`] says, and if so whether that may fail.
    fn builtin_conversion(&mut self, target: &Ty, source: &Ty) -> Option<bool> {
        match (target, source) {
            (Ty::Str, _) => Some(false),
            (Ty::Float, Ty::Int) => Some(false),
            (Ty::Int, Ty::Float | Ty::Str) | (Ty::Float, Ty::Str) => Some(true),
            (Ty::Bytes, Ty::List(elem)) if self.may_match(elem, &Ty::Int, false) => {
                self.unify(elem, &Ty::Int);
                Some(true)
            }
            // a set from a list's elements, and a list from a set's
            (Ty::Map(key, value), Ty::List(elem)) | (Ty::List(elem), Ty::Map(key, value))
                if is_no_value(&self.resolve(value)) && self.may_match(key, elem, false) =>
            {
                self.unify(key, elem);
                Some(false)
            }
            // every type converts from itself, its type arguments as they are
            (target, source)
                if self.may_match(target, source, false)
                    && std::mem::discriminant(target) == std::mem::discriminant(source)
                    && match (target, source) {
                        (Ty::Struct(a, _), Ty::Struct(b, _)) | (Ty::Enum(a, _), Ty::Enum(b, _)) => {
                            a == b
                        }
                        _ => true,
                    } =>
            {
                self.unify(target, source).then_some(false)
            }
            _ => None,
        }
    }

    /// Finds the impl of `from` or `try_from` that converts a `source` to a `target`, the
    /// impl of the target's type or, for a type parameter, its bound, recording the call at
    /// `call` of its function, or returns why there is none.
    fn impl_conversion(
        &mut self,
        call: Span,
        target: &Ty,
        source: &Ty,
    ) -> Result<ConversionInfo, String> {
        let shown = self.show(source);
        if let Ty::Param(param) = target {
            let name = self.type_params[*param].name.clone();
            let bounds: Vec<TraitBound> = self.type_params[*param]
                .bounds
                .iter()
                .filter(|b| {
                    [FROM, TRY_FROM].contains(&b.name.as_str())
                        && self.may_match(&b.args[0], source, false)
                })
                .cloned()
                .collect();
            let [bound] = bounds.as_slice() else {
                return Err(match bounds.is_empty() {
                    true => format!(
                        "cannot convert {shown} to '{name}', since '{name}' may be any type; \
                         bound it, as in '[{name}: from[{shown}]]'"
                    ),
                    false => format!(
                        "'{name}' converts from {shown} through both 'from' and 'try_from', so \
                         this could mean either"
                    ),
                });
            };
            self.unify(&bound.args[0], source);
            return Ok(ConversionInfo {
                target: target.clone(),
                source: source.clone(),
                fallible: bound.name == TRY_FROM,
                function: None,
                bound: Some(bound.name.clone()),
            });
        }
        let not_found = || match target {
            Ty::Struct(..) => {
                let target = self.show(target);
                format!(
                    "cannot convert {shown} to {target}; say how with 'impl from[{shown}] for {target}:'"
                )
            }
            _ => format!("cannot convert {shown} to {}", self.show(target)),
        };
        let Some(key) = ty_key(target) else {
            return Err(not_found());
        };
        let type_args = match target {
            Ty::Struct(_, args) => args.clone(),
            _ => vec![],
        };
        for trait_ in [FROM, TRY_FROM] {
            let Some(pattern) = self.impl_for(target, trait_, std::slice::from_ref(source)) else {
                continue;
            };
            let method = format!("{trait_}{}", self.method_suffix(&pattern));
            if !self
                .struct_methods
                .get(&key)
                .is_some_and(|methods| methods.contains_key(&method))
            {
                // its block was reported
                continue;
            }
            let (function, copy) = self.method_function(&key, &type_args, &method);
            let (params, _) = self.instantiate(call, &function, copy);
            self.unify(&params[0], source);
            return Ok(ConversionInfo {
                target: target.clone(),
                source: source.clone(),
                fallible: trait_ == TRY_FROM,
                function: Some(function),
                bound: None,
            });
        }
        Err(not_found())
    }

    fn infer_struct(
        &mut self,
        call: &Expr,
        func: &Expr,
        name: &str,
        args: &[Expr],
        keywords: &[Keyword],
    ) -> Ty {
        let symbol = self.structs[name].symbol;
        self.add_reference(func.span, symbol);
        self.expr_types.push((func.span, Ty::Unit));
        for arg in args {
            self.infer(arg);
        }
        // each value fills in the struct's type parameters with types of its own
        let type_args = self.fresh_args(name);
        let struct_ty = Ty::Struct(name.to_string(), type_args.clone());
        // only the struct's own file sets its private fields, so only it makes one
        let private = self.structs[name]
            .fields
            .iter()
            .any(|f| f.name.starts_with('_'));
        if private && self.symbols[symbol].span.file != call.span.file {
            let (module, short) = name.rsplit_once('.').unwrap_or(("", name));
            self.error(
                Code::PrivateField,
                call.span,
                format!("'{short}' has private fields, so only module '{module}' makes one"),
            );
            for keyword in keywords {
                self.infer(&keyword.value);
            }
            return struct_ty;
        }
        let type_params = self.structs[name].type_params.clone();
        let mut given: Vec<&str> = vec![];
        for keyword in keywords {
            let hint = self.structs[name]
                .fields
                .iter()
                .find(|f| f.name == keyword.arg)
                .map(|f| f.ty.clone());
            let found = self.infer_expecting(&keyword.value, hint.as_ref());
            let field = self.structs[name]
                .fields
                .iter()
                .find(|f| f.name == keyword.arg)
                .map(|f| (f.symbol, Self::substitute(&f.ty, &type_params, &type_args)));
            let Some((field_symbol, ty)) = field else {
                self.error(
                    Code::Construction,
                    keyword.arg_span,
                    format!("'{name}' has no field '{}'", keyword.arg),
                );
                continue;
            };
            self.add_reference(keyword.arg_span, field_symbol);
            if given.contains(&keyword.arg.as_str()) {
                self.error(
                    Code::Construction,
                    keyword.arg_span,
                    format!("field '{}' is given more than once", keyword.arg),
                );
                continue;
            }
            given.push(&keyword.arg);
            self.expect_value(&ty, &found, keyword.value.span, None);
        }
        if !args.is_empty() {
            let example = self.struct_example(name);
            self.error(
                Code::Construction,
                call.span,
                format!("a struct's values are named, as in '{example}'"),
            );
            return struct_ty;
        }
        let missing: Vec<String> = self.structs[name]
            .fields
            .iter()
            .filter(|f| !given.contains(&f.name.as_str()))
            .map(|f| format!("'{}'", f.name))
            .collect();
        if !missing.is_empty() {
            let (noun, names) = match &missing[..] {
                [only] => ("field", only.clone()),
                [rest @ .., last] => ("fields", format!("{} and {last}", rest.join(", "))),
                [] => unreachable!(),
            };
            self.error(
                Code::Construction,
                call.span,
                format!("missing {noun} {names} for '{name}'"),
            );
        }
        struct_ty
    }

    /// Infers `base.attr`, the field `attr` of a struct, written as `expr`, and returns the
    /// field's type.
    ///
    /// For example, `p.x` is a `float` if `p` is a `Point` whose `x` is a `float`.
    fn field_of(&mut self, expr: &Expr, base: &Expr, attr: &str) -> Ty {
        let base_ty = self.infer(base);
        let attr_span = Self::attr_span(expr, attr);
        match self.shallow(&base_ty) {
            Ty::Struct(name, args) => self.struct_field(&name, &args, attr, attr_span),
            Ty::Var(_) if self.is_global_in_function(base) => {
                // a function checked before the global's assignment, which makes it a struct
                let result = self.fresh();
                self.deferred_fields.push(DeferredField {
                    value_ty: base_ty,
                    attr: attr.to_string(),
                    attr_span,
                    result: result.clone(),
                });
                result
            }
            Ty::Var(_) => {
                let hint = match &base.kind {
                    ExprKind::Name { id, .. } if self.is_lambda_parameter(id) => format!(
                        "; give the lambda's parameter its type, as in '|{id}: Point| {id}.{attr}'"
                    ),
                    _ => String::new(),
                };
                self.error(
                    Code::UnknownType,
                    base.span,
                    format!(
                        "the type of this value must be known before its field '{attr}' is \
                         read{hint}"
                    ),
                );
                self.fresh()
            }
            other => {
                if METHODS.contains(&attr) {
                    self.error(
                        Code::CallForm,
                        expr.span,
                        format!("'{attr}' is a method, so it can only be called"),
                    );
                } else {
                    let message = format!("{} has no field '{attr}'", self.show(&other));
                    self.error(Code::NoMember, attr_span, message);
                }
                self.fresh()
            }
        }
    }

    /// Returns the type of field `attr` of the struct type `name[args]`, recording the reference
    /// to it at `attr_span`, or reports that there is no such field.
    fn struct_field(&mut self, name: &str, args: &[Ty], attr: &str, attr_span: Span) -> Ty {
        let field = self.structs.get(name).and_then(|info| {
            info.fields
                .iter()
                .find(|f| f.name == attr)
                .map(|f| (f.symbol, Self::substitute(&f.ty, &info.type_params, args)))
        });
        match field {
            Some((symbol, ty)) => {
                self.add_reference(attr_span, symbol);
                self.private_field(name, attr, attr_span);
                ty
            }
            None => {
                let is_method = self.has_struct_method(name, attr);
                let message = if METHODS.contains(&attr) || is_method {
                    format!("'{attr}' is a method, so it can only be called")
                } else {
                    format!("'{name}' has no field '{attr}'")
                };
                self.error(Code::NoMember, attr_span, message);
                self.fresh()
            }
        }
    }

    /// Reports the field `field` of the struct `name` at `span` if it is private, its name
    /// starting with `_`, and `span` is in another file than the struct, returning whether it
    /// did.
    ///
    /// For example, `b._area` in `main.stn` is reported for a `Box` that `shapes.stn` defines,
    /// while `self._area` in a method of `shapes.stn` is not.
    fn private_field(&mut self, name: &str, field: &str, span: Span) -> bool {
        if !field.starts_with('_') {
            return false;
        }
        let Some(info) = self.structs.get(name) else {
            return false;
        };
        if self.symbols[info.symbol].span.file == span.file
            || !info.fields.iter().any(|f| f.name == field)
        {
            return false;
        }
        let (module, short) = name.rsplit_once('.').unwrap_or(("", name));
        let message = format!("the field '{field}' of '{short}' is private to module '{module}'");
        self.error(Code::PrivateField, span, message);
        true
    }

    /// Settles a field read from a global that was not known when it was found.
    fn settle_field(&mut self, deferred: DeferredField) {
        match self.shallow(&deferred.value_ty) {
            Ty::Struct(name, args) => {
                let field = self.struct_field(&name, &args, &deferred.attr, deferred.attr_span);
                self.expect(&field, &deferred.result, deferred.attr_span);
            }
            other => {
                let message = format!("{} has no field '{}'", self.show(&other), deferred.attr);
                self.error(Code::NoMember, deferred.attr_span, message);
            }
        }
    }

    /// Infers the variant `enum_name.variant` of an enum the program defines, written as `func`
    /// (whose value names the enum), with the values `args` if it is called, and returns the
    /// enum's type.
    ///
    /// For example, `Shape.Circle(1.0)` is a `Shape` if `Circle` holds one `float`, and
    /// `Shape.Empty` is one if `Empty` holds nothing.
    fn infer_variant(
        &mut self,
        expr: &Expr,
        func: &Expr,
        enum_name: &str,
        variant: &str,
        args: Option<&[Expr]>,
    ) -> Ty {
        let arg_types: Vec<Ty> = args
            .unwrap_or_default()
            .iter()
            .map(|arg| self.infer(arg))
            .collect();
        // each value fills in the enum's type parameters with types of its own
        let type_args = self.fresh_args(enum_name);
        let enum_ty = Ty::Enum(enum_name.to_string(), type_args.clone());
        let ExprKind::Attribute { value, .. } = &func.kind else {
            return enum_ty;
        };
        let info = &self.enums[enum_name];
        let enum_symbol = info.symbol;
        let type_params = info.type_params.clone();
        let found = info.variants.iter().find(|v| v.name == variant).map(|v| {
            let fields = v
                .fields
                .iter()
                .map(|f| Self::substitute(f, &type_params, &type_args))
                .collect::<Vec<Ty>>();
            (v.symbol, fields)
        });
        self.add_reference(value.span, enum_symbol);
        let attr_span = Self::attr_span(func, variant);
        let Some((symbol, fields)) = found else {
            self.error(
                Code::NoMember,
                attr_span,
                format!("'{enum_name}' has no variant '{variant}'"),
            );
            return enum_ty;
        };
        self.add_reference(attr_span, symbol);
        let written = if prints_bare(enum_name) {
            variant.to_string()
        } else {
            format!("{enum_name}.{variant}")
        };
        if let Some(args) = args
            && !args.is_empty()
            && let Some(example) = self.named_variant_example(enum_name, variant)
        {
            self.error(
                Code::Construction,
                expr.span,
                format!("a named variant's values are named, as in '{example}'"),
            );
            return enum_ty;
        }
        match args {
            None if !fields.is_empty() => {
                let count = values_phrase(fields.len());
                self.error(
                    Code::Construction,
                    expr.span,
                    format!(
                        "'{written}' holds {count}, so make one with a call, as in '{written}(...)'"
                    ),
                );
            }
            Some(_) if fields.is_empty() => {
                self.error(
                    Code::Construction,
                    expr.span,
                    format!(
                        "'{written}' holds no values, so it is written without parentheses, as \
                         '{written}'"
                    ),
                );
            }
            Some(args) if args.len() != fields.len() => {
                let verb = if args.len() == 1 { "was" } else { "were" };
                self.error(
                    Code::Construction,
                    expr.span,
                    format!(
                        "'{written}' holds {}, but {} {verb} given",
                        values_phrase(fields.len()),
                        args.len()
                    ),
                );
            }
            Some(args) => {
                for ((field, arg_ty), arg) in fields.iter().zip(&arg_types).zip(args) {
                    self.expect_value(field, arg_ty, arg.span, None);
                }
            }
            None => {}
        }
        enum_ty
    }

    /// Infers `enum_name.variant(name=value, ...)`, a named variant made with its values named in
    /// any order, written as `call`, evaluating the values in the order they are written, and
    /// returns the enum's type.
    ///
    /// For example, `Shape.Rect(h=2.0, w=1.0)` is a `Shape` if `Rect` holds `w: float` and
    /// `h: float`.
    fn infer_named_variant(
        &mut self,
        call: &Expr,
        func: &Expr,
        enum_name: &str,
        variant: &str,
        args: &[Expr],
        keywords: &[Keyword],
    ) -> Ty {
        for arg in args {
            self.infer(arg);
        }
        let found: Vec<Ty> = keywords.iter().map(|k| self.infer(&k.value)).collect();
        let type_args = self.fresh_args(enum_name);
        let enum_ty = Ty::Enum(enum_name.to_string(), type_args.clone());
        let ExprKind::Attribute { value, .. } = &func.kind else {
            return enum_ty;
        };
        let info = &self.enums[enum_name];
        let enum_symbol = info.symbol;
        let type_params = info.type_params.clone();
        let found_variant = info.variants.iter().find(|v| v.name == variant).map(|v| {
            let fields = v
                .fields
                .iter()
                .map(|f| Self::substitute(f, &type_params, &type_args))
                .collect::<Vec<Ty>>();
            (v.symbol, fields, v.names.clone())
        });
        self.add_reference(value.span, enum_symbol);
        let attr_span = Self::attr_span(func, variant);
        let Some((symbol, fields, names)) = found_variant else {
            self.error(
                Code::NoMember,
                attr_span,
                format!("'{enum_name}' has no variant '{variant}'"),
            );
            return enum_ty;
        };
        self.add_reference(attr_span, symbol);
        let written = format!(
            "{}.{variant}",
            enum_name.rsplit('.').next().unwrap_or(enum_name)
        );
        let Some(names) = names else {
            self.error(
                Code::Construction,
                keywords[0].arg_span,
                format!("'{written}' takes its values in order, without names"),
            );
            return enum_ty;
        };
        let mut given: Vec<&str> = vec![];
        for (keyword, found) in keywords.iter().zip(&found) {
            let Some(position) = names.iter().position(|(n, _)| *n == keyword.arg) else {
                self.error(
                    Code::Construction,
                    keyword.arg_span,
                    format!("'{written}' has no field '{}'", keyword.arg),
                );
                continue;
            };
            self.add_reference(keyword.arg_span, names[position].1);
            if given.contains(&keyword.arg.as_str()) {
                self.error(
                    Code::Construction,
                    keyword.arg_span,
                    format!("field '{}' is given more than once", keyword.arg),
                );
                continue;
            }
            given.push(&keyword.arg);
            self.expect_value(&fields[position], found, keyword.value.span, None);
        }
        if !args.is_empty() {
            let example = self
                .named_variant_example(enum_name, variant)
                .unwrap_or_default();
            self.error(
                Code::Construction,
                call.span,
                format!("a named variant's values are named, as in '{example}'"),
            );
            return enum_ty;
        }
        let missing: Vec<String> = names
            .iter()
            .filter(|(n, _)| !given.contains(&n.as_str()))
            .map(|(n, _)| format!("'{n}'"))
            .collect();
        if !missing.is_empty() {
            let (noun, names) = match &missing[..] {
                [only] => ("field", only.clone()),
                [rest @ .., last] => ("fields", format!("{} and {last}", rest.join(", "))),
                [] => unreachable!(),
            };
            self.error(
                Code::Construction,
                call.span,
                format!("missing {noun} {names} for '{written}'"),
            );
        }
        enum_ty
    }

    /// Returns how the named variant `variant` of the enum `enum_name` is made, as
    /// `Shape.Rect(w=..., h=...)`, or nothing if its values are unnamed.
    fn named_variant_example(&self, enum_name: &str, variant: &str) -> Option<String> {
        let info = self.enums.get(enum_name)?;
        let names = info
            .variants
            .iter()
            .find(|v| v.name == variant)?
            .names
            .as_ref()?;
        let short = enum_name.rsplit('.').next().unwrap_or(enum_name);
        let values: Vec<String> = names.iter().map(|(n, _)| format!("{n}=...")).collect();
        Some(format!("{short}.{variant}({})", values.join(", ")))
    }

    /// Returns whether `name` is an enum whose name no variable may take: any but the prelude's,
    /// whose variants are written alone, so that a value may be named `result`.
    fn value_enum(&self, name: &str) -> bool {
        self.enums.contains_key(name) && !prints_bare(name) && self.sees_type(name)
    }

    /// Returns whether `name` is a struct whose name no variable may take: any but the prelude's,
    /// so that a value may be named `output`. A function still may not take it, since a call of
    /// the name makes the struct.
    fn value_struct(&self, name: &str) -> bool {
        self.structs
            .get(name)
            .is_some_and(|info| self.symbols[info.symbol].span.file != FileId::PRELUDE)
            && self.sees_type(name)
    }

    /// Returns the name of the enum `value` names, if it is one, as in `Shape` in `Shape.Circle`.
    fn enum_named(&self, value: &Expr) -> Option<String> {
        let ExprKind::Name { id, .. } = &value.kind else {
            return None;
        };
        if value.is_unwritten() && self.enums.contains_key(id) {
            return Some(id.clone());
        }
        match self.resolve_name(id) {
            Resolved::Enum(name) => Some(name),
            _ => None,
        }
    }

    /// Returns the name of the struct `value` names, if it is one, as in `Point` in
    /// `Point.origin()`.
    fn struct_named(&self, value: &Expr) -> Option<String> {
        let ExprKind::Name { id, .. } = &value.kind else {
            return None;
        };
        match self.resolve_name(id) {
            Resolved::Struct(name) => Some(name),
            _ => None,
        }
    }

    /// Infers a call of the associated function `name` of the struct `owner`, written as `func`
    /// (whose value names the struct), and returns its result's type.
    ///
    /// For example, `Point.origin()` is a `Point` if `impl Point:` holds
    /// `fn origin() -> Point:`.
    fn infer_associated(
        &mut self,
        call: &Expr,
        func: &Expr,
        value: &Expr,
        owner: &str,
        name: &str,
        args: &[Expr],
    ) -> Ty {
        let arg_types: Vec<Ty> = args.iter().map(|arg| self.infer(arg)).collect();
        let name_span = Self::attr_span(func, name);
        let symbol = self.structs[owner].symbol;
        self.add_reference(value.span, symbol);
        self.expr_types.push((func.span, Ty::Unit));
        let method = self
            .struct_methods
            .get(owner)
            .and_then(|methods| methods.get(name))
            .map(|method| (method.symbol, method.has_self));
        let short = struct_display(owner);
        // a trait's default method always has `self`, so this is a function of the struct's
        let symbol = match method {
            None => {
                self.error(
                    Code::NoMember,
                    name_span,
                    format!("'{short}' has no function '{name}'"),
                );
                return self.fresh();
            }
            Some((_, true)) => {
                self.error(
                    Code::CallForm,
                    name_span,
                    format!("'{name}' is a method, so call it on a value, as in 'value.{name}()'"),
                );
                return self.fresh();
            }
            Some((symbol, false)) => symbol,
        };
        self.add_reference(name_span, symbol);
        let function = format!("{owner}.{name}");
        let type_args = self.fresh_args(owner);
        let (params, ret) = self.instantiate(call.span, &function, type_args);
        self.methods.insert(
            call.span,
            Method {
                function: function.clone(),
                receiver: false,
                changes: false,
                implementations: None,
                trait_args: vec![],
            },
        );
        if params.len() != args.len() {
            let defined = self.functions[&function].name_span;
            self.arity_error_at(call.span, name, params.len(), args.len(), defined);
            return ret;
        }
        self.expect_args(Some(&function), 0, &params, &arg_types, args);
        ret
    }

    /// Infers a call of the method `name` on `receiver`, a value of the struct `owner`, and
    /// returns its result's type. A method that changes `self` changes the receiver, so the call
    /// must be a statement of its own or the value of an assignment, and the receiver a variable
    /// or a place in one, as for `append`.
    ///
    /// For example, `p.norm()` is a `float` if `impl Point:` holds `fn norm(self) -> float:`.
    fn infer_struct_method(
        &mut self,
        call: &Expr,
        func: &Expr,
        receiver: &Expr,
        (owner, type_args): (&str, &[Ty]),
        name: &str,
        args: &[Expr],
    ) -> Ty {
        let arg_types: Vec<Ty> = args.iter().map(|arg| self.infer(arg)).collect();
        let name_span = Self::attr_span(func, name);
        let short = struct_display(owner);
        let method = self
            .struct_methods
            .get(owner)
            .and_then(|methods| methods.get(name))
            .map(|method| (method.symbol, method.has_self, method.changes));
        if method.is_none() && self.has_struct_method(owner, name) {
            let shown = match builtin_key_type(owner) {
                Some(_) => owner.to_string(),
                None => self.show(&Ty::Struct(owner.to_string(), type_args.to_vec())),
            };
            let candidates = self.struct_candidates(owner, type_args, name);
            return self.call_candidates(
                call,
                (func, receiver),
                (name, &shown),
                candidates,
                &arg_types,
                args,
            );
        }
        let (symbol, changes) = match method {
            None if self.function_field(owner, type_args, name).is_some() => {
                let spans: Vec<Span> = args.iter().map(|arg| arg.span).collect();
                let typed: Vec<(Ty, Span)> = arg_types.into_iter().zip(spans).collect();
                return self.field_call(call.span, (owner, type_args), name, name_span, &typed);
            }
            None => {
                let mut message = match builtin_key_type(owner) {
                    Some(_) => format!("{owner} has no method '{name}'"),
                    None => format!("'{short}' has no method '{name}'"),
                };
                if self.struct_field_ty(owner, name).is_some() {
                    message.push_str(&format!(
                        "; '{name}' is a field of '{short}', so read it without parentheses"
                    ));
                    self.error(Code::NoMember, name_span, message);
                } else {
                    let methods = self.method_names(owner);
                    let mut diagnostic = Code::NoMember.error(name_span, message);
                    if let Some(like) = similar(name, methods.iter().map(String::as_str)) {
                        diagnostic = diagnostic.with_help(format!("did you mean '{like}'?"));
                    }
                    self.diagnostics.push(diagnostic);
                }
                return self.fresh();
            }
            Some((_, false, _)) => {
                self.error(
                    Code::CallForm,
                    name_span,
                    format!(
                        "'{name}' has no 'self', so call it on the struct, as in \
                         '{short}.{name}()'"
                    ),
                );
                return self.fresh();
            }
            Some((symbol, true, changes)) => (symbol, changes),
        };
        self.add_reference(name_span, symbol);
        // a method whose name starts with `_` is private to its struct's file, as a field is
        if name.starts_with('_')
            && let Some(info) = self.structs.get(owner)
            && self.symbols[info.symbol].span.file != name_span.file
        {
            let (module, short) = owner.rsplit_once('.').unwrap_or(("", owner));
            let message =
                format!("the method '{name}' of '{short}' is private to module '{module}'");
            self.error(Code::PrivateField, name_span, message);
        }
        let (function, type_args) = self.method_function(owner, type_args, name);
        let (mut params, ret) = self.instantiate(call.span, &function, type_args);
        params.remove(0);
        self.methods.insert(
            call.span,
            Method {
                function: function.clone(),
                receiver: true,
                changes,
                implementations: None,
                trait_args: vec![],
            },
        );
        self.check_method_args(call, (name, Some(&function)), &params, &arg_types, args);
        if changes {
            self.check_changing_call(call.span, receiver, name, &ret);
            self.check_change_of(receiver, true);
        }
        ret
    }

    /// Checks `receiver.m(args)`, a method of lists that the prelude's function `function`
    /// gives, as a call of that function with the list first, so `xs.map(f)` is checked as
    /// `prelude.map(xs, f)` would be, and calls the copy for its types. Only `sort_by_key`
    /// changes its list, to what its function returns, so it gives no value.
    fn infer_prelude_method(
        &mut self,
        call: &Expr,
        receiver: &Expr,
        receiver_ty: &Ty,
        function: &str,
        args: &[Expr],
        arg_types: &[Ty],
    ) -> Ty {
        let name = function.rsplit('.').next().unwrap_or(function);
        let count = self.functions[function].type_params.len();
        let type_args = (0..count).map(|_| self.fresh()).collect();
        let (params, ret) = self.instantiate(call.span, function, type_args);
        // the prelude's `min`, `max`, and `clamp` take any value, whose type's bound is checked
        // with the call's
        if ORD_METHODS.contains(&name) {
            self.unify(&params[0], receiver_ty);
        } else if !self.unify(&params[0], receiver_ty) {
            let message = format!(
                "'{name}' is a method of lists, but this is {}",
                self.show(receiver_ty)
            );
            self.error(Code::NoMember, receiver.span, message);
        }
        self.check_method_args(call, (name, None), &params[1..], arg_types, args);
        if changes_receiver(name) {
            return Ty::Unit;
        }
        self.methods.insert(
            call.span,
            Method {
                function: function.to_string(),
                receiver: true,
                changes: false,
                implementations: None,
                trait_args: vec![],
            },
        );
        self.prelude_result(function, ret)
    }

    /// Returns the type a call of the prelude method `function` gives, from `ret`, its function's:
    /// the same, except that the prelude's `clamp` gives first whether its bounds are in order,
    /// which the call turns into a runtime error, so the call gives only the value.
    fn prelude_result(&self, function: &str, ret: Ty) -> Ty {
        if function == PRELUDE_CLAMP
            && let Ty::Tuple(values) = self.shallow(&ret)
            && let [_, value] = values.as_slice()
        {
            return value.clone();
        }
        ret
    }

    /// Returns the type of the field `field` of the struct type `owner[args]` if it holds a
    /// function, which `p.field(x)` then calls.
    fn function_field(&self, owner: &str, args: &[Ty], field: &str) -> Option<Ty> {
        let ty = self.field_type(owner, args, field)?;
        matches!(self.shallow(&ty), Ty::Fn(..)).then_some(ty)
    }

    /// Checks the call at `call` of the function the field `field` of a value of the struct
    /// type `owner[type_args]` holds, written at `name_span`, with arguments of the types and
    /// at the spans of `args`, and returns what it returns.
    ///
    /// For example, with `run: fn(int) -> int`, `s.run(2)` is an `int`.
    fn field_call(
        &mut self,
        call: Span,
        (owner, type_args): (&str, &[Ty]),
        field: &str,
        name_span: Span,
        args: &[(Ty, Span)],
    ) -> Ty {
        if let Some(symbol) = self
            .structs
            .get(owner)
            .and_then(|info| info.fields.iter().find(|f| f.name == field))
            .map(|f| f.symbol)
        {
            self.add_reference(name_span, symbol);
        }
        let Some(Ty::Fn(params, ret)) = self
            .function_field(owner, type_args, field)
            .map(|ty| self.shallow(&ty))
        else {
            return self.fresh();
        };
        self.indirect_calls.insert(call);
        if params.len() != args.len() {
            self.arity_error(call, field, &params.len().to_string(), args.len());
        } else {
            for (param, (arg_ty, span)) in params.iter().zip(args) {
                self.expect(param, arg_ty, *span);
            }
        }
        *ret
    }

    /// Checks the arguments of a call of the method `name`, whose parameters after `self` are
    /// `params`.
    fn check_method_args(
        &mut self,
        call: &Expr,
        (name, function): (&str, Option<&str>),
        params: &[Ty],
        arg_types: &[Ty],
        args: &[Expr],
    ) {
        let defined = function
            .and_then(|f| self.functions.get(f))
            .map(|info| info.name_span);
        if params.len() != args.len() {
            match defined {
                Some(defined) => {
                    self.arity_error_at(call.span, name, params.len(), args.len(), defined)
                }
                None => self.arity_error(call.span, name, &params.len().to_string(), args.len()),
            }
        } else {
            self.expect_args(function, 1, params, arg_types, args);
        }
    }

    /// Reports the call at `call` of `name`, a method that changes `receiver` and returns `ret`,
    /// unless it is a statement of its own or returns a value, and notes it for
    /// [`Inference::check_stmt`], which checks that a call inside an expression is its
    /// statement's only use of what it changes.
    fn check_changing_call(&mut self, call: Span, receiver: &Expr, name: &str, ret: &Ty) {
        if *ret == Ty::Unit && self.statement_call != Some(call) {
            self.error(
                Code::NoValue,
                call,
                format!(
                    "'{name}' changes its receiver and returns no value, so it can only be a \
                     statement of its own"
                ),
            );
        }
        self.note_changing_call(call, receiver, name, *ret != Ty::Unit);
    }

    /// Notes the call at `call` of `name`, which changes `receiver`, for
    /// [`Inference::check_stmt`]: whether it `returns` a value and is inside an expression,
    /// rather than a statement of its own or the whole value of an assignment.
    fn note_changing_call(&mut self, call: Span, receiver: &Expr, name: &str, returns: bool) {
        // a receiver that is not a variable was reported
        if let Some((root, path)) = changed_path(receiver) {
            let whole = [self.statement_call, self.assigned_call].contains(&Some(call));
            self.changing_calls.push(ChangingCall {
                name: name.to_string(),
                root,
                path,
                inner: returns && !whole,
            });
        }
    }

    /// Returns the function a call of the method `name` on a value of `owner[type_args]`
    /// calls, and the type arguments of its copy: the struct's for one of its own methods, or
    /// the value's type, as `Self`, for a trait's default method.
    fn method_function(&self, owner: &str, type_args: &[Ty], name: &str) -> (String, Vec<Ty>) {
        let info = &self.struct_methods[owner][name];
        if !info.default {
            return (info.function.clone(), type_args.to_vec());
        }
        let this = builtin_key_type(owner)
            .unwrap_or_else(|| Ty::Struct(owner.to_string(), type_args.to_vec()));
        let mut copy = vec![this];
        copy.extend(self.own_trait_args(owner, type_args, &info.trait_args));
        (info.function.clone(), copy)
    }

    /// Returns `trait_args`, the type arguments an `impl` block for the struct `owner` gives a
    /// generic trait, for a value of `owner[type_args]`, its type parameters filled in.
    fn own_trait_args(&self, owner: &str, type_args: &[Ty], trait_args: &[Ty]) -> Vec<Ty> {
        let params = self
            .structs
            .get(owner)
            .map(|info| info.type_params.clone())
            .unwrap_or_default();
        trait_args
            .iter()
            .map(|a| Self::substitute(a, &params, type_args))
            .collect()
    }

    /// Returns a [`Candidate`] for each of the generic trait methods `name` of a value of
    /// `owner[type_args]`, one for each `impl` block.
    fn struct_candidates(&self, owner: &str, type_args: &[Ty], name: &str) -> Vec<Candidate> {
        self.candidates_where(owner, type_args, |m| m.name == name)
    }

    /// Returns a [`Candidate`] for each of the methods of a value of `owner[type_args]` that
    /// `keep` keeps, in the order their blocks are written.
    fn candidates_where(
        &self,
        owner: &str,
        type_args: &[Ty],
        keep: impl Fn(&MethodInfo) -> bool,
    ) -> Vec<Candidate> {
        let Some(methods) = self.struct_methods.get(owner) else {
            return vec![];
        };
        let mut keys: Vec<&String> = methods
            .iter()
            .filter(|(_, m)| keep(m))
            .map(|(key, _)| key)
            .collect();
        // in the order the blocks are written
        keys.sort_by_key(|key| self.struct_methods[owner][*key].symbol);
        keys.into_iter()
            .map(|key| {
                let info = &self.struct_methods[owner][key];
                let (function, copy) = self.method_function(owner, type_args, key);
                let trait_args = self.own_trait_args(owner, type_args, &info.trait_args);
                Candidate {
                    function,
                    type_args: copy,
                    symbol: info.symbol,
                    changes: info.changes,
                    bound: None,
                    text: self.trait_text(info.trait_.as_deref().unwrap_or_default(), &trait_args),
                    trait_args,
                }
            })
            .collect()
    }

    /// Returns which of `candidates` take arguments of the types `arg_types`, as far as they
    /// are known.
    fn fitting(&self, candidates: &[Candidate], arg_types: &[Ty]) -> Vec<usize> {
        (0..candidates.len())
            .filter(|&i| {
                let candidate = &candidates[i];
                let info = &self.functions[&candidate.function];
                info.params.len() == arg_types.len() + 1
                    && info.params[1..].iter().zip(arg_types).all(|(param, arg)| {
                        let param =
                            Self::substitute(param, &info.type_params, &candidate.type_args);
                        self.may_match(&param, arg, false)
                    })
            })
            .collect()
    }

    /// Checks a call of the method `name` on a value of the type `owner` shows, which several
    /// `candidates` have, calling the one its arguments fit, or deciding in `finish` if more
    /// than one may fit until their types are known.
    fn call_candidates(
        &mut self,
        call: &Expr,
        (func, receiver): (&Expr, &Expr),
        (name, owner): (&str, &str),
        candidates: Vec<Candidate>,
        arg_types: &[Ty],
        args: &[Expr],
    ) -> Ty {
        let name_span = Self::attr_span(func, name);
        let candidates = self.complete_candidates(candidates);
        // a single candidate reports its arguments' errors as any method does
        let fits = match candidates.len() {
            1 => vec![0],
            _ => self.fitting(&candidates, arg_types),
        };
        if let [one] = fits.as_slice() {
            let candidate = candidates[*one].clone();
            let ret = self.call_candidate(call.span, name_span, candidate.clone());
            let params = self.candidate_params(&candidate);
            let function = candidate.function.clone();
            self.check_method_args(call, (name, Some(&function)), &params, arg_types, args);
            if candidate.changes {
                self.check_changing_call(call.span, receiver, name, &ret);
                self.check_change_of(receiver, true);
            }
            return ret;
        }
        if fits.is_empty() {
            self.report_no_fit(name_span, (name, owner), &candidates, arg_types);
            return self.fresh();
        }
        // every candidate is the same trait's method, so they agree on changing `self`
        let candidate = &candidates[fits[0]];
        if candidate.changes {
            let ret = Self::substitute(
                &self.functions[&candidate.function].ret,
                &self.functions[&candidate.function].type_params,
                &candidate.type_args,
            );
            self.check_changing_call(call.span, receiver, name, &ret);
            self.check_change_of(receiver, true);
        }
        // until it is settled, the call is known to be a method, not a builtin of the same name
        // such as a set's `add`, which tells whether it changes its receiver
        self.methods.insert(
            call.span,
            Method {
                function: candidate.function.clone(),
                receiver: true,
                changes: candidate.changes,
                implementations: None,
                trait_args: vec![],
            },
        );
        let result = self.fresh();
        self.deferred_overloads.push(DeferredOverload {
            call: call.span,
            name: name.to_string(),
            name_span,
            owner: owner.to_string(),
            candidates: fits.into_iter().map(|i| candidates[i].clone()).collect(),
            args: arg_types
                .iter()
                .cloned()
                .zip(args.iter().map(|a| a.span))
                .collect(),
            result: result.clone(),
        });
        result
    }

    /// Returns the types of the arguments after `self` that `candidate` takes.
    fn candidate_params(&self, candidate: &Candidate) -> Vec<Ty> {
        let info = &self.functions[&candidate.function];
        info.params[1..]
            .iter()
            .map(|p| Self::substitute(p, &info.type_params, &candidate.type_args))
            .collect()
    }

    /// Records the call at `call` of `candidate`, whose name is at `name_span`, and returns
    /// what it returns.
    fn call_candidate(&mut self, call: Span, name_span: Span, candidate: Candidate) -> Ty {
        self.add_reference(name_span, candidate.symbol);
        let (_, ret) = self.instantiate(call, &candidate.function, candidate.type_args);
        let name = candidate
            .function
            .rsplit('.')
            .next()
            .unwrap_or_default()
            .to_string();
        let implementations = candidate
            .bound
            .as_ref()
            .map(|trait_| self.implementations(trait_, &name));
        let trait_args = match candidate.bound {
            Some(_) => candidate
                .trait_args
                .iter()
                .map(|a| self.finalize(a))
                .collect(),
            None => vec![],
        };
        self.methods.insert(
            call,
            Method {
                function: candidate.function,
                receiver: true,
                changes: candidate.changes,
                implementations,
                trait_args,
            },
        );
        ret
    }

    /// Reports that none of `candidates`, the methods `name` a value of the type `owner` shows
    /// has, takes arguments of the types `arg_types`.
    fn report_no_fit(
        &mut self,
        span: Span,
        (name, owner): (&str, &str),
        candidates: &[Candidate],
        arg_types: &[Ty],
    ) {
        let taken = match arg_types {
            [] => "no arguments".to_string(),
            _ => {
                let shown: Vec<String> = arg_types.iter().map(|t| self.show(t)).collect();
                shown.join(", ")
            }
        };
        let texts: Vec<String> = candidates.iter().map(|c| format!("'{}'", c.text)).collect();
        let list = match texts.as_slice() {
            [rest @ .., last] if !rest.is_empty() => format!("{} and {last}", rest.join(", ")),
            _ => texts.join(""),
        };
        self.error(
            Code::Bound,
            span,
            format!("no '{name}' of '{owner}' takes {taken}: '{owner}' implements {list}"),
        );
    }

    /// Settles a call that several candidates may have fit when it was checked.
    fn settle_overload(&mut self, mut deferred: DeferredOverload) {
        deferred.candidates = self.complete_candidates(deferred.candidates);
        let arg_types: Vec<Ty> = deferred.args.iter().map(|(ty, _)| ty.clone()).collect();
        let fits = self.fitting(&deferred.candidates, &arg_types);
        let owner = (deferred.name.as_str(), deferred.owner.as_str());
        let candidate = match fits.as_slice() {
            [] => {
                self.report_no_fit(deferred.name_span, owner, &deferred.candidates, &arg_types);
                return;
            }
            [one] => deferred.candidates[*one].clone(),
            several => {
                let texts: Vec<String> = several
                    .iter()
                    .map(|&i| format!("'{}'", deferred.candidates[i].text))
                    .collect();
                self.error(
                    Code::Ambiguous,
                    deferred.name_span,
                    format!(
                        "this '{}' could be the method of any of {}, since its arguments' types \
                         are not known",
                        deferred.name,
                        texts.join(", ")
                    ),
                );
                return;
            }
        };
        let params = self.candidate_params(&candidate);
        let ret = self.call_candidate(deferred.call, deferred.name_span, candidate);
        for (param, (arg, span)) in params.iter().zip(&deferred.args) {
            self.expect(param, arg, *span);
        }
        self.unify(&deferred.result, &ret);
    }

    /// Lists the function each type that implements `trait_` calls for its method `name`.
    fn implementations(&self, trait_: &str, name: &str) -> Vec<Implementation> {
        let mut found = vec![];
        for ((t, owner), methods) in &self.impls {
            if t != trait_ {
                continue;
            }
            for (key, function) in methods {
                let Some(info) = self.struct_methods.get(owner).and_then(|m| m.get(key)) else {
                    continue;
                };
                if info.name != name {
                    continue;
                }
                let params = self.structs.get(owner).map_or(vec![], |info| {
                    info.type_params
                        .iter()
                        .map(|&p| self.type_params[p].name.clone())
                        .collect()
                });
                found.push(Implementation {
                    ty: owner.clone(),
                    params,
                    args: info.trait_args.iter().map(|a| self.finalize(a)).collect(),
                    function: function.clone(),
                });
            }
        }
        // a type implementing the trait once per set of arguments shares a default method across
        // them, so the arguments break the tie and keep the order from following the hash map
        found.sort_by_cached_key(|i| (i.ty.clone(), i.function.clone(), format!("{:?}", i.args)));
        found
    }

    /// Infers a call of the method `name` on `receiver`, whose type is the type parameter
    /// `param`, through the one trait among its bounds that has the method, and returns its
    /// result's type. Each copy of the function calls the method of its own type.
    ///
    /// For example, in `fn f[T: Shape](x: T) -> float: ret x.area()`, `x.area()` calls
    /// `Shape.area` with `T` as `Self`.
    #[allow(clippy::too_many_arguments)]
    fn infer_trait_call(
        &mut self,
        call: &Expr,
        func: &Expr,
        receiver: &Expr,
        param: usize,
        name: &str,
        args: &[Expr],
        arg_types: &[Ty],
    ) -> Ty {
        let name_span = Self::attr_span(func, name);
        let shown = self.type_params[param].name.clone();
        let bounds: Vec<TraitBound> = self.type_params[param]
            .bounds
            .iter()
            .filter(|b| self.traits[&b.name].methods.iter().any(|m| m.name == name))
            .cloned()
            .collect();
        let mut traits: Vec<&String> = bounds.iter().map(|b| &b.name).collect();
        traits.dedup();
        match traits.as_slice() {
            [_] => {}
            [] => {
                let mut message = format!(
                    "values of type '{shown}' have no method '{name}', since '{shown}' may be any \
                     type"
                );
                let mut having: Vec<&String> = self
                    .traits
                    .iter()
                    .filter(|(_, info)| info.methods.iter().any(|m| m.name == name))
                    .map(|(trait_, _)| trait_)
                    .collect();
                having.sort();
                if let Some(trait_) = having.first() {
                    let short = struct_display(trait_);
                    message.push_str(&format!(
                        " that implements a trait with it, as in '[{shown}: {short}]'"
                    ));
                }
                self.error(Code::NoMember, name_span, message);
                return self.fresh();
            }
            [first, second, ..] => {
                self.error(
                    Code::Ambiguous,
                    name_span,
                    format!(
                        "'{name}' is a method of both '{}' and '{}', which bound '{shown}', so \
                         this call could mean either",
                        struct_display(first),
                        struct_display(second)
                    ),
                );
                return self.fresh();
            }
        }
        let candidates: Vec<Candidate> = bounds
            .iter()
            .filter_map(|bound| {
                let method = self.traits[&bound.name]
                    .methods
                    .iter()
                    .find(|m| m.name == name)?;
                let mut type_args = vec![Ty::Param(param)];
                type_args.extend(bound.args.iter().cloned());
                Some(Candidate {
                    function: format!("{}.{name}", bound.name),
                    type_args,
                    symbol: method.symbol,
                    changes: method.changes,
                    bound: Some(bound.name.clone()),
                    trait_args: bound.args.clone(),
                    text: self.trait_text(&bound.name, &bound.args),
                })
            })
            .collect();
        self.call_candidates(
            call,
            (func, receiver),
            (name, &shown),
            candidates,
            arg_types,
            args,
        )
    }

    /// Infers `receiver.name(args)` on a trait value of `trait_`, which calls the method of the
    /// value's own type through its table, recorded as a call through a bound whose `Self` is the
    /// trait value.
    ///
    /// For example, `s.area()` with `s` a `Shape` calls `Circle.area` for a circle.
    fn infer_trait_value_call(
        &mut self,
        call: &Expr,
        func: &Expr,
        receiver: &Expr,
        trait_: &str,
        name: &str,
        args: &[Expr],
    ) -> Ty {
        let name_span = Self::attr_span(func, name);
        let short = struct_display(trait_).to_string();
        let Some(method) = self.traits[trait_].methods.iter().find(|m| m.name == name) else {
            for arg in args {
                self.infer(arg);
            }
            let mut diagnostic =
                Code::NoMember.error(name_span, format!("'{short}' has no method '{name}'"));
            let names: Vec<&str> = self.traits[trait_]
                .methods
                .iter()
                .map(|m| m.name.as_str())
                .collect();
            if let Some(similar) = crate::diagnostic::similar(name, names) {
                diagnostic = diagnostic.with_help(format!("did you mean '{similar}'?"));
            }
            self.diagnostics.push(diagnostic);
            return self.fresh();
        };
        let candidate = Candidate {
            function: format!("{trait_}.{name}"),
            type_args: vec![Ty::Trait(trait_.to_string())],
            symbol: method.symbol,
            changes: method.changes,
            bound: Some(trait_.to_string()),
            trait_args: vec![],
            text: short.clone(),
        };
        let hints: Vec<Ty> = self.functions[&candidate.function]
            .params
            .iter()
            .skip(1)
            .cloned()
            .collect();
        let arg_types: Vec<Ty> = args
            .iter()
            .enumerate()
            .map(|(i, arg)| self.infer_expecting(arg, hints.get(i)))
            .collect();
        self.call_candidates(
            call,
            (func, receiver),
            (name, &short),
            vec![candidate],
            &arg_types,
            args,
        )
    }

    /// Returns whether any struct, or builtin type a trait is implemented for, has a method named
    /// `name`.
    fn struct_method_named(&self, name: &str) -> bool {
        self.struct_methods
            .values()
            .any(|methods| methods.values().any(|m| m.name == name))
    }

    /// Settles a method called on a value whose type was not known when it was found.
    fn settle_method(&mut self, deferred: DeferredMethod) {
        let name = &deferred.name;
        let ty = self.shallow(&deferred.value_ty);
        // a type without its own `min`, `max`, or `clamp` has the prelude's
        if ORD_METHODS.contains(&name.as_str())
            && let Some(function) = prelude_method(name)
            && !ty_key(&ty).is_some_and(|key| self.has_struct_method(&key, name))
        {
            let count = self.functions[function].type_params.len();
            let type_args = (0..count).map(|_| self.fresh()).collect();
            let (params, ret) = self.instantiate(deferred.call, function, type_args);
            self.unify(&params[0], &ty);
            if deferred.args.len() + 1 != params.len() {
                let expected = (params.len() - 1).to_string();
                self.arity_error(deferred.call, name, &expected, deferred.args.len());
                return;
            }
            for ((arg, span), param) in deferred.args.iter().zip(&params[1..]) {
                self.expect(param, arg, *span);
            }
            self.methods.insert(
                deferred.call,
                Method {
                    function: function.to_string(),
                    receiver: true,
                    changes: false,
                    implementations: None,
                    trait_args: vec![],
                },
            );
            let ret = self.prelude_result(function, ret);
            self.expect(&ret, &deferred.result, deferred.call);
            return;
        }
        let (owner, type_args) = match ty {
            Ty::Struct(owner, args) => (owner, args),
            ty @ Ty::Handle(_) if handle_method(name).is_some() => {
                let ret = self.check_handle_method(
                    deferred.call,
                    (&ty, deferred.receiver.span),
                    name,
                    &deferred.args,
                );
                if ret == Ty::Unit && !deferred.statement {
                    self.error(
                        Code::NoValue,
                        deferred.call,
                        format!(
                            "'{name}' returns no value, so it can only be called as a statement \
                             of its own"
                        ),
                    );
                    return;
                }
                self.expect(&ret, &deferred.result, deferred.call);
                return;
            }
            Ty::Str if STR_METHODS.contains(&name.as_str()) => {
                let receiver = (Ty::Str, deferred.receiver.span);
                let ret = self.check_str_method(deferred.call, receiver, name, &deferred.args);
                self.expect(&ret, &deferred.result, deferred.call);
                return;
            }
            ty if ty_key(&ty).is_some_and(|key| self.struct_methods.contains_key(&key)) => {
                (ty_key(&ty).unwrap_or_default(), vec![])
            }
            Ty::Var(_) => {
                self.error(
                    Code::UnknownType,
                    deferred.receiver.span,
                    format!(
                        "the type of this value must be known before its method '{name}' is called"
                    ),
                );
                return;
            }
            other => {
                let message = format!("{} has no method '{}'", self.show(&other), deferred.name);
                self.error(Code::NoMember, deferred.name_span, message);
                return;
            }
        };
        let method = self
            .struct_methods
            .get(&owner)
            .and_then(|methods| methods.get(name))
            .map(|method| (method.symbol, method.has_self, method.changes));
        if method.is_none() && self.function_field(&owner, &type_args, name).is_some() {
            let owner = (owner.as_str(), type_args.as_slice());
            let ret = self.field_call(
                deferred.call,
                owner,
                name,
                deferred.name_span,
                &deferred.args,
            );
            if self.shallow(&ret) == Ty::Unit && !deferred.statement {
                self.error(
                    Code::NoValue,
                    deferred.call,
                    format!(
                        "'{name}' returns no value, so it can only be called as a statement of \
                         its own"
                    ),
                );
                return;
            }
            self.expect(&ret, &deferred.result, deferred.call);
            return;
        }
        if method.is_none() && self.has_struct_method(&owner, name) {
            let shown = match builtin_key_type(&owner) {
                Some(_) => owner.clone(),
                None => self.show(&Ty::Struct(owner.clone(), type_args.clone())),
            };
            let candidates = self.struct_candidates(&owner, &type_args, name);
            self.settle_overload(DeferredOverload {
                call: deferred.call,
                name: name.clone(),
                name_span: deferred.name_span,
                owner: shown,
                candidates,
                args: deferred.args,
                result: deferred.result,
            });
            return;
        }
        let Some((symbol, true, changes)) = method else {
            let message = format!("'{}' has no method '{name}'", struct_display(&owner));
            self.error(Code::NoMember, deferred.name_span, message);
            return;
        };
        self.add_reference(deferred.name_span, symbol);
        let (function, type_args) = self.method_function(&owner, &type_args, name);
        let (mut params, ret) = self.instantiate(deferred.call, &function, type_args);
        params.remove(0);
        if changes {
            if ret == Ty::Unit && !deferred.statement {
                self.error(
                    Code::NoValue,
                    deferred.call,
                    format!(
                        "'{name}' changes its receiver and returns no value, so it can only be a \
                         statement of its own"
                    ),
                );
            } else if !deferred.statement
                && !deferred.assigned
                && let Some(conflict) = &deferred.conflict
            {
                self.error(
                    Code::ChangeConflict,
                    conflict.span,
                    conflict_message(name, conflict),
                );
            }
            self.check_change_with(&deferred.receiver, true, deferred.outside);
        } else if ret == Ty::Unit && !deferred.statement {
            self.error(
                Code::NoValue,
                deferred.call,
                format!(
                    "'{name}' returns no value, so it can only be called as a statement of its own"
                ),
            );
        }
        self.methods.insert(
            deferred.call,
            Method {
                function,
                receiver: true,
                changes,
                implementations: None,
                trait_args: vec![],
            },
        );
        if params.len() != deferred.args.len() {
            self.arity_error(
                deferred.call,
                name,
                &params.len().to_string(),
                deferred.args.len(),
            );
        } else {
            for (param, (arg_ty, span)) in params.iter().zip(&deferred.args) {
                self.expect(param, arg_ty, *span);
            }
        }
        self.expect(&ret, &deferred.result, deferred.call);
    }

    /// Infers `value?`, the value an `ok` or a `some` holds, checking that `value` is a result
    /// whose error the function it is in returns, or an option in a function that returns one.
    fn infer_try(&mut self, expr: &Expr, value: &Expr) -> Ty {
        let found = self.infer(value);
        let inner = self.fresh();
        let Some(function) = &self.function else {
            let message = "'?' can only return from a function that returns a result or an option";
            self.error(Code::Try, expr.span, message.to_string());
            return inner;
        };
        let (lambda, mut ret) = (function.lambda, self.shallow(&function.ret));
        let name = function_text(&function.name);
        let found_enum = match self.shallow(&found) {
            Ty::Enum(enum_name, _) => Some(enum_name),
            _ => None,
        };
        // a lambda whose return type nothing gave yet returns what `?` passes on
        if lambda && matches!(ret, Ty::Var(_)) {
            let args = match found_enum.as_deref() {
                Some(RESULT) => vec![self.fresh(), self.fresh()],
                Some(OPTION) => vec![self.fresh()],
                _ => vec![],
            };
            if let Some(enum_name) = found_enum.as_ref().filter(|_| !args.is_empty()) {
                self.unify(&ret, &Ty::Enum(enum_name.clone(), args));
                ret = self.shallow(&ret);
            }
        }
        match &ret {
            Ty::Enum(enum_name, args) if enum_name == RESULT => {
                let error = self.fresh();
                let result = Ty::Enum(RESULT.to_string(), vec![inner.clone(), error.clone()]);
                if !self.unify(&result, &found) {
                    let message = match found_enum.as_deref() {
                        Some(OPTION) => format!(
                            "'?' on an option needs {name} to return an option, but it returns {}",
                            self.show(&ret)
                        ),
                        _ => format!("'?' needs a result, found {}", self.show(&found)),
                    };
                    self.error(Code::Try, expr.span, message);
                } else if let Some(returned) = args.get(1)
                    && !self.unify(returned, &error)
                {
                    let message = format!(
                        "{name} returns {}, so '?' needs an error of type {}, found {}",
                        self.show(&ret),
                        self.show(returned),
                        self.show(&error)
                    );
                    self.error(Code::Try, expr.span, message);
                }
            }
            Ty::Enum(enum_name, _) if enum_name == OPTION => {
                let option = Ty::Enum(OPTION.to_string(), vec![inner.clone()]);
                if !self.unify(&option, &found) {
                    let message = match found_enum.as_deref() {
                        Some(RESULT) => format!(
                            "'?' on a result needs {name} to return a result, but it returns {}; \
                             add '.ok()' before '?' to drop the error",
                            self.show(&ret)
                        ),
                        _ => format!("'?' needs an option, found {}", self.show(&found)),
                    };
                    self.error(Code::Try, expr.span, message);
                }
            }
            _ => {
                let returns = match ret {
                    Ty::Unit => "no value".to_string(),
                    _ => self.show(&ret),
                };
                let message = format!(
                    "'?' returns from {name}, which returns {returns}, not a result or an option"
                );
                self.error(Code::Try, expr.span, message);
            }
        }
        inner
    }

    fn infer_kind(&mut self, expr: &Expr) -> Ty {
        match &expr.kind {
            // linking turns every lambda into a function named as a value
            ExprKind::Lambda { .. } => {
                self.error(
                    Code::Placement,
                    expr.span,
                    "a lambda must be linked before it is checked",
                );
                self.fresh()
            }
            ExprKind::Try { value } => self.infer_try(expr, value),
            ExprKind::Closure { function, captures } => {
                self.infer_closure(expr.span, function, captures)
            }
            // any value is written as text, as `print` writes it
            ExprKind::JoinedStr { values } => {
                for value in values {
                    self.infer(value);
                }
                Ty::Str
            }
            ExprKind::FormattedValue { value, spec } => {
                let ty = self.infer(value);
                self.require_spec(ty, spec, value.span);
                Ty::Str
            }
            ExprKind::Constant { value, .. } => match **value {
                Constant::Bool(_) => Ty::Bool,
                Constant::Str(_) | Constant::Char(_) => Ty::Str,
                Constant::Bytes(_) => Ty::Bytes,
                Constant::Float(_) | Constant::F32(_) | Constant::F64(_) | Constant::Decimal(_) => {
                    Ty::Float
                }
                _ => Ty::Int,
            },
            ExprKind::Name { id, .. } => match self.resolve_name(id) {
                Resolved::Variable(symbol) | Resolved::Constant(symbol) => {
                    self.add_reference(expr.span, symbol);
                    self.symbol_types[symbol].clone()
                }
                Resolved::Function(name) => self.function_value(expr.span, id, &name),
                Resolved::Builtin if crate::stdlib::module_constant(id).is_some() => Ty::Float,
                Resolved::Builtin => {
                    self.error(
                        Code::NotAValue,
                        expr.span,
                        format!(
                            "'{id}' is a builtin, which cannot be a value yet; to pass it, define \
                             a function that calls it"
                        ),
                    );
                    self.fresh()
                }
                Resolved::Enum(_) => {
                    self.enum_as_value(expr.span, id);
                    self.fresh()
                }
                Resolved::Struct(_) => {
                    self.struct_as_value(expr.span, id);
                    self.fresh()
                }
                Resolved::Undefined => {
                    self.undefined(expr.span, format!("undefined name '{id}'"), id);
                    self.fresh()
                }
            },
            ExprKind::BinOp { op, left, right } => {
                let l = self.infer(left);
                let r = self.infer(right);
                let one_element = |expr: &Expr| {
                    *op == Operator::Multiply
                        && matches!(&expr.kind, ExprKind::List { elts, .. } if elts.len() == 1)
                };
                let result = self.fresh();
                self.arithmetic(Arithmetic {
                    op: ArithmeticOp::Binary(*op),
                    left: l,
                    right: Some(r),
                    result: result.clone(),
                    span: expr.span,
                    operand_span: right.span,
                    literal_left: one_element(left),
                    literal_right: one_element(right),
                });
                result
            }
            ExprKind::UnaryOp { op, operand } => {
                let ty = self.infer(operand);
                match op {
                    UnaryOp::Not => {
                        self.require_condition(ty, operand.span);
                        Ty::Bool
                    }
                    UnaryOp::UnaryAdd | UnaryOp::UnarySub | UnaryOp::Invert => {
                        let result = self.fresh();
                        self.arithmetic(Arithmetic {
                            op: ArithmeticOp::Unary(*op),
                            left: ty,
                            right: None,
                            result: result.clone(),
                            span: expr.span,
                            operand_span: operand.span,
                            literal_left: false,
                            literal_right: false,
                        });
                        result
                    }
                }
            }
            ExprKind::BoolOp { op: _, values } => {
                for value in values {
                    let ty = self.infer(value);
                    self.require_condition(ty, value.span);
                }
                Ty::Bool
            }
            ExprKind::Compare {
                left,
                ops,
                comparators,
            } if ops.iter().any(CompOp::is_membership) => {
                let needle_ty = self.infer(left);
                let container_ty = self.infer(&comparators[0]);
                let name = match ops.iter().find(|op| op.is_membership()) {
                    Some(CompOp::NotIn) => "not in",
                    _ => "in",
                };
                if ops.len() > 1 {
                    for comparator in &comparators[1..] {
                        self.infer(comparator);
                    }
                    let message = format!(
                        "'{name}' cannot be chained with other comparisons; add parentheses, as \
                         in '(x {name} xs) == b'"
                    );
                    self.error(Code::ChainedIn, expr.span, message);
                    return Ty::Bool;
                }
                self.membership(Membership {
                    span: expr.span,
                    container: comparators[0].span,
                    container_ty,
                    needle: left.span,
                    needle_ty,
                    name,
                });
                Ty::Bool
            }
            ExprKind::Compare {
                left,
                ops,
                comparators,
            } => {
                let mut prev = self.infer(left);
                for (op, comparator) in ops.iter().zip(comparators) {
                    let ty = self.infer(comparator);
                    self.expect(&prev, &ty, comparator.span);
                    let message = match op {
                        CompOp::Equal | CompOp::NotEqual => {
                            self.equalities
                                .push((ty.clone(), expr.span, "'==' and '!='"));
                            prev = ty;
                            continue;
                        }
                        // tests of membership are the arm above's
                        CompOp::In | CompOp::NotIn => continue,
                        CompOp::LessThan => {
                            "'<' needs int, float, str, bytes, or a type that implements 'ord', found {}"
                        }
                        CompOp::LessThanEqual => {
                            "'<=' needs int, float, str, bytes, or a type that implements 'ord', found {}"
                        }
                        CompOp::GreaterThan => {
                            "'>' needs int, float, str, bytes, or a type that implements 'ord', found {}"
                        }
                        CompOp::GreaterThanEqual => {
                            "'>=' needs int, float, str, bytes, or a type that implements 'ord', found {}"
                        }
                    };
                    self.require_ordered(ty.clone(), expr.span, message);
                    prev = ty;
                }
                Ty::Bool
            }
            ExprKind::Call {
                func,
                args,
                keywords,
            } => {
                let lambdas = self.pending_lambdas.len();
                let ty = self.infer_call(expr, func, args, keywords);
                // the call has given its lambdas' parameters their types
                self.check_lambdas_from(lambdas);
                ty
            }
            ExprKind::Attribute { value, attr, .. } => {
                if let Some(name) = self.enum_named(value) {
                    return self.infer_variant(expr, expr, &name, attr, None);
                }
                self.field_of(expr, value, attr)
            }
            ExprKind::Subscript { value, slice, .. } => self.subscript(value, slice),
            ExprKind::List { elts, .. } => {
                let hint = match self.literal_hint.take().map(|h| self.shallow(&h)) {
                    Some(Ty::List(elem)) => Some(*elem),
                    _ => None,
                };
                let elem = match hint.as_ref().map(|h| self.shallow(h)) {
                    Some(trait_ @ Ty::Trait(_)) => trait_,
                    _ => self.fresh(),
                };
                for elt in elts {
                    let ty = self.infer_expecting(elt, hint.as_ref());
                    self.expect_element(&elem, &ty, elt.span);
                }
                let list = Ty::List(Box::new(elem));
                self.list_literals.push((expr.span, list.clone()));
                list
            }
            ExprKind::Dict { keys, values } => {
                let hint = match self.literal_hint.take().map(|h| self.shallow(&h)) {
                    Some(Ty::Map(_, value)) => Some(*value),
                    _ => None,
                };
                let key_ty = self.fresh();
                let value_ty = match hint.as_ref().map(|h| self.shallow(h)) {
                    Some(trait_ @ Ty::Trait(_)) => trait_,
                    _ => self.fresh(),
                };
                for (key, value) in keys.iter().zip(values) {
                    let ty = self.infer(key);
                    self.expect(&key_ty, &ty, key.span);
                    let ty = self.infer_expecting(value, hint.as_ref());
                    self.expect_element(&value_ty, &ty, value.span);
                }
                let key_span = keys.first().map_or(expr.span, |key| key.span);
                self.require(Code::MapKey, key_ty.clone(), MAP_KEYS, key_span, MAP_KEY);
                let map = Ty::Map(Box::new(key_ty), Box::new(value_ty));
                self.map_literals.push((expr.span, map.clone()));
                map
            }
            ExprKind::Set { elts } => {
                self.literal_hint = None;
                let elem = self.fresh();
                for elt in elts {
                    let ty = self.infer(elt);
                    self.expect_element(&elem, &ty, elt.span);
                }
                let span = elts.first().map_or(expr.span, |elt| elt.span);
                self.require(Code::MapKey, elem.clone(), MAP_KEYS, span, SET_ELEMENT);
                set_of(elem)
            }
            ExprKind::Tuple { elts, .. } => {
                Ty::Tuple(elts.iter().map(|elt| self.infer(elt)).collect())
            }
            // the parser only makes a slice inside a subscript, which `subscript` handles
            ExprKind::Slice { .. } => {
                self.error(
                    Code::Placement,
                    expr.span,
                    "a slice can only appear in brackets, as in 'xs[1:]'",
                );
                self.fresh()
            }
        }
    }

    /// Infers `value[slice]`, which must index a list or a string with an int, or slice it, or
    /// index a tuple with a constant. An index gives an element of a list, a string of one byte,
    /// or a field of a tuple, and a slice gives a value of the same type. A value not yet known to
    /// be a string or a tuple is taken to be a list.
    ///
    /// For example, `xs[0]` of a `list[int]` is `int`, `s[1:]` of a `str` is `str`, and `t[-1]`
    /// of a `tuple[int, str]` is `str`.
    fn subscript(&mut self, value: &Expr, slice: &Expr) -> Ty {
        self.subscript_of(value, slice).0
    }

    /// Infers `value[slice]` as [`Inference::subscript`] does, also returning what it indexes.
    fn subscript_of(&mut self, value: &Expr, slice: &Expr) -> (Ty, Indexed) {
        let value_ty = self.infer(value);
        if let Ty::Var(_) = self.shallow(&value_ty)
            && self.is_global_in_function(value)
            && !matches!(slice.kind, ExprKind::Slice { .. })
        {
            // a function checked before the global's assignment, which may make it a tuple, or,
            // for an index not known to be an int, a map
            let index_ty = self.infer(slice);
            if constant_int(slice).is_some() || self.shallow(&index_ty) != Ty::Int {
                let result = self.fresh();
                self.deferred_indexes.push(DeferredIndex {
                    value: value.span,
                    value_ty,
                    slice: slice.clone(),
                    index_ty,
                    result: result.clone(),
                });
                return (result, Indexed::List);
            }
            let elem = self.fresh();
            self.expect(&Ty::List(Box::new(elem.clone())), &value_ty, value.span);
            return (elem, Indexed::List);
        }
        let (sliced, elem, indexed) = match self.shallow(&value_ty) {
            Ty::Str => (Ty::Str, Ty::Str, Indexed::Str),
            Ty::Bytes => (Ty::Bytes, Ty::Int, Indexed::Bytes),
            Ty::Tuple(fields) => {
                return (self.tuple_field(value.span, &fields, slice), Indexed::Tuple);
            }
            Ty::Map(key, entry) => {
                self.indexed_maps.insert(value.span);
                if !self.require_map_values(&value_ty, value.span, SET_INDEX) {
                    self.infer(slice);
                    return (self.fresh(), Indexed::Map);
                }
                if matches!(slice.kind, ExprKind::Slice { .. }) {
                    self.error(Code::WrongKind, slice.span, "a map cannot be sliced");
                    return (*entry, Indexed::Map);
                }
                let index = self.infer(slice);
                self.expect(&key, &index, slice.span);
                return (*entry, Indexed::Map);
            }
            _ => {
                let elem = self.fresh();
                let list = Ty::List(Box::new(elem.clone()));
                self.expect(&list, &value_ty, value.span);
                (list, elem, Indexed::List)
            }
        };
        if let ExprKind::Slice { lower, upper, step } = &slice.kind {
            for bound in [lower, upper, step].into_iter().flatten() {
                let ty = self.infer(bound);
                self.expect(&Ty::Int, &ty, bound.span);
            }
            return (sliced, indexed);
        }
        let index = self.infer(slice);
        self.expect(&Ty::Int, &index, slice.span);
        (elem, indexed)
    }

    /// Requires the map `map_ty`, whose values an operation at `span` reads or writes, not to be
    /// a set, which holds none, reporting `message` with the type for `{}` if it is one. A map
    /// whose values are not known yet can no longer become a set. Returns whether it is a map.
    ///
    /// For example, `s[1]` of a `set[int]` is an error, and so is `m.add(1)` after `m[1] = 2`.
    fn require_map_values(&mut self, map_ty: &Ty, span: Span, message: &str) -> bool {
        let Ty::Map(_, value) = self.shallow(map_ty) else {
            return true;
        };
        match self.shallow(&value) {
            ty if is_no_value(&ty) => {
                let message = message.replace("{}", &self.show(map_ty));
                self.error(Code::WrongKind, span, message);
                false
            }
            _ => {
                self.bound_present(&value);
                true
            }
        }
    }

    /// Notes that the unknown `ty`, if it is one, can never be the value a set's entries hold, as
    /// a map's value that is read cannot, nor a type parameter's argument.
    fn bound_present(&mut self, ty: &Ty) {
        let Ty::Var(x) = self.shallow(ty) else {
            return;
        };
        let bound = match self.bounds.get(&x) {
            Some(old) => old.meet(Bound::Present).unwrap_or(*old),
            None => Bound::Present,
        };
        self.bounds.insert(x, bound);
    }

    /// Requires the receiver of the set method `name`, of type `receiver_ty` at `span`, to be a
    /// set, returning its element type. An empty `{}` not yet known to be a map becomes a set.
    ///
    /// For example, `s.add(1)` makes an unknown `s = {}` a `set[int]`.
    fn require_set(&mut self, receiver_ty: &Ty, span: Span, name: &str) -> Ty {
        let elem = self.fresh();
        if !self.unify(&set_of(elem.clone()), receiver_ty) {
            let message = format!("'{name}' needs a set, found {}", self.show(receiver_ty));
            self.error(Code::WrongKind, span, message);
        }
        elem
    }

    /// Checks a test of whether a container holds a value: a map's key, a list's element, which
    /// `==` compares with the value, or a string's text. A container not yet known waits for
    /// `finish`, which [`Inference::settle_membership`] settles.
    ///
    /// For example, `2 in xs` needs `xs` to be a `list[int]` once `xs` is known to be a list, and
    /// `"a" in m` a `map[str, V]`.
    fn membership(&mut self, test: Membership) {
        if let Ty::Var(_) = self.shallow(&test.container_ty) {
            self.deferred_memberships.push(test);
            return;
        }
        self.settle_membership(test);
    }

    /// Settles a test of whether a container holds a value, taking a container that is still
    /// not known to be a list, as a subscript does.
    fn settle_membership(&mut self, test: Membership) {
        match self.shallow(&test.container_ty) {
            Ty::Map(key, _) => self.expect(&key, &test.needle_ty, test.needle),
            Ty::Str => self.expect(&Ty::Str, &test.needle_ty, test.needle),
            Ty::Bytes => self.expect(&Ty::Bytes, &test.needle_ty, test.needle),
            Ty::List(elem) => self.compare_elements(*elem, &test),
            Ty::Var(_) => {
                let elem = self.fresh();
                let list = Ty::List(Box::new(elem.clone()));
                self.expect(&list, &test.container_ty, test.container);
                self.compare_elements(elem, &test);
            }
            other => {
                let message = format!(
                    "'{}' needs a str, bytes, list, or map, found {}",
                    test.name,
                    self.show(&other)
                );
                self.error(Code::WrongKind, test.container, message);
            }
        }
    }

    /// Checks that a list of `elem` can hold the value `test` looks for, and that `==` can
    /// compare the two.
    fn compare_elements(&mut self, elem: Ty, test: &Membership) {
        self.expect(&elem, &test.needle_ty, test.needle);
        let what = match test.name {
            "contains" => "'contains'",
            _ => "'in' and 'not in'",
        };
        self.equalities.push((elem, test.span, what));
    }

    /// Returns whether `value` names a global from inside a function.
    fn is_global_in_function(&self, value: &Expr) -> bool {
        let ExprKind::Name { id, .. } = &value.kind else {
            return false;
        };
        self.function.is_some() && self.local(id).is_none() && self.globals.contains_key(id)
    }

    /// Settles a constant index into a global that was not known when it was found: a field if
    /// the global turned out to be a tuple, and otherwise an element of a list.
    fn settle_index(&mut self, deferred: DeferredIndex) {
        match self.shallow(&deferred.value_ty) {
            Ty::Tuple(fields) => {
                let field = self.tuple_field(deferred.value, &fields, &deferred.slice);
                self.expect(&field, &deferred.result, deferred.slice.span);
            }
            Ty::Map(key, value) => {
                self.indexed_maps.insert(deferred.value);
                self.require_map_values(&deferred.value_ty, deferred.value, SET_INDEX);
                self.expect(&key, &deferred.index_ty, deferred.slice.span);
                self.expect(&value, &deferred.result, deferred.slice.span);
            }
            _ => {
                self.expect(&Ty::Int, &deferred.index_ty, deferred.slice.span);
                let list = Ty::List(Box::new(deferred.result));
                self.expect(&list, &deferred.value_ty, deferred.value);
            }
        }
    }

    /// Infers field `slice` of the tuple at `value`, whose fields are `fields`. The index must be
    /// an int written in the code, counting from the end if it is negative, so the field's type is
    /// known.
    ///
    /// For example, `t[1]` and `t[-1]` of a `tuple[int, str]` are `str`, while `t[i]` and `t[2]`
    /// are errors.
    fn tuple_field(&mut self, value: Span, fields: &[Ty], slice: &Expr) -> Ty {
        self.indexed_tuples.insert(value);
        if matches!(slice.kind, ExprKind::Slice { .. }) {
            self.error(
                Code::Tuple,
                slice.span,
                "a tuple cannot be sliced; unpack it to name its values, as in 'a, b, c = t'",
            );
            return self.fresh();
        }
        let index = self.infer(slice);
        self.expect(&Ty::Int, &index, slice.span);
        let Some(k) = constant_int(slice) else {
            self.error(
                Code::Tuple,
                slice.span,
                "a tuple index must be a number written in the code, such as 't[0]'; unpack the \
                 tuple to name its values, as in 'a, b = t'",
            );
            return self.fresh();
        };
        let len = fields.len() as i64;
        let position = if k < 0 { k.wrapping_add(len) } else { k };
        if !(0..len).contains(&position) {
            let message = format!(
                "index {k} is out of range for {}, which has {len} values",
                self.show(&Ty::Tuple(fields.to_vec()))
            );
            self.error(Code::Tuple, slice.span, message);
            return self.fresh();
        }
        fields[position as usize].clone()
    }

    fn infer_call(&mut self, call: &Expr, func: &Expr, args: &[Expr], keywords: &[Keyword]) -> Ty {
        if let ExprKind::Name { id, .. } = &func.kind
            && keywords.is_empty()
            && let Some(target) = self.conversion_target(func.span, id, args.len())
        {
            return self.infer_conversion(call, id, target, args);
        }
        if let ExprKind::Name { id, .. } = &func.kind
            && let Resolved::Struct(name) = self.resolve_name(id)
        {
            return self.infer_struct(call, func, &name, args, keywords);
        }
        if let ExprKind::Attribute { value, attr, .. } = &func.kind
            && !keywords.is_empty()
            && let Some(name) = self.enum_named(value)
        {
            return self.infer_named_variant(call, func, &name, attr, args, keywords);
        }
        if let Some(keyword) = keywords.first() {
            // a struct's and a named variant's values are the only named ones, so nothing else
            // is checked
            for arg in args {
                self.infer(arg);
            }
            for keyword in keywords {
                self.infer(&keyword.value);
            }
            self.error(
                Code::Construction,
                keyword.arg_span,
                "only a struct or a named variant is made with named values; pass this value \
                 without its name",
            );
            return self.fresh();
        }
        if let ExprKind::Attribute { value, attr, .. } = &func.kind {
            if let Some(name) = self.enum_named(value) {
                return self.infer_variant(call, func, &name, attr, Some(args));
            }
            if let Some(name) = self.struct_named(value) {
                return self.infer_associated(call, func, value, &name, attr, args);
            }
            return self.infer_method(call, func, value, attr, args);
        }
        let ExprKind::Name { id, .. } = &func.kind else {
            // any other value of a function type, as in `fs[0](x)`
            let func_ty = self.infer(func);
            let arg_types: Vec<Ty> = args.iter().map(|arg| self.infer(arg)).collect();
            return self.infer_value_call(call, func, None, &func_ty, args, &arg_types);
        };
        let hints: Vec<Ty> = match self.resolve_name(id) {
            Resolved::Function(name) => self.functions[&name].params.clone(),
            _ => vec![],
        };
        let arg_types: Vec<Ty> = args
            .iter()
            .enumerate()
            .map(|(i, arg)| self.infer_expecting(arg, hints.get(i)))
            .collect();

        match self.resolve_name(id) {
            Resolved::Function(name) => {
                let (symbol, count) = {
                    let info = &self.functions[&name];
                    (info.symbol, info.type_params.len())
                };
                // each call fills in the type parameters with types of its own
                let type_args = (0..count).map(|_| self.fresh()).collect();
                let (params, ret) = self.instantiate(call.span, &name, type_args);
                self.add_reference(func.span, symbol);
                self.expr_types.push((func.span, Ty::Unit));
                if params.len() != args.len() {
                    let defined = self.functions[&name].name_span;
                    self.arity_error_at(call.span, id, params.len(), args.len(), defined);
                    return ret;
                }
                self.expect_args(Some(&name), 0, &params, &arg_types, args);
                ret
            }
            Resolved::Builtin => self.infer_builtin(call, id, args, &arg_types),
            Resolved::Enum(_) => {
                self.enum_as_value(func.span, id);
                self.fresh()
            }
            // made by `infer_struct`, above
            Resolved::Struct(_) => self.fresh(),
            Resolved::Variable(_) | Resolved::Constant(_) => {
                let func_ty = self.infer(func);
                self.infer_value_call(call, func, Some(id), &func_ty, args, &arg_types)
            }
            Resolved::Undefined if METHODS.contains(&id.as_str()) => {
                let args = if id == "len" { "" } else { "..." };
                self.error(
                    Code::CallForm,
                    func.span,
                    format!("'{id}' is a method, so call it as value.{id}({args})"),
                );
                self.fresh()
            }
            Resolved::Undefined => {
                self.undefined(func.span, format!("undefined function '{id}'"), id);
                self.fresh()
            }
        }
    }

    /// Gives the type of the function `name` named as a value at `span`, where it is written
    /// `id`: a generic function's type parameters are filled in with fresh types, as a call's
    /// are, and the copy is recorded at `span`.
    ///
    /// For example, `double` of `fn double(x: int) -> int:` is a `fn(int) -> int`.
    fn function_value(&mut self, span: Span, id: &str, name: &str) -> Ty {
        let (symbol, type_params) = {
            let info = &self.functions[name];
            (info.symbol, info.type_params.clone())
        };
        // a lambda's are its enclosing function's, the same in every copy of it
        let type_args = match is_lambda(name) {
            true => type_params.iter().map(|&p| Ty::Param(p)).collect(),
            false => type_params.iter().map(|_| self.fresh()).collect(),
        };
        let (mut params, ret) = self.instantiate(span, name, type_args);
        // a closure holds the copies its lambda takes first
        params.drain(..self.functions[name].captures.min(params.len()));
        if is_lambda(name) {
            self.pending_lambdas.push(name.to_string());
        } else {
            self.add_reference(span, symbol);
        }
        let ty = Ty::Fn(params, Box::new(ret));
        self.function_values
            .push((span, id.to_string(), name.to_string(), ty.clone()));
        ty
    }

    /// Checks the body of every lambda named since the first `mark` of
    /// [`Inference::pending_lambdas`], in order, with nothing of the code around it in scope.
    fn check_lambdas_from(&mut self, mark: usize) {
        while self.pending_lambdas.len() > mark {
            let name = self.pending_lambdas.remove(mark);
            let Some((args, body, span)) = self.lambdas.remove(&name) else {
                continue;
            };
            let outer = self.function.take();
            let statement_call = self.statement_call.take();
            let assigned_call = self.assigned_call.take();
            let changing_calls = std::mem::take(&mut self.changing_calls);
            self.lambda_outer.push(outer);
            self.check_function(&name, span, &args, &body);
            self.function = self.lambda_outer.pop().flatten();
            self.statement_call = statement_call;
            self.assigned_call = assigned_call;
            self.changing_calls = changing_calls;
        }
    }

    /// Returns whether `id` is a parameter of the lambda whose body is being checked.
    fn is_lambda_parameter(&self, id: &str) -> bool {
        self.function.as_ref().is_some_and(|scope| {
            scope.lambda
                && scope
                    .locals
                    .get(id)
                    .is_some_and(|&symbol| self.symbols[symbol].kind == SymbolKind::Parameter)
        })
    }

    /// Gives the type of the closure at `span` of the lambda's function `function`, which holds a
    /// copy of each of `captures`, names read where it is made: the function's type without the
    /// parameters that take them.
    ///
    /// For example, `|x| x > limit` with `limit` an `int` is a `fn(int) -> bool`. The copies take
    /// no reference here, since each is written where the lambda's body reads it, which records
    /// one on the same variable.
    fn infer_closure(&mut self, span: Span, function: &str, captures: &[Expr]) -> Ty {
        let Some(params) = self.functions.get(function).map(|info| info.params.clone()) else {
            self.error(
                Code::Placement,
                span,
                "a lambda must be linked before it is checked",
            );
            return self.fresh();
        };
        let (mut symbols, mut values) = (vec![], vec![]);
        for (capture, param) in captures.iter().zip(&params) {
            let ExprKind::Name { id, .. } = &capture.kind else {
                continue;
            };
            let ty = match self.resolve_name(id) {
                Resolved::Variable(symbol) => {
                    symbols.push(Some(symbol));
                    self.symbol_types[symbol].clone()
                }
                _ => {
                    symbols.push(None);
                    self.infer(capture)
                }
            };
            self.expr_types.push((capture.span, ty.clone()));
            self.unify(param, &ty);
            values.push((capture.span, id.clone(), ty));
        }
        self.closure_values.push((span, values));
        self.closure_captures.insert(function.to_string(), symbols);
        self.function_value(span, function, function)
    }

    /// Checks the call `call` of `func`, a value of type `func_ty` rather than a function by
    /// its name, which is `name` if `func` is a variable, with `args` of types `arg_types`.
    ///
    /// For example, with `f` a `fn(int) -> bool`, `f(1)` is a `bool`, and `f("a")` is an error.
    fn infer_value_call(
        &mut self,
        call: &Expr,
        func: &Expr,
        name: Option<&str>,
        func_ty: &Ty,
        args: &[Expr],
        arg_types: &[Ty],
    ) -> Ty {
        let (params, ret) = match self.shallow(func_ty) {
            Ty::Fn(params, ret) => (params, *ret),
            Ty::Var(_) => {
                let params: Vec<Ty> = args.iter().map(|_| self.fresh()).collect();
                let ret = self.fresh();
                self.unify(func_ty, &Ty::Fn(params.clone(), Box::new(ret.clone())));
                (params, ret)
            }
            other => {
                let what = match name {
                    Some(name) => format!("'{name}' is"),
                    None => "this is".to_string(),
                };
                let message = format!(
                    "{what} {}, not a function, so it cannot be called",
                    self.show(&other)
                );
                self.error(Code::CallForm, func.span, message);
                return self.fresh();
            }
        };
        self.indirect_calls.insert(call.span);
        if params.len() != args.len() {
            match name {
                Some(name) => {
                    self.arity_error(call.span, name, &params.len().to_string(), args.len())
                }
                None => {
                    let plural = if params.len() == 1 { "" } else { "s" };
                    let verb = if args.len() == 1 { "was" } else { "were" };
                    let message = format!(
                        "this function takes {} argument{plural}, but {} {verb} given",
                        params.len(),
                        args.len()
                    );
                    self.error(Code::Arity, call.span, message);
                }
            }
            return ret;
        }
        for ((param, arg_ty), arg) in params.iter().zip(arg_types).zip(args) {
            self.expect(param, arg_ty, arg.span);
        }
        ret
    }

    /// Checks a `match` statement: each case's pattern against the subject's type, binding its
    /// names, then the case's body. Whether the cases cover every value is checked in `finish`,
    /// once the subject's type is known.
    fn check_match(&mut self, subject: &Expr, cases: &[MatchCase]) {
        let ty = self.infer(subject);
        for case in cases {
            let mut bound = vec![];
            self.check_pattern(&case.pattern, &ty, &mut bound);
            if case.pattern.alternatives(MAX_ALTERNATIVES + 1) > MAX_ALTERNATIVES {
                self.error(
                    Code::Pattern,
                    case.pattern.span,
                    format!(
                        "this pattern stands for more than {MAX_ALTERNATIVES} patterns without \
                         '|'; split it into more cases"
                    ),
                );
            }
            self.check_block(&case.body);
        }
        self.matches.push(PendingMatch {
            subject: ty,
            subject_span: subject.span,
            patterns: cases.iter().map(|case| case.pattern.clone()).collect(),
        });
    }

    /// Checks that `pattern` can match a value of type `expected`, binding each name in it to a
    /// variable of the type of the value it matches. `bound` holds the names bound so far.
    ///
    /// For example, `Shape.Rect(w, h)` against a `Shape` makes `w` and `h` floats if `Rect` holds
    /// two floats.
    fn check_pattern(&mut self, pattern: &Pattern, expected: &Ty, bound: &mut Vec<String>) {
        self.expr_types.push((pattern.span, expected.clone()));
        match &pattern.kind {
            PatternKind::Wildcard => {}
            PatternKind::Literal(literal) => {
                let ty = match literal {
                    Constant::Int(_) => Ty::Int,
                    Constant::Bool(_) => Ty::Bool,
                    _ => Ty::Str,
                };
                if !self.unify(expected, &ty) {
                    let message = format!(
                        "this pattern matches {}, but the value is {}",
                        self.show(&ty),
                        self.show(expected)
                    );
                    self.error(Code::Pattern, pattern.span, message);
                }
            }
            PatternKind::Or(alternatives) => {
                self.check_alternatives(alternatives, expected, bound);
            }
            PatternKind::Name(id) => {
                if bound.contains(id) {
                    self.error(
                        Code::Pattern,
                        pattern.span,
                        format!("'{id}' is bound more than once in this pattern"),
                    );
                    return;
                }
                bound.push(id.clone());
                if let Ty::Enum(name, _) = self.shallow(expected)
                    && let Some(info) = self.enums.get(&name)
                    && info.variants.iter().any(|v| v.name == *id)
                {
                    let short = name.rsplit('.').next().unwrap_or(&name);
                    self.error(
                        Code::Pattern,
                        pattern.span,
                        format!(
                            "'{id}' here is a new variable that matches any value; to match the \
                             variant, write '{short}.{id}'"
                        ),
                    );
                    return;
                }
                let target = Expr::new(
                    ExprKind::Name {
                        id: id.clone(),
                        ctx: crate::ast::ExprContext::Store,
                    },
                    pattern.span,
                );
                self.check_target(&target, expected, pattern.span);
            }
            PatternKind::As {
                pattern: inner,
                name,
                name_span,
            } => {
                self.check_pattern(inner, expected, bound);
                let narrowed = self
                    .type_patterns
                    .get(&inner.span)
                    .cloned()
                    .unwrap_or_else(|| expected.clone());
                if bound.contains(name) {
                    self.error(
                        Code::Pattern,
                        *name_span,
                        format!("'{name}' is bound more than once in this pattern"),
                    );
                    return;
                }
                bound.push(name.clone());
                let target = Expr::new(
                    ExprKind::Name {
                        id: name.clone(),
                        ctx: crate::ast::ExprContext::Store,
                    },
                    *name_span,
                );
                self.check_target(&target, &narrowed, *name_span);
            }
            PatternKind::Variant { path, fields }
                if let Ty::Trait(trait_) = self.shallow(expected) =>
            {
                self.check_type_pattern(pattern, &trait_, path, fields, bound);
            }
            PatternKind::Variant { path, fields } => {
                let Some((enum_ty, written, field_types, names)) = self.variant_of_pattern(path)
                else {
                    for field in fields {
                        let unknown = self.fresh();
                        self.check_pattern(&field.pattern, &unknown, bound);
                    }
                    return;
                };
                if !self.unify(expected, &enum_ty) {
                    let message = format!(
                        "this pattern matches {}, but the value is {}",
                        self.show(&enum_ty),
                        self.show(expected)
                    );
                    self.error(Code::Pattern, pattern.span, message);
                }
                if let Some(names) = names {
                    self.check_named_fields(&written, fields, &field_types, &names, bound);
                    return;
                }
                if let Some(field) = fields.iter().find(|f| f.name.is_some()) {
                    let (_, span) = field.name.as_ref().unwrap();
                    self.error(
                        Code::Pattern,
                        *span,
                        format!("'{written}' takes its values in order, without names"),
                    );
                }
                if fields.len() != field_types.len() {
                    let message = match field_types.len() {
                        0 => format!(
                            "'{written}' holds no values, so its pattern is written without \
                             parentheses, as '{written}'"
                        ),
                        n => format!(
                            "'{written}' holds {}, but this pattern has {}",
                            values_phrase(n),
                            fields.len()
                        ),
                    };
                    self.error(Code::Pattern, pattern.span, message);
                }
                for (i, field) in fields.iter().enumerate() {
                    let field_ty = field_types.get(i).cloned().unwrap_or_else(|| self.fresh());
                    self.check_pattern(&field.pattern, &field_ty, bound);
                }
            }
        }
    }

    /// Checks the pattern `path(fields)` against a trait value of `trait_`, which tests the type
    /// of the value it holds: a struct, whose fields are matched as a named variant's are, or a
    /// builtin type, whose one value is the value itself, as `int(n)` binds `n`. The type must
    /// implement the trait, and is recorded as the pattern's in `type_patterns`.
    ///
    /// For example, `Circle(r)` against a `Shape` matches a circle and binds its radius.
    fn check_type_pattern(
        &mut self,
        pattern: &Pattern,
        trait_: &str,
        path: &[(String, Span)],
        fields: &[PatternField],
        bound: &mut Vec<String>,
    ) {
        let written = path
            .iter()
            .map(|(name, _)| name.as_str())
            .collect::<Vec<_>>()
            .join(".");
        let span = path.first().map_or(pattern.span, |(_, span)| *span);
        let unknown_fields = |this: &mut Self, bound: &mut Vec<String>| {
            for field in fields {
                let unknown = this.fresh();
                this.check_pattern(&field.pattern, &unknown, bound);
            }
        };
        let builtin = match written.as_str() {
            "int" => Some(Ty::Int),
            "float" => Some(Ty::Float),
            "bool" => Some(Ty::Bool),
            "str" => Some(Ty::Str),
            "bytes" => Some(Ty::Bytes),
            _ => None,
        };
        let tested = match builtin {
            Some(ty) => ty,
            None => {
                let Resolved::Struct(name) = self.resolve_name(&written) else {
                    self.error(
                        Code::Pattern,
                        span,
                        format!(
                            "'{written}' is not a struct or a builtin type, so a {} never holds \
                             one",
                            struct_display(trait_)
                        ),
                    );
                    unknown_fields(self, bound);
                    return;
                };
                self.add_reference(span, self.structs[&name].symbol);
                if !self.structs[&name].type_params.is_empty() {
                    self.error(
                        Code::Pattern,
                        span,
                        format!(
                            "a pattern cannot test for the generic struct '{}' yet",
                            struct_display(&name)
                        ),
                    );
                    unknown_fields(self, bound);
                    return;
                }
                Ty::Struct(name, vec![])
            }
        };
        if !self.satisfies(&tested, trait_) {
            let message = format!(
                "'{}' does not implement '{}', so a {} never holds one",
                self.show(&tested),
                struct_display(trait_),
                struct_display(trait_)
            );
            self.error(Code::Pattern, span, message);
            unknown_fields(self, bound);
            return;
        }
        self.type_patterns.insert(pattern.span, tested.clone());
        match &tested {
            Ty::Struct(name, _) => {
                // a pattern in another file names none of the struct's private fields
                for field in fields {
                    let named = match (&field.name, &field.pattern.kind) {
                        (Some((named, span)), _) => Some((named, *span)),
                        (None, PatternKind::Name(named)) => Some((named, field.pattern.span)),
                        (None, _) => None,
                    };
                    if let Some((named, span)) = named {
                        self.private_field(name, named, span);
                    }
                }
                let names: Vec<(String, usize)> = self.structs[name]
                    .fields
                    .iter()
                    .map(|f| (f.name.clone(), f.symbol))
                    .collect();
                let field_types = self.field_types(name, &[]);
                let short = struct_display(name).to_string();
                self.check_named_fields(&short, fields, &field_types, &names, bound);
            }
            builtin => match fields {
                [] => {}
                [field] if field.name.is_none() => {
                    self.check_pattern(&field.pattern, builtin, bound);
                }
                _ => {
                    self.error(
                        Code::Pattern,
                        pattern.span,
                        format!(
                            "'{written}' holds one value, its own, so its pattern is '{written}(x)'"
                        ),
                    );
                    unknown_fields(self, bound);
                }
            },
        }
    }

    /// Checks the alternatives of an or-pattern against a value of type `expected`, each of which
    /// must bind the same names, which `bound` then holds as one pattern's would.
    ///
    /// For example, `some(x) | x` is an error, since `x` is an option in one and its value in the
    /// other, while `Shape.Rect(w, _) | Shape.Square(w)` binds `w` either way.
    fn check_alternatives(
        &mut self,
        alternatives: &[Pattern],
        expected: &Ty,
        bound: &mut Vec<String>,
    ) {
        let before = bound.len();
        let mut first: Vec<String> = vec![];
        for (i, alternative) in alternatives.iter().enumerate() {
            let mut mine = bound[..before].to_vec();
            self.check_pattern(alternative, expected, &mut mine);
            let names = mine[before..].to_vec();
            if i == 0 {
                first = names;
                continue;
            }
            for name in &first {
                if !names.contains(name) {
                    self.error(
                        Code::Pattern,
                        alternative.span,
                        format!(
                            "'{name}' is bound in '{}' but not in '{alternative}'",
                            alternatives[0]
                        ),
                    );
                }
            }
            for name in &names {
                if !first.contains(name) {
                    self.error(
                        Code::Pattern,
                        alternative.span,
                        format!(
                            "'{name}' is bound in '{alternative}' but not in '{}'",
                            alternatives[0]
                        ),
                    );
                }
            }
        }
        bound.truncate(before);
        bound.extend(first);
    }

    /// Checks the values of a pattern of the named variant `written`, whose fields are `names`
    /// with the types `field_types`: each names a field once, as `w=0.0`, or is the shorthand
    /// `w` for `w=w`, and fields it leaves out match anything.
    ///
    /// For example, `Shape.Rect(w, h=0.0)` binds `w` and matches only a `Rect` whose `h` is 0.0.
    fn check_named_fields(
        &mut self,
        written: &str,
        fields: &[PatternField],
        field_types: &[Ty],
        names: &[(String, usize)],
        bound: &mut Vec<String>,
    ) {
        let short = written;
        let mut given: Vec<&str> = vec![];
        for field in fields {
            let (name, span, shorthand) = match (&field.name, &field.pattern.kind) {
                (Some((name, span)), _) => (name, *span, false),
                (None, PatternKind::Name(name)) => (name, field.pattern.span, true),
                (None, _) => {
                    let example = names
                        .first()
                        .map(|(n, _)| format!("{n}={}", field.pattern))
                        .unwrap_or_default();
                    self.error(
                        Code::Pattern,
                        field.pattern.span,
                        format!(
                            "match a named variant's values by name, as in '{short}({example})'"
                        ),
                    );
                    let unknown = self.fresh();
                    self.check_pattern(&field.pattern, &unknown, bound);
                    continue;
                }
            };
            let Some(position) = names.iter().position(|(n, _)| n == name) else {
                let message = match (
                    shorthand,
                    names.iter().find(|(n, _)| !given.contains(&n.as_str())),
                ) {
                    (true, Some((other, _))) => format!(
                        "'{short}' has no field '{name}'; write '{other}={name}' to bind field \
                         {other} to {name}"
                    ),
                    _ => format!("'{short}' has no field '{name}'"),
                };
                self.error(Code::Pattern, span, message);
                let unknown = self.fresh();
                self.check_pattern(&field.pattern, &unknown, bound);
                continue;
            };
            if given.contains(&name.as_str()) {
                self.error(
                    Code::Pattern,
                    span,
                    format!("field '{name}' is matched more than once"),
                );
                let unknown = self.fresh();
                self.check_pattern(&field.pattern, &unknown, bound);
                continue;
            }
            given.push(name);
            let ty = field_types[position].clone();
            self.check_pattern(&field.pattern, &ty, bound);
            // after the variable a shorthand binds, which is what the name finds first
            self.add_reference(span, names[position].1);
            if shorthand {
                self.shorthand_fields.push(span);
            }
        }
    }

    /// Resolves the variant a pattern names, as `path`, to its enum's type, the variant as
    /// written, and the types of its values, reporting a path that names no variant.
    ///
    /// For example, `["Shape", "Circle"]` gives `Shape`, `Shape.Circle`, and `[float]`, and
    /// `["some"]` gives `option[T]`, `some`, and `[T]` for a new unknown `T`.
    #[allow(clippy::type_complexity)]
    fn variant_of_pattern(
        &mut self,
        path: &[(String, Span)],
    ) -> Option<(Ty, String, Vec<Ty>, Option<Vec<(String, usize)>>)> {
        match path {
            [(name, span)] => {
                self.error(
                    Code::Pattern,
                    *span,
                    format!(
                        "'{name}' is not a variant; write a variant with its enum, as in \
                         'Shape.Circle(r)', or 'some(x)'"
                    ),
                );
                None
            }
            [(enum_name, enum_span), (variant, variant_span)] => {
                // a pattern names an enum, never a variable, so a variable named `result`
                // leaves the `result.ok` that linking wrote for `ok(x)` alone
                let resolved = match self.enums.contains_key(enum_name) && self.sees_type(enum_name)
                {
                    true => Resolved::Enum(enum_name.clone()),
                    false => self.resolve_name(enum_name),
                };
                let Resolved::Enum(name) = resolved else {
                    self.error(
                        Code::Pattern,
                        *enum_span,
                        format!("'{enum_name}' is not an enum"),
                    );
                    return None;
                };
                // the subject fills in the type arguments, as `some(x)` fills in `option`'s
                let type_args = self.fresh_args(&name);
                let info = &self.enums[&name];
                let enum_symbol = info.symbol;
                let type_params = info.type_params.clone();
                let found = info.variants.iter().find(|v| v.name == *variant).map(|v| {
                    let fields = v
                        .fields
                        .iter()
                        .map(|f| Self::substitute(f, &type_params, &type_args))
                        .collect::<Vec<Ty>>();
                    (v.symbol, fields, v.names.clone())
                });
                self.add_reference(*enum_span, enum_symbol);
                let Some((symbol, fields, names)) = found else {
                    self.error(
                        Code::Pattern,
                        *variant_span,
                        format!("'{enum_name}' has no variant '{variant}'"),
                    );
                    return None;
                };
                self.add_reference(*variant_span, symbol);
                // linking writes the enum of a bare `some(x)` with an empty span
                let written = match enum_span.start == enum_span.end {
                    true => variant.clone(),
                    false => format!("{enum_name}.{variant}"),
                };
                Some((Ty::Enum(name, type_args), written, fields, names))
            }
            _ => {
                let names: Vec<&str> = path.iter().map(|(name, _)| name.as_str()).collect();
                let span = path[0].1.to(path[path.len() - 1].1);
                self.error(
                    Code::Pattern,
                    span,
                    format!("'{}' is not a variant", names.join(".")),
                );
                None
            }
        }
    }

    /// Requires `receiver` to be a list that can hold `item`, as `append` and `insert` do.
    fn add_element(&mut self, receiver: &Expr, receiver_ty: &Ty, item: &Expr, item_ty: &Ty) {
        let elem = self.fresh();
        let list = Ty::List(Box::new(elem.clone()));
        if self.unify(&list, receiver_ty) {
            self.expect_value(&elem, item_ty, item.span, None);
        } else {
            // the element pins down the message, as in `expected list[int]`
            self.unify(&elem, item_ty);
            self.expect(&list, receiver_ty, receiver.span);
        }
    }

    /// Infers the method call `receiver.name(args)`, evaluating the receiver before the arguments.
    ///
    /// For example, `xs.append(1)` requires `xs` to be a `list[int]` and has type `none`.
    fn infer_method(
        &mut self,
        call: &Expr,
        func: &Expr,
        receiver: &Expr,
        name: &str,
        args: &[Expr],
    ) -> Ty {
        let receiver_ty = self.infer(receiver);
        match self.shallow(&receiver_ty) {
            // a struct that does not implement `eq` or `display` itself compares or is written
            // part by part
            Ty::Struct(owner, _)
                if (name == "eq" || name == DISPLAY) && !self.has_struct_method(&owner, name) => {}
            // nor one without its own `min`, `max`, or `clamp`, which the prelude gives
            Ty::Struct(owner, type_args)
                if ORD_METHODS.contains(&name)
                    && !self.has_struct_method(&owner, name)
                    && self.function_field(&owner, &type_args, name).is_none() => {}
            Ty::Struct(owner, type_args) => {
                return self.infer_struct_method(
                    call,
                    func,
                    receiver,
                    (&owner, &type_args),
                    name,
                    args,
                );
            }
            // every value is written as text, whatever its bounds
            Ty::Param(_) if name == DISPLAY => {}
            // and every ordered value has the prelude's `min`, `max`, and `clamp`, unless a
            // bound has a method of the same name
            Ty::Param(param)
                if ORD_METHODS.contains(&name)
                    && !self.type_params[param]
                        .bounds
                        .iter()
                        .any(|t| self.traits[&t.name].methods.iter().any(|m| m.name == name)) => {}
            Ty::Param(param) => {
                let arg_types: Vec<Ty> = args.iter().map(|arg| self.infer(arg)).collect();
                return self.infer_trait_call(call, func, receiver, param, name, args, &arg_types);
            }
            // a trait value has its trait's methods, and is written as text like every value
            Ty::Trait(trait_) if name != DISPLAY => {
                return self.infer_trait_value_call(call, func, receiver, &trait_, name, args);
            }
            ty if ty_key(&ty).is_some_and(|key| self.has_struct_method(&key, name)) => {
                let key = ty_key(&ty).unwrap_or_default();
                return self.infer_struct_method(call, func, receiver, (&key, &[]), name, args);
            }
            Ty::Var(_)
                if !METHODS.contains(&name)
                    || HANDLE_METHODS.contains(&name)
                    || (STR_METHODS.contains(&name)
                        || ORD_METHODS.contains(&name)
                        || SET_METHODS.contains(&name))
                        && self.struct_method_named(name) =>
            {
                // as a global a function checked before the global's assignment reads, which
                // makes it a struct, or a str for a method a struct has too
                let arg_types: Vec<Ty> = args.iter().map(|arg| self.infer(arg)).collect();
                let result = self.fresh();
                self.deferred_methods.push(DeferredMethod {
                    call: call.span,
                    receiver: receiver.clone(),
                    outside: self.changes_outside(receiver),
                    statement: self.statement_call == Some(call.span),
                    assigned: self.assigned_call == Some(call.span),
                    value_ty: receiver_ty,
                    name: name.to_string(),
                    name_span: Self::attr_span(func, name),
                    args: arg_types
                        .into_iter()
                        .zip(args.iter().map(|a| a.span))
                        .collect(),
                    result: result.clone(),
                    checked: false,
                    conflict: None,
                });
                return result;
            }
            _ => {}
        }
        let arg_types: Vec<Ty> = args.iter().map(|arg| self.infer(arg)).collect();
        if changes_receiver(name) {
            // `pop` returns what it takes out, `remove` whether it was there, and the others
            // return nothing
            let returns = name == "pop" || name == "remove";
            self.note_changing_call(call.span, receiver, name, returns);
            if !returns && self.statement_call != Some(call.span) {
                let what = if name == "add" { "a set" } else { "a list" };
                self.error(
                    Code::NoValue,
                    call.span,
                    format!(
                        "'{name}' changes {what} and returns none, so it can only be a statement \
                         of its own"
                    ),
                );
            }
            self.check_change(receiver);
        }
        if let Some(function) = prelude_method(name) {
            return self.infer_prelude_method(
                call,
                receiver,
                &receiver_ty,
                function,
                args,
                &arg_types,
            );
        }
        match name {
            "len" => {
                if !args.is_empty() {
                    self.arity_error(call.span, name, "0", args.len());
                }
                self.require(
                    Code::WrongKind,
                    receiver_ty,
                    &[Kind::Str, Kind::Bytes, Kind::List, Kind::Map],
                    receiver.span,
                    "'len' needs a str, bytes, list, or map, found {}",
                );
                Ty::Int
            }
            "contains" => {
                if args.len() != 1 {
                    self.arity_error(call.span, name, "1", args.len());
                    return Ty::Bool;
                }
                self.membership(Membership {
                    span: call.span,
                    container: receiver.span,
                    container_ty: receiver_ty.clone(),
                    needle: args[0].span,
                    needle_ty: arg_types[0].clone(),
                    name: "contains",
                });
                Ty::Bool
            }
            "get" => {
                let key = self.fresh();
                let value = self.fresh();
                let map = Ty::Map(Box::new(key.clone()), Box::new(value.clone()));
                self.expect(&map, &receiver_ty, receiver.span);
                self.require_map_values(&receiver_ty, receiver.span, "'get' needs a map, found {}");
                if args.len() == 1 {
                    self.expect(&key, &arg_types[0], args[0].span);
                } else {
                    self.arity_error(call.span, name, "1", args.len());
                }
                Ty::Enum(OPTION.to_string(), vec![value])
            }
            "add" | "remove" => {
                let elem = self.require_set(&receiver_ty, receiver.span, name);
                match (args, &arg_types[..]) {
                    ([arg], [ty]) => self.expect(&elem, ty, arg.span),
                    _ => self.arity_error(call.span, name, "1", args.len()),
                }
                if name == "add" { Ty::Unit } else { Ty::Bool }
            }
            "union" | "intersection" | "difference" | "is_subset" | "is_superset"
            | "is_disjoint" => {
                let elem = self.require_set(&receiver_ty, receiver.span, name);
                let set = set_of(elem);
                match (args, &arg_types[..]) {
                    ([arg], [ty]) => self.expect(&set, ty, arg.span),
                    _ => self.arity_error(call.span, name, "1", args.len()),
                }
                if name.starts_with("is_") {
                    Ty::Bool
                } else {
                    set
                }
            }
            "append" => {
                if args.len() != 1 {
                    self.arity_error(call.span, name, "1", args.len());
                    return Ty::Unit;
                }
                self.add_element(receiver, &receiver_ty, &args[0], &arg_types[0]);
                Ty::Unit
            }
            "pop" if matches!(self.shallow(&receiver_ty), Ty::Map(..)) => {
                let Ty::Map(key, value) = self.shallow(&receiver_ty) else {
                    unreachable!("the receiver is a map")
                };
                self.require_map_values(
                    &receiver_ty,
                    receiver.span,
                    "'pop' needs a map or list, found {}; 'remove' takes a set's element out",
                );
                match (args, &arg_types[..]) {
                    ([arg], [ty]) => self.expect(&key, ty, arg.span),
                    _ => self.arity_error(call.span, name, "1", args.len()),
                }
                Ty::Enum(OPTION.to_string(), vec![*value])
            }
            "keys" | "values" | "items" => {
                let key = self.fresh();
                let value = self.fresh();
                let map = Ty::Map(Box::new(key.clone()), Box::new(value.clone()));
                self.expect(&map, &receiver_ty, receiver.span);
                let message = format!("'{name}' needs a map, found {{}}");
                self.require_map_values(&receiver_ty, receiver.span, &message);
                if !args.is_empty() {
                    self.arity_error(call.span, name, "0", args.len());
                }
                let elem = match name {
                    "keys" => key,
                    "values" => value,
                    _ => Ty::Tuple(vec![key, value]),
                };
                Ty::List(Box::new(elem))
            }
            "pop" => {
                match (args, &arg_types[..]) {
                    ([], _) => {}
                    ([index], [ty]) => self.expect(&Ty::Int, ty, index.span),
                    _ => self.arity_error(call.span, name, "0 or 1", args.len()),
                }
                let elem = self.fresh();
                self.expect(
                    &Ty::List(Box::new(elem.clone())),
                    &receiver_ty,
                    receiver.span,
                );
                // without an index, an empty list gives none
                match args {
                    [] => Ty::Enum(OPTION.to_string(), vec![elem]),
                    _ => elem,
                }
            }
            "insert" => {
                if args.len() != 2 {
                    self.arity_error(call.span, name, "2", args.len());
                    return Ty::Unit;
                }
                self.expect(&Ty::Int, &arg_types[0], args[0].span);
                self.add_element(receiver, &receiver_ty, &args[1], &arg_types[1]);
                Ty::Unit
            }
            "extend" => {
                if args.len() != 1 {
                    self.arity_error(call.span, name, "1", args.len());
                    return Ty::Unit;
                }
                let list = Ty::List(Box::new(self.fresh()));
                if self.unify(&list, &receiver_ty) {
                    self.expect(&list, &arg_types[0], args[0].span);
                } else {
                    // the argument pins down the message, as in `expected list[int]`
                    self.unify(&list, &arg_types[0]);
                    self.expect(&list, &receiver_ty, receiver.span);
                }
                Ty::Unit
            }
            "cmp" => {
                if args.len() != 1 {
                    self.arity_error(call.span, name, "1", args.len());
                } else {
                    self.expect(&receiver_ty, &arg_types[0], args[0].span);
                }
                self.require_ordered(
                    receiver_ty.clone(),
                    receiver.span,
                    "'cmp' needs int, float, str, bytes, or a type that implements 'ord', found {}",
                );
                Ty::Enum(ORDERING.to_string(), vec![])
            }
            "display" => {
                if !args.is_empty() {
                    self.arity_error(call.span, name, "0", args.len());
                }
                Ty::Str
            }
            // the methods of `math.abs` and `math.floor`
            "abs" | "floor" => {
                if !args.is_empty() {
                    self.arity_error(call.span, name, "0", args.len());
                }
                let message = match name {
                    "abs" => "'abs' needs an int or float, found {}",
                    _ => "'floor' needs an int or float, found {}",
                };
                self.require(
                    Code::WrongKind,
                    receiver_ty.clone(),
                    NUMERIC,
                    receiver.span,
                    message,
                );
                match name {
                    "abs" => receiver_ty,
                    _ => Ty::Int,
                }
            }
            "trailing_zeros" | "leading_zeros" => {
                if !args.is_empty() {
                    self.arity_error(call.span, name, "0", args.len());
                }
                self.expect(&Ty::Int, &receiver_ty, receiver.span);
                Ty::Int
            }
            "eq" => {
                if args.len() != 1 {
                    self.arity_error(call.span, name, "1", args.len());
                } else {
                    self.expect(&receiver_ty, &arg_types[0], args[0].span);
                }
                self.equalities
                    .push((receiver_ty.clone(), call.span, "'==' and '!='"));
                Ty::Bool
            }
            "sort" => {
                if !args.is_empty() {
                    self.arity_error(call.span, name, "0", args.len());
                }
                let elem = self.fresh();
                self.expect(
                    &Ty::List(Box::new(elem.clone())),
                    &receiver_ty,
                    receiver.span,
                );
                self.require_ordered(
                    elem,
                    receiver.span,
                    "'sort' needs a list of int, float, str, or a type that implements 'ord', \
                     found a list of {}",
                );
                Ty::Unit
            }
            "unwrap" | "unwrap_or" | "is_ok" | "is_err" | "unwrap_err" | "ok" | "err"
                if matches!(self.shallow(&receiver_ty), Ty::Enum(ref enum_name, _) if enum_name == RESULT)
                    || !matches!(name, "unwrap" | "unwrap_or") =>
            {
                let value = self.fresh();
                let error = self.fresh();
                let result = Ty::Enum(RESULT.to_string(), vec![value.clone(), error.clone()]);
                if !self.unify(&result, &receiver_ty) {
                    let message =
                        format!("'{name}' needs a result, found {}", self.show(&receiver_ty));
                    self.error(Code::WrongKind, receiver.span, message);
                }
                match (name, args) {
                    ("unwrap_or", [default]) => self.expect(&value, &arg_types[0], default.span),
                    ("unwrap_or", _) => self.arity_error(call.span, name, "1", args.len()),
                    (_, []) => {}
                    _ => self.arity_error(call.span, name, "0", args.len()),
                }
                match name {
                    "is_ok" | "is_err" => Ty::Bool,
                    "unwrap_err" => error,
                    "ok" => Ty::Enum(OPTION.to_string(), vec![value]),
                    "err" => Ty::Enum(OPTION.to_string(), vec![error]),
                    _ => value,
                }
            }
            "u16_le" | "u32_le" | "u64_le" => {
                self.expect(&Ty::Bytes, &receiver_ty, receiver.span);
                match args {
                    [index] => self.expect(&Ty::Int, &arg_types[0], index.span),
                    _ => self.arity_error(call.span, name, "1", args.len()),
                }
                Ty::Int
            }
            "bytes" | "text" => {
                if !args.is_empty() {
                    self.arity_error(call.span, name, "0", args.len());
                }
                if name == "bytes" {
                    self.expect(&Ty::Str, &receiver_ty, receiver.span);
                    Ty::Bytes
                } else {
                    self.expect(&Ty::Bytes, &receiver_ty, receiver.span);
                    Ty::Enum(RESULT.to_string(), vec![Ty::Str, Ty::Str])
                }
            }
            "is_some" | "is_none" | "unwrap" | "unwrap_or" => {
                let elem = self.fresh();
                let option = Ty::Enum(OPTION.to_string(), vec![elem.clone()]);
                if !self.unify(&option, &receiver_ty) {
                    let message = match name {
                        "unwrap" | "unwrap_or" => format!(
                            "'{name}' needs an option or a result, found {}",
                            self.show(&receiver_ty)
                        ),
                        _ => format!(
                            "'{name}' needs an option, found {}",
                            self.show(&receiver_ty)
                        ),
                    };
                    self.error(Code::WrongKind, receiver.span, message);
                }
                match (name, args) {
                    ("unwrap_or", [default]) => self.expect(&elem, &arg_types[0], default.span),
                    ("unwrap_or", _) => self.arity_error(call.span, name, "1", args.len()),
                    (_, []) => {}
                    _ => self.arity_error(call.span, name, "0", args.len()),
                }
                match name {
                    "is_some" | "is_none" => Ty::Bool,
                    _ => elem,
                }
            }
            _ if STR_METHODS.contains(&name) => {
                let arg_spans: Vec<(Ty, Span)> = arg_types
                    .iter()
                    .cloned()
                    .zip(args.iter().map(|a| a.span))
                    .collect();
                self.check_str_method(call.span, (receiver_ty, receiver.span), name, &arg_spans)
            }
            _ if handle_method(name).is_some() => {
                let arg_spans: Vec<(Ty, Span)> = arg_types
                    .iter()
                    .cloned()
                    .zip(args.iter().map(|a| a.span))
                    .collect();
                self.check_handle_method(call.span, (&receiver_ty, receiver.span), name, &arg_spans)
            }
            _ => {
                // the name is the last token of `func`
                let end = func.span.end;
                let start = Pos::new(end.line, end.col - name.chars().count());
                // a struct's methods are found by `infer_struct_method`
                let message = match name {
                    "parse_int" | "parse_float" => {
                        let ty = if name == "parse_int" { "int" } else { "float" };
                        format!(
                            "str has no method '{name}'; convert with '{ty}(s)', which gives a \
                             result[{ty}, str]"
                        )
                    }
                    _ => format!("there is no method '{name}'"),
                };
                self.error(
                    Code::NoMember,
                    Span::new(start, end).in_file(func.span.file),
                    message,
                );
                self.fresh()
            }
        }
    }

    /// Checks a call of the method `name` of a `str`, one of [`STR_METHODS`], given the receiver's
    /// type and span and each argument's, and returns the call's type.
    fn check_str_method(
        &mut self,
        call: Span,
        (receiver_ty, receiver): (Ty, Span),
        name: &str,
        args: &[(Ty, Span)],
    ) -> Ty {
        match name {
            "strip" | "split" | "splitlines" | "lower" | "upper" => {
                let message = match name {
                    "strip" => "'strip' needs a str, found {}",
                    "split" => "'split' needs a str, found {}",
                    "splitlines" => "'splitlines' needs a str, found {}",
                    "lower" => "'lower' needs a str, found {}",
                    _ => "'upper' needs a str, found {}",
                };
                self.require(
                    Code::WrongKind,
                    receiver_ty,
                    &[Kind::Str],
                    receiver,
                    message,
                );
                match (name, args) {
                    (_, []) => {}
                    ("split", [(separator, span)]) => self.expect(&Ty::Str, separator, *span),
                    ("split", _) => self.arity_error(call, name, "0 or 1", args.len()),
                    _ => self.arity_error(call, name, "0", args.len()),
                }
                match name {
                    "split" | "splitlines" => Ty::List(Box::new(Ty::Str)),
                    _ => Ty::Str,
                }
            }
            "replace" => {
                let message = "'replace' needs a str, found {}";
                self.require(
                    Code::WrongKind,
                    receiver_ty,
                    &[Kind::Str],
                    receiver,
                    message,
                );
                match args {
                    [old, new] | [old, new, _] => {
                        self.expect(&Ty::Str, &old.0, old.1);
                        self.expect(&Ty::Str, &new.0, new.1);
                        if let [_, _, (count, span)] = args {
                            self.expect(&Ty::Int, count, *span);
                        }
                    }
                    _ => self.arity_error(call, name, "2 or 3", args.len()),
                }
                Ty::Str
            }
            "join" | "find" | "rfind" | "count" | "startswith" | "endswith" => {
                let (message, arg, result) = match name {
                    "join" => (
                        "'join' needs a str, found {}",
                        Ty::List(Box::new(Ty::Str)),
                        Ty::Str,
                    ),
                    "find" => (
                        "'find' needs a str, found {}",
                        Ty::Str,
                        Ty::Enum(OPTION.to_string(), vec![Ty::Int]),
                    ),
                    "rfind" => (
                        "'rfind' needs a str, found {}",
                        Ty::Str,
                        Ty::Enum(OPTION.to_string(), vec![Ty::Int]),
                    ),
                    "count" => ("'count' needs a str, found {}", Ty::Str, Ty::Int),
                    "startswith" => ("'startswith' needs a str, found {}", Ty::Str, Ty::Bool),
                    _ => ("'endswith' needs a str, found {}", Ty::Str, Ty::Bool),
                };
                self.require(
                    Code::WrongKind,
                    receiver_ty,
                    &[Kind::Str],
                    receiver,
                    message,
                );
                match args {
                    [(only, span)] => self.expect(&arg, only, *span),
                    _ => self.arity_error(call, name, "1", args.len()),
                }
                result
            }
            _ => self.fresh(),
        }
    }

    /// Checks a call of the method `name` of a socket or listener, given the receiver's type and
    /// span and each argument's, and returns the call's type.
    fn check_handle_method(
        &mut self,
        call: Span,
        (receiver_ty, receiver): (&Ty, Span),
        name: &str,
        args: &[(Ty, Span)],
    ) -> Ty {
        let Some((owner, params, ret)) = handle_method(name) else {
            return self.fresh();
        };
        match owner {
            Some(handle) => self.expect(&Ty::Handle(handle), receiver_ty, receiver),
            // `close` and `set_timeout` take any handle but a window
            None if self.resolve(receiver_ty) == Ty::Handle(Handle::Window) => {
                self.error(
                    Code::NoMember,
                    call,
                    format!("'native_window' has no method '{name}'"),
                );
            }
            None => self.require(
                Code::WrongKind,
                receiver_ty.clone(),
                &[Kind::Handle],
                receiver,
                if name == "close" {
                    "'close' needs a socket or listener, found {}"
                } else {
                    "'set_timeout' needs a socket or listener, found {}"
                },
            ),
        }
        if args.len() == params.len() {
            for ((ty, span), param) in args.iter().zip(&params) {
                self.expect(param, ty, *span);
            }
        } else {
            self.arity_error(call, name, &params.len().to_string(), args.len());
        }
        ret
    }

    fn infer_builtin(&mut self, call: &Expr, name: &str, args: &[Expr], arg_types: &[Ty]) -> Ty {
        match name {
            "print" | "eprint" => Ty::Unit,
            "input" => {
                match args {
                    [] => {}
                    [prompt] => self.expect(&Ty::Str, &arg_types[0], prompt.span),
                    _ => self.arity_error(call.span, name, "0 or 1", args.len()),
                }
                Ty::Enum(RESULT.to_string(), vec![Ty::Str, Ty::Str])
            }
            "byte" => {
                match args {
                    [value] => self.expect(&Ty::Int, &arg_types[0], value.span),
                    _ => self.arity_error(call.span, name, "1", args.len()),
                }
                Ty::Bytes
            }
            "eof" | "args" => {
                if !args.is_empty() {
                    self.arity_error(call.span, name, "0", args.len());
                }
                if name == "eof" {
                    Ty::Bool
                } else {
                    Ty::List(Box::new(Ty::Str))
                }
            }
            "range" => {
                self.error(
                    Code::Placement,
                    call.span,
                    "'range' can only be used as the iterable of a 'for' loop",
                );
                Ty::List(Box::new(Ty::Int))
            }
            "os.env" | "os.has_env" | "os.exit" | "os.random_bytes" => {
                let param = match name {
                    "os.exit" | "os.random_bytes" => Ty::Int,
                    _ => Ty::Str,
                };
                match args {
                    [arg] => self.expect(&param, &arg_types[0], arg.span),
                    _ => self.arity_error(call.span, name, "1", args.len()),
                }
                match name {
                    "os.env" => Ty::Enum(OPTION.to_string(), vec![Ty::Str]),
                    "os.has_env" => Ty::Bool,
                    "os.random_bytes" => Ty::Bytes,
                    _ => Ty::Unit,
                }
            }
            "os.run" => {
                match args {
                    [cmd, list] => {
                        self.expect(&Ty::Str, &arg_types[0], cmd.span);
                        self.expect(&Ty::List(Box::new(Ty::Str)), &arg_types[1], list.span);
                    }
                    _ => self.arity_error(call.span, name, "2", args.len()),
                }
                Ty::Enum(
                    RESULT.to_string(),
                    vec![Ty::Struct(OUTPUT.to_string(), vec![]), Ty::Str],
                )
            }
            "net_sys.connect" | "net_sys.listen" | "net_sys.exchange" => {
                let bytes = Ty::List(Box::new(Ty::Int));
                let params = match name {
                    "net_sys.exchange" => {
                        vec![bytes.clone(), Ty::Int, Ty::Str, bytes.clone(), Ty::Int]
                    }
                    "net_sys.connect" => vec![bytes.clone(), Ty::Int, Ty::Str, Ty::Int],
                    _ => vec![bytes.clone(), Ty::Int, Ty::Str],
                };
                if args.len() == params.len() {
                    for ((arg, ty), param) in args.iter().zip(arg_types).zip(&params) {
                        self.expect(param, ty, arg.span);
                    }
                } else {
                    self.arity_error(call.span, name, &params.len().to_string(), args.len());
                }
                let value = match name {
                    "net_sys.connect" => Ty::Handle(Handle::Socket),
                    "net_sys.listen" => Ty::Handle(Handle::Listener),
                    _ => bytes,
                };
                Ty::Enum(RESULT.to_string(), vec![value, Ty::Str])
            }
            "gui_sys.shm_create" | "gui_sys.shm_write" | "gui_sys.shm_send" | "gui_sys.take_fd" => {
                let socket = Ty::Handle(Handle::Socket);
                let params = match name {
                    "gui_sys.shm_create" | "gui_sys.take_fd" => vec![socket, Ty::Int],
                    "gui_sys.shm_write" => vec![socket, Ty::Int, Ty::Bytes],
                    _ => vec![socket, Ty::Bytes],
                };
                if args.len() == params.len() {
                    for ((arg, ty), param) in args.iter().zip(arg_types).zip(&params) {
                        self.expect(param, ty, arg.span);
                    }
                } else {
                    self.arity_error(call.span, name, &params.len().to_string(), args.len());
                }
                let value = match name {
                    "gui_sys.take_fd" => Ty::Bytes,
                    _ => Ty::Int,
                };
                Ty::Enum(RESULT.to_string(), vec![value, Ty::Str])
            }
            "gui_sys.pack" | "gui_sys.pack_scaled" => {
                let mut params = vec![Ty::List(Box::new(Ty::Int)), Ty::Int, Ty::Int, Ty::Int];
                if name == "gui_sys.pack_scaled" {
                    params.extend([Ty::Int, Ty::Int]);
                }
                if args.len() == params.len() {
                    for ((arg, ty), param) in args.iter().zip(arg_types).zip(&params) {
                        self.expect(param, ty, arg.span);
                    }
                } else {
                    self.arity_error(call.span, name, &params.len().to_string(), args.len());
                }
                Ty::Bytes
            }
            "gui_sys.on_windows"
            | "gui_sys.gpu"
            | "net_sys.on_windows"
            | "net_sys.windows_roots"
            | "gui_sys.window_open"
            | "gui_sys.window_events"
            | "gui_sys.window_frame"
            | "gui_sys.window_show"
            | "gui_sys.window_set_title"
            | "gui_sys.window_close"
            | "gui_sys.window_handle"
            | "gui_sys.shaders"
            | "gui_sys.window_presenting" => {
                let window = Ty::Handle(Handle::Window);
                let (params, ret) = match name {
                    "gui_sys.on_windows" | "gui_sys.gpu" | "net_sys.on_windows" => {
                        (vec![], Ty::Bool)
                    }
                    "net_sys.windows_roots" => (vec![], Ty::Bytes),
                    "gui_sys.window_open" => (
                        vec![Ty::Str, Ty::Int, Ty::Int, Ty::Int],
                        Ty::Enum(RESULT.to_string(), vec![window, Ty::Str]),
                    ),
                    "gui_sys.window_events" => (vec![window, Ty::Int], Ty::Bytes),
                    "gui_sys.window_frame" => (vec![window], Ty::Bool),
                    "gui_sys.window_show" => (vec![window, Ty::Int, Ty::Int, Ty::Bytes], Ty::Unit),
                    "gui_sys.window_set_title" => (vec![window, Ty::Str], Ty::Unit),
                    "gui_sys.window_handle" => (vec![window], Ty::Int),
                    "gui_sys.shaders" => (vec![], Ty::Int),
                    "gui_sys.window_presenting" => (vec![window, Ty::Bool], Ty::Unit),
                    _ => (vec![window], Ty::Unit),
                };
                if args.len() == params.len() {
                    for ((arg, ty), param) in args.iter().zip(arg_types).zip(&params) {
                        self.expect(param, ty, arg.span);
                    }
                } else {
                    self.arity_error(call.span, name, &params.len().to_string(), args.len());
                }
                ret
            }
            "gpu_sys.close"
            | "gpu_sys.mmap"
            | "gpu_sys.munmap"
            | "gpu_sys.peek32"
            | "gpu_sys.peek64"
            | "gpu_sys.poke32"
            | "gpu_sys.poke64"
            | "gpu_sys.copy"
            | "gpu_sys.state"
            | "gpu_sys.set_state"
            | "gpu_sys.image"
            | "gpu_sys.plan"
            | "gpu_sys.min_lengths"
            | "gpu_sys.simulated"
            | "gpu_sys.on_windows"
            | "gpu_sys.library"
            | "gpu_sys.gui_state"
            | "gpu_sys.set_gui_state"
            | "gpu_sys.store_ints"
            | "gpu_sys.bytes_at"
            | "gpu_sys.symbol"
            | "gpu_sys.call"
            | "gpu_sys.peek_float"
            | "gpu_sys.poke_float"
            | "gpu_sys.open_read"
            | "gpu_sys.protect"
            | "gpu_sys.environment"
            | "gpu_sys.helper"
            | "gpu_sys.loaded"
            | "gpu_sys.enter"
            | "gpu_sys.dlopen" => {
                let ints = |n: usize| vec![Ty::Int; n];
                let (params, ret) = match name {
                    "gpu_sys.open_read" | "gpu_sys.dlopen" | "gpu_sys.library" => {
                        (vec![Ty::Str], Ty::Int)
                    }
                    "gpu_sys.protect" => (ints(3), Ty::Int),
                    "gpu_sys.enter" => (ints(2), Ty::Int),
                    "gpu_sys.close" | "gpu_sys.set_state" | "gpu_sys.set_gui_state" => {
                        (ints(1), Ty::Unit)
                    }
                    "gpu_sys.store_ints" => (
                        vec![
                            Ty::Int,
                            Ty::List(Box::new(Ty::Int)),
                            Ty::Int,
                            Ty::Int,
                            Ty::Int,
                        ],
                        Ty::Unit,
                    ),
                    "gpu_sys.bytes_at" => (ints(2), Ty::Bytes),
                    "gpu_sys.mmap" => (ints(6), Ty::Int),
                    "gpu_sys.munmap" | "gpu_sys.poke32" | "gpu_sys.poke64" => (ints(2), Ty::Unit),
                    "gpu_sys.peek32" | "gpu_sys.peek64" => (ints(1), Ty::Int),
                    "gpu_sys.copy" => (ints(3), Ty::Unit),
                    "gpu_sys.simulated" | "gpu_sys.on_windows" => (vec![], Ty::Bool),
                    "gpu_sys.symbol" => (vec![Ty::Int, Ty::Str], Ty::Int),
                    "gpu_sys.call" => (vec![Ty::Int, Ty::List(Box::new(Ty::Int))], Ty::Int),
                    "gpu_sys.peek_float" => (ints(1), Ty::Float),
                    "gpu_sys.poke_float" => (vec![Ty::Int, Ty::Float], Ty::Unit),
                    _ => (vec![], Ty::Int),
                };
                if args.len() == params.len() {
                    for ((arg, ty), param) in args.iter().zip(arg_types).zip(&params) {
                        self.expect(param, ty, arg.span);
                    }
                } else {
                    self.arity_error(call.span, name, &params.len().to_string(), args.len());
                }
                ret
            }
            "thread_sys.spawn" | "thread_sys.join" | "thread_sys.done" => {
                let task = Ty::Handle(Handle::Task);
                let value = self.fresh();
                let (params, ret) = match name {
                    "thread_sys.spawn" => (vec![Ty::Fn(vec![], Box::new(value))], task),
                    "thread_sys.join" => (vec![task], value),
                    _ => (vec![task], Ty::Bool),
                };
                if args.len() == params.len() {
                    for ((arg, ty), param) in args.iter().zip(arg_types).zip(&params) {
                        self.expect(param, ty, arg.span);
                    }
                } else {
                    self.arity_error(call.span, name, &params.len().to_string(), args.len());
                }
                ret
            }
            "net_sys.connect_unix" | "net_sys.ready" | "net_sys.lookup" => {
                let params = match name {
                    "net_sys.ready" => vec![Ty::Handle(Handle::Socket), Ty::Int],
                    _ => vec![Ty::Str, Ty::Str],
                };
                if args.len() == params.len() {
                    for ((arg, ty), param) in args.iter().zip(arg_types).zip(&params) {
                        self.expect(param, ty, arg.span);
                    }
                } else {
                    self.arity_error(call.span, name, &params.len().to_string(), args.len());
                }
                match name {
                    "net_sys.ready" => Ty::Bool,
                    "net_sys.lookup" => Ty::Enum(RESULT.to_string(), vec![Ty::Bytes, Ty::Str]),
                    _ => Ty::Enum(
                        RESULT.to_string(),
                        vec![Ty::Handle(Handle::Socket), Ty::Str],
                    ),
                }
            }
            "fs.read" | "fs.read_lines" | "fs.list_dir" | "fs.exists" | "fs.remove"
            | "fs.make_dir" | "fs.write" | "fs.append" => {
                let params = match name {
                    "fs.write" | "fs.append" => 2,
                    _ => 1,
                };
                if args.len() == params {
                    for (arg, ty) in args.iter().zip(arg_types) {
                        self.expect(&Ty::Str, ty, arg.span);
                    }
                } else {
                    self.arity_error(call.span, name, &params.to_string(), args.len());
                }
                let value = match name {
                    "fs.exists" => return Ty::Bool,
                    "fs.read_lines" | "fs.list_dir" => Ty::List(Box::new(Ty::Str)),
                    "fs.write" | "fs.append" => Ty::Int,
                    _ => Ty::Str,
                };
                Ty::Enum(RESULT.to_string(), vec![value, Ty::Str])
            }
            "fs.read_bytes" | "fs.write_bytes" | "fs.append_bytes" => {
                let params = match name {
                    "fs.read_bytes" => vec![Ty::Str],
                    _ => vec![Ty::Str, Ty::Bytes],
                };
                if args.len() == params.len() {
                    for ((arg, ty), param) in args.iter().zip(arg_types).zip(&params) {
                        self.expect(param, ty, arg.span);
                    }
                } else {
                    self.arity_error(call.span, name, &params.len().to_string(), args.len());
                }
                let value = match name {
                    "fs.read_bytes" => Ty::Bytes,
                    _ => Ty::Int,
                };
                Ty::Enum(RESULT.to_string(), vec![value, Ty::Str])
            }
            "os.platform" | "os.arch" | "os.hostname" | "os.cpu_count" | "os.pid" | "os.cwd"
            | "time.now" | "time.clock" => {
                if !args.is_empty() {
                    self.arity_error(call.span, name, "0", args.len());
                }
                match name {
                    "os.cpu_count" | "os.pid" => Ty::Int,
                    "time.now" | "time.clock" => Ty::Float,
                    _ => Ty::Str,
                }
            }
            "random.random" => {
                if !args.is_empty() {
                    self.arity_error(call.span, name, "0", args.len());
                }
                Ty::Float
            }
            "random.seed" => {
                match args {
                    [arg] => self.expect(&Ty::Int, &arg_types[0], arg.span),
                    _ => self.arity_error(call.span, name, "1", args.len()),
                }
                Ty::Unit
            }
            "random.randint" => {
                if args.len() == 2 {
                    for (arg, ty) in args.iter().zip(arg_types) {
                        self.expect(&Ty::Int, ty, arg.span);
                    }
                } else {
                    self.arity_error(call.span, name, "2", args.len());
                }
                Ty::Int
            }
            "random.choice" => {
                let elem = self.fresh();
                match args {
                    [list] => {
                        self.require(
                            Code::WrongKind,
                            arg_types[0].clone(),
                            &[Kind::List],
                            list.span,
                            "'random.choice' needs a list, found {}",
                        );
                        self.unify(&Ty::List(Box::new(elem.clone())), &arg_types[0]);
                    }
                    _ => self.arity_error(call.span, name, "1", args.len()),
                }
                elem
            }
            "time.sleep" => {
                match args {
                    [arg] => self.require(
                        Code::WrongKind,
                        arg_types[0].clone(),
                        NUMERIC,
                        arg.span,
                        "'time.sleep' needs an int or float, found {}",
                    ),
                    _ => self.arity_error(call.span, name, "1", args.len()),
                }
                Ty::Unit
            }
            "math.abs" | "math.sqrt" | "math.floor" => {
                let [arg] = args else {
                    self.arity_error(call.span, name, "1", args.len());
                    return match name {
                        "math.sqrt" => Ty::Float,
                        "math.floor" => Ty::Int,
                        _ => self.fresh(),
                    };
                };
                let message = match name {
                    "math.abs" => "'math.abs' needs an int or float, found {}",
                    "math.sqrt" => "'math.sqrt' needs an int or float, found {}",
                    _ => "'math.floor' needs an int or float, found {}",
                };
                self.require(
                    Code::WrongKind,
                    arg_types[0].clone(),
                    NUMERIC,
                    arg.span,
                    message,
                );
                match name {
                    "math.sqrt" => Ty::Float,
                    "math.floor" => Ty::Int,
                    _ => arg_types[0].clone(),
                }
            }
            "math.sin" | "math.cos" | "math.tan" | "math.asin" | "math.acos" | "math.atan"
            | "math.atan2" => {
                let params = if name == "math.atan2" { 2 } else { 1 };
                if args.len() != params {
                    self.arity_error(call.span, name, &params.to_string(), args.len());
                    return Ty::Float;
                }
                let message = match name {
                    "math.sin" => "'math.sin' needs an int or float, found {}",
                    "math.cos" => "'math.cos' needs an int or float, found {}",
                    "math.tan" => "'math.tan' needs an int or float, found {}",
                    "math.asin" => "'math.asin' needs an int or float, found {}",
                    "math.acos" => "'math.acos' needs an int or float, found {}",
                    "math.atan" => "'math.atan' needs an int or float, found {}",
                    _ => "'math.atan2' needs ints or floats, found {}",
                };
                for (arg, ty) in args.iter().zip(arg_types) {
                    self.require(Code::WrongKind, ty.clone(), NUMERIC, arg.span, message);
                }
                Ty::Float
            }
            "math.pi" | "math.tau" | "math.e" => {
                self.error(
                    Code::CallForm,
                    call.span,
                    format!("'{name}' is a constant, not a function"),
                );
                Ty::Float
            }
            "math.min" | "math.max" => match args {
                [] => {
                    self.arity_error(call.span, name, "1 or more", 0);
                    self.fresh()
                }
                [list] => {
                    self.require(
                        Code::WrongKind,
                        arg_types[0].clone(),
                        &[Kind::List],
                        list.span,
                        "one argument must be a list of numbers, found {}",
                    );
                    let elem = self.fresh();
                    if self.unify(&Ty::List(Box::new(elem.clone())), &arg_types[0]) {
                        self.require(
                            Code::WrongKind,
                            elem.clone(),
                            NUMERIC,
                            list.span,
                            "the list must hold int or float, found list[{}]",
                        );
                    }
                    elem
                }
                [first, ..] => {
                    let message = match name {
                        "math.min" => "'math.min' needs ints or floats, found {}",
                        _ => "'math.max' needs ints or floats, found {}",
                    };
                    self.require(
                        Code::WrongKind,
                        arg_types[0].clone(),
                        NUMERIC,
                        first.span,
                        message,
                    );
                    for (arg, ty) in args.iter().zip(arg_types).skip(1) {
                        self.expect(&arg_types[0], ty, arg.span);
                    }
                    arg_types[0].clone()
                }
            },
            _ => unreachable!("builtin '{name}' has no type rule"),
        }
    }

    /// Reports a call to `name` with `given` arguments when it takes `expected`, such as `1` or
    /// `0 or 1`.
    /// Reports a call at `span` of `name`, a function of the program defined at `defined`, with
    /// `given` arguments where it takes `expected`, labeling its definition.
    fn arity_error_at(
        &mut self,
        span: Span,
        name: &str,
        expected: usize,
        given: usize,
        defined: Span,
    ) {
        self.arity_error(span, name, &expected.to_string(), given);
        if let Some(defined) = labelable(defined)
            && let Some(last) = self.diagnostics.pop()
        {
            let label = format!("'{name}' is defined here");
            self.diagnostics.push(last.with_label(defined, label));
        }
    }

    /// Reports `message` at `span` about `id`, a name nothing defines, with help naming the
    /// closest name that is defined there: a variable, a function, or a builtin.
    fn undefined(&mut self, span: Span, message: String, id: &str) {
        let mut names: Vec<&str> = self
            .function
            .iter()
            .flat_map(|scope| scope.locals.keys())
            .chain(self.globals.keys())
            .map(String::as_str)
            .chain(
                self.functions
                    .keys()
                    .map(String::as_str)
                    .filter(|name| !name.contains('.')),
            )
            .chain(BUILTINS.iter().copied())
            .collect();
        names.sort_unstable();
        names.dedup();
        let mut diagnostic = Code::Undefined.error(span, message);
        if let Some(like) = similar(id, names) {
            diagnostic = diagnostic.with_help(format!("did you mean '{like}'?"));
        }
        self.diagnostics.push(diagnostic);
    }

    /// Returns the names of the methods a struct (or builtin type key) `owner` has, sorted, for
    /// a "did you mean" help.
    fn method_names(&self, owner: &str) -> Vec<String> {
        let mut names: Vec<String> = self
            .struct_methods
            .get(owner)
            .map(|methods| methods.values().map(|m| m.name.clone()).collect())
            .unwrap_or_default();
        names.sort_unstable();
        names.dedup();
        names
    }

    fn arity_error(&mut self, span: Span, name: &str, expected: &str, given: usize) {
        let plural = if expected == "1" { "" } else { "s" };
        let verb = if given == 1 { "was" } else { "were" };
        self.error(
            Code::Arity,
            span,
            format!("'{name}' takes {expected} argument{plural}, but {given} {verb} given"),
        );
    }

    ////////////////////////////////////////////////////////////////
    // results
    ////////////////////////////////////////////////////////////////

    /// Checks the deferred constraints, fills in types nothing pinned down, and builds the
    /// [`Analysis`].
    /// Checks that `==` and `!=` can compare values of type `ty`: numbers, bools, strings, bytes,
    /// and lists, maps, tuples, structs, and enums of them, but no function value or handle, even
    /// inside another value.
    ///
    /// For example, `(1, [2]) == t` is fine, while `(1, f) == t` for a function `f` is an error
    /// naming its type.
    fn check_equality(&mut self, ty: &Ty, span: Span, what: &str) {
        let ty = self.shallow(ty);
        match ty {
            // never pinned down, so take the default
            Ty::Var(_) => {
                self.unify(&ty, &Ty::Int);
            }
            Ty::Unit | Ty::Fn(..) | Ty::Handle(_) | Ty::Trait(_) => {
                let message = format!("{what} cannot compare {}", self.show(&ty));
                self.error(Code::Uncomparable, span, message);
            }
            Ty::Param(p) if self.type_params[p].bounds.iter().any(|b| b.name == EQ) => {}
            Ty::Param(_) => {
                let name = self.show(&ty);
                let message = format!(
                    "{what} cannot compare {name}, since '{name}' may be any type; to compare \
                     its values, bound it by 'eq', as in '[{name}: eq]'"
                );
                self.error(Code::Uncomparable, span, message);
            }
            _ => {
                let Some(found) = self.uncomparable(&ty, &mut HashSet::new()) else {
                    return;
                };
                let holder = match &found.field {
                    Some((owner, field)) => format!("field '{}.{field}'", struct_display(owner)),
                    None => "it".to_string(),
                };
                let message = format!(
                    "{what} cannot compare {}, since {holder} holds {}",
                    self.show(&ty),
                    self.show(&found.ty)
                );
                self.error(Code::Uncomparable, span, message);
            }
        }
    }

    /// Finds a function value, handle, or unbounded type parameter inside `ty`, looking into
    /// lists, the values of maps, tuples, the fields of structs, and the values of every variant
    /// of enums, each enum and struct once, by its name in `seen`.
    fn uncomparable(&self, ty: &Ty, seen: &mut HashSet<String>) -> Option<Uncomparable> {
        match self.shallow(ty) {
            Ty::Param(p) if self.type_params[p].bounds.iter().any(|b| b.name == EQ) => None,
            // a struct that implements `eq` compares however it says
            Ty::Struct(name, _) if self.impls.contains_key(&(EQ.to_string(), name.clone())) => None,
            // a type parameter may be a function
            ty @ (Ty::Param(_) | Ty::Fn(..) | Ty::Handle(_) | Ty::Trait(_)) => {
                Some(Uncomparable { ty, field: None })
            }
            Ty::List(elem) => self.uncomparable(&elem, seen),
            Ty::Map(_, value) => self.uncomparable(&value, seen),
            Ty::Tuple(fields) => fields
                .iter()
                .find_map(|field| self.uncomparable(field, seen)),
            Ty::Enum(name, args) => {
                let info = self.enums.get(&name)?;
                if !seen.insert(self.show(&Ty::Enum(name.clone(), args.clone()))) {
                    return None;
                }
                info.variants
                    .iter()
                    .flat_map(|variant| &variant.fields)
                    .find_map(|field| {
                        let field = Self::substitute(field, &info.type_params, &args);
                        self.uncomparable(&field, seen)
                    })
            }
            Ty::Struct(name, args) => {
                let info = self.structs.get(&name)?;
                if !seen.insert(self.show(&Ty::Struct(name.clone(), args.clone()))) {
                    return None;
                }
                info.fields.iter().find_map(|field| {
                    let ty = Self::substitute(&field.ty, &info.type_params, &args);
                    let mut found = self.uncomparable(&ty, seen)?;
                    found
                        .field
                        .get_or_insert_with(|| (name.clone(), field.name.clone()));
                    Some(found)
                })
            }
            _ => None,
        }
    }

    /// Returns the type parameters that appear in `ty`, in order, each once.
    ///
    /// For example, `tuple[A, list[B], A]` holds `A` and `B`.
    /// Reports each trait written as a type of values whose methods cannot be called through a
    /// table of a type's methods ([`Inference::trait_value_error`]), once every signature is read.
    fn check_trait_types(&mut self) {
        let mut reported = HashSet::new();
        for (span, name) in std::mem::take(&mut self.trait_types) {
            if let Some(message) = self.trait_value_error(&name)
                && reported.insert(span)
            {
                self.error(Code::TraitValue, span, message);
            }
        }
    }

    /// Returns why the trait `name` cannot be a type of values, if it cannot: a value's methods
    /// are called through a table that every type fills the same way, so each must take `self`
    /// first, take and return no other `Self`, and have no type parameters of its own.
    ///
    /// For example, `eq` cannot, since its `eq` takes another `Self`.
    fn trait_value_error(&self, name: &str) -> Option<String> {
        let info = self.traits.get(name)?;
        let short = struct_display(name);
        if !info.params.is_empty() {
            return Some(format!(
                "a trait with type parameters, as '{short}', cannot be a type of values yet"
            ));
        }
        for method in &info.methods {
            let because = |why: &str| {
                format!(
                    "'{short}' cannot be a type of values, since its method '{}' {why}",
                    method.name
                )
            };
            if !method.has_self {
                return Some(because("takes no 'self'"));
            }
            let function = self.functions.get(&format!("{name}.{}", method.name))?;
            if function.type_params.len() > 1 + info.params.len() {
                return Some(because("has type parameters of its own"));
            }
            let mut found = vec![];
            function.params[1..]
                .iter()
                .for_each(|p| self.params_in(p, &mut found));
            if found.contains(&info.self_param) {
                return Some(because("takes another 'Self'"));
            }
            found.clear();
            self.params_in(&function.ret, &mut found);
            if found.contains(&info.self_param) {
                return Some(because("returns 'Self'"));
            }
        }
        None
    }

    fn params_in(&self, ty: &Ty, found: &mut Vec<usize>) {
        match self.shallow(ty) {
            Ty::Param(p) if !found.contains(&p) => found.push(p),
            Ty::List(elem) => self.params_in(&elem, found),
            Ty::Map(key, value) => {
                self.params_in(&key, found);
                self.params_in(&value, found);
            }
            Ty::Tuple(fields) | Ty::Enum(_, fields) | Ty::Struct(_, fields) => {
                fields.iter().for_each(|f| self.params_in(f, found))
            }
            Ty::Fn(params, ret) => {
                params.iter().for_each(|p| self.params_in(p, found));
                self.params_in(&ret, found);
            }
            _ => {}
        }
    }

    /// Checks every call of a generic function: that no call leads back to itself with ever
    /// larger types, which would need infinitely many copies of the function, as `f([x])` does
    /// inside `fn f[T](x: T):`, and that no list element or map entry holds too many values
    /// once the type parameters are filled in, which only the types a call gives can tell.
    fn check_instances(&mut self) {
        let instances: Vec<(Span, Option<String>, String, Vec<Ty>)> = self
            .instances
            .iter()
            .map(|i| {
                let args = i.args.iter().map(|a| self.resolve(a)).collect();
                (i.span, i.caller.clone(), i.function.clone(), args)
            })
            .collect();
        if instances.is_empty() {
            return;
        }
        self.check_bounds(&instances);

        // each type parameter is given to the ones its calls fill in, growing if nested
        let mut edges: Vec<(usize, usize, bool, usize)> = vec![];
        for (i, (_, _, function, args)) in instances.iter().enumerate() {
            let params = self.functions[function].type_params.clone();
            for (&q, arg) in params.iter().zip(args) {
                let mut found = vec![];
                self.params_in(arg, &mut found);
                for p in found {
                    edges.push((p, q, *arg != Ty::Param(p), i));
                }
            }
        }
        let reaches = |from: usize, to: usize| {
            let mut seen = HashSet::from([from]);
            let mut stack = vec![from];
            while let Some(p) = stack.pop() {
                if p == to {
                    return true;
                }
                for &(a, b, _, _) in &edges {
                    if a == p && seen.insert(b) {
                        stack.push(b);
                    }
                }
            }
            false
        };
        let mut growing = vec![];
        for &(p, q, grows, i) in &edges {
            if grows && reaches(q, p) && !growing.contains(&i) {
                growing.push(i);
            }
        }
        for &i in &growing {
            let (span, _, function, args) = &instances[i];
            let params = self.functions[function].type_params.clone();
            let (param, arg) = params
                .iter()
                .zip(args)
                .find(|(_, arg)| !matches!(arg, Ty::Param(_)))
                .map(|(&q, arg)| (self.type_params[q].name.clone(), self.show(arg)))
                .unwrap_or_default();
            let short = function.rsplit('.').next().unwrap_or(function);
            self.error(
                Code::InfiniteType,
                *span,
                format!(
                    "this call gives '{short}' {arg} for '{param}' and leads back to itself, so \
                     '{short}' would need a copy for ever larger types"
                ),
            );
        }
        if !growing.is_empty() {
            return;
        }

        // the list elements, map values, and enum values each generic function's code makes
        let mut held: HashMap<String, Vec<(Ty, Held)>> = HashMap::new();
        let spans: Vec<(String, Span)> = self
            .functions
            .iter()
            .filter(|(_, info)| !info.type_params.is_empty())
            .filter_map(|(name, _)| Some((name.clone(), *self.function_spans.get(name)?)))
            .collect();
        for (span, ty) in &self.expr_types {
            let Some((function, _)) = spans.iter().find(|(_, f)| f.encloses(*span)) else {
                continue;
            };
            let mut found = vec![];
            self.stored(&self.resolve(ty), &mut found, &mut HashSet::new());
            found.retain(|(ty, _)| {
                let mut params = vec![];
                self.params_in(ty, &mut params);
                !params.is_empty()
            });
            held.entry(function.clone()).or_default().extend(found);
        }
        // and the values each closure in generic code captures
        for (span, values) in &self.closure_values {
            let captured = Ty::Tuple(values.iter().map(|(_, _, ty)| self.resolve(ty)).collect());
            let mut params = vec![];
            self.params_in(&captured, &mut params);
            if params.is_empty() {
                continue;
            }
            if let Some((function, _)) = spans
                .iter()
                .find(|(f, span_of)| !is_lambda(f) && span_of.encloses(*span))
            {
                held.entry(function.clone())
                    .or_default()
                    .push((captured, Held::Captures));
            }
        }

        // and the values that become trait values in generic code
        for coercion in &self.coercions {
            let source = self.resolve(&coercion.source);
            let mut params = vec![];
            self.params_in(&source, &mut params);
            if params.is_empty() {
                continue;
            }
            if let Some((function, _)) = spans.iter().find(|(_, f)| f.encloses(coercion.span)) {
                held.entry(function.clone())
                    .or_default()
                    .push((source, Held::TraitValue));
            }
        }

        // fill them in from each call outside a generic function's own type parameters
        let mut seen = HashSet::new();
        let mut reported = HashSet::new();
        let mut pending: Vec<(String, Vec<Ty>, Span)> = instances
            .iter()
            .filter(|(_, _, _, args)| {
                let mut found = vec![];
                args.iter().for_each(|a| self.params_in(a, &mut found));
                found.is_empty()
            })
            .map(|(span, _, function, args)| (function.clone(), args.clone(), *span))
            .collect();
        while let Some((function, args, outer)) = pending.pop() {
            // a trait's method is the type's own for a known type
            let (function, args) = self
                .implementation_of(&function, &args)
                .unwrap_or((function, args));
            if !seen.insert((function.clone(), self.show(&Ty::Tuple(args.clone())))) {
                continue;
            }
            let params = self.functions[&function].type_params.clone();
            for (ty, kind) in held.get(&function).cloned().unwrap_or_default() {
                let ty = Self::substitute(&ty, &params, &args);
                self.held_types.push((ty.clone(), kind));
                let (what, count) = self.held_width(&ty, kind);
                if count > MAX_ELEMENT_VALUES && reported.insert(outer) {
                    let short = function.rsplit('.').next().unwrap_or(&function);
                    self.error(
                        Code::TooManyValues,
                        outer,
                        format!(
                            "this call makes '{short}' store {what}, which holds {count} \
                             values, but at most {MAX_ELEMENT_VALUES} fit"
                        ),
                    );
                }
            }
            for (_, caller, callee, inner) in &instances {
                if caller.as_deref() == Some(function.as_str()) {
                    let inner = inner
                        .iter()
                        .map(|a| Self::substitute(a, &params, &args))
                        .collect();
                    pending.push((callee.clone(), inner, outer));
                }
            }
        }
    }

    /// Reports each call of a generic function whose type arguments do not implement the
    /// traits that bound its type parameters, as `total([1])` does for `fn total[T: Shape]`
    /// unless `int` implements `Shape`. Inside another generic function, a type argument that
    /// is its own type parameter must have the bound itself.
    fn check_bounds(&mut self, instances: &[(Span, Option<String>, String, Vec<Ty>)]) {
        for (span, _, function, args) in instances {
            let params = self.functions[function].type_params.clone();
            for (&q, arg) in params.iter().zip(args) {
                for bound in self.type_params[q].bounds.clone() {
                    let bound = TraitBound {
                        args: bound
                            .args
                            .iter()
                            .map(|a| Self::substitute(a, &params, args))
                            .collect(),
                        name: bound.name,
                    };
                    if self.satisfies_bound(arg, &bound) {
                        continue;
                    }
                    let short = function.rsplit('.').next().unwrap_or(function);
                    let message = format!(
                        "'{}' does not implement '{}', which '{short}' needs for '{}'",
                        self.show(arg),
                        self.trait_text(&bound.name, &bound.args),
                        self.type_params[q].name
                    );
                    self.error(Code::Bound, *span, message);
                }
            }
        }
    }

    /// Returns whether values of type `ty` have the methods of `trait_`: a type parameter if
    /// it is bounded by the trait, and any other type if it implements it.
    fn satisfies(&self, ty: &Ty, trait_: &str) -> bool {
        match self.shallow(ty) {
            // every value is written as text
            ty if trait_ == DISPLAY => !matches!(ty, Ty::Unit),
            Ty::Param(p) => self.type_params[p].bounds.iter().any(|b| b.name == trait_),
            // a trait value has its own trait's methods, through its type's
            Ty::Trait(name) => name == trait_,
            // every type `==` compares part by part
            ty if trait_ == EQ => {
                !matches!(ty, Ty::Unit | Ty::Fn(..) | Ty::Handle(_) | Ty::Trait(_))
                    && self.uncomparable(&ty, &mut HashSet::new()).is_none()
            }
            Ty::Int | Ty::Float | Ty::Str | Ty::Bytes if trait_ == ORD => true,
            Ty::Int | Ty::Float if trait_ == NEG => true,
            Ty::Int if trait_ == INVERT => true,
            ty => {
                ty_key(&ty).is_some_and(|key| self.impls.contains_key(&(trait_.to_string(), key)))
            }
        }
    }

    /// Returns whether values of type `ty` have the methods of `bound`, a trait with its type
    /// arguments: a type parameter if it has the same bound, and any other type if it
    /// implements the trait for those arguments.
    fn satisfies_bound(&self, ty: &Ty, bound: &TraitBound) -> bool {
        if bound.args.is_empty() {
            return self.satisfies(ty, &bound.name);
        }
        let same = |a: &[Ty], b: &[Ty]| {
            a.len() == b.len()
                && a.iter()
                    .zip(b)
                    .all(|(a, b)| self.resolve(a) == self.resolve(b))
        };
        match self.shallow(ty) {
            Ty::Param(p) => self.type_params[p]
                .bounds
                .iter()
                .any(|b| b.name == bound.name && same(&b.args, &bound.args)),
            ty if [FROM, TRY_FROM].contains(&bound.name.as_str())
                && let Some(fallible) =
                    builtin_conversion(&self.finalize(&ty), &self.finalize(&bound.args[0])) =>
            {
                fallible == (bound.name == TRY_FROM)
            }
            ty if OPERATOR_TRAITS.contains(&bound.name.as_str())
                && matches!(ty, Ty::Int | Ty::Float | Ty::Bool | Ty::Str | Ty::Bytes) =>
            {
                let args: Vec<Type> = bound.args.iter().map(|a| self.finalize(a)).collect();
                builtin_operator(&self.finalize(&ty), &bound.name, &args)
            }
            ty => self.impl_for(&ty, &bound.name, &bound.args).is_some(),
        }
    }

    /// Returns the type arguments of the `impl` block of the generic trait `trait_` for `ty`, a
    /// known type, whose type arguments, with the struct's type parameters filled in, fit
    /// `args`, as the block writes them, or `None` if there is none.
    fn impl_for(&self, ty: &Ty, trait_: &str, args: &[Ty]) -> Option<Vec<Ty>> {
        let key = ty_key(ty)?;
        let type_args = match ty {
            Ty::Struct(_, type_args) => type_args.clone(),
            _ => vec![],
        };
        self.impl_args
            .get(&(trait_.to_string(), key.clone()))?
            .iter()
            .find(|pattern| {
                let own = self.own_trait_args(&key, &type_args, pattern);
                own.len() == args.len()
                    && own
                        .iter()
                        .zip(args)
                        .all(|(a, b)| self.may_match(a, b, false))
            })
            .cloned()
    }

    /// Returns the function that the trait method `function` is for a known type `args[0]`,
    /// as `Circle.area` is for `Shape.area`, with the type arguments of its copy, or `None` if
    /// `function` is not a trait's method or the type is not known.
    fn implementation_of(&self, function: &str, args: &[Ty]) -> Option<(String, Vec<Ty>)> {
        let (trait_, name) = function.rsplit_once('.')?;
        if !self.traits.contains_key(trait_) {
            return None;
        }
        let [this, rest @ ..] = args else {
            return None;
        };
        // after the trait's type arguments come the method's own
        let (trait_args, own) = rest.split_at(self.traits[trait_].params.len().min(rest.len()));
        let key = ty_key(this)?;
        let suffix = match trait_args {
            [] => String::new(),
            _ => self.method_suffix(&self.impl_for(this, trait_, trait_args)?),
        };
        let implemented = self
            .impls
            .get(&(trait_.to_string(), key))?
            .get(&format!("{name}{suffix}"))?;
        if implemented
            .rsplit_once('.')
            .is_some_and(|(owner, _)| owner == trait_)
        {
            return Some((implemented.clone(), args.to_vec()));
        }
        let mut type_args = match this {
            Ty::Struct(_, type_args) => type_args.clone(),
            _ => vec![],
        };
        type_args.extend(own.iter().cloned());
        Some((implemented.clone(), type_args))
    }

    /// Lists the list elements, map values, and values of generic enums that a value of type
    /// `ty` holds, looking into tuples, structs, and enums, each struct and enum type once.
    ///
    /// For example, a `tuple[list[int], Box[str]]` holds list elements of `int` and the values
    /// of `Box[str]`.
    fn stored(&self, ty: &Ty, out: &mut Vec<(Ty, Held)>, seen: &mut HashSet<String>) {
        match self.shallow(ty) {
            Ty::List(elem) => {
                out.push(((*elem).clone(), Held::Element));
                self.stored(&elem, out, seen);
            }
            Ty::Map(key, value) => {
                out.push(((*value).clone(), Held::Entry));
                self.stored(&key, out, seen);
                self.stored(&value, out, seen);
            }
            Ty::Tuple(fields) => fields.iter().for_each(|f| self.stored(f, out, seen)),
            ty @ Ty::Enum(..) => {
                if !seen.insert(self.show(&ty)) {
                    return;
                }
                out.push((ty.clone(), Held::Variants));
                for (_, fields) in self.ty_variants(&ty).unwrap_or_default() {
                    fields.iter().for_each(|f| self.stored(f, out, seen));
                }
            }
            Ty::Struct(name, args) => {
                if !seen.insert(self.show(&Ty::Struct(name.clone(), args.clone()))) {
                    return;
                }
                for field in self.field_types(&name, &args) {
                    self.stored(&field, out, seen);
                }
            }
            _ => {}
        }
    }

    /// Describes what a value of type `ty`, held as `kind`, stores and how many values that is,
    /// counting each value of tuples and structs: one element of a list, a map's key and value,
    /// or the widest variant of an enum.
    fn held_width(&self, ty: &Ty, kind: Held) -> (String, usize) {
        match kind {
            Held::Element => (
                format!("a list element of {}", self.show(ty)),
                self.values(ty),
            ),
            Held::Entry => (
                format!("a map entry of a key and {}", self.show(ty)),
                1 + self.values(ty),
            ),
            Held::Variants => {
                let widest = self
                    .ty_variants(ty)
                    .unwrap_or_default()
                    .into_iter()
                    .map(|(variant, fields)| {
                        let count: usize = fields.iter().map(|f| self.values(f)).sum();
                        (variant, count)
                    })
                    .max_by_key(|(_, count)| *count);
                let Some((variant, count)) = widest else {
                    return (String::new(), 0);
                };
                (
                    format!("a value of {} variant '{variant}'", self.show(ty)),
                    count,
                )
            }
            Held::Captures => (
                format!("the values a lambda captures, {}", self.show(ty)),
                self.values(ty),
            ),
            Held::TraitValue => (
                format!("a trait value of {}", self.show(ty)),
                self.values(ty),
            ),
        }
    }

    /// Reports a value of a generic enum, made outside generic functions, whose variant holds
    /// more values than an enum value can once its type arguments are filled in.
    ///
    /// For example, with `enum Box[T]:` holding `Full(T)`, `Box.Full(t)` for a tuple `t` of 40
    /// values is too wide, though `Full(T)` alone is not.
    fn check_variant_widths(&mut self) {
        let generic: Vec<Span> = self
            .functions
            .iter()
            .filter(|(_, info)| !info.type_params.is_empty())
            .filter_map(|(name, _)| self.function_spans.get(name).copied())
            .collect();
        let mut seen = HashSet::new();
        let mut errors = vec![];
        let mut held = vec![];
        for (span, ty) in &self.expr_types {
            if generic.iter().any(|f| f.encloses(*span)) {
                continue;
            }
            let mut found = vec![];
            self.stored(&self.resolve(ty), &mut found, &mut HashSet::new());
            held.extend(found.iter().cloned());
            for (ty, kind) in found {
                if kind != Held::Variants || !seen.insert(self.show(&ty)) {
                    continue;
                }
                let (what, count) = self.held_width(&ty, kind);
                if count > MAX_ELEMENT_VALUES {
                    errors.push((
                        Code::TooManyValues,
                        *span,
                        format!(
                            "this makes {what}, which holds {count} values, but at most \
                             {MAX_ELEMENT_VALUES} fit"
                        ),
                    ));
                }
            }
        }
        errors.sort_by_key(|(_, span, _)| (span.file, span.start));
        for (code, span, message) in errors {
            self.error(code, span, message);
        }
        self.held_types.extend(held);
    }

    /// Reports a global whose type holds a type parameter, which a generic function gave it by
    /// reading it, since outside that function the type parameter means nothing.
    ///
    /// For example, after `g = []`, `fn f[T]() -> T: ret g[0]` makes `g` a `list[T]`.
    fn check_captured_params(&mut self) {
        let mut globals: Vec<(&String, &usize)> = self.globals.iter().collect();
        globals.sort_by_key(|(_, symbol)| **symbol);
        let mut errors = vec![];
        for (name, &symbol) in globals {
            let mut found = vec![];
            self.params_in(&self.symbol_types[symbol], &mut found);
            if let Some(&p) = found.first() {
                let param = &self.type_params[p];
                let function = self.symbols[param.symbol].scope.clone().unwrap_or_default();
                errors.push((
                    Code::TypeParameter,
                    self.symbols[symbol].span,
                    format!(
                        "'{name}' holds a value of type {}, the type parameter of '{function}', \
                         which means nothing outside '{function}'",
                        param.name
                    ),
                ));
            }
        }
        for (code, span, message) in errors {
            self.error(code, span, message);
        }
    }

    /// Reports a value that becomes a trait value but holds what one cannot hold yet, a function
    /// or a handle, or more values than one object holds. One whose type depends on a type
    /// parameter is counted for each copy, in [`Inference::check_instances`].
    ///
    /// For example, a struct of 33 int fields cannot become a `display`.
    fn check_coercions(&mut self) {
        let mut errors = vec![];
        for coercion in &self.coercions {
            let source = self.resolve(&coercion.source);
            let mut params = vec![];
            self.params_in(&source, &mut params);
            if !params.is_empty() {
                continue;
            }
            if let Some(what) = self.unholdable(&source, &mut HashSet::new()) {
                errors.push((
                    coercion.span,
                    format!(
                        "a trait value cannot hold {} yet, since it holds {what}",
                        self.show(&source)
                    ),
                ));
                continue;
            }
            let count = self.values(&source);
            if count > MAX_ELEMENT_VALUES {
                errors.push((
                    coercion.span,
                    format!(
                        "a trait value holds at most {MAX_ELEMENT_VALUES} values, but a {} is \
                         {count}",
                        self.show(&source)
                    ),
                ));
                continue;
            }
            self.held_types.push((source, Held::TraitValue));
        }
        for (span, message) in errors {
            self.error(Code::TraitValue, span, message);
        }
    }

    /// Returns what inside `ty` a trait value cannot hold yet, a function or a handle, if
    /// anything, looking into lists, maps, tuples, struct fields, and variants, each enum and
    /// struct once, by its name in `seen`.
    fn unholdable(&self, ty: &Ty, seen: &mut HashSet<String>) -> Option<String> {
        match self.shallow(ty) {
            Ty::Fn(..) => Some("a function".to_string()),
            Ty::Handle(handle) => Some(format!("a {}", handle.name())),
            Ty::List(elem) => self.unholdable(&elem, seen),
            Ty::Map(key, value) => self
                .unholdable(&key, seen)
                .or_else(|| self.unholdable(&value, seen)),
            Ty::Tuple(fields) => fields.iter().find_map(|f| self.unholdable(f, seen)),
            ty @ Ty::Struct(..) => {
                if !seen.insert(self.show(&ty)) {
                    return None;
                }
                let Ty::Struct(name, args) = &ty else {
                    return None;
                };
                self.field_types(name, args)
                    .iter()
                    .find_map(|f| self.unholdable(f, seen))
            }
            ty @ Ty::Enum(..) => {
                if !seen.insert(self.show(&ty)) {
                    return None;
                }
                self.ty_variants(&ty)
                    .unwrap_or_default()
                    .iter()
                    .flat_map(|(_, fields)| fields)
                    .find_map(|f| self.unholdable(f, seen))
            }
            _ => None,
        }
    }

    /// Reports a closure that captures more values than one object holds. One whose copies'
    /// types depend on a type parameter is checked for each copy, in
    /// [`Inference::check_instances`].
    ///
    /// For example, `|x: int| b.f0 + x` cannot capture a struct `b` of 33 fields.
    fn check_closures(&mut self) {
        let mut errors = vec![];
        for (span, values) in &self.closure_values {
            // values of a type parameter are counted for each copy, in `check_instances`
            let mut params = vec![];
            values
                .iter()
                .for_each(|(_, _, ty)| self.params_in(ty, &mut params));
            let count: usize = values.iter().map(|(_, _, ty)| self.values(ty)).sum();
            if params.is_empty() {
                let captured = values.iter().map(|(_, _, ty)| self.resolve(ty)).collect();
                self.held_types.push((Ty::Tuple(captured), Held::Captures));
            }
            if count > MAX_ELEMENT_VALUES && params.is_empty() {
                errors.push((
                    Code::TooManyValues,
                    *span,
                    format!(
                        "a lambda can capture at most {MAX_ELEMENT_VALUES} values, but this one \
                         captures {count}; pass some as parameters instead"
                    ),
                ));
            }
        }
        for (code, span, message) in errors {
            self.error(code, span, message);
        }
    }

    fn finish(mut self) -> Analysis {
        self.add_cached();
        for deferred in std::mem::take(&mut self.deferred_indexes) {
            self.settle_index(deferred);
        }
        for deferred in std::mem::take(&mut self.deferred_fields) {
            self.settle_field(deferred);
        }
        // a method's receiver may be a deferred field, as in `g.inner.get()`
        for deferred in std::mem::take(&mut self.deferred_methods) {
            self.settle_method(deferred);
        }
        for deferred in std::mem::take(&mut self.deferred_overloads) {
            self.settle_overload(deferred);
        }
        for pending in std::mem::take(&mut self.deferred_conversions) {
            self.settle_conversion(pending, true);
        }
        // and so may a container, as in `k in g.inner`
        for deferred in std::mem::take(&mut self.deferred_memberships) {
            self.settle_membership(deferred);
        }
        // solving one operation can pin down another's operands, so force one only when none can
        // be solved otherwise
        let mut pending = std::mem::take(&mut self.arithmetic);
        while !pending.is_empty() {
            let before = pending.len();
            pending.retain(|op| !self.solve_arithmetic(op, false));
            if pending.len() == before {
                let op = pending.remove(0);
                self.solve_arithmetic(&op, true);
            }
        }
        for (span, list) in std::mem::take(&mut self.list_literals) {
            if let Ty::List(elem) = self.resolve(&list) {
                self.check_element_width(&elem, span);
            }
        }
        for (span, map) in std::mem::take(&mut self.map_literals) {
            if let Ty::Map(_, value) = self.resolve(&map) {
                self.check_entry_width(&value, span);
            }
        }
        for constraint in std::mem::take(&mut self.constraints) {
            let ty = self.shallow(&constraint.ty);
            let Some(kind) = Kind::of(&ty) else {
                // never pinned down, so take the default
                let default = match constraint.allowed[0] {
                    Kind::Int => Ty::Int,
                    Kind::Float => Ty::Float,
                    Kind::Bool => Ty::Bool,
                    Kind::Str => Ty::Str,
                    Kind::Bytes => Ty::Bytes,
                    Kind::Unit => Ty::Unit,
                    Kind::List => Ty::List(Box::new(self.fresh())),
                    // no constraint allows a map, tuple, enum, or struct first, and nothing tells
                    // which
                    Kind::Map
                    | Kind::Tuple
                    | Kind::Enum
                    | Kind::Struct
                    | Kind::Param
                    | Kind::Function
                    | Kind::Handle
                    | Kind::Trait => continue,
                };
                self.unify(&ty, &default);
                continue;
            };
            if !constraint.allowed.contains(&kind) && !(constraint.ord && self.satisfies(&ty, ORD))
            {
                let message = constraint.message.replace("{}", &self.show(&ty));
                self.error(constraint.code, constraint.span, message);
            }
        }
        for (ty, span, what) in std::mem::take(&mut self.equalities) {
            self.check_equality(&ty, span, what);
        }
        self.record();
        self.check_instances();
        self.check_variant_widths();
        self.check_captured_params();
        self.check_closures();
        self.check_coercions();
        for pending in std::mem::take(&mut self.matches) {
            self.check_cases(pending);
        }
        // suggest the type inference found, which is what the program already relies on
        for (name, span, ty) in std::mem::take(&mut self.untyped_params) {
            let ty = self.finalize(&ty);
            let mut diagnostic = Code::UntypedParam.error(
                span,
                format!("parameter '{name}' needs a type, such as '{name}: {ty}'"),
            );
            if labelable(span).is_some() {
                let at = Span {
                    start: span.end,
                    ..span
                };
                diagnostic = diagnostic.with_suggestion(
                    "write the type its calls give it",
                    at,
                    format!(": {ty}"),
                );
            }
            self.diagnostics.push(diagnostic);
        }
        for (name, span, ty) in std::mem::take(&mut self.untyped_returns) {
            let ty = self.finalize(&ty);
            self.error(
                Code::ReturnType,
                span,
                format!(
                    "'{name}' has no return type, so it cannot return {ty}; add '-> {ty}' after \
                     its parameters"
                ),
            );
        }

        let constants = self.evaluate_constants();
        let mut analysis = Analysis {
            constants,
            ..Analysis::default()
        };
        for (span, ty) in std::mem::take(&mut self.expr_types) {
            let ty = self.finalize(&ty);
            analysis.types.insert(span, ty);
        }
        for (i, symbol) in self.symbols.iter().enumerate() {
            let ty = match symbol.kind {
                SymbolKind::Function | SymbolKind::Method => {
                    let info = match (&symbol.kind, &symbol.scope) {
                        (SymbolKind::Method, _) if self.method_functions.contains_key(&i) => {
                            &self.functions[&self.method_functions[&i]]
                        }
                        (SymbolKind::Method, Some(owner)) => {
                            &self.functions[&format!("{owner}.{}", symbol.name)]
                        }
                        _ => &self.functions[&symbol.name],
                    };
                    // a closure holds the copies its lambda takes first
                    let params = &info.params[info.captures.min(info.params.len())..];
                    Type::Function {
                        params: params.iter().map(|p| self.finalize(p)).collect(),
                        ret: Box::new(self.finalize(&info.ret)),
                    }
                }
                SymbolKind::Variant => {
                    let enum_name = symbol.scope.clone().unwrap_or_default();
                    let fields = self.enums[&enum_name]
                        .variants
                        .iter()
                        .find(|v| v.symbol == i)
                        .map(|v| v.fields.iter().map(|f| self.finalize(f)).collect())
                        .unwrap_or_default();
                    Type::Function {
                        params: fields,
                        ret: Box::new(self.finalize(&self.own_type(&enum_name))),
                    }
                }
                SymbolKind::Field => {
                    let owner = symbol.scope.clone().unwrap_or_default();
                    match self.structs.get(&owner) {
                        Some(info) => info
                            .fields
                            .iter()
                            .find(|f| f.symbol == i)
                            .map_or(Type::Int, |f| self.finalize(&f.ty)),
                        // a named variant's field, scoped to `<Enum>.<Variant>`
                        None => self.finalize(&self.symbol_types[i]),
                    }
                }
                _ => self.finalize(&self.symbol_types[i]),
            };
            analysis.symbols.push(Symbol {
                ty,
                ..symbol.clone()
            });
        }
        let names = |params: &[usize]| -> Vec<String> {
            params
                .iter()
                .map(|&p| self.type_params[p].name.clone())
                .collect()
        };
        for (name, info) in &self.enums {
            let variants = info
                .variants
                .iter()
                .map(|v| {
                    let fields = v.fields.iter().map(|f| self.finalize(f)).collect();
                    (v.name.clone(), fields)
                })
                .collect();
            let params = names(&info.type_params);
            if !params.is_empty() {
                analysis.type_params.insert(name.clone(), params.clone());
            }
            let field_names = info
                .variants
                .iter()
                .map(|v| {
                    v.names
                        .as_ref()
                        .map(|names| names.iter().map(|(n, _)| n.clone()).collect())
                })
                .collect();
            analysis.enums.insert(
                name.clone(),
                EnumDef {
                    params,
                    variants,
                    names: field_names,
                },
            );
        }
        for (name, info) in &self.structs {
            let fields = info
                .fields
                .iter()
                .map(|f| (f.name.clone(), self.finalize(&f.ty)))
                .collect();
            let params = names(&info.type_params);
            if !params.is_empty() {
                analysis.type_params.insert(name.clone(), params.clone());
            }
            analysis
                .structs
                .insert(name.clone(), StructDef { params, fields });
        }
        for (span, _, name, _) in std::mem::take(&mut self.function_values) {
            analysis.function_values.insert(span, name);
        }
        analysis.indirect_calls = std::mem::take(&mut self.indirect_calls);
        for instance in std::mem::take(&mut self.instances) {
            let args = instance.args.iter().map(|a| self.finalize(a)).collect();
            analysis.instances.insert(
                instance.span,
                Instance {
                    function: instance.function,
                    args,
                },
            );
        }
        for (span, info) in std::mem::take(&mut self.conversions) {
            let implementations = info
                .bound
                .as_ref()
                .map(|trait_| self.implementations(trait_, trait_));
            analysis.conversions.insert(
                span,
                Conversion {
                    target: self.finalize(&info.target),
                    source: self.finalize(&info.source),
                    fallible: info.fallible,
                    function: info.function,
                    implementations,
                },
            );
        }
        for (trait_, owner) in self.impls.keys() {
            analysis
                .implemented
                .entry(owner.clone())
                .or_default()
                .push(trait_.clone());
        }
        analysis
            .implemented
            .values_mut()
            .for_each(|traits| traits.sort());
        for info in &self.type_params {
            if !info.bounds.is_empty() && self.symbols[info.symbol].kind == SymbolKind::TypeParam {
                let bounds = info.bounds.iter().map(|b| b.name.clone()).collect();
                analysis.bounds.insert(info.symbol, bounds);
            }
        }
        for (name, info) in &self.functions {
            if !info.type_params.is_empty() {
                let names = info
                    .type_params
                    .iter()
                    .map(|&p| self.type_params[p].name.clone())
                    .collect();
                analysis.type_params.insert(name.clone(), names);
            }
        }
        for coercion in std::mem::take(&mut self.coercions) {
            analysis.coercions.insert(
                coercion.span,
                Coercion {
                    trait_: coercion.trait_,
                    source: self.finalize(&coercion.source),
                },
            );
        }
        for name in std::mem::take(&mut self.trait_values) {
            if self.trait_value_error(&name).is_some() {
                continue;
            }
            let methods = self.traits[&name]
                .methods
                .iter()
                .map(|m| {
                    let function = format!("{name}.{}", m.name);
                    let info = &self.functions[&function];
                    TraitValueMethod {
                        name: m.name.clone(),
                        method: Method {
                            function: function.clone(),
                            receiver: true,
                            changes: m.changes,
                            implementations: Some(self.implementations(&name, &m.name)),
                            trait_args: vec![],
                        },
                        params: info.params[1..].iter().map(|p| self.finalize(p)).collect(),
                        ret: self.finalize(&info.ret),
                    }
                })
                .collect();
            analysis.trait_values.insert(name, methods);
        }
        for (span, ty) in std::mem::take(&mut self.type_patterns) {
            analysis.type_patterns.insert(span, self.finalize(&ty));
        }
        analysis.method_functions = std::mem::take(&mut self.method_functions);
        analysis.shorthand_fields = std::mem::take(&mut self.shorthand_fields);
        let mut seen = HashSet::new();
        for (ty, kind) in std::mem::take(&mut self.held_types) {
            let ty = self.finalize(&ty);
            if !ty.has_params() && seen.insert(format!("{ty:?}{kind:?}")) {
                analysis.held_types.push((ty, kind));
            }
        }
        analysis.references = self.references;
        analysis
            .references
            .sort_by_key(|r| (r.span.file, r.span.start));
        // a written type can be read more than once
        analysis.references.dedup();
        analysis.functions = self.function_spans;
        analysis.preconditions = self.preconditions;
        analysis.postconditions = self.postconditions;
        analysis.methods = self.methods;
        self.diagnostics
            .sort_by_key(|d| (d.span.file, d.span.start));
        analysis.diagnostics = self.diagnostics;
        analysis.facts = self.recorded;
        analysis
    }

    /// Converts an inference type to a final [`Type`], treating anything still unknown as `int`.
    ///
    /// For example, the elements of `xs` in `xs = []`, which nothing else uses, are `int`.
    fn finalize(&self, ty: &Ty) -> Type {
        match self.resolve(ty) {
            Ty::Int | Ty::Var(_) => Type::Int,
            Ty::Float => Type::Float,
            Ty::Bool => Type::Bool,
            Ty::Str => Type::Str,
            Ty::Bytes => Type::Bytes,
            Ty::Unit => Type::Unit,
            Ty::List(elem) => Type::List(Box::new(self.finalize(&elem))),
            Ty::Map(key, value) => Type::Map(
                Box::new(self.finalize(&key)),
                Box::new(self.finalize(&value)),
            ),
            Ty::Tuple(fields) => Type::Tuple(fields.iter().map(|f| self.finalize(f)).collect()),
            Ty::Enum(name, args) => Type::Enum {
                name,
                args: args.iter().map(|a| self.finalize(a)).collect(),
            },
            Ty::Struct(name, args) => Type::Struct {
                name,
                args: args.iter().map(|a| self.finalize(a)).collect(),
            },
            Ty::Param(p) => Type::Param(self.type_params[p].name.clone()),
            Ty::Fn(params, ret) => Type::Function {
                params: params.iter().map(|p| self.finalize(p)).collect(),
                ret: Box::new(self.finalize(&ret)),
            },
            Ty::Handle(handle) => Type::Handle(handle),
            Ty::Trait(name) => Type::Trait(name),
        }
    }

    ////////////////////////////////////////////////////////////////
    // match cases
    ////////////////////////////////////////////////////////////////

    /// Checks that the cases of a `match` cover every value of its subject, reporting one they
    /// miss, and warns about a case that can never run because the cases before it match every
    /// value it would.
    ///
    /// This is the usefulness check of Maranget's "Warnings for pattern matching": a case is
    /// reachable if some value matches it and no case before it.
    fn check_cases(&mut self, pending: PendingMatch) {
        let subject = self.resolve(&pending.subject);
        if !matches!(
            subject,
            Ty::Enum(..) | Ty::Int | Ty::Str | Ty::Bool | Ty::Trait(_)
        ) {
            let message = format!(
                "'match' needs an enum, option, int, str, bool, or trait value, found {}",
                self.show(&subject)
            );
            self.error(Code::WrongKind, pending.subject_span, message);
            return;
        }
        let mut rows: Vec<Vec<Space>> = vec![];
        let types = std::slice::from_ref(&subject);
        for pattern in &pending.patterns {
            // a pattern that names no variant was reported already
            let Some(space) = self.space(pattern, &subject) else {
                return;
            };
            let Space::Or(alternatives) = space else {
                if !self.useful(&rows, std::slice::from_ref(&space), types) {
                    self.diagnostics.push(Lint::UnreachableCase.warning(
                        pattern.span,
                        "this case never runs, since the cases before it match every value it \
                         would",
                    ));
                }
                rows.push(vec![space]);
                continue;
            };
            let PatternKind::Or(written) = &pattern.kind else {
                return;
            };
            // each alternative is tried after the ones before it
            let mut useless = vec![];
            let start = rows.len();
            for (alternative, written) in alternatives.into_iter().zip(written) {
                if !self.useful(&rows, std::slice::from_ref(&alternative), types) {
                    useless.push(written.span);
                }
                rows.push(vec![alternative]);
            }
            if useless.len() == rows.len() - start {
                self.diagnostics.push(Lint::UnreachableCase.warning(
                    pattern.span,
                    "this case never runs, since the cases before it match every value it would",
                ));
                continue;
            }
            for span in useless {
                self.diagnostics.push(Lint::UnreachableCase.warning(
                    span,
                    "this alternative never matches, since the patterns before it match every \
                     value it would",
                ));
            }
        }
        if let Some(witness) = self.missing(&rows, types) {
            let missed = &witness[0];
            let message = match missed.as_str() {
                "_" => "'match' does not cover every value; add 'case _:'".to_string(),
                _ => format!("'match' does not cover {missed}; add 'case {missed}:' or 'case _:'"),
            };
            self.error(Code::NonExhaustive, pending.subject_span, message);
        }
    }

    /// Returns the variants of the enum type `ty`, each with the types of its values, or `None` if
    /// `ty` is not an enum.
    fn ty_variants(&self, ty: &Ty) -> Option<Vec<(String, Vec<Ty>)>> {
        match self.resolve(ty) {
            Ty::Enum(name, args) => self.enums.get(&name).map(|info| {
                info.variants
                    .iter()
                    .map(|v| {
                        let fields = v
                            .fields
                            .iter()
                            .map(|f| Self::substitute(f, &info.type_params, &args))
                            .collect();
                        (v.name.clone(), fields)
                    })
                    .collect()
            }),
            _ => None,
        }
    }

    /// Returns the variants a `match` tells apart in a value of type `ty`, as
    /// [`Inference::ty_variants`] does, plus `false` and `true` for a bool, which `match` treats
    /// as an enum of two variants without values.
    fn match_variants(&self, ty: &Ty) -> Option<Vec<(String, Vec<Ty>)>> {
        match self.resolve(ty) {
            Ty::Bool => Some(vec![
                ("false".to_string(), vec![]),
                ("true".to_string(), vec![]),
            ]),
            _ => self.ty_variants(ty),
        }
    }

    /// Returns the names of the values of the variant `tag` of the enum type `ty`, if it names
    /// them.
    fn variant_field_names(&self, ty: &Ty, tag: usize) -> Option<Vec<String>> {
        let Ty::Enum(name, _) = self.resolve(ty) else {
            return None;
        };
        let names = self.enums.get(&name)?.variants.get(tag)?.names.as_ref()?;
        Some(names.iter().map(|(n, _)| n.clone()).collect())
    }

    /// Converts `pattern`, which matches a value of type `ty`, to the [`Space`] of values it
    /// matches, or `None` if it names a variant `ty` does not have.
    fn space(&self, pattern: &Pattern, ty: &Ty) -> Option<Space> {
        match &pattern.kind {
            PatternKind::Wildcard | PatternKind::Name(_) => Some(Space::Any),
            PatternKind::Literal(Constant::Bool(b)) => Some(Space::Variant(*b as usize, vec![])),
            PatternKind::Literal(Constant::Int(n)) => Some(Space::Lit(Literal::Int(*n))),
            PatternKind::Literal(Constant::Str(text)) => {
                Some(Space::Lit(Literal::Str(text.clone())))
            }
            PatternKind::Literal(_) => None,
            PatternKind::Or(alternatives) => Some(Space::Or(
                alternatives
                    .iter()
                    .map(|a| self.space(a, ty))
                    .collect::<Option<Vec<_>>>()?,
            )),
            PatternKind::As { pattern, .. } => self.space(pattern, ty),
            PatternKind::Variant { fields, .. }
                if self.type_patterns.contains_key(&pattern.span) =>
            {
                let tested = self.type_patterns[&pattern.span].clone();
                let key = ty_key(&tested)?;
                let (field_types, names) = match &tested {
                    Ty::Struct(name, args) => (
                        self.field_types(name, args),
                        Some(
                            self.structs[name]
                                .fields
                                .iter()
                                .map(|f| f.name.clone())
                                .collect(),
                        ),
                    ),
                    builtin => (vec![builtin.clone()], None),
                };
                let names: Option<Vec<String>> = names;
                let arranged = crate::ast::arrange_fields(fields, names.as_deref());
                let mut spaces = vec![];
                for (i, field_ty) in field_types.iter().enumerate() {
                    spaces.push(match arranged.get(i).copied().flatten() {
                        Some(field) => self.space(field, field_ty)?,
                        None => Space::Any,
                    });
                }
                Some(Space::Type(key, spaces, field_types))
            }
            PatternKind::Variant { path, fields } => {
                let variant = &path.last()?.0;
                let variants = self.ty_variants(ty)?;
                let tag = variants.iter().position(|(name, _)| name == variant)?;
                let field_types = &variants[tag].1;
                let names = self.variant_field_names(ty, tag);
                let arranged = crate::ast::arrange_fields(fields, names.as_deref());
                if field_types.len() != arranged.len() {
                    return None;
                }
                let fields = arranged
                    .into_iter()
                    .zip(field_types)
                    .map(|(field, ty)| match field {
                        Some(field) => self.space(field, ty),
                        None => Some(Space::Any),
                    })
                    .collect::<Option<Vec<_>>>()?;
                Some(Space::Variant(tag, fields))
            }
        }
    }

    /// Returns whether some values of types `types` match the patterns `row` but none of the
    /// rows of `rows`.
    fn useful(&self, rows: &[Vec<Space>], row: &[Space], types: &[Ty]) -> bool {
        let Some((ty, rest)) = types.split_first() else {
            return rows.is_empty();
        };
        let rows = &expand_rows(rows);
        let variants = self.match_variants(ty);
        match &row[0] {
            Space::Or(alternatives) => alternatives.iter().any(|alternative| {
                let row: Vec<Space> = std::iter::once(alternative.clone())
                    .chain(row[1..].iter().cloned())
                    .collect();
                self.useful(rows, &row, types)
            }),
            Space::Lit(literal) => {
                let specialized: Vec<Vec<Space>> = rows
                    .iter()
                    .filter(|r| match &r[0] {
                        Space::Lit(other) => other == literal,
                        _ => matches!(r[0], Space::Any),
                    })
                    .map(|r| r[1..].to_vec())
                    .collect();
                self.useful(&specialized, &row[1..], rest)
            }
            Space::Type(key, fields, field_types) => {
                let specialized: Vec<Vec<Space>> = rows
                    .iter()
                    .filter_map(|r| {
                        let head = match &r[0] {
                            Space::Type(other, fields, _) if other == key => fields.clone(),
                            Space::Any => vec![Space::Any; fields.len()],
                            _ => return None,
                        };
                        Some(head.into_iter().chain(r[1..].iter().cloned()).collect())
                    })
                    .collect();
                let row: Vec<Space> = fields.iter().chain(&row[1..]).cloned().collect();
                let types: Vec<Ty> = field_types.iter().chain(rest).cloned().collect();
                self.useful(&specialized, &row, &types)
            }
            Space::Variant(tag, fields) => {
                let field_types = variants.map(|v| v[*tag].1.clone()).unwrap_or_default();
                let specialized = specialize(rows, *tag, fields.len());
                let row: Vec<Space> = fields.iter().chain(&row[1..]).cloned().collect();
                let types: Vec<Ty> = field_types
                    .into_iter()
                    .chain(rest.iter().cloned())
                    .collect();
                self.useful(&specialized, &row, &types)
            }
            Space::Any => match variants {
                Some(variants) if covers_all(rows, variants.len()) => {
                    variants.iter().enumerate().any(|(tag, (_, field_types))| {
                        let specialized = specialize(rows, tag, field_types.len());
                        let row: Vec<Space> = std::iter::repeat_n(Space::Any, field_types.len())
                            .chain(row[1..].iter().cloned())
                            .collect();
                        let types: Vec<Ty> = field_types.iter().chain(rest).cloned().collect();
                        self.useful(&specialized, &row, &types)
                    })
                }
                _ => self.useful(&default_rows(rows), &row[1..], rest),
            },
        }
    }

    /// Returns patterns, one per type of `types` and as written in stone, for values that match
    /// none of `rows`, or `None` if every value matches one of them.
    ///
    /// For example, rows for `Shape.Circle(_)` alone, against a `Shape`, give
    /// `["Shape.Rect(_, _)"]` if `Rect` is the next variant.
    fn missing(&self, rows: &[Vec<Space>], types: &[Ty]) -> Option<Vec<String>> {
        let Some((ty, rest)) = types.split_first() else {
            return rows.is_empty().then(Vec::new);
        };
        let rows = &expand_rows(rows);
        let variants = self.match_variants(ty);
        match variants {
            Some(variants) if covers_all(rows, variants.len()) => {
                for (tag, (name, field_types)) in variants.iter().enumerate() {
                    let specialized = specialize(rows, tag, field_types.len());
                    let types: Vec<Ty> = field_types.iter().chain(rest).cloned().collect();
                    if let Some(witness) = self.missing(&specialized, &types) {
                        let (fields, after) = witness.split_at(field_types.len());
                        let mut out = vec![self.written_variant(ty, tag, name, fields)];
                        out.extend(after.iter().cloned());
                        return Some(out);
                    }
                }
                None
            }
            _ => {
                let after = self.missing(&default_rows(rows), rest)?;
                let used = used_tags(rows);
                let first = match variants {
                    Some(variants) if !used.is_empty() => {
                        let (tag, (name, field_types)) = variants
                            .iter()
                            .enumerate()
                            .find(|(tag, _)| !used.contains(tag))?;
                        let wild = vec!["_".to_string(); field_types.len()];
                        self.written_variant(ty, tag, name, &wild)
                    }
                    _ => "_".to_string(),
                };
                let mut out = vec![first];
                out.extend(after);
                Some(out)
            }
        }
    }

    /// Writes the variant `name`, with the tag `tag`, of the enum type `ty` with the patterns
    /// `fields`, as a pattern is written, such as `Shape.Rect(_, _)`, `none`, or, for a named
    /// variant, `Shape.Rect(w=0.0)`, leaving out the fields any value matches.
    fn written_variant(&self, ty: &Ty, tag: usize, name: &str, fields: &[String]) -> String {
        let prefix = match self.resolve(ty) {
            Ty::Enum(enum_name, _) if !prints_bare(&enum_name) => format!("{enum_name}.{name}"),
            _ => name.to_string(),
        };
        let fields: Vec<String> = match self.variant_field_names(ty, tag) {
            Some(names) => names
                .iter()
                .zip(fields)
                .filter(|(_, field)| *field != "_")
                .map(|(name, field)| format!("{name}={field}"))
                .collect(),
            None => fields.to_vec(),
        };
        if fields.is_empty() {
            prefix
        } else {
            format!("{prefix}({})", fields.join(", "))
        }
    }
}

/// The values a pattern matches, for checking `match` cases: any value, a variant, by its tag,
/// whose values match the given spaces (`false` and `true` are a bool's tags 0 and 1), a value
/// equal to an int or a string, or any of several spaces.
#[derive(Clone)]
enum Space {
    Any,
    Variant(usize, Vec<Space>),
    Lit(Literal),
    Or(Vec<Space>),
    /// A trait value holding a value of the type with this key, whose values match the given
    /// spaces, of the given types. A trait's types are never all listed, like ints.
    Type(String, Vec<Space>, Vec<Ty>),
}

/// An int or a string a pattern matches, which, unlike an enum's variants, are never all
/// listed.
#[derive(Clone, PartialEq)]
enum Literal {
    Int(i64),
    Str(String),
}

/// Returns `rows` with each row that starts with alternatives replaced by a row for each of them,
/// in order, so the rows start with no [`Space::Or`].
fn expand_rows(rows: &[Vec<Space>]) -> Vec<Vec<Space>> {
    let mut out = Vec::with_capacity(rows.len());
    for row in rows {
        match &row[0] {
            Space::Or(alternatives) => {
                let expanded: Vec<Vec<Space>> = alternatives
                    .iter()
                    .map(|a| {
                        std::iter::once(a.clone())
                            .chain(row[1..].iter().cloned())
                            .collect()
                    })
                    .collect();
                out.extend(expand_rows(&expanded));
            }
            _ => out.push(row.clone()),
        }
    }
    out
}

/// Returns the tags of the variants that start the rows of `rows`.
fn used_tags(rows: &[Vec<Space>]) -> HashSet<usize> {
    rows.iter()
        .filter_map(|row| match &row[0] {
            Space::Variant(tag, _) => Some(*tag),
            Space::Any | Space::Lit(_) | Space::Or(_) | Space::Type(..) => None,
        })
        .collect()
}

/// Returns whether the rows of `rows` start with every one of an enum's `count` variants.
fn covers_all(rows: &[Vec<Space>], count: usize) -> bool {
    let used = used_tags(rows);
    !used.is_empty() && used.len() == count
}

/// Returns the rows of `rows` that match the variant `tag`, which holds `arity` values, with
/// their first pattern replaced by a pattern for each of those values.
fn specialize(rows: &[Vec<Space>], tag: usize, arity: usize) -> Vec<Vec<Space>> {
    rows.iter()
        .filter_map(|row| {
            let head: Vec<Space> = match &row[0] {
                Space::Variant(t, fields) if *t == tag => fields.clone(),
                Space::Variant(..) | Space::Lit(_) | Space::Or(_) | Space::Type(..) => return None,
                Space::Any => vec![Space::Any; arity],
            };
            Some(head.into_iter().chain(row[1..].iter().cloned()).collect())
        })
        .collect()
}

/// Returns the rows of `rows` that match any value first, without their first pattern.
fn default_rows(rows: &[Vec<Space>]) -> Vec<Vec<Space>> {
    rows.iter()
        .filter(|row| matches!(row[0], Space::Any))
        .map(|row| row[1..].to_vec())
        .collect()
}

/// The most patterns without `|` a case's pattern may stand for ([`Pattern::alternatives`]),
/// since compiled code tests each of them in turn.
pub const MAX_ALTERNATIVES: usize = 256;

/// Writes how many values a variant holds, such as `1 value` or `2 values`.
fn values_phrase(count: usize) -> String {
    match count {
        1 => "1 value".to_string(),
        n => format!("{n} values"),
    }
}

impl Inference {}

/// The names definitely assigned at some point in a program, or `None` if that point can never be
/// reached, such as right after a `ret`.
type Assigned = Option<HashSet<String>>;

/// Checks that variables are assigned on every path before they are read, since the interpreter
/// stops with an error on such a read while compiled code would read a leftover value.
///
/// For example, after `if c: x = 1`, reading `x` is an error, but after `if c: x = 1` followed by
/// `else: x = 2` it is fine.
struct AssignmentCheck<'a> {
    /// The variables this check covers: the globals for top-level code, or a function's locals.
    tracked: HashSet<String>,
    /// Variables already reported, so each is reported once.
    reported: HashSet<String>,
    /// Where each variable is first assigned in the code walked so far, which an error labels.
    first: HashMap<String, Span>,
    diagnostics: &'a mut Vec<Diagnostic>,
}

impl<'a> AssignmentCheck<'a> {
    fn new(tracked: HashSet<String>, diagnostics: &'a mut Vec<Diagnostic>) -> Self {
        AssignmentCheck {
            tracked,
            reported: HashSet::new(),
            first: HashMap::new(),
            diagnostics,
        }
    }

    /// Notes that `name`, a variable's name written as a target, assigns it.
    fn assign(&mut self, name: &Expr, assigned: &mut HashSet<String>) {
        if let ExprKind::Name { id, .. } = &name.kind {
            assigned.insert(id.clone());
            self.first.entry(id.clone()).or_insert(name.span);
        }
    }

    /// Checks a block that starts with `state` and returns the state after it.
    fn block(&mut self, body: &[Stmt], mut state: Assigned) -> Assigned {
        for stmt in body {
            state = self.stmt(stmt, state);
        }
        state
    }

    fn stmt(&mut self, stmt: &Stmt, state: Assigned) -> Assigned {
        // unreachable code cannot read anything
        let mut assigned = state?;
        match &stmt.kind {
            StmtKind::Assign { targets, value } => {
                self.reads(value, &assigned);
                for target in targets {
                    match &target.kind {
                        ExprKind::Name { .. } | ExprKind::Tuple { .. } => {
                            let mut names = Vec::new();
                            target_names(target, &mut names);
                            for name in names {
                                self.assign(name, &mut assigned);
                            }
                        }
                        _ => self.reads(target, &assigned),
                    }
                }
                Some(assigned)
            }
            // the target's old value is read first
            StmtKind::AugAssign { target, value, .. } => {
                self.reads(target, &assigned);
                self.reads(value, &assigned);
                Some(assigned)
            }
            StmtKind::Assert { test, msg } => {
                self.reads(test, &assigned);
                if let Some(msg) = msg {
                    self.reads(msg, &assigned);
                }
                Some(assigned)
            }
            StmtKind::Expr { value } => {
                self.reads(value, &assigned);
                Some(assigned)
            }
            StmtKind::Return { value } => {
                if let Some(value) = value {
                    self.reads(value, &assigned);
                }
                None
            }
            StmtKind::If { test, body, orelse } => {
                self.reads(test, &assigned);
                let then = self.block(body, Some(assigned.clone()));
                let otherwise = self.block(orelse, Some(assigned));
                match (then, otherwise) {
                    (None, other) | (other, None) => other,
                    (Some(a), Some(b)) => Some(a.intersection(&b).cloned().collect()),
                }
            }
            StmtKind::While { test, body } => {
                self.reads(test, &assigned);
                // the body might not run, so what it assigns does not count afterward
                self.block(body, Some(assigned.clone()));
                if is_always_true(test) && !breaks(body) {
                    None
                } else {
                    Some(assigned)
                }
            }
            StmtKind::For { target, iter, body } => {
                self.reads(iter, &assigned);
                let mut inside = assigned.clone();
                let mut names = Vec::new();
                target_names(target, &mut names);
                for name in names {
                    self.assign(name, &mut inside);
                }
                self.block(body, Some(inside));
                Some(assigned)
            }
            StmtKind::Match { subject, cases } => {
                self.reads(subject, &assigned);
                // the cases cover every value, so one of them always runs
                let mut after: Assigned = None;
                for case in cases {
                    let mut inside = assigned.clone();
                    let mut names = vec![];
                    case.pattern.names(&mut names);
                    inside.extend(names.into_iter().map(|(name, _)| name.to_string()));
                    let end = self.block(&case.body, Some(inside));
                    after = match (after, end) {
                        (None, other) | (other, None) => other,
                        (Some(a), Some(b)) => Some(a.intersection(&b).cloned().collect()),
                    };
                }
                after
            }
            StmtKind::Break | StmtKind::Continue => None,
            StmtKind::FunctionDef { .. }
            | StmtKind::Test { .. }
            | StmtKind::ConstDef { .. }
            | StmtKind::Use { .. }
            | StmtKind::EnumDef { .. }
            | StmtKind::StructDef { .. }
            | StmtKind::ImplDef { .. }
            | StmtKind::TraitDef { .. } => Some(assigned),
        }
    }

    /// Reports every tracked variable `expr` reads that is not assigned yet.
    fn reads(&mut self, expr: &Expr, assigned: &HashSet<String>) {
        match &expr.kind {
            ExprKind::Lambda { .. } => {}
            ExprKind::Name { .. } if expr.is_unwritten() => {}
            ExprKind::Name { id, .. } => {
                if self.tracked.contains(id)
                    && !assigned.contains(id)
                    && self.reported.insert(id.clone())
                {
                    let mut diagnostic = Code::Unassigned.error(
                        expr.span,
                        format!("'{id}' might be used before it is assigned"),
                    );
                    if let Some(&at) = self.first.get(id)
                        && let Some(at) = labelable(at)
                    {
                        diagnostic = diagnostic.with_label(
                            at,
                            format!("'{id}' is assigned here, but not on every path to its use"),
                        );
                    }
                    self.diagnostics.push(diagnostic.with_note(
                        "a variable must be assigned on every path that reaches a read of it, \
                         since a loop's body or an 'if' without an 'else' might not run",
                    ));
                }
            }
            // a closure reads each variable it captures where it is made
            ExprKind::BoolOp { values, .. }
            | ExprKind::JoinedStr { values }
            | ExprKind::Closure {
                captures: values, ..
            } => {
                for value in values {
                    self.reads(value, assigned);
                }
            }
            ExprKind::BinOp { left, right, .. } => {
                self.reads(left, assigned);
                self.reads(right, assigned);
            }
            ExprKind::UnaryOp { operand, .. }
            | ExprKind::Try { value: operand }
            | ExprKind::FormattedValue { value: operand, .. } => self.reads(operand, assigned),
            ExprKind::Compare {
                left, comparators, ..
            } => {
                self.reads(left, assigned);
                for comparator in comparators {
                    self.reads(comparator, assigned);
                }
            }
            ExprKind::Call {
                func,
                args,
                keywords,
            } => {
                // a called name is a function, but a method's receiver is read
                if let ExprKind::Attribute { .. } = &func.kind {
                    self.reads(func, assigned);
                }
                for arg in args {
                    self.reads(arg, assigned);
                }
                for keyword in keywords {
                    self.reads(&keyword.value, assigned);
                }
            }
            ExprKind::Attribute { value, .. } => self.reads(value, assigned),
            ExprKind::Subscript { value, slice, .. } => {
                self.reads(value, assigned);
                self.reads(slice, assigned);
            }
            ExprKind::List { elts, .. } | ExprKind::Tuple { elts, .. } | ExprKind::Set { elts } => {
                for elt in elts {
                    self.reads(elt, assigned);
                }
            }
            ExprKind::Dict { keys, values } => {
                for (key, value) in keys.iter().zip(values) {
                    self.reads(key, assigned);
                    self.reads(value, assigned);
                }
            }
            ExprKind::Slice { lower, upper, step } => {
                for bound in [lower, upper, step].into_iter().flatten() {
                    self.reads(bound, assigned);
                }
            }
            ExprKind::Constant { .. } => {}
        }
    }
}

/// Returns the arguments of `iter` if it is a call to `range`, as in `for i in range(3):`.
///
/// Both backends count through a `range` directly rather than building a list, so it only has
/// meaning as a `for` loop's iterable.
pub fn range_args(iter: &Expr) -> Option<&[Expr]> {
    match &iter.kind {
        ExprKind::Call { func, args, .. } => match &func.kind {
            ExprKind::Name { id, .. } if id == "range" => Some(args),
            _ => None,
        },
        _ => None,
    }
}

/// Works out the value of the constant `i` of `values`, first those it reads, keeping each
/// constant's state in `states` (`None` before it is reached, `Some(None)` while its value is
/// being worked out, then its value, or `Err` if it has none) and adding to `errors` why one has
/// none.
fn constant_value(
    i: usize,
    values: &[(String, Expr)],
    index: &HashMap<&str, usize>,
    states: &mut [Option<Option<Result<ConstValue, ()>>>],
    errors: &mut Vec<Diagnostic>,
) -> Result<ConstValue, ()> {
    match &states[i] {
        Some(Some(done)) => return done.clone(),
        Some(None) => return Err(()),
        None => {}
    }
    states[i] = Some(None);
    let mut lookup = |name: &str, span: Span| {
        let &j = index.get(name)?;
        if states[j] == Some(None) {
            errors.push(Code::Constant.error(
                span,
                format!(
                    "'{}' is defined in terms of itself",
                    struct_display(&values[j].0)
                ),
            ));
            states[j] = Some(Some(Err(())));
            return Some(Err(()));
        }
        Some(constant_value(j, values, index, states, errors))
    };
    let result = match constant::evaluate(&values[i].1, &mut lookup) {
        Ok(value) => Ok(value),
        Err(failure) => {
            match failure {
                Failure::NotConstant(span, what) => errors.push(Code::Constant.error(
                    span,
                    format!(
                        "a constant's value is worked out when the program is built, so it \
                         cannot {what}"
                    ),
                )),
                Failure::Fails(span, message) => errors.push(Code::Constant.error(span, message)),
                Failure::Silent => {}
            }
            Err(())
        }
    };
    // a cycle through this constant has already given it no value
    if states[i] == Some(None) {
        states[i] = Some(Some(result.clone()));
    }
    match &states[i] {
        Some(Some(done)) => done.clone(),
        _ => Err(()),
    }
}

/// Collects every name assigned in `body`, with the span of its first assignment, without
/// looking inside function definitions.
///
/// For example, for `x = 1` followed by `if x: y = x`, this collects `x` and then `y`.
pub(crate) fn collect_assigned(body: &[Stmt], out: &mut Vec<(String, Span)>) {
    let add = |target: &Expr, out: &mut Vec<(String, Span)>| {
        let mut names = Vec::new();
        target_names(target, &mut names);
        for name in names {
            if let ExprKind::Name { id, .. } = &name.kind
                && !out.iter().any(|(seen, _)| seen == id)
            {
                out.push((id.clone(), name.span));
            }
        }
    };
    for stmt in body {
        match &stmt.kind {
            StmtKind::Assign { targets, .. } => {
                for target in targets {
                    add(target, out);
                }
            }
            StmtKind::AugAssign { target, .. } => add(target, out),
            StmtKind::For { target, body, .. } => {
                add(target, out);
                collect_assigned(body, out);
            }
            StmtKind::While { body, .. } => collect_assigned(body, out),
            StmtKind::If { body, orelse, .. } => {
                collect_assigned(body, out);
                collect_assigned(orelse, out);
            }
            StmtKind::Match { cases, .. } => {
                for case in cases {
                    let mut names = vec![];
                    case.pattern.names(&mut names);
                    for (name, span) in names {
                        if !out.iter().any(|(seen, _)| seen == name) {
                            out.push((name.to_string(), span));
                        }
                    }
                    collect_assigned(&case.body, out);
                }
            }
            StmtKind::FunctionDef { .. }
            | StmtKind::EnumDef { .. }
            | StmtKind::StructDef { .. }
            | StmtKind::ImplDef { .. }
            | StmtKind::TraitDef { .. }
            | StmtKind::Use { .. }
            | StmtKind::Return { .. }
            | StmtKind::Expr { .. }
            | StmtKind::Assert { .. }
            | StmtKind::Test { .. }
            | StmtKind::ConstDef { .. }
            | StmtKind::Break
            | StmtKind::Continue => {}
        }
    }
}

/// What the checker reports for a change to a slice, such as `xs[1:].append(2)`.
const SLICE_CHANGE: &str = "a slice is a new list, so changing it has no effect";
const STRING_CHANGE: &str =
    "a string cannot be changed; build a new one, as in 's = s[:i] + c + s[i + 1:]'";

const BYTES_CHANGE: &str = "bytes cannot be changed; build new bytes instead";
const TUPLE_CHANGE: &str = "a tuple cannot be changed; build a new one, as in 't = (v, t[1])'";
/// The error for a `for` loop that unpacks a map's elements, which are its keys.
const MAP_PAIRS: &str = "a map gives its keys; iterate 'm.items()' for its keys and values";
/// The kinds a map's keys may be, which hash and compare exactly.
const MAP_KEYS: &[Kind] = &[Kind::Int, Kind::Str, Kind::Bool];

/// The error for a set element of a kind [`MAP_KEYS`] does not allow.
const SET_ELEMENT: &str = "a set element must be int, str, or bool, found {}";

/// The error for indexing a set, which holds no values to read.
const SET_INDEX: &str = "a set cannot be indexed; test 'x in s' or loop over it";

/// Returns the type of the values a set's entries hold, since a set is a map whose entries
/// hold none: an empty tuple, which no program can write.
fn no_value() -> Ty {
    Ty::Tuple(vec![])
}

/// Returns whether `ty` is the empty tuple a set's entries hold, [`no_value`].
fn is_no_value(ty: &Ty) -> bool {
    matches!(ty, Ty::Tuple(fields) if fields.is_empty())
}

/// Returns the type of a set of `elem`, a map from `elem` to [`no_value`].
///
/// For example, `set_of(Ty::Int)` is `set[int]`.
fn set_of(elem: Ty) -> Ty {
    Ty::Map(Box::new(elem), Box::new(no_value()))
}

impl Indexed {
    /// Returns the error for changing an element of what was indexed, if it cannot be changed.
    fn change_error(self) -> Option<&'static str> {
        match self {
            Indexed::List => None,
            Indexed::Str => Some(STRING_CHANGE),
            Indexed::Bytes => Some(BYTES_CHANGE),
            Indexed::Tuple => Some(TUPLE_CHANGE),
            Indexed::Map => None,
        }
    }
}

/// Returns whether the value `expr`, which a statement changes, is a slice or inside one.
///
/// For example, `xs[1:]` and `grid[:2][0]` are, but `grid[0]` is not.
fn has_slice(expr: &Expr) -> bool {
    match &expr.kind {
        ExprKind::Subscript { value, slice, .. } => {
            matches!(slice.kind, ExprKind::Slice { .. }) || has_slice(value)
        }
        ExprKind::Attribute { value, .. } => has_slice(value),
        _ => false,
    }
}

/// Returns the span of the variable that `receiver`, a place a call changes, starts from, and
/// that variable followed by the fields after it up to the first index, which is what the call
/// may change.
///
/// For example, `self.items[0]` gives `self`'s span and `["self", "items"]`, and `f().x` gives
/// `None`.
fn changed_path(receiver: &Expr) -> Option<(Span, Vec<String>)> {
    let (root, steps) = place(receiver)?;
    Some((place_root(receiver).span, field_path(root, &steps)))
}

/// Returns `root` followed by the fields at the start of `steps`, up to the first index.
fn field_path(root: &str, steps: &[Step]) -> Vec<String> {
    let fields = steps.iter().map_while(|step| match step {
        Step::Field(field) => Some(field.to_string()),
        Step::Index(_) => None,
    });
    [root.to_string()].into_iter().chain(fields).collect()
}

/// Pushes each variable `expr` uses, in order, as the span of the variable and the path
/// [`field_path`] gives for the place it is read through, leaving out a method's name and a
/// called function's.
///
/// For example, `f(p.x, xs[i].len())` gives `p` with `["p", "x"]`, `xs` with `["xs"]`, and `i`
/// with `["i"]`.
fn place_mentions(expr: &Expr, out: &mut Vec<(Span, Vec<String>)>) {
    match &expr.kind {
        ExprKind::Name { .. } | ExprKind::Subscript { .. } | ExprKind::Attribute { .. }
            if let Some((root, steps)) = place(expr) =>
        {
            out.push((place_root(expr).span, field_path(root, &steps)));
            for step in steps {
                if let Step::Index(index) = step {
                    place_mentions(index, out);
                }
            }
        }
        ExprKind::Call {
            func,
            args,
            keywords,
        } => {
            match &func.kind {
                ExprKind::Name { .. } => {}
                ExprKind::Attribute { value, .. } => place_mentions(value, out),
                _ => place_mentions(func, out),
            }
            for arg in args
                .iter()
                .chain(keywords.iter().map(|keyword| &keyword.value))
            {
                place_mentions(arg, out);
            }
        }
        _ => {
            for child in expr.children() {
                place_mentions(child, out);
            }
        }
    }
}

/// Returns the first of `mentions`, from [`place_mentions`], that overlaps `changed`, a path
/// that [`changed_path`] gave, because one path starts with the other, leaving out the variables
/// at `exempt`, those other calls change.
///
/// For example, a change to `self.items` overlaps `self` and `self.items.len()`, but not
/// `self.offset`.
fn first_conflict(
    mentions: &[(Span, Vec<String>)],
    changed: &[String],
    exempt: &HashSet<Span>,
) -> Option<Conflict> {
    let (span, used) = mentions.iter().find(|(span, used)| {
        used[0] == changed[0]
            && !exempt.contains(span)
            && used.iter().zip(changed).all(|(a, b)| a == b)
    })?;
    Some(Conflict {
        changed: changed.join("."),
        used: used.join("."),
        span: *span,
    })
}

/// Returns the error for `conflict`, another use of what a call of the method `name` changes.
fn conflict_message(name: &str, conflict: &Conflict) -> String {
    format!(
        "'{name}' changes '{}' in this statement, so '{}' cannot also be used in it; assign the \
         result of '{name}' to a variable first",
        conflict.changed, conflict.used
    )
}

/// Returns the expression the place `expr` starts from, following its subscripts and fields.
///
/// For example, the root of `grid[i][j]` and of `ps[i].x` is `grid` or `ps`, and the root of
/// `f()[0]` is `f()`.
pub(crate) fn place_root(expr: &Expr) -> &Expr {
    match &expr.kind {
        ExprKind::Subscript { value, .. } | ExprKind::Attribute { value, .. } => place_root(value),
        _ => expr,
    }
}

/// One step from a variable toward the value a statement changes: an index into a list, or a
/// field of a struct.
#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) enum Step<'a> {
    Index(&'a Expr),
    Field(&'a str),
}

/// Splits a value that a statement changes into the variable it starts from and the steps that
/// lead from that variable to it, outermost first, or returns `None` if it is not in a variable.
///
/// For example, `grid[i][j]` gives `grid` and the indexes `i` and `j`, `ps[i].x` gives `ps`, the
/// index `i`, and the field `x`, `xs` gives `xs` and no steps, and `f()[0]` gives `None`.
pub(crate) fn place(expr: &Expr) -> Option<(&str, Vec<Step<'_>>)> {
    match &expr.kind {
        ExprKind::Name { id, .. } => Some((id, vec![])),
        ExprKind::Subscript { value, slice, .. } => {
            let (root, mut steps) = place(value)?;
            steps.push(Step::Index(slice));
            Some((root, steps))
        }
        ExprKind::Attribute { value, attr, .. } => {
            let (root, mut steps) = place(value)?;
            steps.push(Step::Field(attr));
            Some((root, steps))
        }
        _ => None,
    }
}

/// Returns the span of each step in `place`, a variable or a value inside one, outermost first,
/// matching the steps [`place`] returns: a subscript's or a field's whole expression. A runtime
/// error for an index out of range points at its subscript.
///
/// For example, `grid[i][j]` gives the spans of `grid[i]` and `grid[i][j]`.
pub(crate) fn place_spans(place: &Expr) -> Vec<Span> {
    match &place.kind {
        ExprKind::Subscript { value, .. } | ExprKind::Attribute { value, .. } => {
            let mut spans = place_spans(value);
            spans.push(place.span);
            spans
        }
        _ => vec![],
    }
}

/// Returns the receiver of `expr` if it calls a method that changes its receiver: a builtin one,
/// or one of a struct's that changes `self`, as `methods` resolved it.
///
/// For example, for `grid[0].append(1)` this returns `grid[0]`, and for `xs.len()` it returns
/// `None`.
pub(crate) fn changed_receiver<'a>(expr: &'a Expr, methods: &Methods) -> Option<&'a Expr> {
    let ExprKind::Call { func, .. } = &expr.kind else {
        return None;
    };
    let ExprKind::Attribute { value, attr, .. } = &func.kind else {
        return None;
    };
    let changes = match methods.get(&expr.span) {
        Some(method) => method.receiver && method.changes,
        None => changes_receiver(attr),
    };
    changes.then_some(value.as_ref())
}

/// Collects the name of every variable that `body` changes in place, through `xs[i] = v`,
/// `p.x = v`, `xs.append(v)`, or a method that changes `self`, as `methods` resolved it, wherever
/// the call is in a statement (`print(zs.pop())`), without looking inside function definitions.
///
/// For example, for `grid[0][1] = 2` followed by `if x: ys.append(1)`, this collects `grid` and
/// `ys`.
pub(crate) fn collect_changed(body: &[Stmt], out: &mut HashSet<String>, methods: &Methods) {
    let add = |list: &Expr, out: &mut HashSet<String>| {
        if let Some((root, _)) = place(list) {
            out.insert(root.to_string());
        }
    };
    for stmt in body {
        match &stmt.kind {
            StmtKind::Assign { targets, .. } => {
                for target in targets {
                    match &target.kind {
                        ExprKind::Subscript { value, .. } => add(value, out),
                        ExprKind::Attribute { .. } => add(target, out),
                        _ => {}
                    }
                }
            }
            StmtKind::AugAssign { target, .. } => match &target.kind {
                ExprKind::Subscript { value, .. } => add(value, out),
                ExprKind::Attribute { .. } => add(target, out),
                _ => {}
            },
            _ => {}
        }
        // a call that changes its receiver may be anywhere in the statement's own expressions
        for expr in stmt.exprs() {
            expr.visit(&mut |expr| {
                if let Some(receiver) = changed_receiver(expr, methods) {
                    add(receiver, out);
                }
            });
        }
        match &stmt.kind {
            StmtKind::For { body, .. } | StmtKind::While { body, .. } => {
                collect_changed(body, out, methods)
            }
            StmtKind::If { body, orelse, .. } => {
                collect_changed(body, out, methods);
                collect_changed(orelse, out, methods);
            }
            StmtKind::Match { cases, .. } => {
                for case in cases {
                    collect_changed(&case.body, out, methods);
                }
            }
            _ => {}
        }
    }
}

/// Returns where `body` first changes the parameter `name` if it never reads it anywhere else,
/// since the caller cannot see the change and nothing else uses it.
///
/// For example, the change in `fn push(xs: list[int], x: int): xs.append(x)` is lost, but a
/// later `ret xs` or `print(xs)` uses it.
fn lost_change(body: &[Stmt], name: &str, methods: &Methods) -> Option<Span> {
    let mut usage = ParameterUse {
        name,
        methods,
        changed: None,
        read: false,
    };
    usage.block(body);
    if usage.read { None } else { usage.changed }
}

/// How a function body uses one of its parameters, for [`lost_change`].
struct ParameterUse<'a> {
    name: &'a str,
    methods: &'a Methods,
    /// Where the body first changes the parameter in place.
    changed: Option<Span>,
    /// Whether the body reads the parameter anywhere other than to change it.
    read: bool,
}

impl ParameterUse<'_> {
    fn block(&mut self, body: &[Stmt]) {
        for stmt in body {
            self.stmt(stmt);
        }
    }

    fn stmt(&mut self, stmt: &Stmt) {
        match &stmt.kind {
            StmtKind::Assign { targets, value } => {
                self.expr(value);
                for target in targets {
                    match &target.kind {
                        ExprKind::Name { .. } | ExprKind::Tuple { .. } => {}
                        ExprKind::Subscript { value, slice, .. } => {
                            self.change(value);
                            self.expr(slice);
                        }
                        ExprKind::Attribute { .. } => self.change(target),
                        _ => self.expr(target),
                    }
                }
            }
            // reading an element only to change it still loses the change
            StmtKind::AugAssign { target, value, .. } => {
                match &target.kind {
                    ExprKind::Subscript { value, slice, .. } => {
                        self.change(value);
                        self.expr(slice);
                    }
                    ExprKind::Attribute { .. } => self.change(target),
                    _ => self.expr(target),
                }
                self.expr(value);
            }
            StmtKind::Expr { value } => self.expr(value),
            StmtKind::Assert { test, msg } => {
                self.expr(test);
                if let Some(msg) = msg {
                    self.expr(msg);
                }
            }
            StmtKind::Return { value } => {
                if let Some(value) = value {
                    self.expr(value);
                }
            }
            StmtKind::If { test, body, orelse } => {
                self.expr(test);
                self.block(body);
                self.block(orelse);
            }
            StmtKind::While { test, body } => {
                self.expr(test);
                self.block(body);
            }
            StmtKind::For { iter, body, .. } => {
                self.expr(iter);
                self.block(body);
            }
            StmtKind::Match { subject, cases } => {
                self.expr(subject);
                for case in cases {
                    self.block(&case.body);
                }
            }
            StmtKind::FunctionDef { .. }
            | StmtKind::EnumDef { .. }
            | StmtKind::StructDef { .. }
            | StmtKind::ImplDef { .. }
            | StmtKind::TraitDef { .. }
            | StmtKind::Use { .. }
            | StmtKind::Test { .. }
            | StmtKind::ConstDef { .. }
            | StmtKind::Break
            | StmtKind::Continue => {}
        }
    }

    /// Notes a change to `list`, which changes the parameter if `list` starts from it.
    fn change(&mut self, list: &Expr) {
        match place(list) {
            Some((root, steps)) if root == self.name => {
                self.changed.get_or_insert(place_root(list).span);
                for step in steps {
                    if let Step::Index(index) = step {
                        self.expr(index);
                    }
                }
            }
            _ => self.expr(list),
        }
    }

    /// Notes whether `expr` reads the parameter, and any change a call in it makes, as in
    /// `xs.append(x)` or `print(xs.pop())`.
    fn expr(&mut self, expr: &Expr) {
        if let (Some(receiver), ExprKind::Call { args, .. }) =
            (changed_receiver(expr, self.methods), &expr.kind)
        {
            self.change(receiver);
            args.iter().for_each(|arg| self.expr(arg));
            return;
        }
        match &expr.kind {
            ExprKind::Lambda { .. } => {}
            ExprKind::Name { id, .. } => self.read |= id == self.name && !expr.is_unwritten(),
            ExprKind::BoolOp { values, .. }
            | ExprKind::JoinedStr { values }
            | ExprKind::Closure {
                captures: values, ..
            } => values.iter().for_each(|value| self.expr(value)),
            ExprKind::BinOp { left, right, .. } => {
                self.expr(left);
                self.expr(right);
            }
            ExprKind::UnaryOp { operand, .. }
            | ExprKind::Try { value: operand }
            | ExprKind::FormattedValue { value: operand, .. } => self.expr(operand),
            ExprKind::Compare {
                left, comparators, ..
            } => {
                self.expr(left);
                comparators.iter().for_each(|value| self.expr(value));
            }
            ExprKind::Call {
                func,
                args,
                keywords,
            } => {
                // a called name is a function, but a method's receiver is read
                if let ExprKind::Attribute { .. } = &func.kind {
                    self.expr(func);
                }
                args.iter().for_each(|arg| self.expr(arg));
                keywords.iter().for_each(|k| self.expr(&k.value));
            }
            ExprKind::Attribute { value, .. } => self.expr(value),
            ExprKind::Subscript { value, slice, .. } => {
                self.expr(value);
                self.expr(slice);
            }
            ExprKind::List { elts, .. } | ExprKind::Tuple { elts, .. } | ExprKind::Set { elts } => {
                elts.iter().for_each(|elt| self.expr(elt))
            }
            ExprKind::Dict { keys, values } => {
                keys.iter().chain(values).for_each(|elt| self.expr(elt))
            }
            ExprKind::Slice { lower, upper, step } => [lower, upper, step]
                .into_iter()
                .flatten()
                .for_each(|bound| self.expr(bound)),
            ExprKind::Constant { .. } => {}
        }
    }
}

/// Returns whether running `body` can never reach its end, because every path returns or loops
/// forever.
///
/// For example, `if x: ret 1` followed by `else: ret 2` always exits, and so does `while 1:` with no
/// `break`, but `if x: ret 1` alone does not.
fn always_exits(body: &[Stmt]) -> bool {
    body.iter().any(|stmt| match &stmt.kind {
        StmtKind::Return { .. } => true,
        StmtKind::If { body, orelse, .. } => always_exits(body) && always_exits(orelse),
        StmtKind::While { test, body } => is_always_true(test) && !breaks(body),
        // the cases cover every value, so one of them always runs
        StmtKind::Match { cases, .. } => cases.iter().all(|case| always_exits(&case.body)),
        _ => false,
    })
}

/// Returns whether `test` is the literal `true`.
fn is_always_true(test: &Expr) -> bool {
    matches!(&test.kind, ExprKind::Constant { value, .. } if matches!(**value, Constant::Bool(true)))
}

/// Returns whether `body` contains a `break` for the loop it belongs to, not counting `break`s of
/// loops nested inside it.
fn breaks(body: &[Stmt]) -> bool {
    body.iter().any(|stmt| match &stmt.kind {
        StmtKind::Break => true,
        StmtKind::If { body, orelse, .. } => breaks(body) || breaks(orelse),
        StmtKind::Match { cases, .. } => cases.iter().any(|case| breaks(&case.body)),
        _ => false,
    })
}
