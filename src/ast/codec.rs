//! A compact binary encoding of a parsed file, which the build cache keeps so a build need not
//! parse a file whose text it parsed before (see [`crate::codegen::cache`]).
//!
//! It uses the IR codec's [`Writer`] and [`Reader`]: a table of the strings the file holds, then
//! its statements, every number a LEB128 varint. A span is written without the file it is in when
//! that is the file being encoded, and [`decode`] gives it the file it is asked to, so a file
//! keeps one encoding wherever it loads among a program's files. A parse holds no span in another
//! file, since the lexer puts every token in its own, but one would be written with its file.
//!
//! For example, `x = 1` encodes in about 20 bytes, and decoding them for file 3 gives the
//! statement back with every span in file 3.
//!
//! Decoding reads bytes that may be damaged, so it returns `None` rather than panic on anything
//! out of place, and stops at [`MAX_DEPTH`] nested values.

use super::{
    Arg, Arguments, BoolOp, CompOp, Constant, Expr, ExprContext, ExprKind, Field, Keyword,
    MatchCase, Mod, Operator, Pattern, PatternField, PatternKind, Stmt, StmtKind, TraitName,
    TypeExpr, TypeExprKind, TypeParam, UnaryOp, Variant,
};
use crate::codegen::ir::codec::{Reader, Spans, Writer};
use crate::span::{FileId, Pos, Span};
use crate::stdlib::spec::{Align, FormatSpec, Presentation, Sign};

/// How deeply statements, expressions, patterns, and types may nest in an encoding [`decode`]
/// accepts. A deeper file is still parsed, just never taken from the cache.
pub const MAX_DEPTH: usize = 1_000;

/// Returns the encoding of `module`, the parse of a file whose spans are in `file`.
///
/// For example, `decode(&encode(&m, FileId(2)), FileId(2))` is `Some(m)`.
pub fn encode(module: &Mod, file: FileId) -> Vec<u8> {
    let mut spans = Spans::growing();
    let mut out = Encoder {
        w: Writer::new(&mut spans),
        file,
    };
    let Mod::Module { body } = module;
    out.stmts(body);
    out.w.finish()
}

/// Returns the parse `bytes` encodes, with the spans of the file it was encoded for in `file`,
/// or `None` if `bytes` is not an encoding [`encode`] wrote.
pub fn decode(bytes: &[u8], file: FileId) -> Option<Mod> {
    let mut decoder = Decoder {
        r: Reader::new(bytes, &[])?,
        file,
        depth: 0,
    };
    let body = decoder.stmts()?;
    decoder.r.done().then_some(Mod::Module { body })
}

struct Encoder<'a> {
    w: Writer<'a>,
    file: FileId,
}

impl Encoder<'_> {
    fn pos(&mut self, pos: Pos) {
        self.w.usize(pos.line);
        self.w.usize(pos.col);
    }

    fn span(&mut self, span: Span) {
        if span.file == self.file {
            self.w.byte(0);
        } else {
            self.w.byte(1);
            self.w.unsigned(u64::from(span.file.0));
        }
        self.pos(span.start);
        self.pos(span.end);
    }

    fn name(&mut self, name: &str, span: Span) {
        self.w.text(name);
        self.span(span);
    }

    fn option_name(&mut self, name: &Option<(String, Span)>) {
        match name {
            None => self.w.byte(0),
            Some((name, span)) => {
                self.w.byte(1);
                self.name(name, *span);
            }
        }
    }

    fn path(&mut self, path: &[(String, Span)]) {
        self.w.usize(path.len());
        for (name, span) in path {
            self.name(name, *span);
        }
    }

    fn stmts(&mut self, stmts: &[Stmt]) {
        self.w.usize(stmts.len());
        for stmt in stmts {
            self.stmt(stmt);
        }
    }

    fn stmt(&mut self, stmt: &Stmt) {
        self.span(stmt.span);
        match &stmt.kind {
            StmtKind::FunctionDef {
                name,
                name_span,
                public,
                type_params,
                args,
                returns,
                body,
            } => {
                self.w.byte(0);
                self.name(name, *name_span);
                self.w.bool(*public);
                self.type_params(type_params);
                self.arguments(args);
                self.option_type(returns.as_ref());
                self.stmts(body);
            }
            StmtKind::Return { value } => {
                self.w.byte(1);
                self.option_expr(value.as_deref());
            }
            StmtKind::Assign { targets, value } => {
                self.w.byte(2);
                self.exprs(targets);
                self.expr(value);
            }
            StmtKind::AugAssign { target, op, value } => {
                self.w.byte(3);
                self.expr(target);
                self.operator(*op);
                self.expr(value);
            }
            StmtKind::For { target, iter, body } => {
                self.w.byte(4);
                self.expr(target);
                self.expr(iter);
                self.stmts(body);
            }
            StmtKind::While { test, body } => {
                self.w.byte(5);
                self.expr(test);
                self.stmts(body);
            }
            StmtKind::If { test, body, orelse } => {
                self.w.byte(6);
                self.expr(test);
                self.stmts(body);
                self.stmts(orelse);
            }
            StmtKind::Expr { value } => {
                self.w.byte(7);
                self.expr(value);
            }
            StmtKind::Use { path, alias } => {
                self.w.byte(8);
                self.path(path);
                self.option_name(alias);
            }
            StmtKind::EnumDef {
                name,
                name_span,
                public,
                type_params,
                variants,
            } => {
                self.w.byte(9);
                self.name(name, *name_span);
                self.w.bool(*public);
                self.type_params(type_params);
                self.w.usize(variants.len());
                for variant in variants {
                    self.variant(variant);
                }
            }
            StmtKind::StructDef {
                name,
                name_span,
                public,
                type_params,
                fields,
            } => {
                self.w.byte(10);
                self.name(name, *name_span);
                self.w.bool(*public);
                self.type_params(type_params);
                self.w.usize(fields.len());
                for field in fields {
                    self.field(field);
                }
            }
            StmtKind::ImplDef {
                name,
                name_span,
                trait_name,
                methods,
            } => {
                self.w.byte(11);
                self.name(name, *name_span);
                match trait_name {
                    None => self.w.byte(0),
                    Some(trait_name) => {
                        self.w.byte(1);
                        self.trait_name(trait_name);
                    }
                }
                self.stmts(methods);
            }
            StmtKind::TraitDef {
                name,
                name_span,
                public,
                type_params,
                methods,
            } => {
                self.w.byte(12);
                self.name(name, *name_span);
                self.w.bool(*public);
                self.type_params(type_params);
                self.stmts(methods);
            }
            StmtKind::Match { subject, cases } => {
                self.w.byte(13);
                self.expr(subject);
                self.w.usize(cases.len());
                for case in cases {
                    self.pattern(&case.pattern);
                    self.stmts(&case.body);
                }
            }
            StmtKind::Assert { test, msg } => {
                self.w.byte(14);
                self.expr(test);
                self.option_expr(msg.as_deref());
            }
            StmtKind::Test {
                name,
                name_span,
                body,
            } => {
                self.w.byte(15);
                self.name(name, *name_span);
                self.stmts(body);
            }
            StmtKind::ConstDef {
                name,
                name_span,
                public,
                value,
            } => {
                self.w.byte(16);
                self.name(name, *name_span);
                self.w.bool(*public);
                self.expr(value);
            }
            StmtKind::Break => self.w.byte(17),
            StmtKind::Continue => self.w.byte(18),
        }
    }

    fn variant(&mut self, variant: &Variant) {
        self.name(&variant.name, variant.span);
        self.type_exprs(&variant.fields);
        match &variant.names {
            None => self.w.byte(0),
            Some(names) => {
                self.w.byte(1);
                self.path(names);
            }
        }
    }

    fn field(&mut self, field: &Field) {
        self.name(&field.name, field.span);
        self.type_expr(&field.annotation);
    }

    fn type_params(&mut self, params: &[TypeParam]) {
        self.w.usize(params.len());
        for param in params {
            self.name(&param.name, param.span);
            self.w.usize(param.bounds.len());
            for bound in &param.bounds {
                self.trait_name(bound);
            }
        }
    }

    fn trait_name(&mut self, trait_name: &TraitName) {
        self.name(&trait_name.name, trait_name.span);
        self.type_exprs(&trait_name.args);
    }

    fn arguments(&mut self, args: &Arguments) {
        self.w.usize(args.args.len());
        for arg in &args.args {
            self.name(&arg.arg, arg.span);
            self.option_type(arg.annotation.as_ref());
        }
        self.w.usize(args.captures);
    }

    fn option_type(&mut self, ty: Option<&TypeExpr>) {
        match ty {
            None => self.w.byte(0),
            Some(ty) => {
                self.w.byte(1);
                self.type_expr(ty);
            }
        }
    }

    fn type_exprs(&mut self, types: &[TypeExpr]) {
        self.w.usize(types.len());
        for ty in types {
            self.type_expr(ty);
        }
    }

    fn type_expr(&mut self, ty: &TypeExpr) {
        self.span(ty.span);
        match &ty.kind {
            TypeExprKind::Int => self.w.byte(0),
            TypeExprKind::Float => self.w.byte(1),
            TypeExprKind::Bool => self.w.byte(2),
            TypeExprKind::Str => self.w.byte(3),
            TypeExprKind::Bytes => self.w.byte(4),
            TypeExprKind::List(element) => {
                self.w.byte(5);
                self.type_expr(element);
            }
            TypeExprKind::Map(key, value) => {
                self.w.byte(6);
                self.type_expr(key);
                self.type_expr(value);
            }
            TypeExprKind::Set(element) => {
                self.w.byte(7);
                self.type_expr(element);
            }
            TypeExprKind::Tuple(types) => {
                self.w.byte(8);
                self.type_exprs(types);
            }
            TypeExprKind::Named { name, args } => {
                self.w.byte(9);
                self.w.text(name);
                self.type_exprs(args);
            }
            TypeExprKind::Function { params, ret } => {
                self.w.byte(10);
                self.type_exprs(params);
                self.option_type(ret.as_deref());
            }
        }
    }

    fn pattern(&mut self, pattern: &Pattern) {
        self.span(pattern.span);
        match &pattern.kind {
            PatternKind::Wildcard => self.w.byte(0),
            PatternKind::Name(name) => {
                self.w.byte(1);
                self.w.text(name);
            }
            PatternKind::Variant { path, fields } => {
                self.w.byte(2);
                self.path(path);
                self.w.usize(fields.len());
                for field in fields {
                    self.option_name(&field.name);
                    self.pattern(&field.pattern);
                }
            }
            PatternKind::Literal(constant) => {
                self.w.byte(3);
                self.constant(constant);
            }
            PatternKind::Or(patterns) => {
                self.w.byte(4);
                self.w.usize(patterns.len());
                for pattern in patterns {
                    self.pattern(pattern);
                }
            }
            PatternKind::As {
                pattern,
                name,
                name_span,
            } => {
                self.w.byte(5);
                self.pattern(pattern);
                self.name(name, *name_span);
            }
        }
    }

    fn exprs(&mut self, exprs: &[Expr]) {
        self.w.usize(exprs.len());
        for expr in exprs {
            self.expr(expr);
        }
    }

    fn option_expr(&mut self, expr: Option<&Expr>) {
        match expr {
            None => self.w.byte(0),
            Some(expr) => {
                self.w.byte(1);
                self.expr(expr);
            }
        }
    }

    fn ctx(&mut self, ctx: &ExprContext) {
        self.w.bool(*ctx == ExprContext::Store);
    }

    fn operator(&mut self, op: Operator) {
        self.w.byte(match op {
            Operator::Add => 0,
            Operator::Subtract => 1,
            Operator::Multiply => 2,
            Operator::Divide => 3,
            Operator::Modulo => 4,
            Operator::Power => 5,
            Operator::BitAnd => 6,
            Operator::BitOr => 7,
            Operator::BitXor => 8,
            Operator::LShift => 9,
            Operator::RShift => 10,
        });
    }

    fn expr(&mut self, expr: &Expr) {
        self.span(expr.span);
        match &expr.kind {
            ExprKind::BoolOp { op, values } => {
                self.w.byte(0);
                self.w.bool(*op == BoolOp::Or);
                self.exprs(values);
            }
            ExprKind::BinOp { op, left, right } => {
                self.w.byte(1);
                self.operator(*op);
                self.expr(left);
                self.expr(right);
            }
            ExprKind::UnaryOp { op, operand } => {
                self.w.byte(2);
                self.w.byte(match op {
                    UnaryOp::Not => 0,
                    UnaryOp::UnaryAdd => 1,
                    UnaryOp::UnarySub => 2,
                    UnaryOp::Invert => 3,
                });
                self.expr(operand);
            }
            ExprKind::Compare {
                left,
                ops,
                comparators,
            } => {
                self.w.byte(3);
                self.expr(left);
                self.w.usize(ops.len());
                for op in ops {
                    self.w.byte(match op {
                        CompOp::Equal => 0,
                        CompOp::NotEqual => 1,
                        CompOp::LessThan => 2,
                        CompOp::LessThanEqual => 3,
                        CompOp::GreaterThan => 4,
                        CompOp::GreaterThanEqual => 5,
                        CompOp::In => 6,
                        CompOp::NotIn => 7,
                    });
                }
                self.exprs(comparators);
            }
            ExprKind::Call {
                func,
                args,
                keywords,
            } => {
                self.w.byte(4);
                self.expr(func);
                self.exprs(args);
                self.keywords(keywords);
            }
            ExprKind::JoinedStr { values } => {
                self.w.byte(5);
                self.exprs(values);
            }
            ExprKind::FormattedValue { value, spec } => {
                self.w.byte(6);
                self.expr(value);
                self.spec(spec);
            }
            ExprKind::Constant { value, kind } => {
                self.w.byte(7);
                self.constant(value);
                match kind {
                    None => self.w.byte(0),
                    Some(kind) => {
                        self.w.byte(1);
                        self.w.text(kind);
                    }
                }
            }
            ExprKind::Subscript { value, slice, ctx } => {
                self.w.byte(8);
                self.expr(value);
                self.expr(slice);
                self.ctx(ctx);
            }
            ExprKind::Attribute { value, attr, ctx } => {
                self.w.byte(9);
                self.expr(value);
                self.w.text(attr);
                self.ctx(ctx);
            }
            ExprKind::Try { value } => {
                self.w.byte(10);
                self.expr(value);
            }
            ExprKind::Name { id, ctx } => {
                self.w.byte(11);
                self.w.text(id);
                self.ctx(ctx);
            }
            ExprKind::List { elts, ctx } => {
                self.w.byte(12);
                self.exprs(elts);
                self.ctx(ctx);
            }
            ExprKind::Dict { keys, values } => {
                self.w.byte(13);
                self.exprs(keys);
                self.exprs(values);
            }
            ExprKind::Set { elts } => {
                self.w.byte(14);
                self.exprs(elts);
            }
            ExprKind::Tuple { elts, ctx } => {
                self.w.byte(15);
                self.exprs(elts);
                self.ctx(ctx);
            }
            ExprKind::Slice { lower, upper, step } => {
                self.w.byte(16);
                self.option_expr(lower.as_deref());
                self.option_expr(upper.as_deref());
                self.option_expr(step.as_deref());
            }
            ExprKind::Lambda { args, body } => {
                self.w.byte(17);
                self.arguments(args);
                self.expr(body);
            }
            ExprKind::Closure { function, captures } => {
                self.w.byte(18);
                self.w.text(function);
                self.exprs(captures);
            }
        }
    }

    fn keywords(&mut self, keywords: &[Keyword]) {
        self.w.usize(keywords.len());
        for keyword in keywords {
            self.name(&keyword.arg, keyword.arg_span);
            self.expr(&keyword.value);
        }
    }

    fn char(&mut self, c: char) {
        self.w.unsigned(u64::from(c));
    }

    fn option_usize(&mut self, n: Option<usize>) {
        match n {
            None => self.w.byte(0),
            Some(n) => {
                self.w.byte(1);
                self.w.usize(n);
            }
        }
    }

    fn spec(&mut self, spec: &FormatSpec) {
        self.char(spec.fill);
        self.w.byte(match spec.align {
            None => 0,
            Some(Align::Left) => 1,
            Some(Align::Right) => 2,
            Some(Align::Center) => 3,
            Some(Align::AfterSign) => 4,
        });
        self.w.byte(match spec.sign {
            Sign::Minus => 0,
            Sign::Plus => 1,
            Sign::Space => 2,
        });
        self.w.bool(spec.alternate);
        self.w.bool(spec.zero);
        self.w.usize(spec.width);
        match spec.grouping {
            None => self.w.byte(0),
            Some(c) => {
                self.w.byte(1);
                self.char(c);
            }
        }
        self.option_usize(spec.precision);
        let (tag, upper) = match spec.ty {
            None => (0, false),
            Some(Presentation::Decimal) => (1, false),
            Some(Presentation::Binary) => (2, false),
            Some(Presentation::Octal) => (3, false),
            Some(Presentation::Hex { upper }) => (4, upper),
            Some(Presentation::Fixed { upper }) => (5, upper),
            Some(Presentation::Exponent { upper }) => (6, upper),
            Some(Presentation::General { upper }) => (7, upper),
            Some(Presentation::Percent) => (8, false),
            Some(Presentation::Str) => (9, false),
        };
        self.w.byte(tag);
        self.w.bool(upper);
    }

    fn constant(&mut self, constant: &Constant) {
        match constant {
            Constant::Int(n) => {
                self.w.byte(0);
                self.w.signed(*n);
            }
            Constant::I8(n) => {
                self.w.byte(1);
                self.w.signed(i64::from(*n));
            }
            Constant::I16(n) => {
                self.w.byte(2);
                self.w.signed(i64::from(*n));
            }
            Constant::I32(n) => {
                self.w.byte(3);
                self.w.signed(i64::from(*n));
            }
            Constant::I64(n) => {
                self.w.byte(4);
                self.w.signed(*n);
            }
            Constant::I128(n) => {
                self.w.byte(5);
                self.w.wide(*n);
            }
            Constant::U8(n) => {
                self.w.byte(6);
                self.w.unsigned(u64::from(*n));
            }
            Constant::U16(n) => {
                self.w.byte(7);
                self.w.unsigned(u64::from(*n));
            }
            Constant::U32(n) => {
                self.w.byte(8);
                self.w.unsigned(u64::from(*n));
            }
            Constant::U64(n) => {
                self.w.byte(9);
                self.w.unsigned(*n);
            }
            Constant::U128(n) => {
                self.w.byte(10);
                self.w.wide(*n as i128);
            }
            Constant::ISize(n) => {
                self.w.byte(11);
                self.w.signed(*n as i64);
            }
            Constant::USize(n) => {
                self.w.byte(12);
                self.w.unsigned(*n as u64);
            }
            Constant::Float(x) => {
                self.w.byte(13);
                self.w.unsigned(x.to_bits());
            }
            Constant::F32(x) => {
                self.w.byte(14);
                self.w.unsigned(u64::from(x.to_bits()));
            }
            Constant::F64(x) => {
                self.w.byte(15);
                self.w.unsigned(x.to_bits());
            }
            Constant::Decimal(x) => {
                self.w.byte(16);
                self.w.unsigned(x.to_bits());
            }
            Constant::Bool(b) => {
                self.w.byte(17);
                self.w.bool(*b);
            }
            Constant::Char(c) => {
                self.w.byte(18);
                self.char(*c);
            }
            Constant::Str(text) => {
                self.w.byte(19);
                self.w.bytes(text.as_bytes());
            }
            Constant::Bytes(bytes) => {
                self.w.byte(20);
                self.w.bytes(bytes);
            }
        }
    }
}

struct Decoder<'a> {
    r: Reader<'a>,
    file: FileId,
    depth: usize,
}

/// Reads a count of values, each of which takes a byte at least, so a damaged count runs out of
/// bytes rather than memory.
macro_rules! many {
    ($self:ident, $read:expr) => {{
        let count = $self.r.usize()?;
        (0..count).map(|_| $read).collect::<Option<Vec<_>>>()
    }};
}

impl Decoder<'_> {
    fn nested<T>(&mut self, read: impl FnOnce(&mut Self) -> Option<T>) -> Option<T> {
        if self.depth >= MAX_DEPTH {
            return None;
        }
        self.depth += 1;
        let value = read(self);
        self.depth -= 1;
        value
    }

    fn pos(&mut self) -> Option<Pos> {
        Some(Pos::new(self.r.usize()?, self.r.usize()?))
    }

    fn span(&mut self) -> Option<Span> {
        let file = match self.r.byte()? {
            0 => self.file,
            1 => FileId(u32::try_from(self.r.unsigned()?).ok()?),
            _ => return None,
        };
        let start = self.pos()?;
        let end = self.pos()?;
        Some(Span { file, start, end })
    }

    fn name(&mut self) -> Option<(String, Span)> {
        Some((self.r.string()?, self.span()?))
    }

    fn option_name(&mut self) -> Option<Option<(String, Span)>> {
        match self.r.byte()? {
            0 => Some(None),
            1 => Some(Some(self.name()?)),
            _ => None,
        }
    }

    fn path(&mut self) -> Option<Vec<(String, Span)>> {
        many!(self, self.name())
    }

    fn stmts(&mut self) -> Option<Vec<Stmt>> {
        many!(self, self.stmt())
    }

    fn stmt(&mut self) -> Option<Stmt> {
        self.nested(|d| {
            let span = d.span()?;
            let kind = match d.r.byte()? {
                0 => {
                    let (name, name_span) = d.name()?;
                    StmtKind::FunctionDef {
                        name,
                        name_span,
                        public: d.r.bool()?,
                        type_params: d.type_params()?,
                        args: d.arguments()?,
                        returns: d.option_type()?,
                        body: d.stmts()?,
                    }
                }
                1 => StmtKind::Return {
                    value: d.option_expr()?.map(Box::new),
                },
                2 => StmtKind::Assign {
                    targets: d.exprs()?,
                    value: Box::new(d.expr()?),
                },
                3 => StmtKind::AugAssign {
                    target: Box::new(d.expr()?),
                    op: d.operator()?,
                    value: Box::new(d.expr()?),
                },
                4 => StmtKind::For {
                    target: Box::new(d.expr()?),
                    iter: Box::new(d.expr()?),
                    body: d.stmts()?,
                },
                5 => StmtKind::While {
                    test: Box::new(d.expr()?),
                    body: d.stmts()?,
                },
                6 => StmtKind::If {
                    test: Box::new(d.expr()?),
                    body: d.stmts()?,
                    orelse: d.stmts()?,
                },
                7 => StmtKind::Expr {
                    value: Box::new(d.expr()?),
                },
                8 => StmtKind::Use {
                    path: d.path()?,
                    alias: d.option_name()?,
                },
                9 => {
                    let (name, name_span) = d.name()?;
                    StmtKind::EnumDef {
                        name,
                        name_span,
                        public: d.r.bool()?,
                        type_params: d.type_params()?,
                        variants: many!(d, d.variant())?,
                    }
                }
                10 => {
                    let (name, name_span) = d.name()?;
                    StmtKind::StructDef {
                        name,
                        name_span,
                        public: d.r.bool()?,
                        type_params: d.type_params()?,
                        fields: many!(d, d.field())?,
                    }
                }
                11 => {
                    let (name, name_span) = d.name()?;
                    let trait_name = match d.r.byte()? {
                        0 => None,
                        1 => Some(d.trait_name()?),
                        _ => return None,
                    };
                    StmtKind::ImplDef {
                        name,
                        name_span,
                        trait_name,
                        methods: d.stmts()?,
                    }
                }
                12 => {
                    let (name, name_span) = d.name()?;
                    StmtKind::TraitDef {
                        name,
                        name_span,
                        public: d.r.bool()?,
                        type_params: d.type_params()?,
                        methods: d.stmts()?,
                    }
                }
                13 => StmtKind::Match {
                    subject: Box::new(d.expr()?),
                    cases: many!(
                        d,
                        Some(MatchCase {
                            pattern: d.pattern()?,
                            body: d.stmts()?,
                        })
                    )?,
                },
                14 => StmtKind::Assert {
                    test: Box::new(d.expr()?),
                    msg: d.option_expr()?.map(Box::new),
                },
                15 => {
                    let (name, name_span) = d.name()?;
                    StmtKind::Test {
                        name,
                        name_span,
                        body: d.stmts()?,
                    }
                }
                16 => {
                    let (name, name_span) = d.name()?;
                    StmtKind::ConstDef {
                        name,
                        name_span,
                        public: d.r.bool()?,
                        value: Box::new(d.expr()?),
                    }
                }
                17 => StmtKind::Break,
                18 => StmtKind::Continue,
                _ => return None,
            };
            Some(Stmt { kind, span })
        })
    }

    fn variant(&mut self) -> Option<Variant> {
        let (name, span) = self.name()?;
        let fields = self.type_exprs()?;
        let names = match self.r.byte()? {
            0 => None,
            1 => Some(self.path()?),
            _ => return None,
        };
        Some(Variant {
            name,
            span,
            fields,
            names,
        })
    }

    fn field(&mut self) -> Option<Field> {
        let (name, span) = self.name()?;
        Some(Field {
            name,
            span,
            annotation: self.type_expr()?,
        })
    }

    fn type_params(&mut self) -> Option<Vec<TypeParam>> {
        many!(self, {
            let (name, span) = self.name()?;
            Some(TypeParam {
                name,
                span,
                bounds: many!(self, self.trait_name())?,
            })
        })
    }

    fn trait_name(&mut self) -> Option<TraitName> {
        let (name, span) = self.name()?;
        Some(TraitName {
            name,
            span,
            args: self.type_exprs()?,
        })
    }

    fn arguments(&mut self) -> Option<Arguments> {
        let args = many!(self, {
            let (arg, span) = self.name()?;
            Some(Arg {
                arg,
                span,
                annotation: self.option_type()?,
            })
        })?;
        Some(Arguments {
            args,
            captures: self.r.usize()?,
        })
    }

    fn option_type(&mut self) -> Option<Option<TypeExpr>> {
        match self.r.byte()? {
            0 => Some(None),
            1 => Some(Some(self.type_expr()?)),
            _ => None,
        }
    }

    fn type_exprs(&mut self) -> Option<Vec<TypeExpr>> {
        many!(self, self.type_expr())
    }

    fn type_expr(&mut self) -> Option<TypeExpr> {
        self.nested(|d| {
            let span = d.span()?;
            let kind = match d.r.byte()? {
                0 => TypeExprKind::Int,
                1 => TypeExprKind::Float,
                2 => TypeExprKind::Bool,
                3 => TypeExprKind::Str,
                4 => TypeExprKind::Bytes,
                5 => TypeExprKind::List(Box::new(d.type_expr()?)),
                6 => TypeExprKind::Map(Box::new(d.type_expr()?), Box::new(d.type_expr()?)),
                7 => TypeExprKind::Set(Box::new(d.type_expr()?)),
                8 => TypeExprKind::Tuple(d.type_exprs()?),
                9 => TypeExprKind::Named {
                    name: d.r.string()?,
                    args: d.type_exprs()?,
                },
                10 => TypeExprKind::Function {
                    params: d.type_exprs()?,
                    ret: d.option_type()?.map(Box::new),
                },
                _ => return None,
            };
            Some(TypeExpr { kind, span })
        })
    }

    fn pattern(&mut self) -> Option<Pattern> {
        self.nested(|d| {
            let span = d.span()?;
            let kind = match d.r.byte()? {
                0 => PatternKind::Wildcard,
                1 => PatternKind::Name(d.r.string()?),
                2 => PatternKind::Variant {
                    path: d.path()?,
                    fields: many!(
                        d,
                        Some(PatternField {
                            name: d.option_name()?,
                            pattern: d.pattern()?,
                        })
                    )?,
                },
                3 => PatternKind::Literal(d.constant()?),
                4 => PatternKind::Or(many!(d, d.pattern())?),
                5 => {
                    let pattern = Box::new(d.pattern()?);
                    let (name, name_span) = d.name()?;
                    PatternKind::As {
                        pattern,
                        name,
                        name_span,
                    }
                }
                _ => return None,
            };
            Some(Pattern { kind, span })
        })
    }

    fn exprs(&mut self) -> Option<Vec<Expr>> {
        many!(self, self.expr())
    }

    fn option_expr(&mut self) -> Option<Option<Expr>> {
        match self.r.byte()? {
            0 => Some(None),
            1 => Some(Some(self.expr()?)),
            _ => None,
        }
    }

    fn ctx(&mut self) -> Option<ExprContext> {
        Some(match self.r.bool()? {
            false => ExprContext::Load,
            true => ExprContext::Store,
        })
    }

    fn operator(&mut self) -> Option<Operator> {
        Some(match self.r.byte()? {
            0 => Operator::Add,
            1 => Operator::Subtract,
            2 => Operator::Multiply,
            3 => Operator::Divide,
            4 => Operator::Modulo,
            5 => Operator::Power,
            6 => Operator::BitAnd,
            7 => Operator::BitOr,
            8 => Operator::BitXor,
            9 => Operator::LShift,
            10 => Operator::RShift,
            _ => return None,
        })
    }

    fn boxed(&mut self) -> Option<Box<Expr>> {
        self.expr().map(Box::new)
    }

    fn expr(&mut self) -> Option<Expr> {
        self.nested(|d| {
            let span = d.span()?;
            let kind = match d.r.byte()? {
                0 => ExprKind::BoolOp {
                    op: match d.r.bool()? {
                        false => BoolOp::And,
                        true => BoolOp::Or,
                    },
                    values: d.exprs()?,
                },
                1 => ExprKind::BinOp {
                    op: d.operator()?,
                    left: d.boxed()?,
                    right: d.boxed()?,
                },
                2 => ExprKind::UnaryOp {
                    op: match d.r.byte()? {
                        0 => UnaryOp::Not,
                        1 => UnaryOp::UnaryAdd,
                        2 => UnaryOp::UnarySub,
                        3 => UnaryOp::Invert,
                        _ => return None,
                    },
                    operand: d.boxed()?,
                },
                3 => {
                    let left = d.boxed()?;
                    let ops = many!(
                        d,
                        Some(match d.r.byte()? {
                            0 => CompOp::Equal,
                            1 => CompOp::NotEqual,
                            2 => CompOp::LessThan,
                            3 => CompOp::LessThanEqual,
                            4 => CompOp::GreaterThan,
                            5 => CompOp::GreaterThanEqual,
                            6 => CompOp::In,
                            7 => CompOp::NotIn,
                            _ => return None,
                        })
                    )?;
                    ExprKind::Compare {
                        left,
                        ops,
                        comparators: d.exprs()?,
                    }
                }
                4 => ExprKind::Call {
                    func: d.boxed()?,
                    args: d.exprs()?,
                    keywords: many!(d, {
                        let (arg, arg_span) = d.name()?;
                        Some(Keyword {
                            arg,
                            arg_span,
                            value: d.expr()?,
                        })
                    })?,
                },
                5 => ExprKind::JoinedStr { values: d.exprs()? },
                6 => ExprKind::FormattedValue {
                    value: d.boxed()?,
                    spec: Box::new(d.spec()?),
                },
                7 => ExprKind::Constant {
                    value: Box::new(d.constant()?),
                    kind: match d.r.byte()? {
                        0 => None,
                        1 => Some(d.r.string()?),
                        _ => return None,
                    },
                },
                8 => ExprKind::Subscript {
                    value: d.boxed()?,
                    slice: d.boxed()?,
                    ctx: d.ctx()?,
                },
                9 => ExprKind::Attribute {
                    value: d.boxed()?,
                    attr: d.r.string()?,
                    ctx: d.ctx()?,
                },
                10 => ExprKind::Try { value: d.boxed()? },
                11 => ExprKind::Name {
                    id: d.r.string()?,
                    ctx: d.ctx()?,
                },
                12 => ExprKind::List {
                    elts: d.exprs()?,
                    ctx: d.ctx()?,
                },
                13 => ExprKind::Dict {
                    keys: d.exprs()?,
                    values: d.exprs()?,
                },
                14 => ExprKind::Set { elts: d.exprs()? },
                15 => ExprKind::Tuple {
                    elts: d.exprs()?,
                    ctx: d.ctx()?,
                },
                16 => ExprKind::Slice {
                    lower: d.option_expr()?.map(Box::new),
                    upper: d.option_expr()?.map(Box::new),
                    step: d.option_expr()?.map(Box::new),
                },
                17 => ExprKind::Lambda {
                    args: d.arguments()?,
                    body: d.boxed()?,
                },
                18 => ExprKind::Closure {
                    function: d.r.string()?,
                    captures: d.exprs()?,
                },
                _ => return None,
            };
            Some(Expr { kind, span })
        })
    }

    fn char(&mut self) -> Option<char> {
        char::from_u32(u32::try_from(self.r.unsigned()?).ok()?)
    }

    fn option_usize(&mut self) -> Option<Option<usize>> {
        match self.r.byte()? {
            0 => Some(None),
            1 => Some(Some(self.r.usize()?)),
            _ => None,
        }
    }

    fn spec(&mut self) -> Option<FormatSpec> {
        let fill = self.char()?;
        let align = match self.r.byte()? {
            0 => None,
            1 => Some(Align::Left),
            2 => Some(Align::Right),
            3 => Some(Align::Center),
            4 => Some(Align::AfterSign),
            _ => return None,
        };
        let sign = match self.r.byte()? {
            0 => Sign::Minus,
            1 => Sign::Plus,
            2 => Sign::Space,
            _ => return None,
        };
        let alternate = self.r.bool()?;
        let zero = self.r.bool()?;
        let width = self.r.usize()?;
        let grouping = match self.r.byte()? {
            0 => None,
            1 => Some(self.char()?),
            _ => return None,
        };
        let precision = self.option_usize()?;
        let tag = self.r.byte()?;
        let upper = self.r.bool()?;
        let ty = match tag {
            0 => None,
            1 => Some(Presentation::Decimal),
            2 => Some(Presentation::Binary),
            3 => Some(Presentation::Octal),
            4 => Some(Presentation::Hex { upper }),
            5 => Some(Presentation::Fixed { upper }),
            6 => Some(Presentation::Exponent { upper }),
            7 => Some(Presentation::General { upper }),
            8 => Some(Presentation::Percent),
            9 => Some(Presentation::Str),
            _ => return None,
        };
        Some(FormatSpec {
            fill,
            align,
            sign,
            alternate,
            zero,
            width,
            grouping,
            precision,
            ty,
        })
    }

    fn constant(&mut self) -> Option<Constant> {
        let r = &mut self.r;
        Some(match r.byte()? {
            0 => Constant::Int(r.signed()?),
            1 => Constant::I8(i8::try_from(r.signed()?).ok()?),
            2 => Constant::I16(i16::try_from(r.signed()?).ok()?),
            3 => Constant::I32(i32::try_from(r.signed()?).ok()?),
            4 => Constant::I64(r.signed()?),
            5 => Constant::I128(r.wide()?),
            6 => Constant::U8(u8::try_from(r.unsigned()?).ok()?),
            7 => Constant::U16(u16::try_from(r.unsigned()?).ok()?),
            8 => Constant::U32(u32::try_from(r.unsigned()?).ok()?),
            9 => Constant::U64(r.unsigned()?),
            10 => Constant::U128(r.wide()? as u128),
            11 => Constant::ISize(isize::try_from(r.signed()?).ok()?),
            12 => Constant::USize(usize::try_from(r.unsigned()?).ok()?),
            13 => Constant::Float(f64::from_bits(r.unsigned()?)),
            14 => Constant::F32(f32::from_bits(u32::try_from(r.unsigned()?).ok()?)),
            15 => Constant::F64(f64::from_bits(r.unsigned()?)),
            16 => Constant::Decimal(f64::from_bits(r.unsigned()?)),
            17 => Constant::Bool(r.bool()?),
            18 => {
                let c = r.unsigned()?;
                Constant::Char(char::from_u32(u32::try_from(c).ok()?)?)
            }
            19 => Constant::Str(String::from_utf8(r.bytes()?).ok()?),
            20 => Constant::Bytes(r.bytes()?),
            _ => return None,
        })
    }
}

#[cfg(test)]
mod tests;
