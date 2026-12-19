//! A library's checked form: what checking the bodies of one file's functions adds to the
//! checker's state, which a later check of a program using the file takes instead of checking
//! those bodies again (see [`crate::driver::check_linked_cached`]).
//!
//! The checker still declares every type, trait, impl, function, and constant of every file, so
//! a program's own code sees a library exactly as before, and only the bodies of a cached file's
//! functions are skipped. Their facts go back into the checker's state as it finishes, before
//! anything that reads the whole program (the copies generic functions need, the values other
//! values hold, which types implement a trait), so those come out as a full check gives them.
//! A call through a trait's bound keeps only that it is one, and finishing finds the types that
//! implement the trait in the program at hand.
//!
//! The facts hold the checker's types with every unknown settled. A type parameter is written
//! as `Type::Param` of an index into [`BodyFacts::params`], which names it by where it is
//! declared, so it is found again however the program numbers its type parameters.

use super::{
    ConversionInfo, Inference, Method, PendingCoercion, PendingInstance, Postconditions, Symbol,
    SymbolKind, Ty, Type,
};
use crate::ast::is_lambda;
use crate::codegen::ir::codec::{Reader, Spans, Writer};
use crate::span::{FileId, Pos, Span};
use std::collections::HashMap;

/// A copy a closure takes: its span, name, and type.
pub type Copied = (Span, String, Type);

/// What checking the bodies of one file's functions adds to the checker's state.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct BodyFacts {
    /// The type parameters the facts' types name, each by the span of its declaration and its
    /// name. `Type::Param("2")` is the third.
    pub params: Vec<(Span, String)>,
    /// The type of each expression, in the order the checker found them.
    pub expr_types: Vec<(Span, Type)>,
    /// The symbols the bodies declare, parameters and locals, each with its type.
    pub symbols: Vec<Symbol>,
    /// Each function named as a value: its span, the name written, the function, and its type.
    pub function_values: Vec<(Span, String, String, Type)>,
    pub indirect_calls: Vec<Span>,
    /// Each call of a generic function: its span, the function it is in, the function called,
    /// and the type arguments.
    pub instances: Vec<(Span, Option<String>, String, Vec<Type>)>,
    pub conversions: Vec<(Span, Conversion)>,
    /// Each value that becomes a trait value: its span, the trait, and the value's type.
    pub coercions: Vec<(Span, String, Type)>,
    /// The copies each closure takes: its span, then each copy's span, name, and type.
    pub closure_values: Vec<(Span, Vec<Copied>)>,
    pub type_patterns: Vec<(Span, Type)>,
    /// How each method call was resolved, with whether it is a call through a bound, whose
    /// implementations finishing finds again (it is kept with none).
    pub methods: Vec<(Span, Method, bool)>,
    pub shorthand_fields: Vec<Span>,
    /// Each trait named as a type of values, with where.
    pub trait_types: Vec<(Span, String)>,
    pub preconditions: Vec<(String, Vec<Span>)>,
    pub postconditions: Vec<(String, Postconditions)>,
    /// The parameter types and return type of each lambda, which its use settles.
    pub lambdas: Vec<(String, Vec<Type>, Type)>,
}

/// A conversion `Type(value)` as the checker keeps it until it finishes.
#[derive(Debug, Clone, PartialEq)]
pub struct Conversion {
    pub target: Type,
    pub source: Type,
    pub fallible: bool,
    pub function: Option<String>,
    pub bound: Option<String>,
}

/// How long each of the checker's lists was when it started checking bodies, so recording takes
/// only what bodies added.
#[derive(Debug, Clone, Copy, Default)]
pub(super) struct Marks {
    symbols: usize,
    expr_types: usize,
    instances: usize,
    function_values: usize,
    conversions: usize,
    coercions: usize,
    closure_values: usize,
    trait_types: usize,
}

/// The type parameters a file's facts name, gathered while recording them.
#[derive(Default)]
struct Params {
    index: HashMap<usize, usize>,
    params: Vec<(Span, String)>,
}

/// Returns a span's position for sorting, which spans in one file have no order for otherwise.
fn order(span: &Span) -> (usize, usize, usize, usize) {
    (span.start.line, span.start.col, span.end.line, span.end.col)
}

impl Inference {
    /// Notes how long each list is as checking bodies starts, then readies the facts of each
    /// cached file: a file whose facts name a type parameter the program lacks is checked after
    /// all, and recorded, so the cache's entry for it is replaced. `STONE_TIME` counts the first
    /// as `check cache hits` and the second as `check cache misses`.
    pub(super) fn start_bodies(&mut self) {
        self.marks = Marks {
            symbols: self.symbols.len(),
            expr_types: self.expr_types.len(),
            instances: self.instances.len(),
            function_values: self.function_values.len(),
            conversions: self.conversions.len(),
            coercions: self.coercions.len(),
            closure_values: self.closure_values.len(),
            trait_types: self.trait_types.len(),
        };
        let declared: HashMap<(Span, &str), usize> = self
            .type_params
            .iter()
            .enumerate()
            .map(|(p, info)| ((self.symbols[info.symbol].span, info.name.as_str()), p))
            .collect();
        let mut ready = vec![];
        for (file, facts) in std::mem::take(&mut self.cached) {
            let params: Option<Vec<usize>> = facts
                .params
                .iter()
                .map(|(span, name)| declared.get(&(*span, name.as_str())).copied())
                .collect();
            match params {
                Some(params) => {
                    self.skipped.insert(file);
                    ready.push((file, facts, params));
                }
                None => {
                    self.recording.insert(file);
                    crate::timing::count("check cache misses", 1);
                }
            }
        }
        if !ready.is_empty() {
            crate::timing::count("check cache hits", ready.len() as u64);
        }
        self.ready = ready;
    }

    /// Puts the facts of every cached file into the checker's state, as checking their bodies
    /// would have.
    pub(super) fn add_cached(&mut self) {
        for (_, facts, params) in std::mem::take(&mut self.ready) {
            let ty = |ty: &Type| ty_of(ty, &params);
            for (span, t) in &facts.expr_types {
                self.expr_types.push((*span, ty(t)));
            }
            for symbol in &facts.symbols {
                self.symbols.push(Symbol {
                    ty: Type::Unit,
                    ..symbol.clone()
                });
                self.symbol_types.push(ty(&symbol.ty));
            }
            for (span, written, function, t) in &facts.function_values {
                self.function_values
                    .push((*span, written.clone(), function.clone(), ty(t)));
            }
            self.indirect_calls
                .extend(facts.indirect_calls.iter().copied());
            for (span, caller, function, args) in &facts.instances {
                self.instances.push(PendingInstance {
                    span: *span,
                    caller: caller.clone(),
                    function: function.clone(),
                    args: args.iter().map(ty).collect(),
                });
            }
            for (span, c) in &facts.conversions {
                self.conversions.push((
                    *span,
                    ConversionInfo {
                        target: ty(&c.target),
                        source: ty(&c.source),
                        fallible: c.fallible,
                        function: c.function.clone(),
                        bound: c.bound.clone(),
                    },
                ));
            }
            for (span, trait_, source) in &facts.coercions {
                self.coercions.push(PendingCoercion {
                    span: *span,
                    trait_: trait_.clone(),
                    source: ty(source),
                });
            }
            for (span, values) in &facts.closure_values {
                let values = values
                    .iter()
                    .map(|(at, name, t)| (*at, name.clone(), ty(t)))
                    .collect();
                self.closure_values.push((*span, values));
            }
            for (span, t) in &facts.type_patterns {
                self.type_patterns.insert(*span, ty(t));
            }
            for (span, method, bound) in &facts.methods {
                let mut method = method.clone();
                if *bound {
                    let (trait_, name) = method.function.rsplit_once('.').unwrap_or_default();
                    method.implementations = Some(self.implementations(trait_, name));
                }
                self.methods.insert(*span, method);
            }
            self.shorthand_fields
                .extend(facts.shorthand_fields.iter().copied());
            for (span, name) in &facts.trait_types {
                self.trait_types.push((*span, name.clone()));
                self.trait_values.insert(name.clone());
            }
            for (name, spans) in &facts.preconditions {
                self.preconditions.insert(name.clone(), spans.clone());
            }
            for (name, posts) in &facts.postconditions {
                self.postconditions.insert(name.clone(), posts.clone());
            }
            for (name, lambda_params, ret) in &facts.lambdas {
                if let Some(info) = self.functions.get_mut(name) {
                    info.params = lambda_params.iter().map(ty).collect();
                    info.ret = ty(ret);
                }
            }
        }
    }

    /// Records what checking the bodies of each file of [`Inference::recording`] added, once
    /// every type is settled.
    pub(super) fn record(&mut self) {
        if self.recording.is_empty() {
            return;
        }
        let marks = self.marks;
        let mut out: HashMap<FileId, (BodyFacts, Params)> = self
            .recording
            .iter()
            .map(|&file| (file, Default::default()))
            .collect();
        for (span, ty) in &self.expr_types[marks.expr_types..] {
            if let Some((facts, params)) = out.get_mut(&span.file) {
                facts.expr_types.push((*span, self.keyed(ty, params)));
            }
        }
        for i in marks.symbols..self.symbols.len() {
            let symbol = &self.symbols[i];
            if let Some((facts, params)) = out.get_mut(&symbol.span.file) {
                let ty = self.keyed(&self.symbol_types[i], params);
                facts.symbols.push(Symbol {
                    ty,
                    ..symbol.clone()
                });
            }
        }
        for (span, written, function, ty) in &self.function_values[marks.function_values..] {
            if let Some((facts, params)) = out.get_mut(&span.file) {
                let ty = self.keyed(ty, params);
                facts
                    .function_values
                    .push((*span, written.clone(), function.clone(), ty));
            }
        }
        for span in &self.indirect_calls {
            if let Some((facts, _)) = out.get_mut(&span.file) {
                facts.indirect_calls.push(*span);
            }
        }
        for instance in &self.instances[marks.instances..] {
            if let Some((facts, params)) = out.get_mut(&instance.span.file) {
                let args = instance
                    .args
                    .iter()
                    .map(|a| self.keyed(a, params))
                    .collect();
                facts.instances.push((
                    instance.span,
                    instance.caller.clone(),
                    instance.function.clone(),
                    args,
                ));
            }
        }
        for (span, info) in &self.conversions[marks.conversions..] {
            if let Some((facts, params)) = out.get_mut(&span.file) {
                let conversion = Conversion {
                    target: self.keyed(&info.target, params),
                    source: self.keyed(&info.source, params),
                    fallible: info.fallible,
                    function: info.function.clone(),
                    bound: info.bound.clone(),
                };
                facts.conversions.push((*span, conversion));
            }
        }
        for coercion in &self.coercions[marks.coercions..] {
            if let Some((facts, params)) = out.get_mut(&coercion.span.file) {
                let source = self.keyed(&coercion.source, params);
                facts
                    .coercions
                    .push((coercion.span, coercion.trait_.clone(), source));
            }
        }
        for (span, values) in &self.closure_values[marks.closure_values..] {
            if let Some((facts, params)) = out.get_mut(&span.file) {
                let values = values
                    .iter()
                    .map(|(at, name, ty)| (*at, name.clone(), self.keyed(ty, params)))
                    .collect();
                facts.closure_values.push((*span, values));
            }
        }
        for (span, ty) in &self.type_patterns {
            if let Some((facts, params)) = out.get_mut(&span.file) {
                facts.type_patterns.push((*span, self.keyed(ty, params)));
            }
        }
        for (span, method) in &self.methods {
            if let Some((facts, _)) = out.get_mut(&span.file) {
                let bound = method.implementations.is_some();
                let method = Method {
                    implementations: None,
                    ..method.clone()
                };
                facts.methods.push((*span, method, bound));
            }
        }
        for span in &self.shorthand_fields {
            if let Some((facts, _)) = out.get_mut(&span.file) {
                facts.shorthand_fields.push(*span);
            }
        }
        for (span, name) in &self.trait_types[marks.trait_types..] {
            if let Some((facts, _)) = out.get_mut(&span.file) {
                facts.trait_types.push((*span, name.clone()));
            }
        }
        let file_of = |name: &str| self.function_spans.get(name).map(|span| span.file);
        for (name, spans) in &self.preconditions {
            if let Some((facts, _)) = file_of(name).and_then(|file| out.get_mut(&file)) {
                facts.preconditions.push((name.clone(), spans.clone()));
            }
        }
        for (name, posts) in &self.postconditions {
            if let Some((facts, _)) = file_of(name).and_then(|file| out.get_mut(&file)) {
                facts.postconditions.push((name.clone(), posts.clone()));
            }
        }
        for (name, info) in &self.functions {
            if !is_lambda(name) {
                continue;
            }
            if let Some((facts, params)) = out.get_mut(&info.name_span.file) {
                let lambda_params = info.params.iter().map(|p| self.keyed(p, params)).collect();
                let ret = self.keyed(&info.ret, params);
                facts.lambdas.push((name.clone(), lambda_params, ret));
            }
        }
        self.recorded = out
            .into_iter()
            .map(|(file, (mut facts, params))| {
                facts.params = params.params;
                facts.sort();
                (file, facts)
            })
            .collect();
    }

    /// Returns `ty` settled, as [`Inference::finalize`] does, but with each type parameter as an
    /// index into `params`, which gains the ones it lacks.
    fn keyed(&self, ty: &Ty, params: &mut Params) -> Type {
        match self.resolve(ty) {
            Ty::Int | Ty::Var(_) => Type::Int,
            Ty::Float => Type::Float,
            Ty::Bool => Type::Bool,
            Ty::Str => Type::Str,
            Ty::Bytes => Type::Bytes,
            Ty::Unit => Type::Unit,
            Ty::List(elem) => Type::List(Box::new(self.keyed(&elem, params))),
            Ty::Map(key, value) => Type::Map(
                Box::new(self.keyed(&key, params)),
                Box::new(self.keyed(&value, params)),
            ),
            Ty::Tuple(fields) => {
                Type::Tuple(fields.iter().map(|f| self.keyed(f, params)).collect())
            }
            Ty::Enum(name, args) => Type::Enum {
                name,
                args: args.iter().map(|a| self.keyed(a, params)).collect(),
            },
            Ty::Struct(name, args) => Type::Struct {
                name,
                args: args.iter().map(|a| self.keyed(a, params)).collect(),
            },
            Ty::Param(p) => {
                let next = params.params.len();
                let i = *params.index.entry(p).or_insert(next);
                if i == next {
                    let info = &self.type_params[p];
                    let span = self.symbols[info.symbol].span;
                    params.params.push((span, info.name.clone()));
                }
                Type::Param(i.to_string())
            }
            Ty::Fn(fn_params, ret) => Type::Function {
                params: fn_params.iter().map(|p| self.keyed(p, params)).collect(),
                ret: Box::new(self.keyed(&ret, params)),
            },
            Ty::Handle(handle) => Type::Handle(handle),
            Ty::Trait(name) => Type::Trait(name),
        }
    }
}

/// Returns the checker's type for `ty`, a type of a file's facts, whose type parameter `i` is
/// the program's `params[i]`.
fn ty_of(ty: &Type, params: &[usize]) -> Ty {
    let all = |types: &[Type]| types.iter().map(|t| ty_of(t, params)).collect();
    match ty {
        Type::Int => Ty::Int,
        Type::Float => Ty::Float,
        Type::Bool => Ty::Bool,
        Type::Str => Ty::Str,
        Type::Bytes => Ty::Bytes,
        Type::Unit => Ty::Unit,
        Type::List(elem) => Ty::List(Box::new(ty_of(elem, params))),
        Type::Map(key, value) => {
            Ty::Map(Box::new(ty_of(key, params)), Box::new(ty_of(value, params)))
        }
        Type::Tuple(fields) => Ty::Tuple(all(fields)),
        Type::Enum { name, args } => Ty::Enum(name.clone(), all(args)),
        Type::Struct { name, args } => Ty::Struct(name.clone(), all(args)),
        // `start_bodies` made sure every index has a parameter
        Type::Param(i) => i
            .parse::<usize>()
            .ok()
            .and_then(|i| params.get(i))
            .map_or(Ty::Int, |&p| Ty::Param(p)),
        Type::Function { params: types, ret } => Ty::Fn(all(types), Box::new(ty_of(ret, params))),
        Type::Handle(handle) => Ty::Handle(*handle),
        Type::Trait(name) => Ty::Trait(name.clone()),
    }
}

impl BodyFacts {
    /// Puts the facts that came from unordered sets and maps in the order of their spans, so a
    /// file's facts encode the same each time.
    fn sort(&mut self) {
        self.indirect_calls.sort_by_key(order);
        self.type_patterns.sort_by_key(|(span, _)| order(span));
        self.methods.sort_by_key(|(span, _, _)| order(span));
        self.shorthand_fields.sort_by_key(order);
        self.preconditions.sort_by(|a, b| a.0.cmp(&b.0));
        self.postconditions.sort_by(|a, b| a.0.cmp(&b.0));
        self.lambdas.sort_by(|a, b| a.0.cmp(&b.0));
    }
}

/// Returns the encoding of `facts`, the facts of the file `file`, naming any other file a span
/// is in by `name`, or `None` if `name` has none for one.
pub fn encode(
    facts: &BodyFacts,
    file: FileId,
    name: &dyn Fn(FileId) -> Option<String>,
) -> Option<Vec<u8>> {
    let mut spans = Spans::growing();
    let mut e = Encoder {
        w: Writer::new(&mut spans),
        file,
        name,
    };
    e.facts(facts)?;
    Some(e.w.finish())
}

/// Returns the facts `bytes` encodes for the file `file`, finding any other file a span is in
/// by `id`, or `None` if `bytes` is not an encoding [`encode`] wrote or names a file `id` lacks.
pub fn decode(
    bytes: &[u8],
    file: FileId,
    id: &dyn Fn(&str) -> Option<FileId>,
) -> Option<BodyFacts> {
    let mut d = Decoder {
        r: Reader::new(bytes, &[])?,
        file,
        id,
    };
    let facts = d.facts()?;
    d.r.done().then_some(facts)
}

struct Encoder<'a> {
    w: Writer<'a>,
    file: FileId,
    name: &'a dyn Fn(FileId) -> Option<String>,
}

impl Encoder<'_> {
    fn span(&mut self, span: Span) -> Option<()> {
        if span.file == self.file {
            self.w.byte(0);
        } else {
            let name = (self.name)(span.file)?;
            self.w.byte(1);
            self.w.text(&name);
        }
        for n in [span.start.line, span.start.col, span.end.line, span.end.col] {
            self.w.usize(n);
        }
        Some(())
    }

    fn spans(&mut self, spans: &[Span]) -> Option<()> {
        self.w.usize(spans.len());
        spans.iter().try_for_each(|span| self.span(*span))
    }

    fn option_text(&mut self, text: &Option<String>) {
        match text {
            None => self.w.byte(0),
            Some(text) => {
                self.w.byte(1);
                self.w.text(text);
            }
        }
    }

    fn facts(&mut self, f: &BodyFacts) -> Option<()> {
        self.w.usize(f.params.len());
        for (span, name) in &f.params {
            self.span(*span)?;
            self.w.text(name);
        }
        self.w.usize(f.expr_types.len());
        for (span, ty) in &f.expr_types {
            self.span(*span)?;
            self.w.ty(ty);
        }
        self.w.usize(f.symbols.len());
        for symbol in &f.symbols {
            self.w.text(&symbol.name);
            self.w.byte(symbol_kind(symbol.kind));
            self.span(symbol.span)?;
            self.w.ty(&symbol.ty);
            self.option_text(&symbol.scope);
        }
        self.w.usize(f.function_values.len());
        for (span, written, function, ty) in &f.function_values {
            self.span(*span)?;
            self.w.text(written);
            self.w.text(function);
            self.w.ty(ty);
        }
        self.spans(&f.indirect_calls)?;
        self.w.usize(f.instances.len());
        for (span, caller, function, args) in &f.instances {
            self.span(*span)?;
            self.option_text(caller);
            self.w.text(function);
            self.w.types(args);
        }
        self.w.usize(f.conversions.len());
        for (span, c) in &f.conversions {
            self.span(*span)?;
            self.w.ty(&c.target);
            self.w.ty(&c.source);
            self.w.bool(c.fallible);
            self.option_text(&c.function);
            self.option_text(&c.bound);
        }
        self.w.usize(f.coercions.len());
        for (span, trait_, source) in &f.coercions {
            self.span(*span)?;
            self.w.text(trait_);
            self.w.ty(source);
        }
        self.w.usize(f.closure_values.len());
        for (span, values) in &f.closure_values {
            self.span(*span)?;
            self.w.usize(values.len());
            for (at, name, ty) in values {
                self.span(*at)?;
                self.w.text(name);
                self.w.ty(ty);
            }
        }
        self.w.usize(f.type_patterns.len());
        for (span, ty) in &f.type_patterns {
            self.span(*span)?;
            self.w.ty(ty);
        }
        self.w.usize(f.methods.len());
        for (span, method, bound) in &f.methods {
            self.span(*span)?;
            self.w.text(&method.function);
            self.w.bool(method.receiver);
            self.w.bool(method.changes);
            self.w.bool(*bound);
            self.w.types(&method.trait_args);
        }
        self.spans(&f.shorthand_fields)?;
        self.w.usize(f.trait_types.len());
        for (span, name) in &f.trait_types {
            self.span(*span)?;
            self.w.text(name);
        }
        self.w.usize(f.preconditions.len());
        for (name, spans) in &f.preconditions {
            self.w.text(name);
            self.spans(spans)?;
        }
        self.w.usize(f.postconditions.len());
        for (name, posts) in &f.postconditions {
            self.w.text(name);
            self.spans(&posts.tests)?;
            self.span(posts.ret)?;
            self.w.bool(posts.between);
        }
        self.w.usize(f.lambdas.len());
        for (name, params, ret) in &f.lambdas {
            self.w.text(name);
            self.w.types(params);
            self.w.ty(ret);
        }
        Some(())
    }
}

/// Returns the tag a symbol's kind encodes as.
fn symbol_kind(kind: SymbolKind) -> u8 {
    match kind {
        SymbolKind::Function => 0,
        SymbolKind::Enum => 1,
        SymbolKind::Variant => 2,
        SymbolKind::Struct => 3,
        SymbolKind::Field => 4,
        SymbolKind::Method => 5,
        SymbolKind::Trait => 6,
        SymbolKind::TypeParam => 7,
        SymbolKind::Parameter => 8,
        SymbolKind::Local => 9,
        SymbolKind::Global => 10,
        SymbolKind::Constant => 11,
    }
}

struct Decoder<'a> {
    r: Reader<'a>,
    file: FileId,
    id: &'a dyn Fn(&str) -> Option<FileId>,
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
    fn span(&mut self) -> Option<Span> {
        let file = match self.r.byte()? {
            0 => self.file,
            1 => (self.id)(self.r.text()?)?,
            _ => return None,
        };
        let start = Pos::new(self.r.usize()?, self.r.usize()?);
        let end = Pos::new(self.r.usize()?, self.r.usize()?);
        Some(Span { file, start, end })
    }

    fn spans(&mut self) -> Option<Vec<Span>> {
        many!(self, self.span())
    }

    fn option_text(&mut self) -> Option<Option<String>> {
        match self.r.byte()? {
            0 => Some(None),
            1 => Some(Some(self.r.string()?)),
            _ => None,
        }
    }

    fn symbol_kind(&mut self) -> Option<SymbolKind> {
        Some(match self.r.byte()? {
            0 => SymbolKind::Function,
            1 => SymbolKind::Enum,
            2 => SymbolKind::Variant,
            3 => SymbolKind::Struct,
            4 => SymbolKind::Field,
            5 => SymbolKind::Method,
            6 => SymbolKind::Trait,
            7 => SymbolKind::TypeParam,
            8 => SymbolKind::Parameter,
            9 => SymbolKind::Local,
            10 => SymbolKind::Global,
            11 => SymbolKind::Constant,
            _ => return None,
        })
    }

    fn facts(&mut self) -> Option<BodyFacts> {
        Some(BodyFacts {
            params: many!(self, Some((self.span()?, self.r.string()?)))?,
            expr_types: many!(self, Some((self.span()?, self.r.ty()?)))?,
            symbols: many!(
                self,
                Some(Symbol {
                    name: self.r.string()?,
                    kind: self.symbol_kind()?,
                    span: self.span()?,
                    ty: self.r.ty()?,
                    scope: self.option_text()?,
                })
            )?,
            function_values: many!(
                self,
                Some((
                    self.span()?,
                    self.r.string()?,
                    self.r.string()?,
                    self.r.ty()?
                ))
            )?,
            indirect_calls: self.spans()?,
            instances: many!(
                self,
                Some((
                    self.span()?,
                    self.option_text()?,
                    self.r.string()?,
                    self.r.types()?
                ))
            )?,
            conversions: many!(
                self,
                Some((
                    self.span()?,
                    Conversion {
                        target: self.r.ty()?,
                        source: self.r.ty()?,
                        fallible: self.r.bool()?,
                        function: self.option_text()?,
                        bound: self.option_text()?,
                    }
                ))
            )?,
            coercions: many!(self, Some((self.span()?, self.r.string()?, self.r.ty()?)))?,
            closure_values: many!(
                self,
                Some((
                    self.span()?,
                    many!(self, Some((self.span()?, self.r.string()?, self.r.ty()?)))?
                ))
            )?,
            type_patterns: many!(self, Some((self.span()?, self.r.ty()?)))?,
            methods: many!(self, {
                let span = self.span()?;
                let function = self.r.string()?;
                let receiver = self.r.bool()?;
                let changes = self.r.bool()?;
                let bound = self.r.bool()?;
                let trait_args = self.r.types()?;
                Some((
                    span,
                    Method {
                        function,
                        receiver,
                        changes,
                        implementations: None,
                        trait_args,
                    },
                    bound,
                ))
            })?,
            shorthand_fields: self.spans()?,
            trait_types: many!(self, Some((self.span()?, self.r.string()?)))?,
            preconditions: many!(self, Some((self.r.string()?, self.spans()?)))?,
            postconditions: many!(
                self,
                Some((
                    self.r.string()?,
                    Postconditions {
                        tests: self.spans()?,
                        ret: self.span()?,
                        between: self.r.bool()?,
                    }
                ))
            )?,
            lambdas: many!(
                self,
                Some((self.r.string()?, self.r.types()?, self.r.ty()?))
            )?,
        })
    }
}

#[cfg(test)]
mod tests;

/// Returns the first way the analysis `cached`, made with some files' checked form, differs
/// from `full`, a full check of the same program, in anything building or running the program
/// reads, or `None` if they agree. Only the references editors use may differ.
///
/// For example, a cached file whose facts lost a local's symbol gives `symbols`.
pub fn difference(full: &super::Analysis, cached: &super::Analysis) -> Option<&'static str> {
    use std::fmt::Debug;
    fn sorted<T: Debug>(items: impl IntoIterator<Item = T>) -> Vec<String> {
        let mut items: Vec<String> = items.into_iter().map(|item| format!("{item:?}")).collect();
        items.sort();
        items
    }
    let (a, b) = (full, cached);
    let fields: [(&'static str, bool); 24] = [
        (
            "diagnostics",
            sorted(&a.diagnostics) != sorted(&b.diagnostics),
        ),
        ("types", sorted(&a.types) != sorted(&b.types)),
        ("symbols", sorted(&a.symbols) != sorted(&b.symbols)),
        ("functions", sorted(&a.functions) != sorted(&b.functions)),
        (
            "preconditions",
            sorted(&a.preconditions) != sorted(&b.preconditions),
        ),
        (
            "postconditions",
            sorted(&a.postconditions) != sorted(&b.postconditions),
        ),
        ("task_globals", a.task_globals != b.task_globals),
        ("enums", sorted(&a.enums) != sorted(&b.enums)),
        ("structs", sorted(&a.structs) != sorted(&b.structs)),
        ("methods", sorted(&a.methods) != sorted(&b.methods)),
        ("instances", sorted(&a.instances) != sorted(&b.instances)),
        (
            "type_params",
            sorted(&a.type_params) != sorted(&b.type_params),
        ),
        ("bounds", sorted(&a.bounds) != sorted(&b.bounds)),
        (
            "implemented",
            sorted(&a.implemented) != sorted(&b.implemented),
        ),
        (
            "function_values",
            sorted(&a.function_values) != sorted(&b.function_values),
        ),
        (
            "indirect_calls",
            sorted(&a.indirect_calls) != sorted(&b.indirect_calls),
        ),
        (
            "conversions",
            sorted(&a.conversions) != sorted(&b.conversions),
        ),
        (
            "method_functions",
            sorted(&a.method_functions) != sorted(&b.method_functions),
        ),
        (
            "shorthand_fields",
            sorted(&a.shorthand_fields) != sorted(&b.shorthand_fields),
        ),
        ("held_types", sorted(&a.held_types) != sorted(&b.held_types)),
        ("coercions", sorted(&a.coercions) != sorted(&b.coercions)),
        (
            "trait_values",
            sorted(&a.trait_values) != sorted(&b.trait_values),
        ),
        (
            "type_patterns",
            sorted(&a.type_patterns) != sorted(&b.type_patterns),
        ),
        ("constants", sorted(&a.constants) != sorted(&b.constants)),
    ];
    fields
        .into_iter()
        .find(|(_, differs)| *differs)
        .map(|(name, _)| name)
}

/// Returns the key the cache keeps each library file's facts under: every file of `linked` but
/// the entry, and the prelude. A file's facts depend on its own text, on the files it uses
/// directly or not, and on the `impl` blocks elsewhere that give one of those files' types, or a
/// builtin type, methods a body might call, with the traits they implement. So the key covers
/// all of these, each file named by its module, and so is the same whatever ids the files have.
///
/// For example, for `main.stn` using `shapes.stn`, which uses `geometry.stn`, the key of
/// `shapes` covers both libraries' text, and `main`'s `impl shapes.Shape for shapes.Square`,
/// if it has one.
pub fn keys(linked: &crate::project::Linked) -> HashMap<FileId, [u8; 16]> {
    use crate::ast::{Mod, StmtKind};
    use crate::codegen::cache::key;
    let sources = &linked.sources;
    let name = |id: FileId| -> String {
        if id == FileId::PRELUDE {
            "<prelude>".to_string()
        } else {
            sources.file(id).module.clone()
        }
    };
    // each file's own text, hashed once
    let mut digests: HashMap<FileId, [u8; 16]> = HashMap::new();
    let mut digest = |id: FileId| -> [u8; 16] {
        *digests.entry(id).or_insert_with(|| {
            let file = sources.file(id);
            let package = file.package.as_deref().unwrap_or("");
            key(
                "file",
                &[
                    name(id).as_bytes(),
                    package.as_bytes(),
                    file.source.as_bytes(),
                ],
            )
        })
    };
    let Mod::Module { body } = &linked.module;
    let mut declared: HashMap<&str, FileId> = HashMap::new();
    let mut traits: HashMap<&str, Span> = HashMap::new();
    let mut impls = vec![];
    for stmt in body {
        match &stmt.kind {
            StmtKind::StructDef { name, .. } | StmtKind::EnumDef { name, .. } => {
                declared.insert(name, stmt.span.file);
            }
            StmtKind::TraitDef { name, .. } => {
                traits.insert(name, stmt.span);
            }
            StmtKind::ImplDef {
                name, trait_name, ..
            } => impls.push((stmt.span, name.as_str(), trait_name)),
            _ => {}
        }
    }
    let text = |span: Span| -> &str {
        sources
            .text(span)
            .unwrap_or(&sources.file(span.file).source)
    };
    let mut libraries: Vec<FileId> = sources
        .files()
        .filter(|(id, file)| *id != FileId::ENTRY && !file.is_package_file())
        .map(|(id, _)| id)
        .collect();
    libraries.push(FileId::PRELUDE);
    let mut keys = HashMap::new();
    for file in libraries {
        let mut closure = vec![file, FileId::PRELUDE];
        let mut next = 0;
        while next < closure.len() {
            let uses = linked
                .file_uses
                .get(closure[next].0 as usize)
                .filter(|_| closure[next] != FileId::PRELUDE);
            for &used in uses.into_iter().flatten() {
                if !closure.contains(&used) {
                    closure.push(used);
                }
            }
            next += 1;
        }
        let mut parts: Vec<Vec<u8>> = closure
            .iter()
            .map(|&id| {
                let mut part = name(id).into_bytes();
                part.push(0);
                part.extend_from_slice(&digest(id));
                part
            })
            .collect();
        parts.sort();
        let mut foreign: Vec<Vec<u8>> = vec![];
        for (span, owner, trait_name) in &impls {
            if closure.contains(&span.file) {
                continue;
            }
            let owner_file = declared.get(owner);
            if owner_file.is_some_and(|f| !closure.contains(f)) {
                continue;
            }
            let mut part = name(span.file).into_bytes();
            part.push(0);
            part.extend_from_slice(text(*span).as_bytes());
            if let Some(trait_name) = trait_name
                && let Some(&def) = traits.get(trait_name.name.as_str())
                && !closure.contains(&def.file)
            {
                part.push(0);
                part.extend_from_slice(text(def).as_bytes());
            }
            foreign.push(part);
        }
        foreign.sort();
        // the file's own name comes first, so two files with the same uses differ
        let own = name(file);
        let mut all: Vec<&[u8]> = vec![own.as_bytes()];
        all.extend(parts.iter().map(Vec::as_slice));
        all.push(b"impls");
        all.extend(foreign.iter().map(Vec::as_slice));
        keys.insert(file, key("check", &all));
    }
    keys
}
