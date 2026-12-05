//! Signature help: the signature of the function a call being typed calls, with the parameter
//! the cursor is at.

use super::*;
use lsp_types::{ParameterInformation, ParameterLabel, SignatureHelp, SignatureInformation};

/// Returns the signature of what the call around `position` calls, with the parameter the
/// argument at `position` goes to active, or `None` if `position` is in no call's parentheses.
///
/// For example, typing `scale(2, ` shows `fn scale(factor: int, values: list[int])` with
/// `values: list[int]` active, typing `p.shift(` shows a method's signature with its first
/// parameter after `self` active, and typing `Point(y=1.0, x=` shows the struct's fields with `x`
/// active. The call is found from the line's tokens, since a call being typed does not parse yet.
pub fn signature_help(
    doc: &Document,
    position: Position,
    sources: &dyn Sources,
) -> Option<SignatureHelp> {
    let pos = doc.index.pos(position);
    if !doc.in_code(pos) {
        return None;
    }
    let call = Call::around(doc, pos)?;
    let callee = Callee::resolve(doc, &call, pos, sources)?;
    let mut signatures = callee.signatures(doc);
    if signatures.is_empty() {
        return None;
    }
    // each signature's parameter at the cursor, by name or by position
    let mut active_signature = 0;
    let mut active = None;
    for (i, signature) in signatures.iter_mut().enumerate() {
        let labels: Vec<&str> = signature
            .parameters
            .iter()
            .flatten()
            .map(|p| match &p.label {
                ParameterLabel::Simple(label) => label.as_str(),
                ParameterLabel::LabelOffsets(_) => "",
            })
            .collect();
        let index = match &call.named {
            Some(name) => labels
                .iter()
                .position(|label| parameter_name(label) == name),
            None => {
                let skip = usize::from(callee.through_value && labels.first() == Some(&"self"));
                let index = call.commas + skip;
                // a variadic builtin, as `print(values...)`, takes every argument in its last
                let last = labels.len().saturating_sub(1);
                match labels.last().is_some_and(|l| l.contains("...")) {
                    true => Some(index.min(last)),
                    false => (index < labels.len()).then_some(index),
                }
            }
        };
        let index = index.map(|i| i as u32);
        signature.active_parameter = index;
        if active.is_none() && index.is_some() {
            active_signature = i as u32;
            active = index;
        }
    }
    Some(SignatureHelp {
        signatures,
        active_signature: Some(active_signature),
        active_parameter: active,
    })
}

/// Returns the name a parameter's label gives, as `dx` for `dx: float` or `values` for
/// `values...`.
fn parameter_name(label: &str) -> &str {
    let end = label
        .find(|c: char| !(c.is_alphanumeric() || c == '_'))
        .unwrap_or(label.len());
    &label[..end]
}

/// A call whose arguments are being typed, read from the tokens before the cursor on its line.
struct Call {
    /// The index of the name that is called, as `shift` in `p.shift(`.
    name: usize,
    /// How many arguments come before the one at the cursor.
    commas: usize,
    /// The name of the value at the cursor if it is named, as `x` in `Point(y=1.0, x=`.
    named: Option<String>,
}

impl Call {
    /// Finds the innermost call whose parentheses `pos` is in, on its line.
    fn around(doc: &Document, pos: Pos) -> Option<Call> {
        let tokens: Vec<(usize, &Token)> = doc
            .tokens
            .iter()
            .enumerate()
            .filter(|(_, t)| t.span.start.line == pos.line && t.span.end <= pos)
            .collect();
        let mut depth = 0;
        let mut commas = 0;
        // the last comma between the call's values, after which the value at the cursor starts
        let mut last_comma: Option<usize> = None;
        for (at, &(index, token)) in tokens.iter().enumerate().rev() {
            match token.r#type {
                TokenType::RParen
                | TokenType::RBracket
                | TokenType::RBrace
                | TokenType::StringEnd(_) => depth += 1,
                TokenType::LParen
                    if depth == 0
                        && index.checked_sub(1).is_some_and(|i| {
                            matches!(doc.tokens[i].r#type, TokenType::Name(_))
                        }) =>
                {
                    let start = last_comma.map_or(at + 1, |comma| comma + 1);
                    let typed: Vec<&Token> = tokens[start..].iter().map(|(_, t)| *t).collect();
                    let named = match typed[..] {
                        [name, eq, ..] if eq.r#type == TokenType::Operator("=") => {
                            match &name.r#type {
                                TokenType::Name(name) => Some(name.clone()),
                                _ => None,
                            }
                        }
                        _ => None,
                    };
                    return Some(Call {
                        name: index - 1,
                        commas,
                        named,
                    });
                }
                // a parenthesized value, list, map, set, or string the cursor is inside, whose
                // commas are its own
                TokenType::LParen
                | TokenType::LBracket
                | TokenType::LBrace
                | TokenType::StringStart(_)
                    if depth == 0 =>
                {
                    commas = 0;
                    last_comma = None;
                }
                TokenType::LParen
                | TokenType::LBracket
                | TokenType::LBrace
                | TokenType::StringStart(_) => depth -= 1,
                TokenType::Comma if depth == 0 => {
                    if last_comma.is_none() {
                        last_comma = Some(at);
                    }
                    commas += 1;
                }
                _ => {}
            }
        }
        None
    }
}

/// What a call calls.
struct Callee<'a> {
    what: Called<'a>,
    /// Whether it is called on a value, as `p.shift(1.0)` is, so a method's `self` is filled.
    through_value: bool,
}

/// A function, method, type, or builtin that can be called.
enum Called<'a> {
    /// A function, method, or variant of the program.
    Symbol(&'a Symbol),
    /// A struct, called with a named value for each field.
    Struct(&'a Symbol),
    /// A builtin function, method, or conversion, documented by its signature.
    Builtin(&'static BuiltinDoc, String),
}

impl<'a> Callee<'a> {
    /// Finds what the call calls: the symbol its name refers to if the statement parsed, or else
    /// what the name means where it is typed.
    fn resolve(doc: &'a Document, call: &Call, pos: Pos, sources: &dyn Sources) -> Option<Self> {
        let analysis = &doc.analysis;
        let token = &doc.tokens[call.name];
        let TokenType::Name(name) = &token.r#type else {
            return None;
        };
        let dotted = call
            .name
            .checked_sub(1)
            .is_some_and(|i| doc.tokens[i].r#type == TokenType::Dot);
        let found = |what| {
            Some(Callee {
                what,
                through_value: false,
            })
        };
        // the statement parsed, so the name refers to something
        if let Some(reference) = analysis.references.iter().find(|r| r.span == token.span) {
            let symbol = &analysis.symbols[reference.symbol];
            let through_value = dotted && symbol.kind == StoneSymbolKind::Method;
            let what = match symbol.kind {
                StoneSymbolKind::Struct => Called::Struct(symbol),
                StoneSymbolKind::Function | StoneSymbolKind::Method | StoneSymbolKind::Variant => {
                    Called::Symbol(symbol)
                }
                _ => return None,
            };
            return Some(Callee {
                what,
                through_value,
            });
        }
        if !dotted {
            let visible = analysis
                .visible_at(doc.file, pos)
                .filter(|s| doc.local_name(s) == name.as_str())
                .find(|s| matches!(s.kind, StoneSymbolKind::Function | StoneSymbolKind::Struct));
            if let Some(symbol) = visible {
                return found(match symbol.kind {
                    StoneSymbolKind::Struct => Called::Struct(symbol),
                    _ => Called::Symbol(symbol),
                });
            }
            for import in doc.imports.iter().filter(|i| i.span.file == doc.file) {
                if import.name != *name {
                    continue;
                }
                match &import.target {
                    Target::Function(linked) => {
                        if let Some(symbol) = doc.function(linked) {
                            return found(Called::Symbol(symbol));
                        }
                        if let Some(builtin) = builtin_doc(linked) {
                            return found(Called::Builtin(builtin, linked.clone()));
                        }
                    }
                    Target::Struct(linked) => {
                        let symbol = top_level(analysis, linked, StoneSymbolKind::Struct)?;
                        return found(Called::Struct(symbol));
                    }
                    _ => {}
                }
            }
            return builtin_doc(name).and_then(|doc| found(Called::Builtin(doc, name.clone())));
        }
        // `receiver.name(`
        let dot = call.name - 1;
        let receiver = dot.checked_sub(1).map(|i| &doc.tokens[i]);
        let simple = receiver.and_then(|r| match &r.r#type {
            TokenType::Name(r) => Some(r.as_str()),
            _ => None,
        });
        let before = dot.checked_sub(2).map(|i| &doc.tokens[i].r#type);
        if let Some(receiver) = simple.filter(|_| before != Some(&TokenType::Dot))
            && let Some(callee) = Self::of_named(doc, receiver, name)
        {
            return Some(callee);
        }
        // a value's method, by the value's type
        let dot_pos = doc.tokens[dot].span.start;
        let ty = doc
            .analysis
            .types
            .iter()
            .filter(|(span, _)| span.file == doc.file && span.end == dot_pos)
            .max_by_key(|(span, _)| span.start)
            .map(|(_, ty)| ty.clone())
            .or_else(|| {
                let line_end = Pos::new(dot_pos.line, usize::MAX / 2);
                let unclosed = unclosed(doc, call.name, dot_pos);
                receiver_type_with(doc, dot_pos, line_end, sources, &[unclosed])
            });
        // a symbol found through a name that lives only here, found again in `analysis`
        let method = |symbol: Option<&Symbol>| {
            symbol.map(|symbol| Callee {
                what: Called::Symbol(&analysis.symbols[symbol_index(analysis, symbol)]),
                through_value: true,
            })
        };
        match ty {
            Some(Type::Struct { name: owner, .. }) => {
                let own = struct_methods(analysis, &owner).find(|m| m.name == *name);
                let default = || {
                    analysis
                        .implemented
                        .get(owner.as_str())
                        .into_iter()
                        .flatten()
                        .flat_map(|t| trait_methods(analysis, t))
                        .find(|m| m.name == *name)
                };
                method(own.or_else(default))
            }
            Some(Type::Param(param)) => {
                method(bound_methods(doc, pos, &param).find(|m| m.name == *name))
            }
            Some(Type::Trait(trait_)) => {
                method(trait_methods(analysis, &trait_).find(|m| m.name == *name))
            }
            _ => method_doc(name).map(|doc| Callee {
                what: Called::Builtin(doc, name.clone()),
                through_value: true,
            }),
        }
    }

    /// Finds `receiver.name` where `receiver` is a module, a struct, or an enum, as in
    /// `math.sqrt`, `Point.origin`, or `Shape.Circle`.
    fn of_named(doc: &'a Document, receiver: &str, name: &str) -> Option<Self> {
        let analysis = &doc.analysis;
        let found = |what| {
            Some(Callee {
                what,
                through_value: false,
            })
        };
        for import in doc.imports.iter().filter(|i| i.span.file == doc.file) {
            if import.name != receiver {
                continue;
            }
            match &import.target {
                Target::Module(file) => {
                    let module = &doc.sources.file(*file).module;
                    let symbol = doc.function(&format!("{module}.{name}"))?;
                    return found(Called::Symbol(symbol));
                }
                Target::BuiltinModule(module) => {
                    let linked = format!("{module}.{name}");
                    let builtin = stone::stdlib::module_function(&linked)?;
                    return found(Called::Builtin(builtin, linked));
                }
                Target::Struct(linked) => return Self::of_type(doc, linked, name),
                Target::Enum(linked) => return Self::of_type(doc, linked, name),
                _ => {}
            }
        }
        let own = analysis.symbols.iter().find(|s| {
            matches!(s.kind, StoneSymbolKind::Struct | StoneSymbolKind::Enum)
                && s.scope.is_none()
                && doc.local_name(s) == receiver
        })?;
        Self::of_type(doc, &own.name, name)
    }

    /// Finds the associated function or variant `name` of the struct or enum `owner`.
    fn of_type(doc: &'a Document, owner: &'a str, name: &str) -> Option<Self> {
        let analysis = &doc.analysis;
        let symbol = struct_methods(analysis, owner)
            .find(|m| m.name == name)
            .or_else(|| enum_variants(analysis, owner).find(|v| v.name == name))?;
        Some(Callee {
            what: Called::Symbol(symbol),
            through_value: false,
        })
    }

    /// Returns the signatures to show: one for a function, method, variant, or struct, and one
    /// for each form of a builtin, such as a list's and a map's `pop`.
    fn signatures(&self, doc: &Document) -> Vec<SignatureInformation> {
        let analysis = &doc.analysis;
        match &self.what {
            Called::Symbol(symbol) => {
                let label = doc.shown(&signature(analysis, symbol));
                let docs = symbol_comment(doc, symbol);
                let params = parameter_labels(&label, &symbol.name)
                    .into_iter()
                    .map(|param| {
                        let entry = docs
                            .as_ref()
                            .and_then(|d| d.param(parameter_name(&param)))
                            .map(documentation);
                        ParameterInformation {
                            label: ParameterLabel::Simple(param),
                            documentation: entry,
                        }
                    })
                    .collect();
                let summary = docs.map(|d| d.summary).filter(|s| !s.is_empty());
                vec![SignatureInformation {
                    label,
                    documentation: summary.map(documentation),
                    parameters: Some(params),
                    active_parameter: None,
                }]
            }
            Called::Struct(symbol) => {
                let fields: Vec<&Symbol> = struct_fields(analysis, &symbol.name).collect();
                let params: Vec<String> = fields
                    .iter()
                    .map(|f| doc.shown(&format!("{}: {}", f.name, f.ty)))
                    .collect();
                let label = format!("{}({})", doc.local_name(symbol), params.join(", "));
                let parameters = fields
                    .iter()
                    .zip(params)
                    .map(|(field, param)| ParameterInformation {
                        label: ParameterLabel::Simple(param),
                        documentation: symbol_docs(doc, field).map(documentation),
                    })
                    .collect();
                let docs = symbol_comment(doc, symbol)
                    .map(|d| d.summary)
                    .filter(|s| !s.is_empty());
                vec![SignatureInformation {
                    label,
                    documentation: docs.map(documentation),
                    parameters: Some(parameters),
                    active_parameter: None,
                }]
            }
            Called::Builtin(builtin, name) => {
                let short = name.rsplit('.').next().unwrap_or(name);
                signature_forms(builtin.signature)
                    .into_iter()
                    .map(|form| SignatureInformation {
                        label: form.to_string(),
                        documentation: Some(documentation(builtin.description)),
                        parameters: Some(
                            parameter_labels(form, short)
                                .into_iter()
                                .map(|label| ParameterInformation {
                                    label: ParameterLabel::Simple(label),
                                    documentation: None,
                                })
                                .collect(),
                        ),
                        active_parameter: None,
                    })
                    .collect()
            }
        }
    }
}

/// Returns the comment above `symbol`'s definition, read as documentation.
fn symbol_comment(doc: &Document, symbol: &Symbol) -> Option<Docs> {
    let text = &doc.sources.file(symbol.span.file).source;
    docs(text, symbol)
}

/// Returns the top-level symbol of kind `kind` named `name`.
fn top_level<'a>(analysis: &'a Analysis, name: &str, kind: StoneSymbolKind) -> Option<&'a Symbol> {
    analysis
        .symbols
        .iter()
        .find(|s| s.kind == kind && s.scope.is_none() && s.name == name)
}

/// Returns as many `)` as the line has `(` open before the call at token `name`, which close the
/// line once the call is cut off, as `print(p` needs one.
fn unclosed(doc: &Document, name: usize, dot: Pos) -> String {
    let mut open: i32 = 0;
    for token in doc.tokens[..name]
        .iter()
        .filter(|t| t.span.start.line == dot.line && t.span.end <= dot)
    {
        match token.r#type {
            TokenType::LParen => open += 1,
            TokenType::RParen => open -= 1,
            _ => {}
        }
    }
    ")".repeat(open.max(0) as usize)
}

/// Splits the parameters out of a signature such as `fn scale(factor: int, values: list[int])`,
/// `fn first[T](xs: list[T]) -> T`, or `list[T].insert(index: int, value: T)`: what is written
/// between the parentheses after `name` (and any type parameters), split at its commas.
fn parameter_labels(label: &str, name: &str) -> Vec<String> {
    let starts = label.match_indices(name).map(|(i, _)| i + name.len());
    let Some(open) = starts
        .filter_map(|after| {
            let rest = &label[after..];
            let mut depth = 0;
            for (i, c) in rest.char_indices() {
                match c {
                    '[' => depth += 1,
                    ']' => depth -= 1,
                    '(' if depth == 0 => return Some(after + i),
                    _ if depth == 0 => return None,
                    _ => {}
                }
            }
            None
        })
        .next()
    else {
        return vec![];
    };
    let mut params = vec![];
    let mut depth = 0;
    let mut start = open + 1;
    for (i, c) in label[open..].char_indices().skip(1) {
        let at = open + i;
        match c {
            '(' | '[' => depth += 1,
            ')' if depth == 0 => {
                let last = label[start..at].trim();
                if !last.is_empty() {
                    params.push(last.to_string());
                }
                break;
            }
            ')' | ']' => depth -= 1,
            ',' if depth == 0 => {
                params.push(label[start..at].trim().to_string());
                start = at + 1;
            }
            _ => {}
        }
    }
    params
}
