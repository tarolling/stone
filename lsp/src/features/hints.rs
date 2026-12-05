//! Inlay hints: the types stone infers, and the names of the parameters arguments go to, shown in
//! the code where nothing is written.

use super::*;
use lsp_types::{InlayHint, InlayHintKind, InlayHintLabel, InlayHintTooltip};

/// Which kinds of inlay hints to show, all of them by default.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct HintOptions {
    /// The type of a variable where it is first assigned, as `: list[int]` after `xs` in
    /// `xs = []`.
    pub variable_types: bool,
    /// The type of a lambda's parameter written without one, as `: int` after `x` in `|x| x * 2`.
    pub lambda_parameter_types: bool,
    /// The type a lambda returns, as `-> int` after the bars of `|x| x * 2`.
    pub lambda_return_types: bool,
    /// The name of the parameter an argument goes to, as `factor:` before `2` in `scale(2, xs)`.
    pub parameter_names: bool,
}

impl Default for HintOptions {
    fn default() -> Self {
        HintOptions {
            variable_types: true,
            lambda_parameter_types: true,
            lambda_return_types: true,
            parameter_names: true,
        }
    }
}

impl HintOptions {
    /// Reads the options from the `inlayHints` object of the extension's settings, such as
    /// `{"variableTypes": false}`, keeping `self`'s value for any it does not give.
    pub fn updated(self, settings: &serde_json::Value) -> Self {
        let flag =
            |key: &str, old: bool| settings.get(key).and_then(|v| v.as_bool()).unwrap_or(old);
        HintOptions {
            variable_types: flag("variableTypes", self.variable_types),
            lambda_parameter_types: flag("lambdaParameterTypes", self.lambda_parameter_types),
            lambda_return_types: flag("lambdaReturnTypes", self.lambda_return_types),
            parameter_names: flag("parameterNames", self.parameter_names),
        }
    }
}

/// A type longer than this many characters is cut short in a hint, with the whole type in its
/// tooltip.
const LONGEST_TYPE: usize = 40;

/// Returns the inlay hints of the document within `range` that `options` asks for, in order of
/// position.
///
/// For example, in `xs = []` followed by `xs.append(1)`, `xs` gets `: list[int]`; in
/// `scale(2, xs)`, `2` gets `factor:` if `scale`'s first parameter is `factor`; and `|x| x * 2`
/// passed where an `fn(int) -> int` goes gets `: int` after `x` and `-> int` after its bars.
pub fn inlay_hints(doc: &Document, range: Range, options: &HintOptions) -> Vec<InlayHint> {
    let hints = Hints {
        doc,
        references: doc
            .analysis
            .references
            .iter()
            .filter(|r| r.span.file == doc.file)
            .map(|r| (r.span, r.symbol))
            .collect(),
    };
    let mut found = vec![];
    if options.variable_types {
        hints.variables(&mut found);
    }
    if options.lambda_parameter_types || options.lambda_return_types {
        hints.lambdas(options, &mut found);
    }
    if options.parameter_names {
        hints.parameter_names(&mut found);
    }
    found.retain(|hint| range.start <= hint.position && hint.position < range.end);
    found.sort_by_key(|hint| (hint.position.line, hint.position.character));
    found
}

/// What finding hints needs besides the document: the symbol each name in its file refers to.
struct Hints<'a> {
    doc: &'a Document,
    references: HashMap<Span, usize>,
}

impl Hints<'_> {
    /// Gives each variable its type where it is first assigned, unless the value assigned names
    /// its type already, as a literal, a struct, a conversion, or a variant does.
    fn variables(&self, found: &mut Vec<InlayHint>) {
        let doc = self.doc;
        let variables = doc.analysis.symbols.iter().filter(|s| {
            matches!(s.kind, StoneSymbolKind::Local | StoneSymbolKind::Global)
                && s.span.file == doc.file
                && !s.name.starts_with('_')
                && s.span.start != s.span.end
        });
        for symbol in variables {
            let Some(next) = self.token_after(symbol.span) else {
                continue;
            };
            if matches!(doc.tokens[next].r#type, TokenType::Operator("="))
                && self.names_its_type(next + 1)
            {
                continue;
            }
            found.push(self.type_hint(doc.index.position(symbol.span.end), ": ", &symbol.ty));
        }
    }

    /// Returns whether the value starting at token `start`, the rest of its line, shows its own
    /// type: a literal (perhaps negated), a struct built or converted to, a variant, or a
    /// conversion to a builtin type, such as `int(s)`.
    fn names_its_type(&self, start: usize) -> bool {
        let tokens = &self.doc.tokens;
        let end = (start..tokens.len())
            .find(|&i| matches!(tokens[i].r#type, TokenType::Newline | TokenType::Eof))
            .unwrap_or(tokens.len());
        let mut value: Vec<&Token> = tokens[start..end].iter().collect();
        if value
            .first()
            .is_some_and(|t| t.r#type == TokenType::Operator("-"))
        {
            value.remove(0);
        }
        let literal = |t: &Token| {
            matches!(
                t.r#type,
                TokenType::Number(_)
                    | TokenType::Float(_)
                    | TokenType::String(_)
                    | TokenType::Bytes(_)
                    | TokenType::Keyword("true" | "false")
            )
        };
        if let [only] = value[..]
            && literal(only)
        {
            return true;
        }
        // a dotted name, perhaps called, with the call ending the line
        let mut i = 0;
        let mut last = None;
        while let Some(TokenType::Name(name)) = value.get(i).map(|t| &t.r#type) {
            last = Some((name, value[i].span, i == 0));
            i += 1;
            if value.get(i).map(|t| &t.r#type) != Some(&TokenType::Dot) {
                break;
            }
            i += 1;
        }
        let Some((name, span, alone)) = last else {
            return false;
        };
        let rest = &value[i..];
        let called = rest.first().map(|t| &t.r#type) == Some(&TokenType::LParen)
            && closing(&self.doc.tokens, start + i) == Some(start + value.len() - 1);
        if !(rest.is_empty() || called) {
            return false;
        }
        if alone && called && TYPE_DOCS.iter().any(|ty| ty.name == name.as_str()) {
            return true;
        }
        self.references.get(&span).is_some_and(|&symbol| {
            matches!(
                self.doc.analysis.symbols[symbol].kind,
                StoneSymbolKind::Struct | StoneSymbolKind::Variant
            )
        })
    }

    /// Gives each lambda's parameters written without a type their types, and its bars the type
    /// it returns.
    fn lambdas(&self, options: &HintOptions, found: &mut Vec<InlayHint>) {
        let doc = self.doc;
        let tokens = &doc.tokens;
        for (open, token) in tokens.iter().enumerate() {
            if token.r#type != TokenType::VBar {
                continue;
            }
            // a lambda is an expression that starts at its bar; a `|` between values starts none
            let Some(Type::Function { params, ret }) = doc
                .analysis
                .types
                .iter()
                .filter(|(span, ty)| {
                    span.file == doc.file
                        && span.start == token.span.start
                        && matches!(ty, Type::Function { .. })
                })
                .min_by_key(|(span, _)| span.end)
                .map(|(_, ty)| ty)
            else {
                continue;
            };
            let Some(close) = (open + 1..tokens.len())
                .find(|&i| matches!(tokens[i].r#type, TokenType::VBar | TokenType::Newline))
                .filter(|&i| tokens[i].r#type == TokenType::VBar)
            else {
                continue;
            };
            if options.lambda_parameter_types {
                let names = arguments(tokens, open + 1, close);
                for (param, ty) in names.iter().zip(params) {
                    let [name] = tokens[param.clone()].iter().take(2).collect::<Vec<_>>()[..]
                    else {
                        // written with its type
                        continue;
                    };
                    if matches!(name.r#type, TokenType::Name(_)) {
                        found.push(self.type_hint(doc.index.position(name.span.end), ": ", ty));
                    }
                }
            }
            if options.lambda_return_types && **ret != Type::Unit {
                let mut hint =
                    self.type_hint(doc.index.position(tokens[close].span.end), "-> ", ret);
                hint.padding_left = Some(true);
                found.push(hint);
            }
        }
    }

    /// Names the parameter each argument of a call of a function or method goes to, unless the
    /// argument says it already: a variable or field of the parameter's name, or a lambda passed
    /// as a function's only argument.
    fn parameter_names(&self, found: &mut Vec<InlayHint>) {
        let doc = self.doc;
        let analysis = &doc.analysis;
        for (&span, &index) in &self.references {
            let symbol = &analysis.symbols[index];
            let function = match symbol.kind {
                StoneSymbolKind::Function => symbol.name.clone(),
                StoneSymbolKind::Method => analysis.method_function(index),
                _ => continue,
            };
            if span == symbol.span || is_lambda(&function) {
                continue;
            }
            let Some(open) = self.token_after(span) else {
                continue;
            };
            if doc.tokens[open].r#type != TokenType::LParen {
                continue;
            }
            let Some(close) = closing(&doc.tokens, open) else {
                continue;
            };
            let mut names: Vec<&str> = analysis
                .symbols
                .iter()
                .filter(|s| {
                    s.kind == StoneSymbolKind::Parameter && s.scope.as_deref() == Some(&function)
                })
                .map(|s| s.name.as_str())
                .collect();
            if names.first() == Some(&"self") {
                names.remove(0);
            }
            let args = arguments(&doc.tokens, open + 1, close);
            let only = names.len() == 1;
            for (arg, name) in args.iter().zip(&names) {
                let arg = &doc.tokens[arg.clone()];
                let says_it = match arg {
                    [] => true,
                    // a named value, which only a struct takes
                    [_, eq, ..] if eq.r#type == TokenType::Operator("=") => true,
                    [first, ..] if first.r#type == TokenType::VBar => only,
                    [.., before, last] if before.r#type == TokenType::Dot => is_named(last, name),
                    [last] => is_named(last, name),
                    _ => false,
                };
                if says_it {
                    continue;
                }
                found.push(InlayHint {
                    position: doc.index.position(arg[0].span.start),
                    label: InlayHintLabel::String(format!("{name}:")),
                    kind: Some(InlayHintKind::PARAMETER),
                    text_edits: None,
                    tooltip: None,
                    padding_left: None,
                    padding_right: Some(true),
                    data: None,
                });
            }
        }
    }

    /// Returns the index of the token right after the one at `span`, if a token starts there.
    fn token_after(&self, span: Span) -> Option<usize> {
        let tokens = &self.doc.tokens;
        let at = tokens
            .binary_search_by_key(&span.start, |t| t.span.start)
            .ok()?;
        (at + 1 < tokens.len()).then_some(at + 1)
    }

    /// Makes a hint of `ty` at `position`, after `prefix`, cutting a long type short.
    fn type_hint(&self, position: Position, prefix: &str, ty: &Type) -> InlayHint {
        let text = self.doc.shown(&ty.to_string());
        let (label, tooltip) = match text.chars().count() > LONGEST_TYPE {
            true => {
                let short: String = text.chars().take(LONGEST_TYPE - 3).collect();
                (
                    format!("{prefix}{short}..."),
                    Some(InlayHintTooltip::String(text)),
                )
            }
            false => (format!("{prefix}{text}"), None),
        };
        InlayHint {
            position,
            label: InlayHintLabel::String(label),
            kind: Some(InlayHintKind::TYPE),
            text_edits: None,
            tooltip,
            padding_left: None,
            padding_right: None,
            data: None,
        }
    }
}

/// Returns whether `token` is the name `name`.
fn is_named(token: &Token, name: &str) -> bool {
    matches!(&token.r#type, TokenType::Name(n) if n == name)
}

/// Returns the index of the `)`, `]`, or `}` that closes the bracket at `open`, on its line.
fn closing(tokens: &[Token], open: usize) -> Option<usize> {
    let mut depth = 0;
    for (i, token) in tokens.iter().enumerate().skip(open) {
        match token.r#type {
            TokenType::LParen | TokenType::LBracket | TokenType::LBrace => depth += 1,
            TokenType::RParen | TokenType::RBracket | TokenType::RBrace => {
                depth -= 1;
                if depth == 0 {
                    return Some(i);
                }
            }
            TokenType::Newline | TokenType::Eof => return None,
            _ => {}
        }
    }
    None
}

/// Splits the tokens from `start` up to `end` into the values separated by commas outside
/// brackets, strings' values, and a lambda's parameters, as the arguments of a call or the
/// parameters of a lambda are, giving each value's range of token indexes.
fn arguments(tokens: &[Token], start: usize, end: usize) -> Vec<std::ops::Range<usize>> {
    let mut values = vec![];
    let mut first = start;
    let mut depth = 0;
    // inside a lambda's parameters, whose commas separate nothing here
    let mut in_bars = false;
    for (i, token) in tokens.iter().enumerate().take(end).skip(start) {
        match token.r#type {
            TokenType::LParen
            | TokenType::LBracket
            | TokenType::LBrace
            | TokenType::StringStart(_) => depth += 1,
            TokenType::RParen
            | TokenType::RBracket
            | TokenType::RBrace
            | TokenType::StringEnd(_) => depth -= 1,
            TokenType::VBar if depth == 0 && (in_bars || i == first) => in_bars = !in_bars,
            TokenType::Comma if depth == 0 && !in_bars => {
                values.push(first..i);
                first = i + 1;
            }
            _ => {}
        }
    }
    if first < end || !values.is_empty() {
        values.push(first..end);
    }
    values
}
