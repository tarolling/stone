//! The language features, each a function from a [`Document`] and a position to an LSP result.
//!
//! The work is done by [`stone::driver::analyze_linked`] over the whole program a document
//! belongs to. These functions only find what is at a position and convert it to LSP types, so
//! they are tested without running a server.

use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};

use lsp_types::{
    CodeAction, CodeActionKind, CodeActionOrCommand, CodeDescription, CompletionItem,
    CompletionItemKind, Diagnostic, DiagnosticRelatedInformation, DiagnosticSeverity,
    DiagnosticTag, DocumentSymbol, Documentation, Hover, HoverContents, Location, MarkupContent,
    MarkupKind, NumberOrString, Position, PrepareRenameResponse, Range, SymbolKind, TextEdit, Uri,
    WorkspaceEdit,
};
use stone::ast::{is_lambda, is_test};
use stone::checker::{
    Analysis, DISPLAY, ORD, Symbol, SymbolKind as StoneSymbolKind, Type, prints_bare,
    struct_display,
};
use stone::diagnostic::Severity;
use stone::lexer::Lexer;
use stone::package::LIB;
use stone::project::{
    DEFAULT_ENTRY, Import, Linked, MapSources, PackageInfo, SourceFile, SourceMap, Sources, Target,
    link, link_in, shown_names,
};
use stone::span::{FileId, Pos, Span};
use stone::stdlib::{
    BUILTIN_DOCS, BUILTINS, BuiltinDoc, METHOD_DOCS, METHODS, MODULES, ORD_METHODS, PRELUDE,
    PRELUDE_VARIANTS, SOURCE_MODULES, TYPE_DOCS, builtin_doc, builtins_reference, is_reserved,
    method_doc, source_module, type_doc,
};
use stone::token::{RESERVED_KEYWORDS, Token, TokenType};

use crate::line_index::{Encoding, LineIndex};
use crate::uri::file_uri;

mod hints;
mod signature;
pub use hints::{HintOptions, inlay_hints};
pub use signature::signature_help;

#[cfg(test)]
mod tests;

/// An open document and everything the checker learned about the program it belongs to.
pub struct Document {
    pub text: String,
    pub analysis: Analysis,
    /// A warning for each thing the program defines and never uses, which `stone check` reports
    /// too.
    pub unused: Vec<stone::diagnostic::Diagnostic>,
    pub index: LineIndex,
    /// The document's file in its program.
    pub file: FileId,
    /// Every file of the program.
    pub sources: SourceMap,
    /// Every name the program's files bind with `use`.
    pub imports: Vec<Import>,
    /// The linked names of the program's `pub` functions, such as `util.twice`.
    pub public: HashSet<String>,
    /// The directory module paths start from.
    pub root: PathBuf,
    /// An error at each `use` of a package that could not be read, saying why.
    unavailable: Vec<stone::diagnostic::Diagnostic>,
    /// The program, then every package it uses.
    packages: Vec<PackageInfo>,
    /// The package each file belongs to, by index into `packages`.
    file_packages: Vec<usize>,
    /// Where downloaded packages are kept, whose files are never changed.
    store: Option<PathBuf>,
    /// The document's tokens, which tell the text of its strings from code.
    tokens: Vec<Token>,
    encoding: Encoding,
}

impl Document {
    /// Analyzes `text` on its own, as a program of one file, keeping the result for answering
    /// requests until the text changes.
    pub fn new(text: String, encoding: Encoding) -> Self {
        let linked = link(Path::new(DEFAULT_ENTRY), &text, &MapSources::default());
        Self::from_linked(linked, FileId(0), None, encoding)
    }

    /// Analyzes the file at `path` as part of its program, reading every file from `sources`, or
    /// returns `None` if there is no file at `path`.
    ///
    /// The program's root is the nearest directory, the file's own or one above it, that holds a
    /// `main.stn` or a package's `stone.toml`, and its entry file is that `main.stn` or, for a
    /// library, its `lib.stn`. If that program does not use the file yet, the file is checked as
    /// an entry file of its own, from the program's root if it is in a directory under it.
    pub fn in_program(path: &Path, sources: &dyn Sources, encoding: Encoding) -> Option<Self> {
        let text = sources.read(path)?;
        let linked = program_of(path, &text, sources);
        let file = linked.sources.find(path).unwrap_or(FileId(0));
        Some(Self::from_linked(linked, file, sources.store(), encoding))
    }

    /// Analyzes `text`, a file the server wrote beside the builtins reference, as what it is: the
    /// prelude, or a module written in stone, linked into a program that uses it. Returns `None`
    /// if `text` is no longer the source stone embeds, which is then checked like any file.
    ///
    /// For example, the prelude's `enum option[T]:` names a variant `none`, which no other file
    /// may, so it has no errors only when analyzed as the prelude.
    pub fn builtin(written: Written, text: &str, encoding: Encoding) -> Option<Self> {
        let (source, entry, required) = match written {
            Written::Prelude => (PRELUDE, String::new(), None),
            // a program cannot use an internal module, so it is linked as required
            Written::Module(module) => match stone::stdlib::is_internal_module(module) {
                true => (source_module(module)?, String::new(), Some(module)),
                false => (source_module(module)?, format!("use {module}\n"), None),
            },
        };
        if text != source {
            return None;
        }
        let linked = stone::project::link_with(
            Path::new(DEFAULT_ENTRY),
            &entry,
            &MapSources::default(),
            required.as_slice(),
        );
        let file = match written {
            Written::Prelude => FileId::PRELUDE,
            Written::Module(module) => {
                linked
                    .sources
                    .files()
                    .find(|(_, file)| file.module == module && file.is_builtin())?
                    .0
            }
        };
        Some(Self::from_linked(linked, file, None, encoding))
    }

    fn from_linked(
        linked: Linked,
        file: FileId,
        store: Option<PathBuf>,
        encoding: Encoding,
    ) -> Self {
        let mut analysis = stone::driver::analyze_linked(&linked);
        let found = std::mem::take(&mut analysis.diagnostics);
        analysis.diagnostics = stone::lint::apply(found, &linked.lints, &linked.sources);
        let unused = stone::unused::find(&linked, &analysis);
        let unused = stone::lint::apply(unused, &linked.lints, &linked.sources);
        let text = linked.sources.file(file).source.clone();
        let index = LineIndex::new(&text, encoding);
        let (tokens, _) = Lexer::with_file(&text, file).lex_recovering();
        Document {
            tokens,
            text,
            analysis,
            unused,
            index,
            file,
            sources: linked.sources,
            imports: linked.imports,
            public: linked.public,
            root: linked.root,
            unavailable: linked.unavailable,
            packages: linked.packages,
            file_packages: linked.file_packages,
            store,
            encoding,
        }
    }

    /// Returns `text` with the linked names of packages' modules written as the program's files
    /// write them, as `geo.shapes.area` for `geo.1.shapes.area`.
    /// Writes the linked names in `text` as the program writes them, such as `geo.shapes.area`
    /// for `geo.1.shapes.area`.
    pub fn shown(&self, text: &str) -> String {
        shown_names(text, &self.packages)
    }

    /// Returns the problems in the document's own file, in order, each with whether it is about
    /// a name that is never used, which an editor fades.
    ///
    /// These are the checker's errors and warnings, an error at each `use` of a package that
    /// cannot be read, and the unused names `stone check` warns about.
    pub fn problems(&self) -> Vec<(&stone::diagnostic::Diagnostic, bool)> {
        let found = self.analysis.diagnostics.iter().map(|d| (d, false));
        // the program's errors say once, in the manifest, why a package cannot be used, and an
        // editor shows it at each `use` of it too
        let unavailable = self.unavailable.iter().map(|d| (d, false));
        let unused = self.unused.iter().map(|d| (d, true));
        let mut problems: Vec<_> = found
            .chain(unavailable)
            .chain(unused)
            .filter(|(d, _)| d.span.file == self.file)
            .collect();
        problems.sort_by_key(|(d, _)| d.span.start);
        problems
    }

    /// Returns the package `file` belongs to: its index in `packages`.
    fn package_of(&self, file: FileId) -> usize {
        self.file_packages
            .get(file.0 as usize)
            .copied()
            .unwrap_or(0)
    }

    /// Returns the name of the package whose code `file` is, if it is not the program's own to
    /// change: a package the program depends on, or a program in the store, which is a
    /// downloaded package opened on its own.
    fn package_owning(&self, file: FileId) -> Option<String> {
        let source = self.sources.file(file);
        if let Some(package) = &source.package {
            return Some(package.clone());
        }
        let stored = self
            .store
            .as_ref()
            .is_some_and(|store| source.path.starts_with(store));
        stored.then(|| self.packages[self.package_of(file)].name.clone())
    }

    /// Returns the symbol whose name is at `position`, with the span of that appearance.
    fn symbol_at(&self, position: Position) -> Option<(usize, Span)> {
        let reference = self
            .analysis
            .reference_at(self.file, self.index.pos(position))?;
        Some((reference.symbol, reference.span))
    }

    /// Returns the `use` of this document whose last name is at `position`.
    fn import_at(&self, position: Position) -> Option<&Import> {
        let pos = self.index.pos(position);
        self.imports
            .iter()
            .find(|i| i.span.file == self.file && i.span.contains(pos))
    }

    /// Returns where `span` is, given that this document is at `uri`.
    /// The prelude is not in any program's files, so a span in it has no location here; see
    /// [`Builtins::prelude_location`].
    fn location(&self, span: Span, uri: &Uri) -> Option<Location> {
        // which may be the prelude itself, opened from where the server writes it
        if span.file == self.file {
            return Some(Location::new(uri.clone(), self.index.range(span)));
        }
        if span.file == FileId::PRELUDE || self.sources.file(span.file).is_builtin() {
            return None;
        }
        let file = self.sources.file(span.file);
        let index = LineIndex::new(&file.source, self.encoding);
        Some(Location::new(file_uri(&file.path)?, index.range(span)))
    }

    /// Returns the name a symbol has in its own file, which for a module's function leaves out
    /// the module, such as `twice` for `util.twice`.
    fn local_name<'a>(&self, symbol: &'a Symbol) -> &'a str {
        let module = &self.sources.file(symbol.span.file).module;
        if module.is_empty() || symbol.scope.is_some() {
            return &symbol.name;
        }
        symbol
            .name
            .strip_prefix(module.as_str())
            .and_then(|rest| rest.strip_prefix('.'))
            .unwrap_or(&symbol.name)
    }

    /// Returns the text `span` covers, if it is on one line.
    fn text_at(&self, span: Span) -> Option<String> {
        let line = self
            .sources
            .file(span.file)
            .source
            .lines()
            .nth(span.start.line.checked_sub(1)?)?;
        (span.start.line == span.end.line).then(|| {
            line.chars()
                .skip(span.start.col - 1)
                .take(span.end.col - span.start.col)
                .collect()
        })
    }

    /// Returns the symbol of the function with this linked name, such as `util.twice`, which a
    /// lambda's function has none of, since it is only an expression.
    fn function(&self, name: &str) -> Option<&Symbol> {
        self.analysis
            .symbols
            .iter()
            .filter(|s| !is_lambda(&s.name))
            .find(|s| s.kind == StoneSymbolKind::Function && s.name == name)
    }

    /// Returns whether `pos` is in code, rather than in the text of a string or in a comment.
    ///
    /// For example, in `x = "a{b}c" // d`, `b` is code, but `a`, `c`, and `d` are not. A position
    /// right before a string's quote or right before the `}` that ends one of its values is still
    /// code, so a name being typed there is completed.
    fn in_code(&self, pos: Pos) -> bool {
        let in_text = |pos: Pos| {
            self.tokens.iter().any(|token| {
                matches!(
                    token.r#type,
                    TokenType::String(_)
                        | TokenType::StringStart(_)
                        | TokenType::StringMiddle(_)
                        | TokenType::StringEnd(_)
                        | TokenType::FormatSpec(_)
                        | TokenType::Bytes(_)
                ) && token.span.start < pos
                    && pos < token.span.end
            })
        };
        if in_text(pos) {
            return false;
        }
        // a comment starts at the first `//` outside a string's text
        let Some(line) = self.text.lines().nth(pos.line - 1) else {
            return true;
        };
        let chars: Vec<char> = line.chars().collect();
        let comment = (1..chars.len())
            .find(|&i| chars[i - 1] == '/' && chars[i] == '/' && !in_text(Pos::new(pos.line, i)));
        comment.is_none_or(|col| pos.col <= col)
    }

    /// Returns the builtin module this document binds to `name`, such as `os` for `system` after
    /// `use os as system`.
    fn builtin_module(&self, name: &str) -> Option<&str> {
        self.imports.iter().find_map(|i| match &i.target {
            Target::BuiltinModule(module) if i.span.file == self.file && i.name == name => {
                Some(module.as_str())
            }
            _ => None,
        })
    }
}

/// Links the program the file at `path` belongs to. See [`Document::in_program`].
fn program_of(path: &Path, text: &str, sources: &dyn Sources) -> Linked {
    let dir = path.parent().unwrap_or(Path::new(""));
    let Some(root) = stone::driver::program_root(path, sources) else {
        return link(path, text, sources);
    };
    let root = root.as_path();
    let lib = format!("{LIB}.stn");
    let entry = [DEFAULT_ENTRY, lib.as_str()]
        .into_iter()
        .map(|name| root.join(name))
        .find(|entry| sources.read(entry).is_some());
    if let Some(entry) = entry {
        if entry == path {
            return link(path, text, sources);
        }
        let linked = link(&entry, &sources.read(&entry).unwrap_or_default(), sources);
        if linked.sources.find(path).is_some() {
            return linked;
        }
    }
    // not used by the program yet
    if dir == root {
        link(path, text, sources)
    } else {
        link_in(root, path, text, sources)
    }
}

/// Returns the document's problems as LSP diagnostics.
pub fn diagnostics(doc: &Document) -> Vec<Diagnostic> {
    doc.problems()
        .into_iter()
        .map(|(d, unused)| lsp_diagnostic(doc, &doc.index, d, unused))
        .collect()
}

/// Returns the diagnostics of each `stone.toml` and `stone.lock` of the program `doc` belongs
/// to, by the file's URI. A file with none is included too, so an editor clears what it showed
/// before.
pub fn package_diagnostics(doc: &Document) -> Vec<(Uri, Vec<Diagnostic>)> {
    doc.sources
        .files()
        .filter(|(_, file)| file.is_package_file())
        .filter_map(|(id, file)| {
            let index = LineIndex::new(&file.source, doc.encoding);
            let found = doc
                .analysis
                .diagnostics
                .iter()
                .filter(|d| d.span.file == id)
                .map(|d| lsp_diagnostic(doc, &index, d, false))
                .collect();
            Some((file_uri(&file.path)?, found))
        })
        .collect()
}

/// Converts a diagnostic of a file whose lines `index` knows to the protocol's, tagged as
/// `unused` code if it is one.
fn lsp_diagnostic(
    doc: &Document,
    index: &LineIndex,
    d: &stone::diagnostic::Diagnostic,
    unused: bool,
) -> Diagnostic {
    let d = d.map_texts(|text| doc.shown(text));
    let related: Vec<DiagnosticRelatedInformation> = d
        .labels()
        .iter()
        .filter_map(|label| {
            Some(DiagnosticRelatedInformation {
                location: span_location(doc, label.span)?,
                message: label.text.clone(),
            })
        })
        .collect();
    // an editor shows the message alone, so the notes and help go after it
    let mut message = d.message.clone();
    for note in d.notes() {
        message.push_str(&format!("\nnote: {note}"));
    }
    for help in d.help() {
        message.push_str(&format!("\nhelp: {}", help.text));
    }
    Diagnostic {
        range: index.range(d.span),
        severity: Some(match d.severity {
            Severity::Error => DiagnosticSeverity::ERROR,
            Severity::Warning => DiagnosticSeverity::WARNING,
        }),
        code: d
            .code()
            .map(|code| NumberOrString::String(code.to_string())),
        code_description: d
            .code()
            .and_then(|code| stone::explain::docs_url(code).parse().ok())
            .map(|href| CodeDescription { href }),
        source: Some("stone".to_string()),
        message,
        related_information: (!related.is_empty()).then_some(related),
        tags: unused.then(|| vec![DiagnosticTag::UNNECESSARY]),
        ..Diagnostic::default()
    }
}

/// Returns where `span` is, in any file of `doc`'s program that is on disk, or `None` for the
/// prelude, a builtin module, or a file without a path an editor can open.
fn span_location(doc: &Document, span: Span) -> Option<Location> {
    let own = file_uri(&doc.sources.file(doc.file).path)?;
    doc.location(span, &own)
}

/// Returns the quick fixes for the problems of `doc` that `range` touches: each suggestion of
/// their help, as an edit of the file it changes.
///
/// For example, at a parameter written without a type, the fix writes the type its calls give it.
pub fn code_actions(doc: &Document, range: Range) -> Vec<CodeActionOrCommand> {
    let mut actions = vec![];
    for (d, unused) in doc.problems() {
        let at = doc.index.range(d.span);
        if at.end < range.start || range.end < at.start {
            continue;
        }
        let shown = d.map_texts(|text| doc.shown(text));
        for help in shown.help() {
            let Some(suggestion) = &help.suggestion else {
                continue;
            };
            let Some(location) = span_location(doc, suggestion.span) else {
                continue;
            };
            let edit = TextEdit {
                range: location.range,
                new_text: suggestion.replacement.clone(),
            };
            actions.push(CodeActionOrCommand::CodeAction(CodeAction {
                title: help.text.clone(),
                kind: Some(CodeActionKind::QUICKFIX),
                diagnostics: Some(vec![lsp_diagnostic(doc, &doc.index, d, unused)]),
                edit: Some(WorkspaceEdit {
                    changes: Some(HashMap::from([(location.uri, vec![edit])])),
                    ..WorkspaceEdit::default()
                }),
                is_preferred: Some(true),
                ..CodeAction::default()
            }));
        }
    }
    actions
}

/// Describes a symbol the way stone would declare it, such as `fn add(a: int) -> int`,
/// `fn greet(name: str)`, or `(local) sum: int`.
fn signature(analysis: &Analysis, symbol: &Symbol) -> String {
    match (&symbol.kind, &symbol.ty) {
        (StoneSymbolKind::Function, Type::Function { params, ret }) => {
            function_signature(analysis, &symbol.name, &symbol.name, params, ret)
        }
        (StoneSymbolKind::Method, Type::Function { params, ret }) => {
            let owner = symbol.scope.as_deref().unwrap_or_default();
            let function = analysis.method_function(symbol_index(analysis, symbol));
            let shown = format!("{}.{}", struct_display(owner), symbol.name);
            function_signature(analysis, &function, &shown, params, ret)
        }
        (StoneSymbolKind::Enum, _) => {
            let variants: Vec<String> = analysis
                .symbols
                .iter()
                .filter(|s| {
                    s.kind == StoneSymbolKind::Variant && s.scope.as_deref() == Some(&symbol.name)
                })
                .map(|variant| format!("\n    {}", variant_signature(analysis, variant)))
                .collect();
            let params = type_params_of(analysis, &symbol.name, Some(symbol.span.file));
            format!("enum {}{params}{}", symbol.name, variants.concat())
        }
        (StoneSymbolKind::Variant, Type::Function { ret, .. }) => match &**ret {
            Type::Enum { name, .. } if prints_bare(name) => variant_signature(analysis, symbol),
            _ => format!("{ret}.{}", variant_signature(analysis, symbol)),
        },
        (StoneSymbolKind::Struct, _) => {
            let fields: Vec<String> = struct_fields(analysis, &symbol.name)
                .map(|field| format!("\n    {}: {}", field.name, field.ty))
                .collect();
            let params = type_params_of(analysis, &symbol.name, Some(symbol.span.file));
            format!("struct {}{params}{}", symbol.name, fields.concat())
        }
        (StoneSymbolKind::Field, ty) => {
            let owner = symbol.scope.as_deref().unwrap_or_default();
            format!("{owner}.{}: {ty}", symbol.name)
        }
        (StoneSymbolKind::Trait, _) => {
            let methods: Vec<String> = trait_methods(analysis, &symbol.name)
                .filter_map(|method| match &method.ty {
                    Type::Function { params, ret } => {
                        let function = format!("{}.{}", symbol.name, method.name);
                        let shown =
                            function_signature(analysis, &function, &method.name, params, ret);
                        Some(format!("\n    {shown}"))
                    }
                    _ => None,
                })
                .collect();
            let params = type_params_of(analysis, &symbol.name, Some(symbol.span.file));
            format!("trait {}{params}{}", symbol.name, methods.concat())
        }
        // a constant shows its value, which is what every read of it is
        (StoneSymbolKind::Constant, ty) => match analysis.constants.get(&symbol.name) {
            Some(value) => format!("const {}: {ty} = {value}", symbol.name),
            None => format!("const {}: {ty}", symbol.name),
        },
        (StoneSymbolKind::TypeParam, _) => {
            let index = analysis
                .symbols
                .iter()
                .position(|s| std::ptr::eq(s, symbol))
                .unwrap_or(usize::MAX);
            format!(
                "(type parameter) {}{}",
                symbol.name,
                bounds_of(analysis, index)
            )
        }
        (kind, ty) => {
            let kind = match kind {
                StoneSymbolKind::Parameter => "parameter",
                StoneSymbolKind::Local => "local",
                StoneSymbolKind::Global
                | StoneSymbolKind::Function
                | StoneSymbolKind::Enum
                | StoneSymbolKind::Variant
                | StoneSymbolKind::Struct
                | StoneSymbolKind::Field
                | StoneSymbolKind::Method
                | StoneSymbolKind::Trait
                | StoneSymbolKind::Constant
                | StoneSymbolKind::TypeParam => "global",
            };
            format!("({kind}) {}: {ty}", symbol.name)
        }
    }
}

/// Describes the function `function` as its definition declares it, named `shown`, such as
/// `fn add(a: int) -> int` or `fn first[T](xs: list[T]) -> T`, with a method's `self` without
/// its type, as in `fn Point.norm(self) -> float`.
fn function_signature(
    analysis: &Analysis,
    function: &str,
    shown: &str,
    params: &[Type],
    ret: &Type,
) -> String {
    let file = analysis.functions.get(function).map(|extent| extent.file);
    let type_params = type_params_of(analysis, function, file);
    signature_text(analysis, function, shown, params, ret, &type_params)
}

/// Writes the signature of `function`, named `shown`, with the parameter types `params`, the
/// return type `ret`, and `type_params` (such as `[T]`, or nothing) after its name.
fn signature_text(
    analysis: &Analysis,
    function: &str,
    shown: &str,
    params: &[Type],
    ret: &Type,
    type_params: &str,
) -> String {
    let names = analysis
        .symbols
        .iter()
        .filter(|s| s.kind == StoneSymbolKind::Parameter && s.scope.as_deref() == Some(function));
    let params: Vec<String> = names
        .zip(params)
        .enumerate()
        .map(|(i, (param, ty))| match param.name.as_str() {
            "self" if i == 0 => "self".to_string(),
            name => format!("{name}: {ty}"),
        })
        .collect();
    let returns = match ret {
        Type::Unit => String::new(),
        ret => format!(" -> {ret}"),
    };
    format!("fn {shown}{type_params}({}){returns}", params.join(", "))
}

/// Writes the type parameters of the generic function, struct, enum, or trait `owner`, defined
/// in `file` if that is known, as its definition does, such as `[A, B]`, or nothing if it is not
/// generic. The file tells a function from a prelude trait of the same name, as `fn add` is
/// from the trait `add[R]`.
fn type_params_of(analysis: &Analysis, owner: &str, file: Option<FileId>) -> String {
    let names: Vec<String> = analysis
        .symbols
        .iter()
        .enumerate()
        .filter(|(_, s)| {
            s.kind == StoneSymbolKind::TypeParam
                && s.scope.as_deref() == Some(owner)
                && file.is_none_or(|file| s.span.file == file)
        })
        .map(|(i, s)| format!("{}{}", s.name, bounds_of(analysis, i)))
        .collect();
    match names.is_empty() {
        true => String::new(),
        false => format!("[{}]", names.join(", ")),
    }
}

/// Writes the bounds of the type parameter whose symbol is at index `symbol` as its definition
/// does, such as `: Shape + Named`, or nothing if it has none.
fn bounds_of(analysis: &Analysis, symbol: usize) -> String {
    match analysis.bounds.get(&symbol) {
        Some(bounds) => {
            let shown: Vec<&str> = bounds.iter().map(|b| struct_display(b)).collect();
            format!(": {}", shown.join(" + "))
        }
        None => String::new(),
    }
}

/// Returns the methods of the trait with the linked name `name`, in order.
fn trait_methods<'a>(analysis: &'a Analysis, name: &'a str) -> impl Iterator<Item = &'a Symbol> {
    analysis
        .symbols
        .iter()
        .filter(move |s| s.kind == StoneSymbolKind::Method && s.scope.as_deref() == Some(name))
}

/// Returns the methods a value of the type parameter `param` has at `pos`: those of the traits
/// that bound it in the function `pos` is inside, or of the trait whose default method that is,
/// for `Self`.
fn bound_methods<'a>(
    doc: &'a Document,
    pos: stone::span::Pos,
    param: &str,
) -> impl Iterator<Item = &'a Symbol> {
    let analysis = &doc.analysis;
    let function = analysis
        .functions
        .iter()
        .find(|(_, span)| span.file == doc.file && span.contains(pos))
        .map(|(name, _)| name.as_str());
    let mut traits: Vec<&str> = vec![];
    if let Some(function) = function {
        if param == "Self"
            && let Some((owner, _)) = function.rsplit_once('.')
            && is_trait(analysis, owner)
        {
            traits.push(owner);
        }
        if let Some((i, _)) = analysis.symbols.iter().enumerate().find(|(_, s)| {
            s.kind == StoneSymbolKind::TypeParam
                && s.name == param
                && s.scope.as_deref() == Some(function)
                && s.span.file == doc.file
        }) {
            traits.extend(
                analysis
                    .bounds
                    .get(&i)
                    .into_iter()
                    .flatten()
                    .map(String::as_str),
            );
        }
    }
    traits
        .into_iter()
        .flat_map(move |trait_| trait_methods(analysis, trait_))
}

/// Returns whether the program defines a trait with the linked name `name`.
fn is_trait(analysis: &Analysis, name: &str) -> bool {
    analysis
        .symbols
        .iter()
        .any(|s| s.kind == StoneSymbolKind::Trait && s.name == name)
}

/// Writes a variant as its enum declares it, such as `Rect(float, float)` or `Empty`.
fn variant_signature(analysis: &Analysis, variant: &Symbol) -> String {
    match &variant.ty {
        Type::Function { params, .. } if !params.is_empty() => {
            let owner = format!(
                "{}.{}",
                variant.scope.as_deref().unwrap_or_default(),
                variant.name
            );
            let names: Vec<&str> = analysis
                .symbols
                .iter()
                .filter(|s| s.kind == StoneSymbolKind::Field && s.scope.as_deref() == Some(&owner))
                .map(|s| s.name.as_str())
                .collect();
            let params: Vec<String> = params
                .iter()
                .enumerate()
                .map(|(i, ty)| match names.get(i) {
                    Some(name) if names.len() == params.len() => format!("{name}: {ty}"),
                    _ => ty.to_string(),
                })
                .collect();
            format!("{}({})", variant.name, params.join(", "))
        }
        _ => variant.name.clone(),
    }
}

/// The documentation a `//` comment directly above a definition gives: its text, and an entry for
/// each parameter it documents with a line that starts with the parameter's name in backticks and
/// a colon.
///
/// For example, `// halves n\n// `n`: the number to halve` documents a function with the summary
/// `halves n` and the parameter `n` as `the number to halve`. A parameter's entry goes on through
/// the indented lines after it.
#[derive(Debug, Default, PartialEq)]
struct Docs {
    summary: String,
    params: Vec<(String, String)>,
}

impl Docs {
    /// Reads the comment lines `lines`, without their `//` and the space after it.
    fn parse(lines: &[&str]) -> Self {
        let mut summary: Vec<&str> = vec![];
        let mut params: Vec<(String, String)> = vec![];
        // whether the line before belongs to a parameter's entry, which an indented line continues
        let mut in_param = false;
        for line in lines {
            if let Some((name, text)) = parameter_line(line) {
                params.push((name.to_string(), text.trim().to_string()));
                in_param = true;
            } else if in_param && line.starts_with(char::is_whitespace) && !line.trim().is_empty() {
                let entry = &mut params.last_mut().expect("an entry is open").1;
                if !entry.is_empty() {
                    entry.push(' ');
                }
                entry.push_str(line.trim());
            } else {
                in_param = false;
                summary.push(line);
            }
        }
        // blank lines around the summary, left where parameter lines were, mean nothing
        while summary.first().is_some_and(|line| line.is_empty()) {
            summary.remove(0);
        }
        while summary.last().is_some_and(|line| line.is_empty()) {
            summary.pop();
        }
        summary.dedup_by(|a, b| a.is_empty() && b.is_empty());
        Docs {
            summary: summary.join("\n"),
            params,
        }
    }

    /// Writes the documentation as Markdown: the summary, then a list of the parameters.
    ///
    /// For example, `halves n` with `n` documented as `the number` writes
    /// `"halves n\n\n**Parameters**\n\n- `n`: the number"`.
    fn markdown(&self) -> String {
        let mut text = self.summary.clone();
        if !self.params.is_empty() {
            if !text.is_empty() {
                text.push_str("\n\n");
            }
            text.push_str("**Parameters**\n");
            for (name, entry) in &self.params {
                text.push_str(&format!("\n- `{name}`: {entry}"));
            }
        }
        text
    }

    /// Returns the entry of the parameter `name`, if the comment documents it.
    fn param(&self, name: &str) -> Option<&str> {
        let (_, entry) = self.params.iter().find(|(param, _)| param == name)?;
        Some(entry)
    }
}

/// Splits a comment line that documents a parameter, such as `` `n`: the number``, into the
/// parameter's name and the rest of the line, or returns `None` for any other line.
fn parameter_line(line: &str) -> Option<(&str, &str)> {
    let rest = line.strip_prefix('`')?;
    let (name, text) = rest.split_once("`:")?;
    is_name(name).then_some((name, text))
}

/// Returns the documentation of a definition from the `//` comment lines directly above it.
///
/// For example, for `f` in `"// adds one\n// to n\nfn f(n):\n    ret n + 1\n"` the summary is
/// `"adds one\nto n"`. A line that is only `//` becomes a paragraph break. A blank line between
/// the comment and the definition detaches it. A function, method, struct, enum, trait,
/// constant, field, variant, or variable is documented, but neither a parameter, whose function's
/// comment documents it (see [`parameter_docs`]), nor a definition that does not start its line,
/// such as `i` in `for i in range(3):`.
fn docs(text: &str, symbol: &Symbol) -> Option<Docs> {
    if symbol.kind == StoneSymbolKind::Parameter {
        return None;
    }
    let line = symbol.span.start.line - 1;
    let before: String = text
        .lines()
        .nth(line)?
        .chars()
        .take(symbol.span.start.col - 1)
        .collect();
    let keyword = before.trim();
    let keyword = keyword.strip_prefix("pub ").unwrap_or(keyword).trim_start();
    if !matches!(keyword, "" | "fn" | "struct" | "enum" | "trait" | "const") {
        return None;
    }
    comment_above(text, line)
}

/// Returns the documentation the `//` comment lines right above line `line` (counted from 0) of
/// `text` give, or `None` if there are none.
fn comment_above(text: &str, line: usize) -> Option<Docs> {
    let lines: Vec<&str> = text.lines().collect();
    let comment: Vec<&str> = lines
        .get(..line)?
        .iter()
        .rev()
        .map_while(|line| line.trim_start().strip_prefix("//"))
        .map(|line| line.strip_prefix(' ').unwrap_or(line).trim_end())
        .collect();
    if comment.is_empty() {
        return None;
    }
    let lines: Vec<&str> = comment.into_iter().rev().collect();
    Some(Docs::parse(&lines))
}

/// Returns what the comment above a parameter's function says about it, from a line such as
/// `` // `n`: the number to halve``.
fn parameter_docs(doc: &Document, symbol: &Symbol) -> Option<String> {
    let function = symbol.scope.as_deref()?;
    if is_lambda(function) {
        return None;
    }
    let span = doc.analysis.functions.get(function)?;
    let text = &doc.sources.file(span.file).source;
    let docs = comment_above(text, span.start.line - 1)?;
    docs.param(&symbol.name).map(str::to_string)
}

/// Returns the documentation of `symbol` as Markdown, from the comment above its definition or,
/// for a parameter, its function's.
fn symbol_docs(doc: &Document, symbol: &Symbol) -> Option<String> {
    if symbol.kind == StoneSymbolKind::Parameter {
        return parameter_docs(doc, symbol);
    }
    let text = &doc.sources.file(symbol.span.file).source;
    let docs = docs(text, symbol)?;
    Some(docs.markdown()).filter(|text| !text.is_empty())
}

/// Returns the documentation of what a `use` binds: a module's comment at the top of its file, a
/// builtin module's description, or the comment above a function, constant, or type.
fn import_docs(doc: &Document, target: &Target) -> Option<String> {
    let symbol = |name: &str, kinds: &[StoneSymbolKind]| {
        let symbol = doc
            .analysis
            .symbols
            .iter()
            .find(|s| s.scope.is_none() && s.name == name && kinds.contains(&s.kind))?;
        symbol_docs(doc, symbol)
    };
    match target {
        Target::Module(file) => module_comment(&doc.sources.file(*file).source),
        Target::BuiltinModule(module) => {
            stone::stdlib::module(module).map(|module| module.doc.to_string())
        }
        Target::Function(name) => symbol(
            name,
            &[StoneSymbolKind::Function, StoneSymbolKind::Constant],
        )
        .or_else(|| builtin_doc(name).map(|doc| doc.description.to_string())),
        Target::Struct(name) => symbol(name, &[StoneSymbolKind::Struct]),
        Target::Enum(name) => symbol(name, &[StoneSymbolKind::Enum]),
        Target::Trait(name) => symbol(name, &[StoneSymbolKind::Trait]),
    }
}

/// Wraps Markdown as a completion item's documentation.
fn documentation(text: impl Into<String>) -> Documentation {
    Documentation::MarkupContent(MarkupContent {
        kind: MarkupKind::Markdown,
        value: text.into(),
    })
}

/// Returns the `//` comment lines at the very top of a module's file, without their `//` and the
/// space after it, as Markdown for hover.
///
/// For example, for `"// summary statistics\n\npub fn mean(xs):\n..."` this returns
/// `"summary statistics"`. A comment directly above a definition documents that definition
/// instead (see [`docs`]), so only one followed by a blank line or the end of the file
/// counts.
fn module_comment(text: &str) -> Option<String> {
    let lines: Vec<&str> = text.lines().collect();
    let comment: Vec<&str> = lines
        .iter()
        .map_while(|line| line.trim_start().strip_prefix("//"))
        .map(|line| line.strip_prefix(' ').unwrap_or(line).trim_end())
        .collect();
    let after = lines.get(comment.len());
    if comment.is_empty() || after.is_some_and(|line| !line.trim().is_empty()) {
        return None;
    }
    Some(comment.join("\n"))
}

/// Returns the module named at `position` and the span of its name: the last name of a
/// `use` path that binds a module, or a name bound to a module right before a `.`, as `stats`
/// is in `stats.mean(xs)`.
fn module_at(doc: &Document, position: Position) -> Option<(FileId, Span)> {
    if let Some(import) = doc.import_at(position) {
        return match import.target {
            Target::Module(file) => Some((file, import.span)),
            Target::Function(_)
            | Target::BuiltinModule(_)
            | Target::Enum(_)
            | Target::Struct(_)
            | Target::Trait(_) => None,
        };
    }
    let (word, span) = word_at(doc, doc.index.pos(position))?;
    if !precedes_dot(doc, span.end) {
        return None;
    }
    doc.imports.iter().find_map(|i| match i.target {
        Target::Module(file) if i.span.file == doc.file && i.name == word => Some((file, span)),
        _ => None,
    })
}

/// Returns the builtin module named at `position` and the span of its name, like [`module_at`]
/// does for module files, as `os` is in `use os` and in `os.pid()`.
fn builtin_module_at(doc: &Document, position: Position) -> Option<(String, Span)> {
    if let Some(import) = doc.import_at(position) {
        return match &import.target {
            Target::BuiltinModule(module) => Some((module.clone(), import.span)),
            _ => None,
        };
    }
    let (word, span) = word_at(doc, doc.index.pos(position))?;
    if !precedes_dot(doc, span.end) {
        return None;
    }
    Some((doc.builtin_module(&word)?.to_string(), span))
}

/// Returns the documentation of the builtin named at `position`, whether it is a method, and the
/// span of its name.
///
/// A name right after a `.` is a method, as `len` is in `xs.len()`, unless the `.` follows a
/// builtin module, as in `os.pid()`. Other names are builtin functions, either by their own name,
/// such as `print`, or through a `use` that binds one, such as `getenv` after
/// `use os.env as getenv`.
fn builtin_at(doc: &Document, position: Position) -> Option<(&'static BuiltinDoc, bool, Span)> {
    if let Some(import) = doc.import_at(position) {
        return match &import.target {
            Target::Function(name) => builtin_doc(name).map(|d| (d, false, import.span)),
            _ => None,
        };
    }
    let (word, span) = word_at(doc, doc.index.pos(position))?;
    if follows_dot(doc, span.start) {
        if let Some(module) = receiver(doc, span.start).and_then(|r| doc.builtin_module(&r)) {
            return builtin_doc(&format!("{module}.{word}")).map(|d| (d, false, span));
        }
        return method_doc(&word).map(|d| (d, true, span));
    }
    let imported = doc.imports.iter().find_map(|i| match &i.target {
        Target::Function(name) if i.span.file == doc.file && i.name == word => Some(name.as_str()),
        _ => None,
    });
    builtin_doc(imported.unwrap_or(&word)).map(|d| (d, false, span))
}

/// Returns the documentation of the builtin type named at `position` and the span of its name.
///
/// `int`, `str`, `float`, and `bytes` also name conversion functions, so a name followed by a `(`
/// is left to [`builtin_at`], as `int` is in `int(x)` but not in `x: int` or `list[int]`. A name
/// right after a `.` is a method, as `bytes` is in `s.bytes()`. `fn` is the other way around: it
/// is a function type only followed by a `(`, as in `fn(int) -> str`, and otherwise the keyword
/// that starts a definition.
fn builtin_type_at(doc: &Document, position: Position) -> Option<(&'static BuiltinDoc, Span)> {
    if doc.import_at(position).is_some() {
        return None;
    }
    let (word, span) = word_at(doc, doc.index.pos(position))?;
    let called = next_char(doc, span.end) == Some('(');
    if follows_dot(doc, span.start) || called != (word == "fn") {
        return None;
    }
    type_doc(&word).map(|d| (d, span))
}

/// Returns the first character at or after `pos` on its line that is not whitespace, such as the
/// `(` in `int (x)` from the end of `int`.
fn next_char(doc: &Document, pos: Pos) -> Option<char> {
    let line = doc.text.lines().nth(pos.line - 1)?;
    line.chars()
        .skip(pos.col - 1)
        .find(|ch| !ch.is_whitespace())
}

/// Returns the identifier the position is on or just after, and its span.
fn word_at(doc: &Document, pos: Pos) -> Option<(String, Span)> {
    let line: Vec<char> = doc.text.lines().nth(pos.line - 1)?.chars().collect();
    let is_word = |i: usize| {
        line.get(i)
            .is_some_and(|c| c.is_alphanumeric() || *c == '_')
    };
    let cursor = pos.col - 1;
    let mut start = if is_word(cursor) {
        cursor
    } else if cursor > 0 && is_word(cursor - 1) {
        cursor - 1
    } else {
        return None;
    };
    while start > 0 && is_word(start - 1) {
        start -= 1;
    }
    let mut end = start;
    while is_word(end) {
        end += 1;
    }
    let word = line[start..end].iter().collect();
    let span = Span::new(Pos::new(pos.line, start + 1), Pos::new(pos.line, end + 1));
    Some((word, span))
}

/// Returns whether the text right at `pos` is a `.`, so a name ending there is a module or a
/// receiver, as `xs` is in `xs.len()`.
fn precedes_dot(doc: &Document, pos: Pos) -> bool {
    doc.text
        .lines()
        .nth(pos.line - 1)
        .and_then(|line| line.chars().nth(pos.col - 1))
        == Some('.')
}

/// Returns the name right before the `.` that comes right before `pos`, such as `os` when `pos`
/// is the start of `pid` in `os.pid()`.
fn receiver(doc: &Document, pos: Pos) -> Option<String> {
    if !follows_dot(doc, pos) {
        return None;
    }
    let line: Vec<char> = doc.text.lines().nth(pos.line - 1)?.chars().collect();
    let dot = pos.col - 2;
    let start = (0..dot)
        .rev()
        .take_while(|&i| line[i].is_alphanumeric() || line[i] == '_')
        .last()?;
    Some(line[start..dot].iter().collect())
}

/// Returns whether the text right before `pos` is a `.`, so a name there is a method, as `len` is
/// in `xs.len()`.
fn follows_dot(doc: &Document, pos: Pos) -> bool {
    pos.col > 1
        && doc
            .text
            .lines()
            .nth(pos.line - 1)
            .and_then(|line| line.chars().nth(pos.col - 2))
            == Some('.')
}

fn markdown(code: &str, text: Option<&str>) -> HoverContents {
    let mut value = format!("```stone\n{code}\n```");
    if let Some(text) = text {
        value.push('\n');
        value.push_str(text);
    }
    HoverContents::Markup(MarkupContent {
        kind: MarkupKind::Markdown,
        value,
    })
}

/// Describes what is at `position`: a symbol's declaration with the comment above its definition
/// (see [`docs`]), a builtin's documentation, or the type of the innermost expression there.
pub fn hover(doc: &Document, position: Position) -> Option<Hover> {
    let mut hover = hover_at(doc, position)?;
    if let HoverContents::Markup(markup) = &mut hover.contents {
        markup.value = doc.shown(&markup.value);
    }
    Some(hover)
}

/// Does the work of [`hover`], with names as they are linked.
fn hover_at(doc: &Document, position: Position) -> Option<Hover> {
    let pos = doc.index.pos(position);
    if !doc.in_code(pos) {
        return expression_hover(doc, pos);
    }
    if let Some((symbol, span)) = doc.symbol_at(position) {
        let symbol = &doc.analysis.symbols[symbol];
        let comment = symbol_docs(doc, symbol);
        let mut code = signature(&doc.analysis, symbol);
        // a function shows the asserts it starts with, its preconditions, as written
        let function = match symbol.kind {
            StoneSymbolKind::Function => Some(symbol.name.clone()),
            StoneSymbolKind::Method => Some(
                doc.analysis
                    .method_function(symbol_index(&doc.analysis, symbol)),
            ),
            _ => None,
        };
        // a call of a generic function shows the types it was called with
        let concrete = function
            .as_deref()
            .filter(|_| span != symbol.span)
            .and_then(|f| concrete_signature(doc, symbol, f, span));
        let tests = function
            .as_ref()
            .and_then(|f| doc.analysis.preconditions.get(f));
        for test in tests.into_iter().flatten() {
            if let Some(text) = doc.sources.text(*test) {
                code.push_str(&format!("\n    assert {text}"));
            }
        }
        // and the asserts right before its last `ret`, its postconditions, with that `ret`
        if let Some(posts) = function.and_then(|f| doc.analysis.postconditions.get(&f)) {
            if posts.between {
                code.push_str("\n    ...");
            }
            for test in posts.tests.iter().chain([&posts.ret]) {
                let Some(text) = doc.sources.text(*test) else {
                    continue;
                };
                match test == &posts.ret {
                    true => code.push_str(&format!("\n    {text}")),
                    false => code.push_str(&format!("\n    assert {text}")),
                }
            }
        }
        if let Some(concrete) = concrete {
            code.push_str(&format!("\n\n{concrete}"));
        }
        return Some(Hover {
            contents: markdown(&code, comment.as_deref()),
            range: Some(doc.index.range(span)),
        });
    }
    // a local that shadows a module is a symbol, so this only finds real modules
    if let Some((file, span)) = module_at(doc, position) {
        let module = doc.sources.file(file);
        return Some(Hover {
            contents: markdown(
                &format!("module {}", module.module),
                module_comment(&module.source).as_deref(),
            ),
            range: Some(doc.index.range(span)),
        });
    }
    if let Some((module, span)) = builtin_module_at(doc, position) {
        return Some(Hover {
            contents: markdown(
                &format!("module {module}"),
                stone::stdlib::module(&module).map(|m| m.doc),
            ),
            range: Some(doc.index.range(span)),
        });
    }
    if let Some((ty, span)) = builtin_type_at(doc, position) {
        return Some(Hover {
            contents: markdown(ty.signature, Some(ty.description)),
            range: Some(doc.index.range(span)),
        });
    }
    if let Some((builtin, _, span)) = builtin_at(doc, position) {
        return Some(Hover {
            contents: markdown(builtin.signature, Some(builtin.description)),
            range: Some(doc.index.range(span)),
        });
    }
    expression_hover(doc, pos)
}

/// Describes the call of the generic function `function`, whose symbol is `symbol`, named at
/// `name`, with the types it was called with: a comment giving each type parameter's type, then
/// the signature with them filled in, such as `// T = int` and `fn first(xs: list[int]) -> int`.
/// Returns `None` if `function` is not generic, or the call is in generic code and still has
/// type parameters.
fn concrete_signature(
    doc: &Document,
    symbol: &Symbol,
    function: &str,
    name: Span,
) -> Option<String> {
    let names = doc.analysis.type_params.get(function)?;
    let (_, instance) = doc
        .analysis
        .instances
        .iter()
        .filter(|(span, instance)| {
            span.file == name.file && span.contains(name.start) && instance.function == function
        })
        .min_by_key(|(span, _)| (std::cmp::Reverse(span.start), span.end))?;
    if instance.args.len() != names.len() || instance.args.iter().any(Type::has_params) {
        return None;
    }
    let substitution: HashMap<String, Type> = names
        .iter()
        .cloned()
        .zip(instance.args.iter().cloned())
        .collect();
    let Type::Function { params, ret } = &symbol.ty else {
        return None;
    };
    let params: Vec<Type> = params.iter().map(|p| p.substitute(&substitution)).collect();
    let ret = ret.substitute(&substitution);
    let shown = match symbol.kind {
        StoneSymbolKind::Method => {
            let owner = symbol.scope.as_deref().unwrap_or_default();
            format!("{}.{}", struct_display(owner), symbol.name)
        }
        _ => symbol.name.clone(),
    };
    let types: Vec<String> = names
        .iter()
        .zip(&instance.args)
        .map(|(name, ty)| format!("{name} = {ty}"))
        .collect();
    let signature = signature_text(&doc.analysis, function, &shown, &params, &ret, "");
    Some(format!("// {}\n{signature}", types.join(", ")))
}

/// Shows the type of the innermost expression at `pos`, if `pos` is on its text rather than the
/// whitespace around it.
fn expression_hover(doc: &Document, pos: Pos) -> Option<Hover> {
    let on_text = doc
        .text
        .lines()
        .nth(pos.line - 1)
        .and_then(|line| line.chars().nth(pos.col - 1))
        .is_some_and(|ch| !ch.is_whitespace());
    if !on_text && word_at(doc, pos).is_none() {
        return None;
    }
    // the innermost expression, which starts last among those that contain the position
    let (span, ty) = doc
        .analysis
        .types
        .iter()
        .filter(|(span, _)| span.file == doc.file && span.contains(pos))
        .max_by_key(|(span, _)| (span.start, std::cmp::Reverse(span.end)))?;
    Some(Hover {
        contents: markdown(&ty.to_string(), None),
        range: Some(doc.index.range(*span)),
    })
}

/// A file of stone's own that the server writes beside the builtins reference, which
/// [`Document::builtin`] analyzes as what it is.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Written {
    /// `prelude.stn`.
    Prelude,
    /// A module written in stone, internal ones included, as `net` for `net.stn`.
    Module(&'static str),
}

/// Where builtins are documented: the file [`builtins_reference`] generates, written out by the
/// server so editors can open it.
pub struct Builtins {
    uri: Uri,
    /// Where the prelude is written, beside the reference as `prelude.stn`.
    prelude: Option<Uri>,
    /// The line and column of each builtin function's name in its signature, counted from 0.
    functions: HashMap<&'static str, (u32, u32)>,
    /// The same for each builtin method, such as `len` in `// (str | list[T]).len() -> int`.
    methods: HashMap<&'static str, (u32, u32)>,
    /// The line and column of each builtin module's name in the heading of its functions, such as
    /// `os` in `// The os module, imported with ...`.
    modules: HashMap<&'static str, (u32, u32)>,
    /// The same for each builtin type, such as `list` in `// list[T]`.
    types: HashMap<&'static str, (u32, u32)>,
}

impl Builtins {
    pub fn new(uri: Uri) -> Self {
        let text = builtins_reference();
        // the signature's line, and the column of `name` where it is followed by a `(`
        let find = |doc: &BuiltinDoc| {
            let signature = format!("// {}", doc.signature);
            let line = text.lines().position(|line| line == signature)?;
            let col = signature.find(&format!("{}(", doc.name))?;
            Some((
                doc.name,
                (line as u32, signature[..col].chars().count() as u32),
            ))
        };
        let functions = BUILTIN_DOCS
            .iter()
            .chain(MODULES.iter().flat_map(|module| module.functions))
            .filter_map(find)
            .collect();
        let methods = METHOD_DOCS.iter().filter_map(find).collect();
        let modules = MODULES
            .iter()
            .filter_map(|module| {
                let heading = format!("// The {} module,", module.name);
                let line = text.lines().position(|line| line.starts_with(&heading))?;
                Some((module.name, (line as u32, "// The ".len() as u32)))
            })
            .collect();
        let types = TYPE_DOCS
            .iter()
            .filter_map(|doc| {
                let signature = format!("// {}", doc.signature);
                let line = text.lines().position(|line| line == signature)?;
                Some((doc.name, (line as u32, "// ".len() as u32)))
            })
            .collect();
        let prelude = uri
            .as_str()
            .rsplit_once('/')
            .and_then(|(dir, _)| format!("{dir}/prelude.stn").parse().ok());
        Builtins {
            uri,
            prelude,
            functions,
            methods,
            modules,
            types,
        }
    }

    /// Returns which of stone's own files `path` is, if it is one the server wrote beside the
    /// reference.
    ///
    /// For example, with the reference at `/tmp/stone-lsp-0.4.3/builtins.stn`,
    /// `/tmp/stone-lsp-0.4.3/net.stn` is `Written::Module("net")`, and `/project/net.stn` is
    /// `None`.
    pub fn written(&self, path: &Path) -> Option<Written> {
        let dir = crate::uri::file_path(&self.uri)?;
        let normal = |path: &Path| {
            let text = path.to_string_lossy().replace('\\', "/");
            // a Windows client may write the drive in either case
            match cfg!(windows) {
                true => text.to_ascii_lowercase(),
                false => text,
            }
        };
        if normal(path.parent()?) != normal(dir.parent()?) {
            return None;
        }
        let name = path.file_name()?.to_str()?.strip_suffix(".stn")?;
        if name == "prelude" {
            return Some(Written::Prelude);
        }
        SOURCE_MODULES
            .iter()
            .chain(&stone::stdlib::INTERNAL_SOURCE_MODULES)
            .find(|(module, _)| *module == name)
            .map(|(module, _)| Written::Module(module))
    }

    /// Returns where `span`, a span in the prelude, is in the prelude's file.
    fn prelude_location(&self, span: Span, encoding: Encoding) -> Option<Location> {
        let index = LineIndex::new(PRELUDE, encoding);
        Some(Location::new(self.prelude.clone()?, index.range(span)))
    }

    /// Returns where `span`, a span in `file`, a module that is part of stone such as `net`, is
    /// in that module's file, which the server writes beside the prelude.
    fn builtin_location(
        &self,
        file: &SourceFile,
        span: Span,
        encoding: Encoding,
    ) -> Option<Location> {
        let (dir, _) = self.prelude.as_ref()?.as_str().rsplit_once('/')?;
        let uri = format!("{dir}/{}.stn", file.module).parse().ok()?;
        let index = LineIndex::new(&file.source, encoding);
        Some(Location::new(uri, index.range(span)))
    }

    /// Returns the location of the builtin module `name` in the heading of its functions.
    fn module_location(&self, name: &str) -> Option<Location> {
        self.name_location(&self.modules, name)
    }

    /// Returns the location of the builtin type `name` in its line, such as `list` in
    /// `// list[T]`.
    fn type_location(&self, name: &str) -> Option<Location> {
        self.name_location(&self.types, name)
    }

    /// Returns the location of the builtin function, or with `method` the builtin method, named
    /// `name` in its signature line.
    fn location(&self, name: &str, method: bool) -> Option<Location> {
        let names = if method {
            &self.methods
        } else {
            &self.functions
        };
        self.name_location(names, name)
    }

    /// Returns the range of `name` in the reference, starting where `names` says it does.
    fn name_location(
        &self,
        names: &HashMap<&'static str, (u32, u32)>,
        name: &str,
    ) -> Option<Location> {
        let &(line, start) = names.get(name)?;
        let end = start + name.chars().count() as u32;
        let range = Range::new(Position::new(line, start), Position::new(line, end));
        Some(Location::new(self.uri.clone(), range))
    }
}

/// Returns where the symbol at `position` is defined, or for a builtin, where `builtins`
/// documents it.
pub fn definition(
    doc: &Document,
    uri: &Uri,
    position: Position,
    builtins: Option<&Builtins>,
) -> Option<Location> {
    if !doc.in_code(doc.index.pos(position)) {
        return None;
    }
    if let Some((symbol, _)) = doc.symbol_at(position) {
        let span = doc.analysis.symbols[symbol].span;
        if span.file == FileId::PRELUDE {
            return builtins?.prelude_location(span, doc.encoding);
        }
        let file = doc.sources.file(span.file);
        if file.is_builtin() {
            return builtins?.builtin_location(file, span, doc.encoding);
        }
        return doc.location(span, uri);
    }
    if let Some(import) = doc.import_at(position) {
        match &import.target {
            Target::Module(file) if doc.sources.file(*file).is_builtin() => {
                let start = Span::new(Pos::new(1, 1), Pos::new(1, 1)).in_file(*file);
                return builtins?.builtin_location(doc.sources.file(*file), start, doc.encoding);
            }
            Target::Module(file) => {
                let start = Range::new(Position::new(0, 0), Position::new(0, 0));
                return Some(Location::new(
                    file_uri(&doc.sources.file(*file).path)?,
                    start,
                ));
            }
            Target::Function(name) if !stone::stdlib::is_builtin(name) => {
                return doc.location(doc.function(name)?.span, uri);
            }
            // a builtin module or function, documented in `builtins`
            _ => {}
        }
    }
    if let Some((module, _)) = builtin_module_at(doc, position) {
        return builtins?.module_location(&module);
    }
    if let Some((ty, _)) = builtin_type_at(doc, position) {
        return builtins?.type_location(ty.name);
    }
    let (builtin, method, _) = builtin_at(doc, position)?;
    builtins?.location(builtin.name, method)
}

/// Returns every appearance of the symbol at `position`, with or without its definition.
pub fn references(
    doc: &Document,
    uri: &Uri,
    position: Position,
    include_declaration: bool,
) -> Vec<Location> {
    let Some((symbol, _)) = doc.symbol_at(position) else {
        return vec![];
    };
    let definition = doc.analysis.symbols[symbol].span;
    doc.analysis
        .references_to(symbol)
        .filter(|r| include_declaration || r.span != definition)
        .filter_map(|r| doc.location(r.span, uri))
        .collect()
}

/// Returns the range of the name at `position` if it can be renamed.
pub fn prepare_rename(doc: &Document, position: Position) -> Option<PrepareRenameResponse> {
    let (symbol, span) = doc.symbol_at(position)?;
    // the prelude's names, such as `some`, and those of modules like `net` belong to the
    // language, and a package's to the package
    let file = doc.analysis.symbols[symbol].span.file;
    if file == FileId::PRELUDE
        || doc.sources.file(file).is_builtin()
        || doc.package_owning(file).is_some()
    {
        return None;
    }
    Some(PrepareRenameResponse::Range(doc.index.range(span)))
}

/// Returns whether `name` could be lexed as a single name.
fn is_name(name: &str) -> bool {
    let mut chars = name.chars();
    chars.next().is_some_and(char::is_alphabetic) && chars.all(|c| c.is_alphanumeric() || c == '_')
}

/// Renames the symbol at `position` everywhere it appears, or explains why it cannot be.
///
/// The new name must be a valid name that is not a keyword or builtin, and must not already mean
/// something else anywhere the symbol is used.
pub fn rename(
    doc: &Document,
    uri: &Uri,
    position: Position,
    new_name: &str,
) -> Result<WorkspaceEdit, String> {
    let Some((index, _)) = doc.symbol_at(position) else {
        return Err("nothing to rename here".to_string());
    };
    if RESERVED_KEYWORDS.contains(&new_name) {
        return Err(format!("'{new_name}' is a keyword"));
    }
    let symbol = &doc.analysis.symbols[index];
    if symbol.span.file == FileId::PRELUDE || doc.sources.file(symbol.span.file).is_builtin() {
        return Err(format!("'{}' is a builtin", doc.local_name(symbol)));
    }
    // renaming it would change the package's files, which other programs use too
    if let Some(package) = doc.package_owning(symbol.span.file) {
        return Err(format!(
            "'{}' belongs to the package '{package}'",
            doc.local_name(symbol)
        ));
    }
    if is_reserved(new_name) {
        return Err(format!("'{new_name}' is a builtin"));
    }
    if !is_name(new_name) {
        return Err(format!("'{new_name}' is not a valid name"));
    }
    let name = doc.local_name(symbol);
    // an alias from `use ... as` keeps its own name
    let mut uses: Vec<Span> = doc
        .analysis
        .references_to(index)
        .map(|r| r.span)
        .filter(|span| doc.text_at(*span).as_deref() == Some(name))
        .collect();
    let target = Target::Function(symbol.name.clone());
    uses.extend(
        doc.imports
            .iter()
            .filter(|i| i.target == target)
            .map(|i| i.span),
    );
    let taken = uses.iter().any(|span| {
        doc.analysis
            .visible_at(span.file, span.start)
            .any(|s| doc.local_name(s) == new_name)
    });
    if taken {
        return Err(format!("'{new_name}' is already defined here"));
    }
    let mut changes: Vec<(Uri, Vec<TextEdit>)> = vec![];
    for span in uses {
        let Some(location) = doc.location(span, uri) else {
            return Err("cannot find a file to rename in".to_string());
        };
        // a shorthand field, as `w` in `Shape.Rect(w)`, names both the field and the variable
        let text = match doc.analysis.shorthand_fields.contains(&span) {
            true if symbol.kind == StoneSymbolKind::Field => format!("{new_name}={name}"),
            true => format!("{name}={new_name}"),
            false => new_name.to_string(),
        };
        let edit = TextEdit::new(location.range, text);
        match changes.iter_mut().find(|(uri, _)| *uri == location.uri) {
            Some((_, edits)) => edits.push(edit),
            None => changes.push((location.uri, vec![edit])),
        }
    }
    Ok(WorkspaceEdit {
        changes: Some(changes.into_iter().collect()),
        ..WorkspaceEdit::default()
    })
}

#[allow(deprecated)] // `DocumentSymbol::deprecated` must still be set
fn document_symbol(doc: &Document, symbol: &Symbol, range: Span) -> DocumentSymbol {
    DocumentSymbol {
        name: doc.local_name(symbol).to_string(),
        detail: Some(signature(&doc.analysis, symbol)),
        kind: match symbol.kind {
            StoneSymbolKind::Function => SymbolKind::FUNCTION,
            StoneSymbolKind::Enum => SymbolKind::ENUM,
            StoneSymbolKind::Variant => SymbolKind::ENUM_MEMBER,
            StoneSymbolKind::Struct => SymbolKind::STRUCT,
            StoneSymbolKind::Field => SymbolKind::FIELD,
            StoneSymbolKind::Method if has_self(&doc.analysis, symbol) => SymbolKind::METHOD,
            StoneSymbolKind::Trait => SymbolKind::INTERFACE,
            StoneSymbolKind::Method => SymbolKind::FUNCTION,
            StoneSymbolKind::TypeParam => SymbolKind::TYPE_PARAMETER,
            StoneSymbolKind::Constant => SymbolKind::CONSTANT,
            _ => SymbolKind::VARIABLE,
        },
        tags: None,
        deprecated: None,
        range: doc.index.range(range),
        selection_range: doc.index.range(symbol.span),
        children: None,
    }
}

/// Formats the document as `stone fmt` would, as one edit replacing its whole text, or `None`
/// if it is formatted already or does not parse.
///
/// For example, `x=1` gives an edit from line 0, character 0 to the end that writes `x = 1`.
pub fn formatting(doc: &Document) -> Option<Vec<TextEdit>> {
    let formatted = stone::format::format(&doc.text).ok()?;
    if formatted == doc.text {
        return None;
    }
    let lines = doc.text.split('\n').count();
    let last = doc.text.rsplit('\n').next().unwrap_or_default();
    let end = Pos::new(lines, last.trim_end_matches('\r').chars().count() + 1);
    Some(vec![TextEdit {
        range: Range::new(Position::new(0, 0), doc.index.position(end)),
        new_text: formatted,
    }])
}

/// Returns an outline of the document: its globals and functions, with each function's parameters
/// and locals inside it.
pub fn document_symbols(doc: &Document) -> Vec<DocumentSymbol> {
    let analysis = &doc.analysis;
    let mut outline: Vec<DocumentSymbol> = analysis
        .symbols
        .iter()
        .filter(|s| s.scope.is_none() && s.span.file == doc.file && !is_lambda(&s.name))
        .map(|symbol| {
            if symbol.kind == StoneSymbolKind::Enum {
                let mut outline = document_symbol(doc, symbol, symbol.span);
                outline.children = Some(
                    enum_variants(analysis, &symbol.name)
                        .map(|s| document_symbol(doc, s, s.span))
                        .collect(),
                );
                return outline;
            }
            if symbol.kind == StoneSymbolKind::Trait {
                let mut outline = document_symbol(doc, symbol, symbol.span);
                outline.children = Some(
                    trait_methods(analysis, &symbol.name)
                        .map(|s| function_outline(doc, s, &format!("{}.{}", symbol.name, s.name)))
                        .collect(),
                );
                return outline;
            }
            if symbol.kind == StoneSymbolKind::Struct {
                let mut outline = document_symbol(doc, symbol, symbol.span);
                let fields =
                    struct_fields(analysis, &symbol.name).map(|s| document_symbol(doc, s, s.span));
                let methods = struct_methods(analysis, &symbol.name)
                    .map(|s| function_outline(doc, s, &format!("{}.{}", symbol.name, s.name)));
                outline.children = Some(fields.chain(methods).collect());
                return outline;
            }
            let mut outline = function_outline(doc, symbol, &symbol.name);
            // a test's symbol is at its description, which names it as written
            if is_test(&symbol.name)
                && let Some(description) = doc.text_at(symbol.span)
            {
                outline.name = format!("test {description}");
                outline.detail = None;
                outline.kind = SymbolKind::METHOD;
            }
            outline
        })
        .collect();
    outline.sort_by_key(|s| (s.range.start.line, s.range.start.character));
    outline
}

/// Outlines `symbol`, the function `function`, over its whole definition, with its parameters
/// and locals as children, or any other symbol at its name.
fn function_outline(doc: &Document, symbol: &Symbol, function: &str) -> DocumentSymbol {
    let analysis = &doc.analysis;
    let Some(&extent) = analysis.functions.get(function) else {
        return document_symbol(doc, symbol, symbol.span);
    };
    let mut outline = document_symbol(doc, symbol, extent);
    let children = analysis
        .symbols
        .iter()
        // a function may share a prelude trait's name, whose members are in the prelude
        .filter(|s| s.scope.as_deref() == Some(function) && s.span.file == extent.file)
        .map(|s| document_symbol(doc, s, s.span))
        .collect();
    outline.children = Some(children);
    outline
}

/// Returns the functions of the `impl` blocks of the struct with the linked name `name`, in
/// order.
/// Returns the index of `symbol`, one of `analysis`'s symbols.
fn symbol_index(analysis: &Analysis, symbol: &Symbol) -> usize {
    analysis
        .symbols
        .iter()
        .position(|s| std::ptr::eq(s, symbol))
        .unwrap_or(usize::MAX)
}

fn struct_methods<'a>(analysis: &'a Analysis, name: &'a str) -> impl Iterator<Item = &'a Symbol> {
    analysis
        .symbols
        .iter()
        .filter(move |s| s.kind == StoneSymbolKind::Method && s.scope.as_deref() == Some(name))
}

/// Returns whether `method`, a function of an `impl` block, takes `self`, so it is called on a
/// value rather than on its struct.
fn has_self(analysis: &Analysis, method: &Symbol) -> bool {
    let function = analysis.method_function(symbol_index(analysis, method));
    analysis
        .symbols
        .iter()
        .find(|s| s.kind == StoneSymbolKind::Parameter && s.scope.as_deref() == Some(&function))
        .is_some_and(|param| param.name == "self")
}

/// Returns the variants of the enum with the linked name `name`, in order.
fn enum_variants<'a>(analysis: &'a Analysis, name: &'a str) -> impl Iterator<Item = &'a Symbol> {
    analysis
        .symbols
        .iter()
        .filter(move |s| s.kind == StoneSymbolKind::Variant && s.scope.as_deref() == Some(name))
}

/// Returns the fields of the struct with the linked name `name`, in order.
fn struct_fields<'a>(analysis: &'a Analysis, name: &'a str) -> impl Iterator<Item = &'a Symbol> {
    analysis
        .symbols
        .iter()
        .filter(move |s| s.kind == StoneSymbolKind::Field && s.scope.as_deref() == Some(name))
}

/// Returns the names that can be written at `position`: symbols in scope, imported names,
/// builtins, and keywords. Right after a `.`, it is the public functions of an imported module,
/// a struct's associated functions, an enum's variants, a struct value's fields and methods, or
/// otherwise the builtin methods, and in a `use`, the modules and directories there are.
///
/// The client filters them by what has been typed so far.
pub fn completion(
    doc: &Document,
    position: Position,
    sources: &dyn Sources,
) -> Vec<CompletionItem> {
    let mut items = completion_at(doc, position, sources);
    for item in &mut items {
        if let Some(detail) = &mut item.detail {
            *detail = doc.shown(detail);
        }
    }
    items
}

/// Does the work of [`completion`], with names as they are linked.
fn completion_at(doc: &Document, position: Position, sources: &dyn Sources) -> Vec<CompletionItem> {
    let pos = doc.index.pos(position);
    if !doc.in_code(pos) {
        return vec![];
    }
    let start = word_at(doc, pos).map_or(pos, |(_, span)| span.start);
    let before: String = doc
        .text
        .lines()
        .nth(pos.line - 1)
        .unwrap_or("")
        .chars()
        .take(start.col - 1)
        .collect();
    if let Some(path) = before.trim_start().strip_prefix("use ") {
        return use_completion(doc, path.trim_start(), sources);
    }
    let tokens: Vec<&Token> = doc
        .tokens
        .iter()
        .filter(|t| t.span.start.line == pos.line && t.span.end <= start)
        .filter(|t| {
            !matches!(
                t.r#type,
                TokenType::Indent | TokenType::Dedent | TokenType::Newline | TokenType::Eof
            )
        })
        .collect();
    if let Some(slot) = slot(doc, pos.line, &tokens) {
        return type_completion(doc, pos, slot);
    }
    // after a `.`, only a module's function or a method can come next, as in `xs.le`
    if let Some(stripped) = before.strip_suffix('.') {
        let receiver: String = stripped
            .chars()
            .rev()
            .take_while(|c| c.is_alphanumeric() || *c == '_')
            .collect::<Vec<char>>()
            .into_iter()
            .rev()
            .collect();
        let module = doc.imports.iter().find_map(|i| match i.target {
            Target::Module(file) if i.span.file == doc.file && i.name == receiver => Some(file),
            _ => None,
        });
        if let Some(file) = module {
            return module_functions(doc, file);
        }
        if let Some(module) = doc.builtin_module(&receiver) {
            return builtin_module_functions(module);
        }
        // a struct offers its associated functions
        let imported = doc.imports.iter().find_map(|i| match &i.target {
            Target::Struct(name) if i.span.file == doc.file && i.name == receiver => {
                Some(name.clone())
            }
            _ => None,
        });
        let own = doc.analysis.symbols.iter().find(|s| {
            s.kind == StoneSymbolKind::Struct
                && s.span.file == doc.file
                && doc.local_name(s) == receiver
        });
        if let Some(name) = imported.or_else(|| own.map(|s| s.name.clone())) {
            return struct_methods(&doc.analysis, &name)
                .filter(|method| !has_self(&doc.analysis, method))
                .map(|method| CompletionItem {
                    label: method.name.clone(),
                    kind: Some(CompletionItemKind::FUNCTION),
                    detail: Some(signature(&doc.analysis, method)),
                    documentation: symbol_docs(doc, method).map(documentation),
                    ..CompletionItem::default()
                })
                .collect();
        }
        let imported = doc.imports.iter().find_map(|i| match &i.target {
            Target::Enum(name) if i.span.file == doc.file && i.name == receiver => {
                Some(name.clone())
            }
            _ => None,
        });
        let own = doc.analysis.symbols.iter().find(|s| {
            s.kind == StoneSymbolKind::Enum
                && s.span.file == doc.file
                && doc.local_name(s) == receiver
        });
        if let Some(name) = imported.or_else(|| own.map(|s| s.name.clone())) {
            return enum_variants(&doc.analysis, &name)
                .map(|variant| CompletionItem {
                    label: variant.name.clone(),
                    kind: Some(CompletionItemKind::ENUM_MEMBER),
                    detail: Some(signature(&doc.analysis, variant)),
                    documentation: symbol_docs(doc, variant).map(documentation),
                    ..CompletionItem::default()
                })
                .collect();
        }
        // a variable offers the members of its type, and so does any other expression, such as
        // `xs[0]` or `f(x)`, whose type comes from the statement as it would be without the `.`
        let name = (!receiver.is_empty()
            && !stripped[..stripped.len() - receiver.len()].ends_with('.'))
        .then_some(receiver.as_str());
        let mut visible: Vec<&Symbol> = doc.analysis.visible_at(doc.file, pos).collect();
        visible.sort_by_key(|s| s.scope.is_none());
        let held = name.and_then(|name| {
            visible
                .iter()
                .find(|s| s.name == name)
                .map(|s| s.ty.clone())
        });
        let dot = Pos::new(pos.line, start.col - 1);
        let end = word_at(doc, pos).map_or(pos, |(_, span)| span.end);
        let held = held.or_else(|| receiver_type(doc, dot, end, sources));
        return member_completion(doc, pos, held.as_ref());
    }
    let mut items: Vec<CompletionItem> = vec![];
    // locals come first, so they win over a global with the same name
    let mut visible: Vec<&Symbol> = doc.analysis.visible_at(doc.file, pos).collect();
    visible.sort_by_key(|s| s.scope.is_none());
    for symbol in visible
        .into_iter()
        .filter(|s| !is_lambda(&s.name) && !is_test(&s.name))
    {
        let label = doc.local_name(symbol);
        if items.iter().any(|item| item.label == label) {
            continue;
        }
        items.push(CompletionItem {
            label: label.to_string(),
            kind: Some(match symbol.kind {
                StoneSymbolKind::Function => CompletionItemKind::FUNCTION,
                StoneSymbolKind::Enum => CompletionItemKind::ENUM,
                StoneSymbolKind::Struct => CompletionItemKind::STRUCT,
                StoneSymbolKind::Constant => CompletionItemKind::CONSTANT,
                _ => CompletionItemKind::VARIABLE,
            }),
            detail: Some(signature(&doc.analysis, symbol)),
            documentation: symbol_docs(doc, symbol).map(documentation),
            ..CompletionItem::default()
        });
    }
    for import in doc.imports.iter().filter(|i| i.span.file == doc.file) {
        let (kind, detail) = match &import.target {
            Target::Module(file) => (
                CompletionItemKind::MODULE,
                Some(format!("module {}", doc.sources.file(*file).module)),
            ),
            Target::Function(name) => (
                builtin_kind(name),
                doc.function(name)
                    .map(|s| signature(&doc.analysis, s))
                    .or_else(|| builtin_doc(name).map(|d| d.signature.to_string())),
            ),
            Target::BuiltinModule(module) => {
                (CompletionItemKind::MODULE, Some(format!("module {module}")))
            }
            Target::Enum(name) => (CompletionItemKind::ENUM, Some(format!("enum {name}"))),
            Target::Struct(name) => (CompletionItemKind::STRUCT, Some(format!("struct {name}"))),
            Target::Trait(name) => (CompletionItemKind::INTERFACE, Some(format!("trait {name}"))),
        };
        items.push(CompletionItem {
            label: import.name.clone(),
            kind: Some(kind),
            detail,
            documentation: import_docs(doc, &import.target).map(documentation),
            ..CompletionItem::default()
        });
    }
    for builtin in BUILTINS {
        items.push(CompletionItem {
            label: builtin.to_string(),
            kind: Some(CompletionItemKind::FUNCTION),
            detail: builtin_doc(builtin).map(|doc| doc.signature.to_string()),
            documentation: builtin_doc(builtin).map(|doc| documentation(doc.description)),
            ..CompletionItem::default()
        });
    }
    // `none` is also a keyword, which is offered below
    for (variant, enum_name) in PRELUDE_VARIANTS {
        if !RESERVED_KEYWORDS.contains(&variant) {
            let detail = match enum_name {
                stone::checker::OPTION => "option[T]",
                stone::checker::RESULT => "result[T, E]",
                other => other,
            };
            items.push(CompletionItem {
                label: variant.to_string(),
                kind: Some(CompletionItemKind::ENUM_MEMBER),
                detail: Some(detail.to_string()),
                ..CompletionItem::default()
            });
        }
    }
    for keyword in RESERVED_KEYWORDS {
        items.push(CompletionItem {
            label: keyword.to_string(),
            kind: Some(CompletionItemKind::KEYWORD),
            ..CompletionItem::default()
        });
    }
    items
}

/// Returns the members a value of type `held` has at `pos`: a type parameter's methods from its
/// bounds, a struct's fields and methods with those of the traits it implements, or the builtin
/// methods of another type, and every builtin method if the type is unknown. Every value has
/// `display`.
fn member_completion(doc: &Document, pos: Pos, held: Option<&Type>) -> Vec<CompletionItem> {
    let method = |method: &Symbol| CompletionItem {
        label: method.name.clone(),
        kind: Some(CompletionItemKind::METHOD),
        detail: Some(signature(&doc.analysis, method)),
        documentation: symbol_docs(doc, method).map(documentation),
        ..CompletionItem::default()
    };
    let mut items: Vec<CompletionItem> = match held {
        Some(Type::Param(param)) => {
            let methods: Vec<&Symbol> = bound_methods(doc, pos, param).collect();
            let mut items: Vec<CompletionItem> = methods.iter().map(|m| method(m)).collect();
            // an ordered value has the prelude's `min`, `max`, and `clamp` too
            if methods.iter().any(|m| m.scope.as_deref() == Some(ORD)) {
                items.extend(ord_methods(&items));
            }
            items
        }
        // a trait value has its trait's methods
        Some(Type::Trait(trait_)) => trait_methods(&doc.analysis, trait_).map(method).collect(),
        Some(Type::Struct { name, .. }) => {
            let fields = struct_fields(&doc.analysis, name).map(|field| CompletionItem {
                label: field.name.clone(),
                kind: Some(CompletionItemKind::FIELD),
                detail: Some(signature(&doc.analysis, field)),
                documentation: symbol_docs(doc, field).map(documentation),
                ..CompletionItem::default()
            });
            let mut own: Vec<&Symbol> = struct_methods(&doc.analysis, name)
                .filter(|method| has_self(&doc.analysis, method))
                .collect();
            // a generic trait's method is offered once, however many impls it has
            let mut seen = HashSet::new();
            own.retain(|method| seen.insert(method.name.clone()));
            // and the defaults of the traits it implements that it does not define again
            let traits = doc.analysis.implemented.get(name.as_str());
            let defaults: Vec<&Symbol> = traits
                .into_iter()
                .flatten()
                .flat_map(|trait_| trait_methods(&doc.analysis, trait_))
                .filter(|method| !own.iter().any(|m| m.name == method.name))
                .collect();
            let methods = own.into_iter().chain(defaults).map(method);
            let mut items: Vec<CompletionItem> = fields.chain(methods).collect();
            if traits.is_some_and(|traits| traits.iter().any(|t| t == ORD)) {
                items.extend(ord_methods(&items));
            }
            items
        }
        // another type offers the builtin methods of its type, and an unknown one every
        // builtin method
        _ => {
            return METHODS
                .iter()
                .filter(|method| held.is_none_or(|ty| method_applies(method, ty)))
                .map(|method| builtin_method(method))
                .collect();
        }
    };
    if !items.iter().any(|item| item.label == "display") {
        items.push(builtin_method("display"));
    }
    items
}

/// Returns the completion of the builtin method `method`.
fn builtin_method(method: &str) -> CompletionItem {
    CompletionItem {
        label: method.to_string(),
        kind: Some(CompletionItemKind::METHOD),
        detail: method_doc(method).map(|doc| doc.signature.to_string()),
        documentation: method_doc(method).map(|doc| documentation(doc.description)),
        ..CompletionItem::default()
    }
}

/// Returns the type of the expression that ends at `dot`, the `.` before a member being typed
/// that ends at `end`, as in `xs[0].le`.
///
/// While a member is being typed, its statement does not parse, so this checks the program again
/// with the line as it would be without the `.` and the member, and also with a `}` in their
/// place, which ends a string's value left open, as in `print("{xs[0].")`.
fn receiver_type(doc: &Document, dot: Pos, end: Pos, sources: &dyn Sources) -> Option<Type> {
    receiver_type_with(doc, dot, end, sources, &[String::new(), "}".to_string()])
}

/// Does the work of [`receiver_type`], trying each of `closings` in place of the `.` and the
/// member, such as `)` to close a call the receiver is an argument of.
fn receiver_type_with(
    doc: &Document,
    dot: Pos,
    end: Pos,
    sources: &dyn Sources,
    closings: &[String],
) -> Option<Type> {
    let path = doc.sources.file(doc.file).path.clone();
    for closing in closings {
        let mut text = String::new();
        for (i, line) in doc.text.split_inclusive('\n').enumerate() {
            if i + 1 != dot.line {
                text.push_str(line);
                continue;
            }
            let chars: Vec<char> = line.chars().collect();
            let (cut, rest) = (dot.col - 1, (end.col - 1).min(chars.len()));
            text.extend(&chars[..cut.min(chars.len())]);
            text.push_str(closing);
            text.extend(&chars[rest..]);
        }
        let overlay = Overlay {
            sources,
            path: &path,
            text,
        };
        let Some(checked) = Document::in_program(&path, &overlay, doc.encoding) else {
            continue;
        };
        // an error on the line, such as an undefined name, leaves its types unknown
        let failed = checked.analysis.diagnostics.iter().any(|d| {
            d.severity == Severity::Error
                && d.span.file == checked.file
                && d.span.start.line <= dot.line
                && dot.line <= d.span.end.line
        });
        if failed {
            continue;
        }
        // the receiver is the expression ending there that starts last, as `xs[0]` is in
        // `n + xs[0]`
        let found = checked
            .analysis
            .types
            .iter()
            .filter(|(span, _)| span.file == checked.file && span.end == dot)
            .max_by_key(|(span, _)| span.start);
        if let Some((_, ty)) = found {
            return Some(ty.clone());
        }
    }
    None
}

/// The files of `sources`, but with `text` as the file at `path`.
struct Overlay<'a> {
    sources: &'a dyn Sources,
    path: &'a Path,
    text: String,
}

impl Sources for Overlay<'_> {
    fn read(&self, path: &Path) -> Option<String> {
        match path == self.path {
            true => Some(self.text.clone()),
            false => self.sources.read(path),
        }
    }

    fn is_dir(&self, path: &Path) -> bool {
        self.sources.is_dir(path)
    }

    fn entries(&self, dir: &Path) -> Vec<PathBuf> {
        self.sources.entries(dir)
    }
}

/// What is written where completion is asked for, when it is not a value.
#[derive(Clone, Copy, Debug, PartialEq)]
enum Slot {
    /// A type, as after `x: ` in a signature.
    Type,
    /// A trait that bounds a type parameter, as after `[T: `.
    Bound,
}

/// Returns what comes right after `tokens`, the tokens of line `line` up to the word being typed,
/// if it is a type or a bound rather than a value.
///
/// For example, a type comes after `fn f(x: `, `-> `, `list[`, `map[str, `, `fn(`, and a
/// lambda's `|p: `, after `x: ` on a field's line in a struct, and inside the parentheses of an
/// enum's variant, and a bound after `fn f[T: ` and `fn f[T: Shape + `. A definition's own type
/// parameters, as in `fn first[`, and the `:` that ends a definition's line are not types. Being
/// tokens, the brackets and bars of a string's text, as in `"|"`, count for nothing.
fn slot(doc: &Document, line: usize, tokens: &[&Token]) -> Option<Slot> {
    let last = &tokens.last()?.r#type;
    if *last == TokenType::Arrow {
        return Some(Slot::Type);
    }
    // where each bracket still open is
    let mut open: Vec<usize> = vec![];
    let mut bars = 0;
    for (i, token) in tokens.iter().enumerate() {
        match token.r#type {
            TokenType::LParen | TokenType::LBracket => open.push(i),
            TokenType::RParen | TokenType::RBracket => {
                open.pop();
            }
            TokenType::VBar => bars += 1,
            _ => {}
        }
    }
    let keyword = |i: usize, word: &'static str| matches!(tokens.get(i), Some(token) if token.r#type == TokenType::Keyword(word));
    let definition = keyword(0, "fn") || (keyword(0, "pub") && keyword(1, "fn"));
    let plus = matches!(last, TokenType::Operator(op) if *op == "+");
    match last {
        // a lambda's parameter
        TokenType::Colon if bars % 2 == 1 => Some(Slot::Type),
        // a parameter, or a type parameter's bounds
        TokenType::Colon | TokenType::Operator(_)
            if (plus || *last == TokenType::Colon) && definition && open.len() == 1 =>
        {
            match tokens[open[0]].r#type {
                TokenType::LParen => (!plus).then_some(Slot::Type),
                _ => Some(Slot::Bound),
            }
        }
        // a named value of a variant, as in `Circle(radius: `
        TokenType::Colon
            if open.len() == 1
                && open[0] == 1
                && tokens[1].r#type == TokenType::LParen
                && matches!(tokens[0].r#type, TokenType::Name(_)) =>
        {
            let header = headers(doc, line).first().copied();
            header
                .is_some_and(|h| starts_with_keyword(h, "enum"))
                .then_some(Slot::Type)
        }
        // a struct's field
        TokenType::Colon if open.is_empty() => {
            let header = headers(doc, line).first().copied();
            (tokens.len() == 2
                && matches!(tokens[0].r#type, TokenType::Name(_))
                && header.is_some_and(|h| starts_with_keyword(h, "struct")))
            .then_some(Slot::Type)
        }
        TokenType::LBracket | TokenType::LParen | TokenType::Comma => {
            let &bracket = open.last()?;
            // the word right before the bracket, after any module, as `geo.Pair` in `geo.Pair[`
            let word = bracket.checked_sub(1)?;
            let mut prefix = &tokens[..word];
            while let [rest @ .., module, dot] = prefix
                && matches!(module.r#type, TokenType::Name(_))
                && dot.r#type == TokenType::Dot
            {
                prefix = rest;
            }
            let in_type = || slot(doc, line, prefix) == Some(Slot::Type);
            let typed = match (&tokens[bracket].r#type, &tokens[word].r#type) {
                // the arguments of a type, as in `list[`
                (TokenType::LBracket, TokenType::Name(_)) => in_type(),
                // the parameters of a function type, as in `fn(`
                (TokenType::LParen, TokenType::Keyword(fn_)) if *fn_ == "fn" => in_type(),
                // the values of a variant, as in `Circle(`
                (TokenType::LParen, TokenType::Name(_)) => {
                    let header = headers(doc, line).first().copied();
                    prefix.is_empty() && header.is_some_and(|h| starts_with_keyword(h, "enum"))
                }
                _ => false,
            };
            typed.then_some(Slot::Type)
        }
        _ => None,
    }
}

/// Returns the lines that open the blocks line `line` is in, trimmed, innermost first, such as
/// `["impl Point:"]` for the line of one of its functions.
fn headers(doc: &Document, line: usize) -> Vec<&str> {
    let lines: Vec<&str> = doc.text.lines().collect();
    let indent = |line: &str| line.len() - line.trim_start().len();
    let mut current = lines.get(line - 1).map_or(0, |line| indent(line));
    let mut found = vec![];
    for above in lines[..(line - 1).min(lines.len())].iter().rev() {
        let trimmed = above.trim();
        if trimmed.is_empty() || trimmed.starts_with("//") {
            continue;
        }
        if indent(above) < current {
            current = indent(above);
            found.push(trimmed);
        }
    }
    found
}

/// Returns whether `line`, a trimmed line, starts with `keyword`, after any `pub`, as
/// `pub struct Point:` starts with `struct`.
fn starts_with_keyword(line: &str, keyword: &str) -> bool {
    let line = line.strip_prefix("pub ").unwrap_or(line);
    line.strip_prefix(keyword)
        .is_some_and(|rest| rest.starts_with(' '))
}

/// Returns the types that can be written at `pos` for a [`Slot::Type`]: the builtin types, the
/// type parameters in scope (and `Self` in an `impl` or `trait` block), and the structs and enums
/// of the document, its imports, and the prelude, or for a [`Slot::Bound`], those places' traits.
fn type_completion(doc: &Document, pos: Pos, slot: Slot) -> Vec<CompletionItem> {
    let analysis = &doc.analysis;
    let mut items: Vec<CompletionItem> = vec![];
    let mut offer =
        |label: &str, kind: CompletionItemKind, detail: String, docs: Option<String>| {
            if !items.iter().any(|item| item.label == label) {
                items.push(CompletionItem {
                    label: label.to_string(),
                    kind: Some(kind),
                    detail: Some(detail),
                    documentation: docs.map(documentation),
                    ..CompletionItem::default()
                });
            }
        };
    if slot == Slot::Type {
        for ty in &TYPE_DOCS {
            let kind = match ty.name {
                "fn" => CompletionItemKind::KEYWORD,
                _ => CompletionItemKind::STRUCT,
            };
            let docs = Some(ty.description.to_string());
            offer(ty.name, kind, ty.signature.to_string(), docs);
        }
        // the function's own, and those of the struct or trait its block is for
        let function = analysis
            .functions
            .iter()
            .find(|(_, span)| span.file == doc.file && span.contains(pos))
            .map(|(name, _)| name.as_str());
        let owner = function
            .and_then(|f| f.rsplit_once('.'))
            .map(|(owner, _)| owner);
        let params = analysis.symbols.iter().filter(|s| {
            s.kind == StoneSymbolKind::TypeParam
                && s.scope.is_some()
                && s.span.file == doc.file
                && (s.scope.as_deref() == function || s.scope.as_deref() == owner)
        });
        for param in params {
            offer(
                &param.name,
                CompletionItemKind::TYPE_PARAMETER,
                signature(analysis, param),
                None,
            );
        }
        let blocks = headers(doc, pos.line);
        if blocks
            .iter()
            .any(|h| starts_with_keyword(h, "impl") || starts_with_keyword(h, "trait"))
        {
            offer(
                "Self",
                CompletionItemKind::TYPE_PARAMETER,
                "(type parameter) Self".to_string(),
                None,
            );
        }
    }
    let wanted = |symbol: &Symbol| match slot {
        // a trait is a type of values too, but of the prelude's only `display` is
        Slot::Type => match symbol.kind {
            StoneSymbolKind::Struct | StoneSymbolKind::Enum => true,
            StoneSymbolKind::Trait => symbol.span.file != FileId::PRELUDE || symbol.name == DISPLAY,
            _ => false,
        },
        Slot::Bound => symbol.kind == StoneSymbolKind::Trait,
    };
    let types = analysis.symbols.iter().filter(|s| {
        s.scope.is_none()
            && wanted(s)
            && (s.span.file == doc.file || s.span.file == FileId::PRELUDE)
    });
    for symbol in types {
        let kind = match symbol.kind {
            StoneSymbolKind::Enum => CompletionItemKind::ENUM,
            StoneSymbolKind::Struct => CompletionItemKind::STRUCT,
            _ => CompletionItemKind::INTERFACE,
        };
        // only the first line, without the fields, variants, or methods
        let shown = signature(analysis, symbol);
        let detail = shown.lines().next().unwrap_or_default().to_string();
        offer(
            doc.local_name(symbol),
            kind,
            detail,
            symbol_docs(doc, symbol),
        );
    }
    for import in doc.imports.iter().filter(|i| i.span.file == doc.file) {
        let (kind, detail) = match (&import.target, slot) {
            (Target::Struct(name), Slot::Type) => {
                (CompletionItemKind::STRUCT, format!("struct {name}"))
            }
            (Target::Enum(name), Slot::Type) => (CompletionItemKind::ENUM, format!("enum {name}")),
            (Target::Trait(name), _) => (CompletionItemKind::INTERFACE, format!("trait {name}")),
            _ => continue,
        };
        offer(&import.name, kind, detail, import_docs(doc, &import.target));
    }
    items
}

/// Returns whether the builtin method `method` can be called on a value of type `ty`, from the
/// receiver its signature names.
///
/// For example, `len` (`(str | list[T] | map[K, V]).len() -> int`) applies to a `str`, a list,
/// and a map, and `append` (`list[T].append(item: T)`) only to a list.
/// Returns the completions of the methods every ordered value has, `min`, `max`, and `clamp`,
/// leaving out any that `items` already offers, as a struct's own `min` would be.
fn ord_methods(items: &[CompletionItem]) -> Vec<CompletionItem> {
    ORD_METHODS
        .iter()
        .filter(|method| !items.iter().any(|item| item.label == **method))
        .map(|method| CompletionItem {
            label: method.to_string(),
            kind: Some(CompletionItemKind::METHOD),
            detail: method_doc(method).map(|doc| doc.signature.to_string()),
            documentation: method_doc(method).map(|doc| documentation(doc.description)),
            ..CompletionItem::default()
        })
        .collect()
}

fn method_applies(method: &str, ty: &Type) -> bool {
    // every value has `display`
    if method == "display" {
        return true;
    }
    let kind = match ty {
        Type::Int => "int",
        Type::Float => "float",
        Type::Bool => "bool",
        Type::Str => "str",
        Type::Bytes => "bytes",
        Type::List(_) => "list",
        Type::Map(..) if ty.is_set() => "set",
        Type::Map(..) => "map",
        Type::Enum { name, .. } if name == stone::checker::OPTION => "option",
        Type::Enum { name, .. } if name == stone::checker::RESULT => "result",
        Type::Handle(handle) => handle.name(),
        _ => return false,
    };
    // the methods of the prelude's traits are on every type that implements them
    match method {
        "eq" => {
            return !matches!(
                kind,
                "list" | "map" | "set" | "socket" | "listener" | "native_window"
            );
        }
        "cmp" | "min" | "max" | "clamp" => {
            return matches!(kind, "int" | "float" | "str" | "bytes");
        }
        _ => {}
    }
    let Some(doc) = method_doc(method) else {
        return false;
    };
    // each form of the signature names its receivers, as `list[T].pop()` and
    // `map[K, V].pop(key: K)` do, and a form like `(str | list[T]).len()` names several
    signature_forms(doc.signature).into_iter().any(|form| {
        form.split_once(&format!(".{method}("))
            .is_some_and(|(receivers, _)| {
                receivers
                    .trim_start_matches('(')
                    .trim_end_matches(')')
                    .split('|')
                    .any(|receiver| receiver.trim().split('[').next() == Some(kind))
            })
    })
}

/// Splits a builtin's signature into its forms, which ` | ` separates outside parentheses and
/// brackets.
///
/// For example, `list[T].pop() -> option[T] | map[K, V].pop(key: K) -> option[V]` has two
/// forms, and `(str | list[T]).len() -> int` one.
fn signature_forms(signature: &str) -> Vec<&str> {
    let mut forms = Vec::new();
    let (mut depth, mut start) = (0, 0);
    for (i, c) in signature.char_indices() {
        match c {
            '(' | '[' => depth += 1,
            ')' | ']' => depth -= 1,
            '|' if depth == 0 => {
                forms.push(signature[start..i].trim());
                start = i + 1;
            }
            _ => {}
        }
    }
    forms.push(signature[start..].trim());
    forms
}

/// Returns the public functions and constants of the module in `file`, by their own names.
fn module_functions(doc: &Document, file: FileId) -> Vec<CompletionItem> {
    doc.analysis
        .symbols
        .iter()
        .filter(|s| {
            matches!(
                s.kind,
                StoneSymbolKind::Function | StoneSymbolKind::Constant
            ) && s.span.file == file
        })
        .filter(|s| doc.public.contains(&s.name))
        .map(|symbol| CompletionItem {
            label: doc.local_name(symbol).to_string(),
            kind: Some(match symbol.kind {
                StoneSymbolKind::Constant => CompletionItemKind::CONSTANT,
                _ => CompletionItemKind::FUNCTION,
            }),
            detail: Some(signature(&doc.analysis, symbol)),
            documentation: symbol_docs(doc, symbol).map(documentation),
            ..CompletionItem::default()
        })
        .collect()
}

/// Returns the functions of the builtin module `module`, by their own names, such as `env` for
/// `os.env`.
/// Returns how completion shows the function or builtin module member with the linked name
/// `name`: a constant such as `math.pi`, or a function.
fn builtin_kind(name: &str) -> CompletionItemKind {
    match stone::stdlib::module_constant(name) {
        Some(_) => CompletionItemKind::CONSTANT,
        None => CompletionItemKind::FUNCTION,
    }
}

fn builtin_module_functions(module: &str) -> Vec<CompletionItem> {
    let Some(module) = stone::stdlib::module(module) else {
        return vec![];
    };
    module
        .functions
        .iter()
        .filter_map(|doc| {
            let name = doc.name.strip_prefix(module.name)?.strip_prefix('.')?;
            Some(CompletionItem {
                label: name.to_string(),
                kind: Some(builtin_kind(doc.name)),
                detail: Some(doc.signature.to_string()),
                documentation: Some(documentation(doc.description)),
                ..CompletionItem::default()
            })
        })
        .collect()
}

/// Returns what can come next in a `use` whose path so far is `path`, such as `geometry.`: the
/// modules and directories in the directory it names, and the public functions of the module it
/// names, if the program has loaded it. At the start of the path, that includes the builtin
/// `os` module, and after `os.`, its functions.
fn use_completion(doc: &Document, path: &str, sources: &dyn Sources) -> Vec<CompletionItem> {
    let parent = path.rsplit_once('.').map_or("", |(parent, _)| parent);
    let names: Vec<&str> = parent.split('.').filter(|n| !n.is_empty()).collect();
    // a path that starts with a dependency's name is in that package's directory
    let package = &doc.packages[doc.package_of(doc.file)];
    let dependency = names.first().and_then(|first| {
        let (_, i) = package.deps.iter().find(|(name, _)| name == first)?;
        Some(&doc.packages[*i])
    });
    let (root, within) = match dependency {
        Some(dependency) => (dependency.root.clone(), &names[1..]),
        None => (doc.root.clone(), &names[..]),
    };
    let dir = within.iter().fold(root, |dir, n| dir.join(n));
    let mut items: Vec<CompletionItem> = vec![];
    for entry in sources.entries(&dir) {
        let Some(name) = entry.file_stem().and_then(|s| s.to_str()) else {
            continue;
        };
        let kind = if entry.extension().is_some_and(|ext| ext == "stn") {
            // the entry file cannot be imported, and a package's lib.stn is the package itself
            if doc.sources.find(&entry) == Some(FileId(0))
                || (dependency.is_some() && within.is_empty() && name == LIB)
            {
                continue;
            }
            CompletionItemKind::MODULE
        } else if sources.is_dir(&entry) {
            CompletionItemKind::FOLDER
        } else {
            continue;
        };
        if items.iter().any(|i| i.label == name) {
            continue;
        }
        items.push(CompletionItem {
            label: name.to_string(),
            kind: Some(kind),
            ..CompletionItem::default()
        });
    }
    if names.is_empty() {
        for (name, i) in &package.deps {
            if items.iter().any(|item| item.label == *name) {
                continue;
            }
            let dependency = &doc.packages[*i];
            let version = dependency
                .version
                .as_ref()
                .map_or(String::new(), |v| format!(" {v}"));
            items.push(CompletionItem {
                label: name.clone(),
                kind: Some(CompletionItemKind::MODULE),
                detail: Some(format!("package {}{version}", dependency.name)),
                ..CompletionItem::default()
            });
        }
        let modules = MODULES.iter().map(|module| module.name);
        for module in modules.chain(SOURCE_MODULES.iter().map(|(name, _)| *name)) {
            if items.iter().any(|i| i.label == module) {
                continue;
            }
            items.push(CompletionItem {
                label: module.to_string(),
                kind: Some(CompletionItemKind::MODULE),
                detail: Some(format!("module {module}")),
                ..CompletionItem::default()
            });
        }
    }
    if let Some(dependency) = dependency {
        // the module the path names, or the package's lib.stn
        let module = match within {
            [] => dependency.prefix.clone(),
            within => format!("{}.{}", dependency.prefix, within.join(".")),
        };
        if let Some((file, _)) = doc.sources.files().find(|(_, f)| f.module == module) {
            items.extend(module_functions(doc, file));
        } else if doc.package_of(doc.file) == 0 {
            // a module the program does not use yet, loaded as the program would load it
            let entry = doc.root.join(DEFAULT_ENTRY);
            let used = link(&entry, &format!("use {}\n", names.join(".")), sources);
            let used = Document::from_linked(used, FileId(0), None, doc.encoding);
            if let Some((file, _)) = used.sources.files().find(|(_, f)| f.module == module) {
                items.extend(module_functions(&used, file));
            }
        }
    } else if let [name] = names[..]
        && stone::stdlib::module(name).is_some()
    {
        items.extend(builtin_module_functions(name));
    } else if !names.is_empty() {
        let module = names.join(".");
        if let Some((file, _)) = doc.sources.files().find(|(_, f)| f.module == module) {
            items.extend(module_functions(doc, file));
        } else if source_module(&module).is_some() {
            // a module written in stone that the program does not use yet, such as `net`
            let used = link(
                Path::new(DEFAULT_ENTRY),
                &format!("use {module}\n"),
                &MapSources::default(),
            );
            let used = Document::from_linked(used, FileId(0), None, doc.encoding);
            if let Some((file, _)) = used.sources.files().find(|(_, f)| f.module == module) {
                items.extend(module_functions(&used, file));
            }
        }
    }
    items
}
