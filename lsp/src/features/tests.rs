use super::*;
use lsp_types::{
    CompletionItemKind, DiagnosticSeverity, Documentation, HoverContents, InlayHintLabel,
    ParameterLabel, Range, SymbolKind,
};
use std::path::Path;
use stone::project::MapSources;
use stone::stdlib::INTERNAL_SOURCE_MODULES;

const SOURCE: &str = "\
total = 0
fn add(a: int, b: int) -> int:
    sum = a + b
    ret sum
for i in range(3):
    total = add(total, i)
print(total, \"é\".len())
";

fn doc(text: &str) -> Document {
    Document::new(text.to_string(), Encoding::Utf16)
}

fn uri() -> Uri {
    "file:///demo.stn".parse().unwrap()
}

/// Returns an LSP position from 1-based line and col, which are easier to read against source.
fn at(line: u32, col: u32) -> Position {
    Position::new(line - 1, col - 1)
}

fn hover_text(doc: &Document, pos: Position) -> Option<String> {
    let hover = hover(doc, pos)?;
    let HoverContents::Markup(markup) = hover.contents else {
        panic!("expected markup");
    };
    Some(markup.value)
}

#[test]
fn diagnostics_have_ranges_and_messages() {
    let doc = doc("x = 1\nx = \"s\"\nprint(x)\n");
    let diagnostics = diagnostics(&doc);
    assert_eq!(diagnostics.len(), 1);
    assert_eq!(
        diagnostics[0].range,
        Range::new(Position::new(1, 4), Position::new(1, 7))
    );
    assert_eq!(diagnostics[0].severity, Some(DiagnosticSeverity::ERROR));
    assert_eq!(
        diagnostics[0].message,
        "cannot assign str to 'x', which is int"
    );
    assert_eq!(diagnostics[0].source.as_deref(), Some("stone"));
}

#[test]
fn unused_names_are_warnings_marked_unnecessary() {
    let doc = doc("fn f(a: int) -> int:\n    ret 1\n\ny = f(1) + \"s\"\n");
    let diagnostics = diagnostics(&doc);
    let found: Vec<(u32, Option<DiagnosticSeverity>, &str, bool)> = diagnostics
        .iter()
        .map(|d| {
            let unnecessary = d.tags == Some(vec![lsp_types::DiagnosticTag::UNNECESSARY]);
            (
                d.range.start.line,
                d.severity,
                d.message.as_str(),
                unnecessary,
            )
        })
        .collect();
    assert_eq!(
        found,
        [
            (
                0,
                Some(DiagnosticSeverity::WARNING),
                "parameter 'a' is never used; remove it or name it '_a'",
                true
            ),
            (
                3,
                Some(DiagnosticSeverity::WARNING),
                "variable 'y' is never used; remove it or name it '_y'",
                true
            ),
            (
                3,
                Some(DiagnosticSeverity::ERROR),
                "expected int, found str",
                false
            ),
        ]
    );
}

#[test]
fn a_valid_document_has_no_diagnostics() {
    assert_eq!(diagnostics(&doc(SOURCE)), []);
}

#[test]
fn hover_shows_a_function_signature() {
    assert_eq!(
        hover_text(&doc(SOURCE), at(6, 14)).unwrap(),
        "```stone\nfn add(a: int, b: int) -> int\n```"
    );
}

#[test]
fn hover_shows_the_asserts_a_function_starts_with() {
    let doc = doc(
        "struct Box:\n    w: int\nimpl Box:\n    fn grow(self, by: int) -> Box:\n        \
         assert by >= 1\n        ret Box(w=self.w + by)\n\
         fn take(xs: list[int], n: int) -> int:\n    assert n >= 0\n    \
         assert n <= xs.len(), \"too few\"\n    print(n)\n    assert n > 1\n    ret xs[n]\n\
         b = Box(w=1).grow(2)\nprint(take([1, 2], 1), b.w)\n",
    );
    // and the asserts right before its last `ret`, its postconditions
    assert_eq!(
        hover_text(&doc, at(14, 7)).unwrap(),
        "```stone\nfn take(xs: list[int], n: int) -> int\n    assert n >= 0\n    \
         assert n <= xs.len()\n    ...\n    assert n > 1\n    ret xs[n]\n```"
    );
    assert_eq!(
        hover_text(&doc, at(13, 14)).unwrap(),
        "```stone\nfn Box.grow(self, by: int) -> Box\n    assert by >= 1\n```"
    );
}

#[test]
fn hover_shows_variables_with_their_kind() {
    let doc = doc(SOURCE);
    assert_eq!(
        hover_text(&doc, at(3, 11)).unwrap(),
        "```stone\n(parameter) a: int\n```"
    );
    assert_eq!(
        hover_text(&doc, at(4, 9)).unwrap(),
        "```stone\n(local) sum: int\n```"
    );
    assert_eq!(
        hover_text(&doc, at(1, 1)).unwrap(),
        "```stone\n(global) total: int\n```"
    );
}

const DOCUMENTED: &str = "\
// the largest value tried
limit = 3

// how many times `n` halves
// before it reaches 1
//
// `n` must be positive.
fn halvings(n: int) -> int:
    // the count so far
    count = 0
    while n > 1:
        n = n / 2
        count = count + 1
    ret count
print(halvings(limit))
";

#[test]
fn hover_shows_the_comment_above_a_function() {
    let doc = doc(DOCUMENTED);
    assert_eq!(
        hover_text(&doc, at(8, 5)).unwrap(),
        "```stone\nfn halvings(n: int) -> int\n```\n\
         how many times `n` halves\nbefore it reaches 1\n\n`n` must be positive."
    );
}

#[test]
fn hover_shows_the_comment_above_a_variable() {
    let doc = doc(DOCUMENTED);
    assert_eq!(
        hover_text(&doc, at(2, 1)).unwrap(),
        "```stone\n(global) limit: int\n```\nthe largest value tried"
    );
    assert_eq!(
        hover_text(&doc, at(10, 5)).unwrap(),
        "```stone\n(local) count: int\n```\nthe count so far"
    );
}

#[test]
fn hover_on_a_use_shows_the_definitions_comment() {
    let doc = doc(DOCUMENTED);
    assert_eq!(
        hover_text(&doc, at(15, 16)).unwrap(),
        "```stone\n(global) limit: int\n```\nthe largest value tried"
    );
    assert!(
        hover_text(&doc, at(15, 7))
            .unwrap()
            .ends_with("`n` must be positive."),
    );
}

#[test]
fn a_blank_line_detaches_a_comment() {
    let doc = doc("// about nothing\n\nx = 1\n");
    assert_eq!(
        hover_text(&doc, at(3, 1)).unwrap(),
        "```stone\n(global) x: int\n```"
    );
}

#[test]
fn a_trailing_comment_is_not_documentation() {
    let doc = doc("y = 1 // about y\nx = 1\n");
    assert_eq!(
        hover_text(&doc, at(2, 1)).unwrap(),
        "```stone\n(global) x: int\n```"
    );
}

#[test]
fn only_a_definition_that_starts_its_line_is_documented() {
    let doc = doc("// about the loop\nfor i in range(3):\n    print(i)\n");
    assert_eq!(
        hover_text(&doc, at(2, 5)).unwrap(),
        "```stone\n(global) i: int\n```"
    );
}

#[test]
fn parameters_have_no_documentation() {
    let doc = doc("// about f\nfn f(n: int) -> int:\n    ret n\nprint(f(1))\n");
    assert_eq!(
        hover_text(&doc, at(2, 7)).unwrap(),
        "```stone\n(parameter) n: int\n```"
    );
}

const DEFINITIONS: &str = "\
// a place on the plane
pub struct Point:
    // how far across
    x: float
// what can be drawn
enum Shape:
    // a single point
    Dot
// a thing with a name
pub trait Named:
    fn name(self) -> str
// the answer to everything
const answer = 42
// the answer, shared
pub const shared = 7
p = Point(x=1.0)
s = Shape.Dot
print(p.x, answer, shared, s)
";

#[test]
fn every_kind_of_definition_shows_its_comment() {
    let doc = doc(DEFINITIONS);
    assert!(diagnostics(&doc).is_empty(), "{:?}", diagnostics(&doc));
    let ends = |line: u32, col: u32, comment: &str| {
        let text = hover_text(&doc, at(line, col)).unwrap();
        assert!(text.ends_with(&format!("```\n{comment}")), "{text}");
    };
    ends(2, 12, "a place on the plane");
    ends(4, 5, "how far across");
    ends(6, 6, "what can be drawn");
    ends(8, 5, "a single point");
    ends(10, 11, "a thing with a name");
    ends(13, 7, "the answer to everything");
    ends(15, 11, "the answer, shared");
    // and every use shows it too
    ends(16, 5, "a place on the plane");
    ends(18, 9, "how far across");
}

const PARAMETERS: &str = "\
// how many times `n` halves
// `n`: the number to halve,
//     which must be positive
// `base`: what it divides by
//
// counts whole steps only
fn halvings(n: int, base: int) -> int:
    ret n / base
print(halvings(8, 2))
";

#[test]
fn a_functions_comment_documents_its_parameters() {
    let doc = doc(PARAMETERS);
    assert_eq!(
        hover_text(&doc, at(7, 5)).unwrap(),
        "```stone\nfn halvings(n: int, base: int) -> int\n```\n\
         how many times `n` halves\n\ncounts whole steps only\n\n\
         **Parameters**\n\n\
         - `n`: the number to halve, which must be positive\n\
         - `base`: what it divides by"
    );
    assert_eq!(
        hover_text(&doc, at(7, 14)).unwrap(),
        "```stone\n(parameter) n: int\n```\nthe number to halve, which must be positive"
    );
    assert_eq!(
        hover_text(&doc, at(8, 13)).unwrap(),
        "```stone\n(parameter) base: int\n```\nwhat it divides by"
    );
}

/// Returns the Markdown documentation of the completion item labeled `label`.
fn completion_documentation(doc: &Document, pos: Position, label: &str) -> String {
    let item = completion(doc, pos, &MapSources::default())
        .into_iter()
        .find(|item| item.label == label)
        .unwrap_or_else(|| panic!("no completion '{label}'"));
    match item.documentation {
        Some(Documentation::MarkupContent(markup)) => markup.value,
        other => panic!("'{label}' has documentation {other:?}"),
    }
}

#[test]
fn completions_carry_documentation() {
    let doc = doc(PARAMETERS);
    let text = completion_documentation(&doc, at(9, 1), "halvings");
    assert!(text.starts_with("how many times `n` halves"), "{text}");
    let text = completion_documentation(&doc, at(9, 1), "print");
    assert!(!text.is_empty());
    let doc = self::doc(
        "// about points\nstruct P:\n    // across\n    x: int\np = P(x=1)\np.x\n\"s\".len()\n",
    );
    assert_eq!(completion_documentation(&doc, at(6, 3), "x"), "across");
    let text = completion_documentation(&doc, at(7, 5), "len");
    assert!(!text.is_empty());
    assert_eq!(
        completion_documentation(&doc, at(6, 1), "P"),
        "about points"
    );
}

const GENERIC_CALLS: &str = "\
fn first[T](xs: list[T]) -> T:
    ret xs[0]
fn wrap[U](x: U) -> list[U]:
    ret [first([x])]
struct Box[T]:
    item: T
impl Box:
    fn map[R](self, f: fn(T) -> R) -> Box[R]:
        ret Box(item=f(self.item))
print(first([1, 2]), wrap(\"a\"))
b = Box(item=2).map(|n| n > 1)
print(b)
";

#[test]
fn hover_on_a_generic_call_shows_its_types() {
    let doc = doc(GENERIC_CALLS);
    assert_eq!(
        hover_text(&doc, at(10, 7)).unwrap(),
        "```stone\nfn first[T](xs: list[T]) -> T\n\n// T = int\nfn first(xs: list[int]) -> int\n```"
    );
    assert_eq!(
        hover_text(&doc, at(10, 23)).unwrap(),
        "```stone\nfn wrap[U](x: U) -> list[U]\n\n// U = str\nfn wrap(x: str) -> list[str]\n```"
    );
    let text = hover_text(&doc, at(11, 17)).unwrap();
    assert!(
        text.ends_with(
            "// T = int, R = bool\nfn Box.map(self, f: fn(int) -> bool) -> Box[bool]\n```"
        ),
        "{text}"
    );
    // a call in generic code has no types to show, nor has the definition
    assert_eq!(
        hover_text(&doc, at(4, 11)).unwrap(),
        "```stone\nfn first[T](xs: list[T]) -> T\n```"
    );
    assert_eq!(
        hover_text(&doc, at(1, 4)).unwrap(),
        "```stone\nfn first[T](xs: list[T]) -> T\n```"
    );
}

#[test]
fn hover_documents_builtins() {
    let text = hover_text(&doc(SOURCE), at(7, 2)).unwrap();
    assert!(
        text.starts_with("```stone\nprint(values...)\n```\n"),
        "{text}"
    );
}

#[test]
fn hover_documents_methods() {
    // the `len` in `"é".len()`
    let text = hover_text(&doc(SOURCE), at(7, 18)).unwrap();
    assert!(
        text.starts_with(
            "```stone\n(str | bytes | list[T] | map[K, V] | set[T]).len() -> int\n```\n"
        ),
        "{text}"
    );
    // a variable named like a method is still a variable
    let text = hover_text(&doc("len = 1\nx = len\n"), at(2, 5)).unwrap();
    assert_eq!(text, "```stone\n(global) len: int\n```");
}

const TYPES: &str = "\
fn f(x: int, xs: list[int], m: map[str, int]) -> str:
    ret str(int(2.5))
";

#[test]
fn hover_documents_builtin_types_where_they_are_written() {
    let doc = doc(TYPES);
    let starts = |pos: Position, code: &str| {
        let text = hover_text(&doc, pos).unwrap();
        assert!(
            text.starts_with(&format!("```stone\n{code}\n```\n")),
            "{text}"
        );
    };
    starts(at(1, 9), "int");
    starts(at(1, 18), "list[T]");
    starts(at(1, 32), "map[K, V]");
    starts(at(1, 50), "str");
    // a type name followed by `(` is the conversion
    starts(at(2, 9), "str(value) -> str");
    starts(
        at(2, 13),
        "int(value: int) -> int | int(value: float | str) -> result[int, str]",
    );
}

#[test]
fn definition_of_a_builtin_type_opens_its_line_in_the_reference_file() {
    let reference: Uri = "file:///cache/builtins.stn".parse().unwrap();
    let builtins = Builtins::new(reference.clone());
    let doc = doc(TYPES);
    let text = stone::stdlib::builtins_reference();
    let line_of = |prefix: &str| text.lines().position(|l| l.starts_with(prefix)).unwrap() as u32;

    let location = definition(&doc, &uri(), at(1, 50), Some(&builtins)).unwrap();
    assert_eq!(location.uri, reference);
    let line = text.lines().position(|l| l == "// str").unwrap() as u32;
    assert_eq!(
        location.range,
        Range::new(Position::new(line, 3), Position::new(line, 6))
    );
    let list = definition(&doc, &uri(), at(1, 18), Some(&builtins)).unwrap();
    let line = line_of("// list[T]");
    assert_eq!(
        list.range,
        Range::new(Position::new(line, 3), Position::new(line, 7))
    );
    // `str(` still leads to the function
    let call = definition(&doc, &uri(), at(2, 9), Some(&builtins)).unwrap();
    assert_eq!(call.range.start.line, line_of("// str("));
}

const HANDLES: &str = "\
use net
fn f(c: socket, l: listener, data: bytes, g: fn(int) -> str):
    print(c, l, data, g(1))
";

#[test]
fn hover_documents_net_bytes_and_function_types() {
    let doc = doc(HANDLES);
    let starts = |pos: Position, code: &str| {
        let text = hover_text(&doc, pos).unwrap();
        assert!(
            text.starts_with(&format!("```stone\n{code}\n```\n")),
            "{text}"
        );
    };
    starts(at(2, 9), "socket");
    starts(at(2, 20), "listener");
    starts(at(2, 36), "bytes");
    starts(at(2, 46), "fn(T1, ...) -> R");
    // the `fn` that starts a definition is only the keyword
    assert_eq!(hover(&doc, at(2, 1)), None);
    let reference: Uri = "file:///cache/builtins.stn".parse().unwrap();
    let builtins = Builtins::new(reference.clone());
    let text = stone::stdlib::builtins_reference();
    let line = text
        .lines()
        .position(|l| l == "// fn(T1, ...) -> R")
        .unwrap() as u32;
    let location = definition(&doc, &uri(), at(2, 46), Some(&builtins)).unwrap();
    assert_eq!(
        (location.uri, location.range),
        (
            reference,
            Range::new(Position::new(line, 3), Position::new(line, 5))
        )
    );
}

#[test]
fn hover_shows_the_type_of_other_expressions() {
    // the `+` in `a + b`
    assert_eq!(
        hover_text(&doc(SOURCE), at(3, 13)).unwrap(),
        "```stone\nint\n```"
    );
}

#[test]
fn hover_on_nothing_is_empty() {
    assert_eq!(hover(&doc(SOURCE), at(2, 1)), None);
}

const VALUES: &str = "\
fn double(x: int) -> int:
    ret x * 2
fn apply(f: fn(int) -> int, x: int) -> int:
    ret f(x)
g = double
print(apply(double, 1), g(2))
";

#[test]
fn function_values_hover_with_their_type_and_lead_to_their_function() {
    let doc = doc(VALUES);
    assert_eq!(
        hover_text(&doc, at(3, 10)).unwrap(),
        "```stone\n(parameter) f: fn(int) -> int\n```"
    );
    assert_eq!(
        hover_text(&doc, at(5, 1)).unwrap(),
        "```stone\n(global) g: fn(int) -> int\n```"
    );
    // `double` named as a value is the function
    assert_eq!(
        hover_text(&doc, at(6, 14)).unwrap(),
        "```stone\nfn double(x: int) -> int\n```"
    );
    let location = definition(&doc, &uri(), at(5, 6), None).unwrap();
    assert_eq!(
        location.range,
        Range::new(Position::new(0, 3), Position::new(0, 9))
    );
    let starts: Vec<Position> = references(&doc, &uri(), at(1, 5), false)
        .into_iter()
        .map(|l| l.range.start)
        .collect();
    assert_eq!(starts, [Position::new(4, 4), Position::new(5, 12)]);
}

#[test]
fn definition_jumps_to_the_name() {
    let doc = doc(SOURCE);
    let location = definition(&doc, &uri(), at(6, 14), None).unwrap();
    assert_eq!(
        location.range,
        Range::new(Position::new(1, 3), Position::new(1, 6))
    );
    assert_eq!(location.uri, uri());
    // without the reference file, builtins have nowhere to go
    assert_eq!(definition(&doc, &uri(), at(7, 2), None), None);
}

#[test]
fn definition_of_a_builtin_opens_the_reference_file() {
    let reference: Uri = "file:///cache/builtins.stn".parse().unwrap();
    let builtins = Builtins::new(reference.clone());
    let doc = doc(SOURCE);

    let location = definition(&doc, &uri(), at(7, 2), Some(&builtins)).unwrap();
    assert_eq!(location.uri, reference);
    // the `print` in the reference's `// print(values...) -> none` line
    let text = stone::stdlib::builtins_reference();
    let line = text
        .lines()
        .position(|l| l.starts_with("// print("))
        .unwrap() as u32;
    assert_eq!(
        location.range,
        Range::new(Position::new(line, 3), Position::new(line, 8))
    );

    // the `len` in the reference's `// (str | bytes | list[T] | map[K, V] | set[T]).len() -> int`
    // line
    let len = definition(&doc, &uri(), at(7, 18), Some(&builtins)).unwrap();
    let line = text
        .lines()
        .position(|l| l.starts_with("// (str | bytes | list[T] | map[K, V] | set[T]).len("))
        .unwrap() as u32;
    assert_eq!(
        len.range,
        Range::new(Position::new(line, 48), Position::new(line, 51))
    );
}

#[test]
fn references_list_every_use() {
    let doc = doc(SOURCE);
    let starts = |include: bool| -> Vec<Position> {
        references(&doc, &uri(), at(6, 5), include)
            .into_iter()
            .map(|l| l.range.start)
            .collect()
    };
    assert_eq!(
        starts(true),
        [
            Position::new(0, 0),
            Position::new(5, 4),
            Position::new(5, 16),
            Position::new(6, 6)
        ]
    );
    assert_eq!(starts(false).len(), 3);
}

#[test]
fn rename_edits_every_reference() {
    let doc = doc(SOURCE);
    let edit = rename(&doc, &uri(), at(3, 5), "result").unwrap();
    let edits = &edit.changes.unwrap()[&uri()];
    let starts: Vec<Position> = edits.iter().map(|e| e.range.start).collect();
    assert_eq!(starts, [Position::new(2, 4), Position::new(3, 8)]);
    assert!(edits.iter().all(|e| e.new_text == "result"));
}

#[test]
fn rename_edits_an_augmented_name_once() {
    let doc = doc("total = 0\ntotal += 2\nprint(total)\n");
    let edit = rename(&doc, &uri(), at(2, 1), "sum").unwrap();
    let edits = &edit.changes.unwrap()[&uri()];
    let starts: Vec<Position> = edits.iter().map(|e| e.range.start).collect();
    assert_eq!(
        starts,
        [
            Position::new(0, 0),
            Position::new(1, 0),
            Position::new(2, 6)
        ]
    );
}

#[test]
fn names_inside_a_strings_values_work_like_any_other() {
    let doc = doc("count = 2\nprint(\"{count} and {count + 1}\")\n");
    assert_eq!(
        hover_text(&doc, at(2, 9)).unwrap(),
        "```stone\n(global) count: int\n```"
    );
    let location = definition(&doc, &uri(), at(2, 21), None).unwrap();
    assert_eq!(
        location.range,
        Range::new(Position::new(0, 0), Position::new(0, 5))
    );
    let edit = rename(&doc, &uri(), at(2, 9), "n").unwrap();
    let edits = &edit.changes.unwrap()[&uri()];
    let starts: Vec<Position> = edits.iter().map(|e| e.range.start).collect();
    assert_eq!(
        starts,
        [
            Position::new(0, 0),
            Position::new(1, 8),
            Position::new(1, 20)
        ]
    );
}

#[test]
fn features_work_while_a_value_in_a_string_is_typed() {
    let doc = doc("xs = [1]\ncount = 2\nprint(\"{xs.\nprint(\"{count}\")\n");
    assert_eq!(diagnostics(&doc).len(), 1);
    let labels = |pos: Position| -> Vec<String> {
        completion(&doc, pos, &MapSources::default())
            .into_iter()
            .map(|item| item.label)
            .collect()
    };
    // the unfinished value still knows what `xs` is
    let methods = labels(at(3, 12));
    assert!(methods.contains(&"append".to_string()), "{methods:?}");
    assert!(!methods.contains(&"strip".to_string()), "{methods:?}");
    assert!(labels(at(3, 9)).contains(&"count".to_string()));
    // and the rest of the file is still checked
    assert_eq!(
        hover_text(&doc, at(4, 10)).unwrap(),
        "```stone\n(global) count: int\n```"
    );
}

const TEXT: &str = "\
x = 1 // print the total
print(\"print {x} it\")
s = \"a // b {x}\"
d = b\"print\"
";

#[test]
fn the_text_of_a_string_and_a_comment_are_not_code() {
    let doc = doc(TEXT);
    let builtins = Builtins::new("file:///cache/builtins.stn".parse().unwrap());
    // a word of a string's text is only part of the string
    assert_eq!(hover_text(&doc, at(2, 9)).unwrap(), "```stone\nstr\n```");
    assert_eq!(definition(&doc, &uri(), at(2, 9), Some(&builtins)), None);
    assert_eq!(hover_text(&doc, at(4, 8)).unwrap(), "```stone\nbytes\n```");
    // and a comment is nothing
    assert_eq!(hover(&doc, at(1, 11)), None);
    assert_eq!(definition(&doc, &uri(), at(1, 11), Some(&builtins)), None);
    let labels = |pos: Position| -> Vec<String> {
        completion(&doc, pos, &MapSources::default())
            .into_iter()
            .map(|item| item.label)
            .collect()
    };
    assert_eq!(labels(at(2, 10)), Vec::<String>::new());
    assert_eq!(labels(at(1, 12)), Vec::<String>::new());
    // a value in a string is code, up to the brace that ends it
    assert!(labels(at(2, 16)).contains(&"x".to_string()));
    assert_eq!(
        hover_text(&doc, at(2, 15)).unwrap(),
        "```stone\n(global) x: int\n```"
    );
    // and a `//` in a string's text starts no comment
    assert_eq!(
        hover_text(&doc, at(3, 14)).unwrap(),
        "```stone\n(global) x: int\n```"
    );
}

#[test]
fn rename_rejects_bad_names() {
    let doc = doc(SOURCE);
    assert_eq!(
        rename(&doc, &uri(), at(3, 5), "ret").unwrap_err(),
        "'ret' is a keyword"
    );
    assert_eq!(
        rename(&doc, &uri(), at(3, 5), "2x").unwrap_err(),
        "'2x' is not a valid name"
    );
    assert_eq!(
        rename(&doc, &uri(), at(3, 5), "print").unwrap_err(),
        "'print' is a builtin"
    );
    // `a` is already a parameter where `sum` is used
    assert_eq!(
        rename(&doc, &uri(), at(3, 5), "a").unwrap_err(),
        "'a' is already defined here"
    );
    assert_eq!(
        rename(&doc, &uri(), at(2, 1), "x").unwrap_err(),
        "nothing to rename here"
    );
}

#[test]
fn prepare_rename_finds_the_name() {
    let doc = doc(SOURCE);
    assert_eq!(
        prepare_rename(&doc, at(6, 14)),
        Some(PrepareRenameResponse::Range(Range::new(
            Position::new(5, 12),
            Position::new(5, 15)
        )))
    );
    assert_eq!(prepare_rename(&doc, at(7, 2)), None);
}

#[test]
fn document_symbols_nest_locals_in_functions() {
    let symbols = document_symbols(&doc(SOURCE));
    let outline: Vec<(String, SymbolKind, Vec<String>)> = symbols
        .into_iter()
        .map(|s| {
            let children = s
                .children
                .unwrap_or_default()
                .into_iter()
                .map(|c| c.name)
                .collect();
            (s.name, s.kind, children)
        })
        .collect();
    assert_eq!(
        outline,
        [
            ("total".to_string(), SymbolKind::VARIABLE, vec![]),
            (
                "add".to_string(),
                SymbolKind::FUNCTION,
                vec!["a".to_string(), "b".to_string(), "sum".to_string()]
            ),
            ("i".to_string(), SymbolKind::VARIABLE, vec![]),
        ]
    );
}

#[test]
fn document_symbols_show_a_test_block_by_its_description() {
    let source = "\
fn double(x: int) -> int:
    ret x * 2

test \"doubles a number\":
    n = double(2)
    assert n == 4
";
    let doc = doc(source);
    let outline: Vec<(String, SymbolKind, Vec<String>)> = document_symbols(&doc)
        .into_iter()
        .map(|s| {
            let children = s
                .children
                .unwrap_or_default()
                .into_iter()
                .map(|c| c.name)
                .collect();
            (s.name, s.kind, children)
        })
        .collect();
    assert_eq!(
        outline,
        [
            (
                "double".to_string(),
                SymbolKind::FUNCTION,
                vec!["x".to_string()]
            ),
            (
                "test \"doubles a number\"".to_string(),
                SymbolKind::METHOD,
                vec!["n".to_string()]
            ),
        ]
    );
    let labels: Vec<String> = completion(&doc, at(5, 9), &MapSources::default())
        .into_iter()
        .map(|item| item.label)
        .collect();
    assert!(labels.contains(&"double".to_string()), "{labels:?}");
    assert!(!labels.iter().any(|l| l.contains("test.")), "{labels:?}");
    let shown = hover(&doc, at(4, 8)).map(|h| format!("{:?}", h.contents));
    assert_eq!(shown, None);
}

#[test]
fn completion_offers_what_is_in_scope() {
    let doc = doc(SOURCE);
    let labels = |pos: Position| -> Vec<(String, Option<CompletionItemKind>)> {
        completion(&doc, pos, &MapSources::default())
            .into_iter()
            .map(|item| (item.label, item.kind))
            .collect()
    };
    let inside = labels(at(3, 5));
    assert!(inside.contains(&("sum".to_string(), Some(CompletionItemKind::VARIABLE))));
    assert!(inside.contains(&("a".to_string(), Some(CompletionItemKind::VARIABLE))));
    assert!(inside.contains(&("add".to_string(), Some(CompletionItemKind::FUNCTION))));
    assert!(inside.contains(&("print".to_string(), Some(CompletionItemKind::FUNCTION))));
    assert!(inside.contains(&("while".to_string(), Some(CompletionItemKind::KEYWORD))));

    let outside = labels(at(7, 1));
    assert!(!outside.iter().any(|(label, _)| label == "sum"));
    assert!(outside.iter().any(|(label, _)| label == "total"));
}

#[test]
fn completion_after_a_dot_offers_methods() {
    let untyped = doc("ys.\n");
    let doc = doc("xs = []\nxs.\nxs.le\n");
    let labels = |pos: Position| -> Vec<(String, Option<CompletionItemKind>)> {
        completion(&doc, pos, &MapSources::default())
            .into_iter()
            .map(|item| (item.label, item.kind))
            .collect()
    };
    let methods: Vec<_> = [
        "len",
        "append",
        "pop",
        "insert",
        "extend",
        "sort",
        "sort_by_key",
        "map",
        "filter",
        "any",
        "all",
        "min_by_key",
        "max_by_key",
        "strip",
        "split",
        "splitlines",
        "join",
        "find",
        "rfind",
        "count",
        "replace",
        "lower",
        "upper",
        "startswith",
        "endswith",
        "is_some",
        "is_none",
        "unwrap",
        "unwrap_or",
        "is_ok",
        "is_err",
        "unwrap_err",
        "ok",
        "err",
        "contains",
        "get",
        "keys",
        "values",
        "items",
        "add",
        "remove",
        "union",
        "intersection",
        "difference",
        "is_subset",
        "is_superset",
        "is_disjoint",
        "eq",
        "cmp",
        "min",
        "max",
        "clamp",
        "abs",
        "floor",
        "trailing_zeros",
        "leading_zeros",
        "display",
        "send",
        "read_line",
        "read",
        "read_all",
        "accept",
        "port",
        "close",
        "bytes",
        "text",
        "u16_le",
        "u32_le",
        "u64_le",
        "set_timeout",
        "send_bytes",
        "read_bytes",
        "read_exact",
        "read_all_bytes",
    ]
    .iter()
    .map(|name| (name.to_string(), Some(CompletionItemKind::METHOD)))
    .collect();
    // a list offers the list methods, even once a name is started, and display, as every
    // value does
    let mut list_methods = methods[..13].to_vec();
    list_methods.push(("contains".to_string(), Some(CompletionItemKind::METHOD)));
    list_methods.push(("display".to_string(), Some(CompletionItemKind::METHOD)));
    assert_eq!(labels(at(2, 4)), list_methods);
    assert_eq!(labels(at(3, 6)), list_methods);
    // and a receiver of unknown type offers every method
    let unknown: Vec<_> = completion(&untyped, at(1, 4), &MapSources::default())
        .into_iter()
        .map(|item| (item.label, item.kind))
        .collect();
    assert_eq!(unknown, methods);
    // and methods are not offered as functions
    let outside = labels(at(1, 1));
    assert!(!outside.iter().any(|(label, _)| label == "len"));
}

#[test]
fn completion_after_a_dot_offers_the_methods_of_the_receivers_type() {
    let doc = doc(
        "xs = [1]\nxs.\ns = \"a\"\ns.\nm = {\"a\": 1}\nm.\no = some(1)\no.\nn = 1\nn.\n\
         r = int(\"1\")\nr.\nt = {1}\nt.\n",
    );
    let labels = |pos: Position| -> Vec<String> {
        completion(&doc, pos, &MapSources::default())
            .into_iter()
            .map(|item| item.label)
            .collect()
    };
    assert_eq!(
        labels(at(2, 4)),
        [
            "len",
            "append",
            "pop",
            "insert",
            "extend",
            "sort",
            "sort_by_key",
            "map",
            "filter",
            "any",
            "all",
            "min_by_key",
            "max_by_key",
            "contains",
            "display"
        ]
    );
    assert_eq!(
        labels(at(4, 3)),
        [
            "len",
            "strip",
            "split",
            "splitlines",
            "join",
            "find",
            "rfind",
            "count",
            "replace",
            "lower",
            "upper",
            "startswith",
            "endswith",
            "contains",
            "eq",
            "cmp",
            "min",
            "max",
            "clamp",
            "display",
            "bytes"
        ]
    );
    assert_eq!(
        labels(at(6, 3)),
        [
            "len", "pop", "contains", "get", "keys", "values", "items", "display"
        ]
    );
    assert_eq!(
        labels(at(8, 3)),
        ["is_some", "is_none", "unwrap", "unwrap_or", "eq", "display"]
    );
    // a number has the methods of the prelude's traits, and its own
    assert_eq!(
        labels(at(10, 3)),
        [
            "eq",
            "cmp",
            "min",
            "max",
            "clamp",
            "abs",
            "floor",
            "trailing_zeros",
            "leading_zeros",
            "display"
        ]
    );
    assert_eq!(
        labels(at(12, 3)),
        [
            "unwrap",
            "unwrap_or",
            "is_ok",
            "is_err",
            "unwrap_err",
            "ok",
            "err",
            "eq",
            "display"
        ]
    );
    assert_eq!(
        labels(at(14, 3)),
        [
            "len",
            "contains",
            "add",
            "remove",
            "union",
            "intersection",
            "difference",
            "is_subset",
            "is_superset",
            "is_disjoint",
            "display"
        ]
    );
}

#[test]
fn completion_details_show_types() {
    let doc = doc(SOURCE);
    let add = completion(&doc, at(7, 1), &MapSources::default())
        .into_iter()
        .find(|item| item.label == "add")
        .unwrap();
    assert_eq!(add.detail.as_deref(), Some("fn add(a: int, b: int) -> int"));
}

#[test]
fn a_function_returning_none_shows_no_return_type() {
    let doc = doc("fn greet(name: str):\n    print(name)\ngreet(\"bo\")\n");
    assert_eq!(
        hover_text(&doc, at(3, 2)).unwrap(),
        "```stone\nfn greet(name: str)\n```"
    );
}

#[test]
fn features_still_work_around_a_syntax_error() {
    let doc = doc("fn f(a: int) -> int:\n    ret a\nx = \nprint(f(1))\n");
    assert_eq!(diagnostics(&doc).len(), 1);
    assert_eq!(
        hover_text(&doc, at(4, 7)).unwrap(),
        "```stone\nfn f(a: int) -> int\n```"
    );
}

#[test]
fn features_work_inside_a_function_with_a_syntax_error() {
    let doc = doc("fn f(a: int) -> int:\n    x = \n    ret a\nprint(f(1))\n");
    assert_eq!(diagnostics(&doc).len(), 1);
    assert_eq!(
        hover_text(&doc, at(3, 9)).unwrap(),
        "```stone\n(parameter) a: int\n```"
    );
}

// programs of several files

const MAIN: &str = "\
use util
use util.twice as double

print(util.twice(1), double(2))
";

const UTIL: &str = "\
// doubles x
pub fn twice(x: int) -> int:
    ret helper(x) * 2

fn helper(x: int) -> int:
    ret x
";

/// Builds in-memory sources for a project under `/p`.
fn project(files: &[(&str, &str)]) -> MapSources {
    let mut sources = MapSources::default();
    for (path, text) in files {
        sources.insert(format!("/p/{path}"), *text);
    }
    sources
}

/// Opens the file at `/p/<path>` of a project, as part of the program it belongs to.
fn project_doc(path: &str, files: &[(&str, &str)]) -> Document {
    let path = format!("/p/{path}");
    Document::in_program(Path::new(&path), &project(files), Encoding::Utf16)
        .expect("the file should exist")
}

fn uri_of(path: &str) -> Uri {
    format!("file:///p/{path}").parse().unwrap()
}

#[test]
fn diagnostics_only_cover_their_own_file() {
    let files = [
        ("main.stn", MAIN),
        ("util.stn", "pub fn twice(x):\n    ret x +\n"),
    ];
    assert_eq!(diagnostics(&project_doc("main.stn", &files)), []);
    let in_util = diagnostics(&project_doc("util.stn", &files));
    assert_eq!(in_util.len(), 1);
    assert_eq!(in_util[0].range.start, Position::new(1, 11));
}

#[test]
fn a_module_is_checked_as_part_of_the_program_that_uses_it() {
    // `twice` is only called with an int from main.stn, so `x` is an int in util.stn
    let doc = project_doc("util.stn", &[("main.stn", MAIN), ("util.stn", UTIL)]);
    assert_eq!(diagnostics(&doc), []);
    assert_eq!(
        hover_text(&doc, at(3, 16)).unwrap(),
        "```stone\n(parameter) x: int\n```"
    );
}

#[test]
fn a_module_the_program_does_not_use_yet_is_checked_from_the_root() {
    let files = [
        ("main.stn", "print(1)\n"),
        ("geometry/vec.stn", "pub fn zero() -> int:\n    ret 0\n"),
        (
            "geometry/shapes.stn",
            "use geometry.vec\n\npub fn area() -> int:\n    ret vec.zero()\n",
        ),
    ];
    assert_eq!(diagnostics(&project_doc("geometry/shapes.stn", &files)), []);
}

#[test]
fn definition_jumps_into_another_file() {
    let doc = project_doc("main.stn", &[("main.stn", MAIN), ("util.stn", UTIL)]);
    let location = definition(&doc, &uri_of("main.stn"), at(4, 13), None).unwrap();
    assert_eq!(location.uri, uri_of("util.stn"));
    assert_eq!(
        location.range,
        Range::new(Position::new(1, 7), Position::new(1, 12))
    );
}

#[test]
fn definition_of_a_use_path_opens_what_it_names() {
    let doc = project_doc("main.stn", &[("main.stn", MAIN), ("util.stn", UTIL)]);
    let module = definition(&doc, &uri_of("main.stn"), at(1, 6), None).unwrap();
    assert_eq!(module.uri, uri_of("util.stn"));
    assert_eq!(module.range.start, Position::new(0, 0));

    let function = definition(&doc, &uri_of("main.stn"), at(2, 11), None).unwrap();
    assert_eq!(function.uri, uri_of("util.stn"));
    assert_eq!(function.range.start, Position::new(1, 7));
}

#[test]
fn hover_on_an_imported_function_shows_its_comment() {
    let doc = project_doc("main.stn", &[("main.stn", MAIN), ("util.stn", UTIL)]);
    assert_eq!(
        hover_text(&doc, at(4, 13)).unwrap(),
        "```stone\nfn util.twice(x: int) -> int\n```\ndoubles x"
    );
}

#[test]
fn references_span_every_file() {
    let doc = project_doc("util.stn", &[("main.stn", MAIN), ("util.stn", UTIL)]);
    let locations: Vec<(Uri, Position)> = references(&doc, &uri_of("util.stn"), at(2, 10), true)
        .into_iter()
        .map(|l| (l.uri, l.range.start))
        .collect();
    assert_eq!(
        locations,
        [
            (uri_of("main.stn"), Position::new(3, 11)),
            (uri_of("main.stn"), Position::new(3, 21)),
            (uri_of("util.stn"), Position::new(1, 7)),
        ]
    );
}

#[test]
fn rename_edits_every_file_but_leaves_aliases() {
    let doc = project_doc("main.stn", &[("main.stn", MAIN), ("util.stn", UTIL)]);
    let edit = rename(&doc, &uri_of("main.stn"), at(4, 13), "triple").unwrap();
    let starts = |path: &str| -> Vec<Position> {
        let mut starts: Vec<Position> = edit.changes.as_ref().unwrap()[&uri_of(path)]
            .iter()
            .map(|e| e.range.start)
            .collect();
        starts.sort_by_key(|p| (p.line, p.character));
        starts
    };
    assert_eq!(starts("util.stn"), [Position::new(1, 7)]);
    // the `twice` of `use util.twice as double` and of `util.twice(1)`, but not `double(2)`
    assert_eq!(
        starts("main.stn"),
        [Position::new(1, 9), Position::new(3, 11)]
    );
}

#[test]
fn rename_checks_names_in_the_definitions_file() {
    let doc = project_doc("main.stn", &[("main.stn", MAIN), ("util.stn", UTIL)]);
    assert_eq!(
        rename(&doc, &uri_of("main.stn"), at(4, 13), "helper").unwrap_err(),
        "'helper' is already defined here"
    );
}

#[test]
fn document_symbols_of_a_module_use_its_own_names() {
    let doc = project_doc("util.stn", &[("main.stn", MAIN), ("util.stn", UTIL)]);
    let names: Vec<String> = document_symbols(&doc).into_iter().map(|s| s.name).collect();
    assert_eq!(names, ["twice", "helper"]);
    let names: Vec<String> = document_symbols(&project_doc(
        "main.stn",
        &[("main.stn", MAIN), ("util.stn", UTIL)],
    ))
    .into_iter()
    .map(|s| s.name)
    .collect();
    assert_eq!(names, Vec::<String>::new());
}

#[test]
fn completion_offers_imported_names() {
    let doc = project_doc("main.stn", &[("main.stn", MAIN), ("util.stn", UTIL)]);
    let items = completion(&doc, at(4, 1), &MapSources::default());
    let kind_of = |label: &str| items.iter().find(|i| i.label == label).and_then(|i| i.kind);
    assert_eq!(kind_of("util"), Some(CompletionItemKind::MODULE));
    assert_eq!(kind_of("double"), Some(CompletionItemKind::FUNCTION));
    assert_eq!(kind_of("helper"), None);
}

#[test]
fn completion_after_a_module_offers_its_public_functions() {
    let doc = project_doc("main.stn", &[("main.stn", MAIN), ("util.stn", UTIL)]);
    let labels: Vec<String> = completion(&doc, at(4, 12), &MapSources::default())
        .into_iter()
        .map(|i| i.label)
        .collect();
    assert_eq!(labels, ["twice"]);
}

#[test]
fn completion_in_a_use_offers_modules_and_directories() {
    let files = [
        ("main.stn", "use \nuse geometry.\n"),
        ("util.stn", UTIL),
        ("geometry/vec.stn", "pub fn zero() -> int:\n    ret 0\n"),
    ];
    let doc = project_doc("main.stn", &files);
    let sources = project(&files);
    let labels = |pos: Position| -> Vec<(String, Option<CompletionItemKind>)> {
        let mut items: Vec<(String, Option<CompletionItemKind>)> = completion(&doc, pos, &sources)
            .into_iter()
            .map(|i| (i.label, i.kind))
            .collect();
        items.sort_by(|a, b| a.0.cmp(&b.0));
        items
    };
    // the files and directories, plus every builtin module
    let mut expected = vec![
        ("geometry".to_string(), Some(CompletionItemKind::FOLDER)),
        ("util".to_string(), Some(CompletionItemKind::MODULE)),
    ];
    for module in &stone::stdlib::MODULES {
        expected.push((module.name.to_string(), Some(CompletionItemKind::MODULE)));
    }
    // and the modules written in stone
    for (module, _) in &stone::stdlib::SOURCE_MODULES {
        expected.push((module.to_string(), Some(CompletionItemKind::MODULE)));
    }
    expected.sort_by(|a, b| a.0.cmp(&b.0));
    assert_eq!(labels(at(1, 5)), expected);
    assert_eq!(
        labels(at(2, 14)),
        [("vec".to_string(), Some(CompletionItemKind::MODULE))]
    );
}

const STATS: &str = "\
// summary statistics
// for lists of ints

pub fn mean(xs: list[int]) -> int:
    ret xs[0]
";

#[test]
fn hover_on_a_module_shows_the_comment_at_the_top_of_its_file() {
    let main = "use stats\nuse stats as s\nprint(stats.mean([1]), s.mean([2]))\n";
    let doc = project_doc("main.stn", &[("main.stn", main), ("stats.stn", STATS)]);
    let expected = "```stone\nmodule stats\n```\nsummary statistics\nfor lists of ints";
    // the `use` path, the module before a `.`, and an alias for it
    assert_eq!(hover_text(&doc, at(1, 6)).unwrap(), expected);
    assert_eq!(hover_text(&doc, at(3, 8)).unwrap(), expected);
    assert_eq!(hover_text(&doc, at(3, 24)).unwrap(), expected);
}

#[test]
fn a_comment_right_above_a_definition_is_not_the_modules() {
    let doc = project_doc("main.stn", &[("main.stn", MAIN), ("util.stn", UTIL)]);
    assert_eq!(
        hover_text(&doc, at(4, 8)).unwrap(),
        "```stone\nmodule util\n```"
    );
}

const OS: &str = "use os\nuse os.env as getenv\nprint(os.pid(), getenv(\"HOME\"))\n";

#[test]
fn hover_documents_the_os_module() {
    let doc = doc(OS);
    // the `pid` in `os.pid()`, and `getenv`, bound to `os.env`
    let text = hover_text(&doc, at(3, 10)).unwrap();
    assert!(
        text.starts_with("```stone\nos.pid() -> int\n```\n"),
        "{text}"
    );
    let text = hover_text(&doc, at(3, 18)).unwrap();
    assert!(
        text.starts_with("```stone\nos.env(name: str) -> option[str]\n```\n"),
        "{text}"
    );
    // the module, in its `use` and before a `.`
    let expected = format!(
        "```stone\nmodule os\n```\n{}",
        stone::stdlib::os::MODULE_DOC
    );
    assert_eq!(hover_text(&doc, at(1, 5)).unwrap(), expected);
    assert_eq!(hover_text(&doc, at(3, 7)).unwrap(), expected);
}

#[test]
fn definition_of_the_os_module_opens_the_reference_file() {
    let reference: Uri = "file:///cache/builtins.stn".parse().unwrap();
    let builtins = Builtins::new(reference.clone());
    let doc = doc(OS);
    let text = stone::stdlib::builtins_reference();
    let line_of = |prefix: &str| text.lines().position(|l| l.starts_with(prefix)).unwrap() as u32;
    let range = |position: Position| {
        let location = definition(&doc, &uri(), position, Some(&builtins)).unwrap();
        assert_eq!(location.uri, reference);
        location.range
    };

    // `os.pid` in its signature line
    let line = line_of("// os.pid(");
    let pid = Range::new(Position::new(line, 3), Position::new(line, 9));
    assert_eq!(range(at(3, 10)), pid);
    // `os.env`, from the name it is bound to and from its `use`
    let line = line_of("// os.env(");
    let env = Range::new(Position::new(line, 3), Position::new(line, 9));
    assert_eq!(range(at(3, 18)), env);
    assert_eq!(range(at(2, 8)), env);
    // the module, from its `use` and before a `.`, goes to its heading
    let line = line_of("// The os module");
    let module = Range::new(Position::new(line, 7), Position::new(line, 9));
    assert_eq!(range(at(1, 5)), module);
    assert_eq!(range(at(3, 7)), module);
}

#[test]
fn completion_after_os_offers_its_functions() {
    let doc = doc("use os as system\nsystem.\n");
    let items = completion(&doc, at(2, 8), &MapSources::default());
    let labels: Vec<&str> = items.iter().map(|i| i.label.as_str()).collect();
    let expected: Vec<&str> = stone::stdlib::os::DOCS
        .iter()
        .map(|doc| doc.name.strip_prefix("os.").unwrap())
        .collect();
    assert_eq!(labels, expected);
    assert_eq!(items[0].kind, Some(CompletionItemKind::FUNCTION));
    assert_eq!(
        items[0].detail.as_deref(),
        Some("os.env(name: str) -> option[str]")
    );
}

#[test]
fn completion_offers_os_imports() {
    let doc = doc(OS);
    let items = completion(&doc, at(4, 1), &MapSources::default());
    let item = |label: &str| items.iter().find(|i| i.label == label).unwrap();
    assert_eq!(item("os").kind, Some(CompletionItemKind::MODULE));
    assert_eq!(item("os").detail.as_deref(), Some("module os"));
    assert_eq!(item("getenv").kind, Some(CompletionItemKind::FUNCTION));
    assert_eq!(
        item("getenv").detail.as_deref(),
        Some("os.env(name: str) -> option[str]")
    );
}

#[test]
fn completion_in_a_use_of_os_offers_its_functions() {
    let files = [("main.stn", "use os.\n")];
    let doc = project_doc("main.stn", &files);
    let labels: Vec<String> = completion(&doc, at(1, 8), &project(&files))
        .into_iter()
        .map(|i| i.label)
        .collect();
    assert_eq!(labels.len(), stone::stdlib::os::DOCS.len());
    assert!(labels.contains(&"env".to_string()), "{labels:?}");
}

#[test]
fn every_builtin_module_has_hover_completion_and_a_definition() {
    let reference: Uri = "file:///cache/builtins.stn".parse().unwrap();
    let builtins = Builtins::new(reference.clone());
    for module in &stone::stdlib::MODULES {
        let name = module.name;
        let function = module.functions[0]
            .name
            .strip_prefix(&format!("{name}."))
            .unwrap();
        let text = format!("use {name} as m\nm.\n");
        let doc = doc(&text);
        // the module, in its `use`
        let expected = format!("```stone\nmodule {name}\n```\n{}", module.doc);
        assert_eq!(
            hover_text(&doc, at(1, 5)).as_deref(),
            Some(expected.as_str())
        );
        let location = definition(&doc, &uri(), at(1, 5), Some(&builtins)).unwrap();
        assert_eq!(location.uri, reference, "{name}");
        // its functions after the name it is bound to
        let labels: Vec<String> = completion(&doc, at(2, 3), &MapSources::default())
            .into_iter()
            .map(|i| i.label)
            .collect();
        assert_eq!(labels.len(), module.functions.len(), "{name}: {labels:?}");
        assert!(labels.iter().any(|l| l == function), "{name}: {labels:?}");
    }
}

#[test]
fn math_constants_complete_and_hover_as_constants() {
    let doc = doc("use math\nuse math.tau\nx = math.pi + tau\nmath.\n");
    let items = completion(&doc, at(4, 6), &MapSources::default());
    let pi = items.iter().find(|i| i.label == "pi").unwrap();
    assert_eq!(pi.kind, Some(CompletionItemKind::CONSTANT));
    assert_eq!(pi.detail.as_deref(), Some("math.pi: float"));
    let sin = items.iter().find(|i| i.label == "sin").unwrap();
    assert_eq!(sin.kind, Some(CompletionItemKind::FUNCTION));
    // a constant imported by name
    let items = completion(&doc, at(4, 1), &MapSources::default());
    let tau = items.iter().find(|i| i.label == "tau").unwrap();
    assert_eq!(tau.kind, Some(CompletionItemKind::CONSTANT));
    let hover = hover_text(&doc, at(3, 11)).unwrap();
    assert!(
        hover.starts_with("```stone\nmath.pi: float\n```"),
        "{hover}"
    );
}

const ENUMS: &str = "\
enum Shape:
    Circle(float)
    Empty
s = Shape.Circle(1.0)
match s:
    case Shape.Circle(r):
        print(r)
    case Shape.Empty:
        print(0)
";

#[test]
fn hover_shows_an_enum_with_its_variants() {
    let doc = doc(ENUMS);
    assert_eq!(
        hover_text(&doc, at(1, 6)).unwrap(),
        "```stone\nenum Shape\n    Circle(float)\n    Empty\n```"
    );
    assert_eq!(
        hover_text(&doc, at(4, 12)).unwrap(),
        "```stone\nShape.Circle(float)\n```"
    );
    assert_eq!(
        hover_text(&doc, at(8, 16)).unwrap(),
        "```stone\nShape.Empty\n```"
    );
}

#[test]
fn a_variant_leads_to_its_definition_and_renames_everywhere() {
    let doc = doc(ENUMS);
    let location = definition(&doc, &uri(), at(6, 16), None).unwrap();
    assert_eq!(location.range.start, Position::new(1, 4));
    let edit = rename(&doc, &uri(), at(2, 5), "Round").unwrap();
    let edits = &edit.changes.unwrap()[&uri()];
    let mut starts: Vec<Position> = edits.iter().map(|e| e.range.start).collect();
    starts.sort_by_key(|p| (p.line, p.character));
    assert_eq!(
        starts,
        [
            Position::new(1, 4),
            Position::new(3, 10),
            Position::new(5, 15)
        ]
    );
}

const NAMED_ENUMS: &str = "enum Shape:
    Rect(w: float, h: float)
    Empty
s = Shape.Rect(h=2.0, w=1.0)
match s:
    case Shape.Rect(w, h=height):
        print(w + height)
    case Shape.Empty:
        print(0)
";

#[test]
fn hover_shows_a_named_variant_with_its_fields() {
    let doc = doc(NAMED_ENUMS);
    assert_eq!(
        hover_text(&doc, at(1, 6)).unwrap(),
        "```stone\nenum Shape\n    Rect(w: float, h: float)\n    Empty\n```"
    );
    assert_eq!(
        hover_text(&doc, at(4, 17)).unwrap(),
        "```stone\nShape.Rect.h: float\n```"
    );
    // a shorthand is the variable it binds
    assert_eq!(
        hover_text(&doc, at(6, 21)).unwrap(),
        "```stone\n(global) w: float\n```"
    );
}

#[test]
fn renaming_a_shorthand_field_keeps_the_other_name() {
    let doc = doc(NAMED_ENUMS);
    let texts = |pos: Position, name: &str| {
        let edit = rename(&doc, &uri(), pos, name).unwrap();
        let mut edits: Vec<(u32, u32, String)> = edit.changes.unwrap()[&uri()]
            .iter()
            .map(|e| {
                (
                    e.range.start.line,
                    e.range.start.character,
                    e.new_text.clone(),
                )
            })
            .collect();
        edits.sort();
        edits
    };
    // the field, from its definition
    assert_eq!(
        texts(at(2, 10), "width"),
        [
            (1, 9, "width".to_string()),
            (3, 22, "width".to_string()),
            (5, 20, "width=w".to_string())
        ]
    );
    // the variable, from its use
    assert_eq!(
        texts(at(7, 15), "size"),
        [(5, 20, "w=size".to_string()), (6, 14, "size".to_string())]
    );
}

#[test]
fn an_enum_is_outlined_with_its_variants() {
    let symbols = document_symbols(&doc(ENUMS));
    let shape = symbols.iter().find(|s| s.name == "Shape").unwrap();
    assert_eq!(shape.kind, SymbolKind::ENUM);
    let children: Vec<(&str, SymbolKind)> = shape
        .children
        .as_ref()
        .unwrap()
        .iter()
        .map(|c| (c.name.as_str(), c.kind))
        .collect();
    assert_eq!(
        children,
        [
            ("Circle", SymbolKind::ENUM_MEMBER),
            ("Empty", SymbolKind::ENUM_MEMBER)
        ]
    );
}

#[test]
fn completion_after_an_enum_offers_its_variants() {
    let doc = doc(&format!("{ENUMS}t = Shape.\n"));
    let labels: Vec<(String, Option<CompletionItemKind>)> =
        completion(&doc, at(10, 11), &MapSources::default())
            .into_iter()
            .map(|item| (item.label, item.kind))
            .collect();
    assert_eq!(
        labels,
        [
            ("Circle".to_string(), Some(CompletionItemKind::ENUM_MEMBER)),
            ("Empty".to_string(), Some(CompletionItemKind::ENUM_MEMBER))
        ]
    );
}

const STRUCTS: &str = "\
struct Point:
    x: float
    y: float
p = Point(x=1.0, y=2.0)
p.x += p.y
print(p.x)
";

#[test]
fn hover_shows_a_struct_with_its_fields() {
    let doc = doc(STRUCTS);
    assert_eq!(
        hover_text(&doc, at(1, 8)).unwrap(),
        "```stone\nstruct Point\n    x: float\n    y: float\n```"
    );
    assert_eq!(
        hover_text(&doc, at(4, 5)).unwrap(),
        "```stone\nstruct Point\n    x: float\n    y: float\n```"
    );
    assert_eq!(
        hover_text(&doc, at(5, 3)).unwrap(),
        "```stone\nPoint.x: float\n```"
    );
    assert_eq!(
        hover_text(&doc, at(4, 18)).unwrap(),
        "```stone\nPoint.y: float\n```"
    );
}

#[test]
fn a_field_leads_to_its_definition_and_renames_everywhere() {
    let doc = doc(STRUCTS);
    let location = definition(&doc, &uri(), at(6, 9), None).unwrap();
    assert_eq!(location.range.start, Position::new(1, 4));
    let edit = rename(&doc, &uri(), at(2, 5), "left").unwrap();
    let edits = &edit.changes.unwrap()[&uri()];
    let mut starts: Vec<Position> = edits.iter().map(|e| e.range.start).collect();
    starts.sort_by_key(|p| (p.line, p.character));
    assert_eq!(
        starts,
        [
            Position::new(1, 4),
            Position::new(3, 10),
            Position::new(4, 2),
            Position::new(5, 8)
        ]
    );
}

#[test]
fn a_struct_is_outlined_with_its_fields() {
    let symbols = document_symbols(&doc(STRUCTS));
    let point = symbols.iter().find(|s| s.name == "Point").unwrap();
    assert_eq!(point.kind, SymbolKind::STRUCT);
    let children: Vec<(&str, SymbolKind)> = point
        .children
        .as_ref()
        .unwrap()
        .iter()
        .map(|c| (c.name.as_str(), c.kind))
        .collect();
    assert_eq!(
        children,
        [("x", SymbolKind::FIELD), ("y", SymbolKind::FIELD)]
    );
}

#[test]
fn completion_after_a_struct_value_offers_its_fields() {
    let doc = doc(&format!("{STRUCTS}q = p.\n"));
    let labels: Vec<(String, Option<CompletionItemKind>)> =
        completion(&doc, at(7, 7), &MapSources::default())
            .into_iter()
            .map(|item| (item.label, item.kind))
            .collect();
    assert_eq!(
        labels,
        [
            ("x".to_string(), Some(CompletionItemKind::FIELD)),
            ("y".to_string(), Some(CompletionItemKind::FIELD)),
            ("display".to_string(), Some(CompletionItemKind::METHOD))
        ]
    );
}

#[test]
fn completion_offers_the_fields_of_what_os_run_returns() {
    let doc = doc("use os\nout = os.run(\"ls\", []).unwrap()\nq = out.\n");
    let labels: Vec<String> = completion(&doc, at(3, 9), &MapSources::default())
        .into_iter()
        .map(|item| item.label)
        .collect();
    assert_eq!(labels, ["status", "stdout", "stderr", "display"]);
}

const METHODS_SOURCE: &str = "\
struct Point:
    x: float
impl Point:
    fn origin() -> Point:
        ret Point(x=0.0)
    fn shift(self, dx: float):
        self.x += dx
p = Point.origin()
p.shift(1.0)
";

#[test]
fn hover_shows_a_method_or_associated_function_with_its_struct() {
    let doc = doc(METHODS_SOURCE);
    let shift = "```stone\nfn Point.shift(self, dx: float)\n```";
    assert_eq!(hover_text(&doc, at(9, 3)).unwrap(), shift);
    assert_eq!(hover_text(&doc, at(6, 8)).unwrap(), shift);
    assert_eq!(
        hover_text(&doc, at(8, 11)).unwrap(),
        "```stone\nfn Point.origin() -> Point\n```"
    );
    assert_eq!(
        hover_text(&doc, at(7, 9)).unwrap(),
        "```stone\n(parameter) self: Point\n```"
    );
}

#[test]
fn a_method_leads_to_its_definition_and_renames_everywhere() {
    let doc = doc(METHODS_SOURCE);
    let location = definition(&doc, &uri(), at(9, 3), None).unwrap();
    assert_eq!(location.range.start, Position::new(5, 7));
    let edit = rename(&doc, &uri(), at(6, 9), "move").unwrap();
    let edits = &edit.changes.unwrap()[&uri()];
    let mut starts: Vec<Position> = edits.iter().map(|e| e.range.start).collect();
    starts.sort_by_key(|p| (p.line, p.character));
    assert_eq!(starts, [Position::new(5, 7), Position::new(8, 2)]);
}

#[test]
fn a_struct_is_outlined_with_its_fields_and_methods() {
    let symbols = document_symbols(&doc(METHODS_SOURCE));
    let point = symbols.iter().find(|s| s.name == "Point").unwrap();
    let children: Vec<(&str, SymbolKind)> = point
        .children
        .as_ref()
        .unwrap()
        .iter()
        .map(|c| (c.name.as_str(), c.kind))
        .collect();
    assert_eq!(
        children,
        [
            ("x", SymbolKind::FIELD),
            ("origin", SymbolKind::FUNCTION),
            ("shift", SymbolKind::METHOD)
        ]
    );
    let shift = &point.children.as_ref().unwrap()[2];
    let locals: Vec<&str> = shift
        .children
        .as_ref()
        .unwrap()
        .iter()
        .map(|c| c.name.as_str())
        .collect();
    assert_eq!(locals, ["self", "dx"]);
    assert!(!symbols.iter().any(|s| s.name == "shift"));
}

#[test]
fn completion_after_a_struct_value_offers_its_methods_and_after_the_struct_its_functions() {
    let labels =
        |source: String, position: Position| -> Vec<(String, Option<CompletionItemKind>)> {
            completion(&doc(&source), position, &MapSources::default())
                .into_iter()
                .map(|item| (item.label, item.kind))
                .collect()
        };
    assert_eq!(
        labels(format!("{METHODS_SOURCE}q = p.\n"), at(10, 7)),
        [
            ("x".to_string(), Some(CompletionItemKind::FIELD)),
            ("shift".to_string(), Some(CompletionItemKind::METHOD)),
            ("display".to_string(), Some(CompletionItemKind::METHOD))
        ]
    );
    assert_eq!(
        labels(format!("{METHODS_SOURCE}q = Point.\n"), at(10, 11)),
        [("origin".to_string(), Some(CompletionItemKind::FUNCTION))]
    );
}

const GENERIC: &str = "\
fn first[T](xs: list[T]) -> T:
    ret xs[0]
x = first([\"a\"])
";

#[test]
fn hover_shows_a_generic_functions_type_parameters() {
    let doc = doc(GENERIC);
    assert_eq!(
        hover_text(&doc, at(3, 6)).unwrap(),
        "```stone\nfn first[T](xs: list[T]) -> T\n\n// T = str\nfn first(xs: list[str]) -> str\n```"
    );
    assert_eq!(
        hover_text(&doc, at(1, 10)).unwrap(),
        "```stone\n(type parameter) T\n```"
    );
    assert_eq!(
        hover_text(&doc, at(1, 15)).unwrap(),
        "```stone\n(parameter) xs: list[T]\n```"
    );
    assert_eq!(
        hover_text(&doc, at(3, 1)).unwrap(),
        "```stone\n(global) x: str\n```"
    );
}

#[test]
fn hover_shows_a_method_s_own_type_parameters() {
    let doc = doc(
        "struct Box[T]:\n    v: T\nimpl Box:\n    fn map[U](self, f: fn(T) -> U) -> Box[U]:\n        ret Box(v=f(self.v))\ntrait t:\n    fn f[U: ord](self, u: U) -> U\nb = Box(v=1).map(|x| x > 0)\n",
    );
    assert_eq!(
        hover_text(&doc, at(8, 14)).unwrap(),
        "```stone\nfn Box.map[U](self, f: fn(T) -> U) -> Box[U]\n\n\
         // T = int, U = bool\nfn Box.map(self, f: fn(int) -> bool) -> Box[bool]\n```"
    );
    assert_eq!(
        hover_text(&doc, at(4, 12)).unwrap(),
        "```stone\n(type parameter) U\n```"
    );
    assert_eq!(
        hover_text(&doc, at(7, 8)).unwrap(),
        "```stone\nfn t.f[U: ord](self, u: U) -> U\n```"
    );
}

#[test]
fn a_type_parameter_renames_everywhere_in_its_function() {
    let doc = doc(GENERIC);
    let edit = rename(&doc, &uri(), at(1, 29), "Item").unwrap();
    let edits = &edit.changes.unwrap()[&uri()];
    let mut ranges: Vec<(u32, u32)> = edits
        .iter()
        .map(|e| (e.range.start.line, e.range.start.character))
        .collect();
    ranges.sort();
    assert_eq!(ranges, [(0, 9), (0, 21), (0, 28)]);
}

#[test]
fn an_outline_lists_a_functions_type_parameters() {
    let doc = doc(GENERIC);
    let outline = document_symbols(&doc);
    let children = outline[0].children.as_ref().unwrap();
    assert_eq!(children[0].name, "T");
    assert_eq!(children[0].kind, SymbolKind::TYPE_PARAMETER);
}

const GENERIC_TYPES: &str = "\
struct Pair[A, B]:
    first: A
    second: B
enum Tree[T]:
    Leaf
    Node(Tree[T], T)
p = Pair(first=1, second=\"s\")
";

#[test]
fn hover_shows_a_generic_types_parameters() {
    let doc = doc(GENERIC_TYPES);
    assert_eq!(
        hover_text(&doc, at(1, 8)).unwrap(),
        "```stone\nstruct Pair[A, B]\n    first: A\n    second: B\n```"
    );
    assert_eq!(
        hover_text(&doc, at(4, 6)).unwrap(),
        "```stone\nenum Tree[T]\n    Leaf\n    Node(Tree[T], T)\n```"
    );
    assert_eq!(
        hover_text(&doc, at(7, 1)).unwrap(),
        "```stone\n(global) p: Pair[int, str]\n```"
    );
}

#[test]
fn completion_offers_a_generic_structs_fields() {
    let source = format!("{GENERIC_TYPES}x = p.\n");
    let doc = doc(&source);
    let items = completion(&doc, at(8, 7), &MapSources::default());
    let labels: Vec<(&str, Option<&str>)> = items
        .iter()
        .map(|i| (i.label.as_str(), i.detail.as_deref()))
        .collect();
    assert_eq!(
        labels,
        [
            ("first", Some("Pair.first: A")),
            ("second", Some("Pair.second: B")),
            ("display", Some("T.display() -> str"))
        ]
    );
}

const OPTIONS: &str =
    "fn f(o: option[int]) -> int:\n    ret o.unwrap_or(0)\nx = some(1)\ny = none\n";

/// Returns the range of `name` on the first line of the prelude that holds it.
fn in_prelude(name: &str) -> Range {
    let (line, text) = stone::stdlib::PRELUDE
        .lines()
        .enumerate()
        .find(|(_, l)| l.contains(name) && !l.starts_with("//"))
        .unwrap();
    let col = text.find(name).unwrap() as u32;
    let line = line as u32;
    Range::new(
        Position::new(line, col),
        Position::new(line, col + name.len() as u32),
    )
}

#[test]
fn the_preludes_names_lead_to_the_prelude_file() {
    let reference: Uri = "file:///cache/builtins.stn".parse().unwrap();
    let builtins = Builtins::new(reference);
    let prelude: Uri = "file:///cache/prelude.stn".parse().unwrap();
    let doc = doc(OPTIONS);
    let target = |position: Position| definition(&doc, &uri(), position, Some(&builtins));

    let some = target(at(3, 6)).unwrap();
    assert_eq!(
        (some.uri.clone(), some.range),
        (prelude.clone(), in_prelude("some"))
    );
    let none = target(at(4, 6)).unwrap();
    assert_eq!(
        (none.uri.clone(), none.range),
        (prelude.clone(), in_prelude("none"))
    );
    let option = target(at(1, 10)).unwrap();
    assert_eq!((option.uri, option.range), (prelude, in_prelude("option")));
    // without the files written out, the prelude has nowhere to go
    assert_eq!(definition(&doc, &uri(), at(3, 6), None), None);
    // and its uses are only found in the program's own files
    let uses = references(&doc, &uri(), at(3, 6), true);
    assert_eq!(uses.len(), 1);
    assert!(uses.iter().all(|l| l.uri == uri()));
}

#[test]
fn the_preludes_names_cannot_be_renamed() {
    let doc = doc(OPTIONS);
    assert_eq!(prepare_rename(&doc, at(3, 6)), None);
    assert_eq!(prepare_rename(&doc, at(1, 10)), None);
    assert_eq!(
        rename(&doc, &uri(), at(3, 6), "maybe").unwrap_err(),
        "'some' is a builtin"
    );
    assert_eq!(
        rename(&doc, &uri(), at(3, 1), "some").unwrap_err(),
        "'some' is a builtin"
    );
}

#[test]
fn hover_shows_the_preludes_variants_as_they_are_written() {
    let doc = doc(OPTIONS);
    assert_eq!(
        hover_text(&doc, at(3, 6)).unwrap(),
        "```stone\nsome(T)\n```"
    );
    assert!(
        hover_text(&doc, at(1, 10))
            .unwrap()
            .starts_with("```stone\nenum option[T]\n    none\n    some(T)\n```"),
        "{:?}",
        hover_text(&doc, at(1, 10))
    );
}

#[test]
fn completion_offers_the_preludes_variants() {
    let doc = doc("x = \n");
    let labels: Vec<String> = completion(&doc, at(1, 5), &MapSources::default())
        .into_iter()
        .map(|i| i.label)
        .collect();
    for (name, _) in stone::stdlib::PRELUDE_VARIANTS {
        assert_eq!(
            labels.iter().filter(|l| *l == name).count(),
            1,
            "{name}: {labels:?}"
        );
    }
}

const TRAITS: &str = "\
trait Shape:
    fn area(self) -> float
    fn half(self) -> float:
        ret self.area() / 2.0
struct Sq:
    s: float
impl Shape for Sq:
    fn area(self) -> float:
        ret self.s * self.s
fn total[T: Shape](xs: list[T]) -> float:
    t = 0.0
    for x in xs:
        t += x.area()
    ret t
q = Sq(s=1.0)
print(total([q]))
";

#[test]
fn hover_shows_a_trait_its_methods_and_bounds() {
    let doc = doc(TRAITS);
    assert_eq!(diagnostics(&doc), []);
    assert_eq!(
        hover_text(&doc, at(1, 7)).unwrap(),
        "```stone\ntrait Shape\n    fn area(self) -> float\n    fn half(self) -> float\n```"
    );
    assert_eq!(
        hover_text(&doc, at(13, 16)).unwrap(),
        "```stone\nfn Shape.area(self) -> float\n```"
    );
    assert_eq!(
        hover_text(&doc, at(10, 4)).unwrap(),
        "```stone\nfn total[T: Shape](xs: list[T]) -> float\n```"
    );
    assert_eq!(
        hover_text(&doc, at(10, 10)).unwrap(),
        "```stone\n(type parameter) T: Shape\n```"
    );
    // the trait named in a bound and an impl block
    assert!(
        hover_text(&doc, at(10, 13))
            .unwrap()
            .starts_with("```stone\ntrait Shape")
    );
    assert!(
        hover_text(&doc, at(7, 7))
            .unwrap()
            .starts_with("```stone\ntrait Shape")
    );
}

#[test]
fn a_call_through_a_bound_leads_to_the_traits_method() {
    let doc = doc(TRAITS);
    let location = definition(&doc, &uri(), at(13, 16), None).unwrap();
    assert_eq!(location.range.start, Position::new(1, 7));
    let location = definition(&doc, &uri(), at(10, 13), None).unwrap();
    assert_eq!(location.range.start, Position::new(0, 6));
}

#[test]
fn a_trait_is_outlined_with_its_methods() {
    let symbols = document_symbols(&doc(TRAITS));
    let shape = symbols.iter().find(|s| s.name == "Shape").unwrap();
    assert_eq!(shape.kind, SymbolKind::INTERFACE);
    let children: Vec<(&str, SymbolKind)> = shape
        .children
        .as_ref()
        .unwrap()
        .iter()
        .map(|c| (c.name.as_str(), c.kind))
        .collect();
    assert_eq!(
        children,
        [("area", SymbolKind::METHOD), ("half", SymbolKind::METHOD)]
    );
}

#[test]
fn completion_offers_the_methods_of_a_bound_and_a_traits_defaults() {
    let labels = |source: String, position: Position| -> Vec<String> {
        completion(&doc(&source), position, &MapSources::default())
            .into_iter()
            .map(|item| item.label)
            .collect()
    };
    assert_eq!(
        labels(format!("{TRAITS}r = q.\n"), at(17, 7)),
        ["s", "area", "half", "display"]
    );
    assert_eq!(
        labels(
            format!("{TRAITS}fn f[T: Shape](x: T) -> float:\n    y = x.\n    ret 1.0\n"),
            at(18, 11)
        ),
        ["area", "half", "display"]
    );
}

#[test]
fn completion_offers_min_max_and_clamp_on_ordered_values() {
    let labels = |source: &str, position: Position| -> Vec<String> {
        completion(&doc(source), position, &MapSources::default())
            .into_iter()
            .map(|item| item.label)
            .collect()
    };
    let version = "struct V:\n    n: int\nimpl ord for V:\n    fn cmp(self, other: Self) -> ordering:\n        ret self.n.cmp(other.n)\n";
    assert_eq!(
        labels(&format!("{version}v = V(n=1)\nw = v.\n"), at(7, 7)),
        ["n", "cmp", "min", "max", "clamp", "display"]
    );
    assert_eq!(
        labels(
            &format!("{version}fn f[T: ord](x: T) -> int:\n    y = x.\n    ret 1\n"),
            at(7, 11)
        ),
        ["cmp", "min", "max", "clamp", "display"]
    );
}

#[test]
fn completion_after_a_socket_or_listener_offers_their_methods() {
    let doc = doc("use net\nfn f(c: socket, l: listener):\n    c.\n    l.\n");
    let labels = |pos: Position| -> Vec<String> {
        completion(&doc, pos, &MapSources::default())
            .into_iter()
            .map(|item| item.label)
            .collect()
    };
    assert_eq!(
        labels(at(3, 7)),
        [
            "display",
            "send",
            "read_line",
            "read",
            "read_all",
            "close",
            "set_timeout",
            "send_bytes",
            "read_bytes",
            "read_exact",
            "read_all_bytes"
        ]
    );
    assert_eq!(
        labels(at(4, 7)),
        ["display", "accept", "port", "close", "set_timeout"]
    );
}

#[test]
fn completion_after_bytes_offers_their_methods() {
    let doc = doc("fn f(data: bytes, s: str):
    data.
    s.
");
    let labels = |pos: Position| -> Vec<String> {
        completion(&doc, pos, &MapSources::default())
            .into_iter()
            .map(|item| item.label)
            .collect()
    };
    assert_eq!(
        labels(at(2, 10)),
        [
            "len", "contains", "eq", "cmp", "min", "max", "clamp", "display", "text", "u16_le",
            "u32_le", "u64_le"
        ]
    );
    assert!(labels(at(3, 7)).contains(&"bytes".to_string()));
}

#[test]
fn the_net_modules_names_lead_to_its_file_and_cannot_be_renamed() {
    let reference: Uri = "file:///cache/builtins.stn".parse().unwrap();
    let builtins = Builtins::new(reference);
    let net: Uri = "file:///cache/net.stn".parse().unwrap();
    let doc = doc("use net\nc = net.connect(\"a\", 1)\n");
    let connect = definition(&doc, &uri(), at(2, 10), Some(&builtins)).unwrap();
    let line = stone::stdlib::net::SOURCE
        .lines()
        .position(|line| line.starts_with("pub fn connect("))
        .unwrap() as u32;
    assert_eq!(
        (connect.uri, connect.range),
        (
            net.clone(),
            Range::new(Position::new(line, 7), Position::new(line, 14))
        )
    );
    // the module itself leads to the top of the file
    let module = definition(&doc, &uri(), at(1, 6), Some(&builtins)).unwrap();
    assert_eq!((module.uri, module.range.start), (net, Position::new(0, 0)));
    assert_eq!(prepare_rename(&doc, at(2, 10)), None);
    assert_eq!(
        rename(&doc, &uri(), at(2, 10), "join").unwrap_err(),
        "'connect' is a builtin"
    );
}

const LAMBDAS: &str = "\
xs = [1, 2]
ys = xs.map(|x| x * 2)
";

#[test]
fn a_lambda_is_not_outlined_or_offered() {
    let doc = doc(LAMBDAS);
    let names: Vec<String> = document_symbols(&doc).into_iter().map(|s| s.name).collect();
    assert_eq!(names, ["xs", "ys"]);
    let labels: Vec<String> = completion(&doc, at(3, 1), &MapSources::default())
        .into_iter()
        .map(|item| item.label)
        .collect();
    assert!(labels.contains(&"ys".to_string()));
    assert!(!labels.iter().any(|label| label.starts_with("lambda")));
    // inside the lambda, its parameter is in scope
    let inside: Vec<String> = completion(&doc, at(2, 17), &MapSources::default())
        .into_iter()
        .map(|item| item.label)
        .collect();
    assert!(inside.contains(&"x".to_string()));
}

#[test]
fn a_lambda_hovers_with_its_type_and_its_parameters_with_theirs() {
    let doc = doc(LAMBDAS);
    assert_eq!(
        hover_text(&doc, at(2, 13)).unwrap(),
        "```stone\nfn(int) -> int\n```"
    );
    assert_eq!(
        hover_text(&doc, at(2, 17)).unwrap(),
        "```stone\n(parameter) x: int\n```"
    );
}

const CLOSURES: &str = "\
fn above(xs: list[int], limit: int) -> list[int]:
    ret xs.filter(|x| x > limit)
print(above([1, 5], 2))
";

#[test]
fn a_captured_name_is_the_variable_it_copies() {
    let doc = doc(CLOSURES);
    // no warning that `limit` is unused, though only the lambda reads it
    assert_eq!(diagnostics(&doc), []);
    assert_eq!(
        hover_text(&doc, at(2, 27)).unwrap(),
        "```stone\n(parameter) limit: int\n```"
    );
    // the lambda is a function of one parameter, though it holds a copy of `limit`
    assert_eq!(
        hover_text(&doc, at(2, 19)).unwrap(),
        "```stone\nfn(int) -> bool\n```"
    );
    let location = definition(&doc, &uri(), at(2, 27), None).unwrap();
    assert_eq!(location.range.start, Position::new(0, 24));
    let edit = rename(&doc, &uri(), at(1, 25), "low").unwrap();
    let edits = &edit.changes.unwrap()[&uri()];
    let starts: Vec<Position> = edits.iter().map(|e| e.range.start).collect();
    assert_eq!(starts, [Position::new(0, 24), Position::new(1, 26)]);
}

const GENERIC_TRAITS: &str = "\
struct V:
    x: int
trait combine[R]:
    fn add(self, other: R) -> Self
impl combine[int] for V:
    fn add(self, other: int) -> Self:
        ret V(x=self.x + other)
impl combine[V] for V:
    fn add(self, other: V) -> Self:
        ret V(x=self.x + other.x)
v = V(x=1).add(2)
w = v.add(3)
print(w)
";

#[test]
fn hover_shows_a_generic_trait_and_the_method_of_each_impl() {
    let doc = doc(GENERIC_TRAITS);
    assert_eq!(diagnostics(&doc), []);
    assert_eq!(
        hover_text(&doc, at(3, 7)).unwrap(),
        "```stone\ntrait combine[R]\n    fn add(self, other: R) -> Self\n```"
    );
    assert_eq!(
        hover_text(&doc, at(6, 8)).unwrap(),
        "```stone\nfn V.add(self, other: int) -> V\n```"
    );
    assert_eq!(
        hover_text(&doc, at(9, 8)).unwrap(),
        "```stone\nfn V.add(self, other: V) -> V\n```"
    );
    // the call picks the impl its argument fits
    assert_eq!(
        hover_text(&doc, at(11, 12)).unwrap(),
        "```stone\nfn V.add(self, other: int) -> V\n```"
    );
    let labels: Vec<String> = completion(&doc, at(12, 7), &MapSources::default())
        .into_iter()
        .map(|item| item.label)
        .filter(|label| label == "add")
        .collect();
    assert_eq!(labels, ["add"]);
}

#[test]
fn completion_in_a_use_of_net_offers_its_functions() {
    let doc = doc("use net.\n");
    let labels: Vec<String> = completion(&doc, at(1, 9), &MapSources::default())
        .into_iter()
        .map(|item| item.label)
        .collect();
    for name in ["connect", "connect_timeout", "listen", "resolve"] {
        assert!(labels.contains(&name.to_string()), "{labels:?}");
    }
    // only its public functions
    assert!(!labels.contains(&"max_servers".to_string()), "{labels:?}");
}

#[test]
fn the_json_module_leads_to_its_file_and_completes_in_a_use() {
    let builtins = Builtins::new("file:///cache/builtins.stn".parse().unwrap());
    let json: Uri = "file:///cache/json.stn".parse().unwrap();
    let program = doc("use json\nv = json.parse(\"1\")\n");
    let parse = definition(&program, &uri(), at(2, 10), Some(&builtins)).unwrap();
    let line = stone::stdlib::json::SOURCE
        .lines()
        .position(|line| line.starts_with("pub fn parse("))
        .unwrap() as u32;
    assert_eq!(
        (parse.uri, parse.range),
        (
            json,
            Range::new(Position::new(line, 7), Position::new(line, 12))
        )
    );
    assert_eq!(prepare_rename(&program, at(2, 10)), None);
    let partial = doc("use json.\n");
    let labels: Vec<String> = completion(&partial, at(1, 10), &MapSources::default())
        .into_iter()
        .map(|item| item.label)
        .collect();
    assert!(labels.contains(&"parse".to_string()), "{labels:?}");
}

#[test]
fn completion_after_a_function_value_or_an_enum_offers_display() {
    let doc = doc("enum E:\n    A\nfn f(g: fn(int) -> int, e: E):\n    g.\n    e.\n");
    let labels = |pos: Position| -> Vec<String> {
        completion(&doc, pos, &MapSources::default())
            .into_iter()
            .map(|item| item.label)
            .collect()
    };
    assert_eq!(labels(at(4, 7)), ["display"]);
    assert_eq!(labels(at(5, 7)), ["display"]);
}

/// Returns the labels of what completion offers at `pos` in `source`.
fn offered(source: &str, pos: Position) -> Vec<String> {
    completion(&doc(source), pos, &MapSources::default())
        .into_iter()
        .map(|item| item.label)
        .collect()
}

#[test]
fn completion_where_a_type_is_written_offers_types() {
    let has = |source: &str, pos: Position, names: &[&str]| {
        let labels = offered(source, pos);
        for name in names {
            assert!(labels.contains(&name.to_string()), "{source:?}: {labels:?}");
        }
        // types only
        for name in ["print", "if", "some"] {
            assert!(
                !labels.contains(&name.to_string()),
                "{source:?}: {labels:?}"
            );
        }
    };
    let types = [
        "int", "float", "bool", "str", "bytes", "list", "map", "tuple", "socket", "listener", "fn",
        "option", "result",
    ];
    let point = "struct Point:\n    x: float\n";
    // a parameter's type, the start of a word or not
    has(&format!("{point}fn f(c: so"), at(3, 11), &types);
    has(&format!("{point}fn f(c: "), at(3, 9), &["Point"]);
    has(&format!("{point}fn f(a: int, c: "), at(3, 17), &["Point"]);
    // the return type
    has("fn f(a: int) -> \n", at(1, 17), &types);
    // inside a type
    has("fn f(xs: list[", at(1, 15), &["listener"]);
    has("fn f(m: map[str, ", at(1, 18), &["socket"]);
    has("fn f(g: fn(int, ", at(1, 17), &["str"]);
    has("fn f(g: fn(", at(1, 12), &["str"]);
    has("fn f() -> list[", at(1, 16), &["bytes"]);
    // a lambda's parameter
    has("xs = [1]\nys = xs.map(|p: ", at(2, 17), &["int"]);
    // a struct's field and an enum's variant
    has("struct Point:\n    x: float\n    y: ", at(3, 8), &["float"]);
    has("enum Shape:\n    Circle(", at(2, 12), &["float"]);
    has("enum Shape:\n    Rect(float, ", at(2, 17), &["float"]);
    has("enum Shape:\n    Rect(w: ", at(2, 13), &["float"]);
    has("enum Shape:\n    Rect(w: float, h: ", at(2, 23), &["float"]);
    // a method's parameter, and `Self` in an `impl` or `trait` block
    has(
        "struct P:\n    x: int\nimpl P:\n    fn me(self) -> Self:\n        ret self\n",
        at(4, 20),
        &["Self", "P"],
    );
    has(
        "trait Shape:\n    fn area(self, o: ",
        at(2, 22),
        &["Self", "int"],
    );
    // and the type parameters in scope
    has(
        "fn first[T](xs: list[T]) -> T:\n    ret xs[0]\n",
        at(1, 22),
        &["T"],
    );
    // a generic struct's, in its `impl` block
    has(
        "struct Pair[A, B]:\n    a: A\n    b: B\nimpl Pair:\n    fn first(self) -> A:\n        ret self.a\n",
        at(5, 23),
        &["A", "B", "Self"],
    );
}

#[test]
fn completion_of_a_bound_offers_traits() {
    let source = "trait Shape:\n    fn area(self) -> float\nfn f[T: ";
    let labels = offered(source, at(3, 9));
    for name in ["Shape", "ord", "eq", "display"] {
        assert!(labels.contains(&name.to_string()), "{labels:?}");
    }
    assert!(!labels.contains(&"int".to_string()), "{labels:?}");
}

#[test]
fn completion_where_a_value_is_written_offers_no_builtin_types() {
    for (source, pos) in [
        ("x = ", at(1, 5)),
        ("fn f() -> int:\n    ", at(2, 5)),
        ("fn f() -> int:", at(1, 15)),
        ("fn f(a: int, ", at(1, 14)),
        ("fn first[", at(1, 10)),
        ("x = [1]\ny = x[", at(2, 7)),
    ] {
        let labels = offered(source, pos);
        assert!(
            labels.contains(&"print".to_string()),
            "{source:?}: {labels:?}"
        );
        assert!(
            !labels.contains(&"socket".to_string()),
            "{source:?}: {labels:?}"
        );
    }
}

#[test]
fn completion_after_a_struct_or_a_type_parameter_offers_display() {
    let labels = offered("struct P:\n    x: int\np = P(x=1)\np.\n", at(4, 3));
    assert_eq!(labels, ["x", "display"]);
    let labels = offered("fn f[T](x: T):\n    x.\n", at(2, 7));
    assert_eq!(labels, ["display"]);
}

const RECEIVERS: &str = "\
struct P:
    items: list[int]
fn make() -> P:
    ret P(items=[1])
xs = [\"a\"]
p = make()
print(xs[0].)
print(make().)
print(p.items.)
print(\"{xs[0].\")
y = [1, 2].
z = xs[0].st
";

#[test]
fn completion_after_any_expression_offers_the_methods_of_its_type() {
    let doc = doc(RECEIVERS);
    let labels = |pos: Position| -> Vec<String> {
        completion(&doc, pos, &MapSources::default())
            .into_iter()
            .map(|item| item.label)
            .collect()
    };
    let text_methods = |labels: Vec<String>| {
        assert!(labels.contains(&"strip".to_string()), "{labels:?}");
        assert!(!labels.contains(&"append".to_string()), "{labels:?}");
    };
    let list_methods = |labels: Vec<String>| {
        assert!(labels.contains(&"append".to_string()), "{labels:?}");
        assert!(!labels.contains(&"strip".to_string()), "{labels:?}");
    };
    // an element, a call, a field, a list, and a method being typed
    text_methods(labels(at(7, 13)));
    assert_eq!(labels(at(8, 14)), ["items", "display"]);
    list_methods(labels(at(9, 15)));
    list_methods(labels(at(11, 12)));
    text_methods(labels(at(12, 13)));
    // and inside a string's value that is not finished
    text_methods(labels(at(10, 15)));
}

#[test]
fn a_bar_or_a_bracket_in_a_strings_text_is_not_code() {
    // the `|` in `"|"` would otherwise end the second lambda's parameters
    let source = "xs = [1]\nys = xs.map(|p: int| \"|\" + str(p)).filter(|q: ";
    let labels = offered(source, at(2, 47));
    assert!(labels.contains(&"int".to_string()), "{labels:?}");
    assert!(!labels.contains(&"print".to_string()), "{labels:?}");
    // and a `(` in one does not open a variant's values
    let labels = offered("enum E:\n    A\nx = f(\"(\", ", at(3, 12));
    assert!(labels.contains(&"print".to_string()), "{labels:?}");
}

#[test]
fn completion_after_a_parenthesized_expression_offers_its_types_methods() {
    let labels = offered("a = \"x\"\nprint((a + a).)\n", at(2, 15));
    assert!(labels.contains(&"strip".to_string()), "{labels:?}");
    assert!(!labels.contains(&"append".to_string()), "{labels:?}");
}

#[test]
fn formatting_replaces_the_whole_document() {
    let messy = doc("x=1\nif x==1:\n  print( \"é\" )\n");
    let edits = formatting(&messy).unwrap();
    assert_eq!(edits.len(), 1);
    assert_eq!(edits[0].range, Range::new(at(1, 1), at(4, 1)));
    assert_eq!(edits[0].new_text, "x = 1\nif x == 1:\n    print(\"é\")\n");

    // nothing to do for formatted code or code that does not parse
    assert_eq!(formatting(&doc("x = 1\n")), None);
    assert_eq!(formatting(&doc("x = \n")), None);
    // a last line without a newline ends the range
    let edits = formatting(&doc("x=1\ny=\"é\"")).unwrap();
    assert_eq!(edits[0].range, Range::new(at(1, 1), at(2, 6)));
}

/// In-memory files at absolute paths, with `/store` as the package store.
fn packaged(files: &[(&str, &str)]) -> MapSources {
    let mut sources = MapSources::default();
    for (path, text) in files {
        sources.insert(*path, *text);
    }
    sources.set_store("/store");
    sources
}

/// Opens the file at `path` of `sources` as part of the program it belongs to.
fn packaged_doc(path: &str, sources: &MapSources) -> Document {
    Document::in_program(Path::new(path), sources, Encoding::Utf16).expect("the file should exist")
}

const APP_MANIFEST: (&str, &str) = (
    "/p/stone.toml",
    "[dependencies]\ngeo = { path = \"../geo\" }\n\
     mime = { github = \"alice/mime\", version = \"1.2\" }\n",
);
const APP_MAIN: (&str, &str) = (
    "/p/main.stn",
    "use geo.shapes\nuse mime\nprint(shapes.area(2), mime.v())\n",
);
const GEO_FILES: [(&str, &str); 3] = [
    (
        "/geo/stone.toml",
        "[package]\nname = \"geo\"\nversion = \"1.2.0\"\n",
    ),
    (
        "/geo/shapes.stn",
        "pub fn area(x: int) -> int:\n    ret x * x\n",
    ),
    ("/geo/lib.stn", "pub fn unit() -> int:\n    ret 1\n"),
];
const JSON_FILES: [(&str, &str); 2] = [
    (
        "/store/github.com/alice/mime/1.2.0/stone.toml",
        "[package]\nname = \"mime\"\nversion = \"1.2.0\"\n",
    ),
    (
        "/store/github.com/alice/mime/1.2.0/lib.stn",
        "pub fn v() -> str:\n    ret \"1.2.0\"\n",
    ),
];

/// The files of a program that uses a package in a directory and one downloaded into the store.
fn app_files() -> Vec<(&'static str, &'static str)> {
    let mut files = vec![APP_MAIN, APP_MANIFEST];
    files.extend(GEO_FILES);
    files.extend(JSON_FILES);
    files
}

#[test]
fn a_program_with_packages_has_no_errors() {
    let doc = packaged_doc("/p/main.stn", &packaged(&app_files()));
    assert_eq!(diagnostics(&doc), []);
}

#[test]
fn a_use_of_a_package_that_is_not_downloaded_says_to_fetch_it() {
    let mut files = vec![APP_MAIN, APP_MANIFEST];
    files.extend(GEO_FILES);
    let doc = packaged_doc("/p/main.stn", &packaged(&files));
    let found = diagnostics(&doc);
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(found[0].range, Range::new(at(2, 5), at(2, 9)));
    assert_eq!(
        found[0].message,
        "'mime' cannot be used: mime 1.2.0 (github:alice/mime) is not downloaded; run `stone fetch`"
    );
}

#[test]
fn errors_in_a_manifest_are_published_for_its_file() {
    let mut files = vec![APP_MAIN, APP_MANIFEST];
    files.extend(GEO_FILES);
    let doc = packaged_doc("/p/main.stn", &packaged(&files));
    let published = package_diagnostics(&doc);
    let manifest: Uri = "file:///p/stone.toml".parse().unwrap();
    let (_, found) = published
        .iter()
        .find(|(uri, _)| *uri == manifest)
        .expect("the program's manifest");
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(found[0].range.start, at(3, 1));
    assert_eq!(
        found[0].message,
        "mime 1.2.0 (github:alice/mime) is not downloaded"
    );
    // every manifest is published, so one that is fixed has its errors cleared
    let geo: Uri = "file:///geo/stone.toml".parse().unwrap();
    assert!(
        published
            .iter()
            .any(|(uri, found)| *uri == geo && found.is_empty())
    );
}

#[test]
fn definition_opens_a_packages_file() {
    let doc = packaged_doc("/p/main.stn", &packaged(&app_files()));
    let location = |pos| definition(&doc, &uri_of("main.stn"), pos, None).unwrap();
    // `area` in `shapes.area(2)`, from a directory
    let area = location(at(3, 15));
    assert_eq!(area.uri.as_str(), "file:///geo/shapes.stn");
    assert_eq!(area.range.start, at(1, 8));
    // `v` in `mime.v()`, from the store
    let v = location(at(3, 28));
    assert_eq!(
        v.uri.as_str(),
        "file:///store/github.com/alice/mime/1.2.0/lib.stn"
    );
    // the `use` of a package's module opens it
    assert_eq!(location(at(1, 10)).uri.as_str(), "file:///geo/shapes.stn");
}

#[test]
fn a_packages_names_cannot_be_renamed() {
    let doc = packaged_doc("/p/main.stn", &packaged(&app_files()));
    assert_eq!(prepare_rename(&doc, at(3, 15)), None);
    assert_eq!(
        rename(&doc, &uri_of("main.stn"), at(3, 15), "size"),
        Err("'area' belongs to the package 'geo'".to_string())
    );
}

#[test]
fn a_downloaded_packages_own_files_cannot_be_renamed() {
    let sources = packaged(&app_files());
    let doc = packaged_doc("/store/github.com/alice/mime/1.2.0/lib.stn", &sources);
    assert_eq!(prepare_rename(&doc, at(1, 8)), None);
    assert_eq!(
        rename(&doc, &uri_of("lib.stn"), at(1, 8), "w"),
        Err("'v' belongs to the package 'mime'".to_string())
    );
}

#[test]
fn hover_names_a_packages_function_as_the_program_does() {
    let doc = packaged_doc("/p/main.stn", &packaged(&app_files()));
    assert_eq!(
        hover_text(&doc, at(3, 15)).unwrap(),
        "```stone\nfn geo.shapes.area(x: int) -> int\n```"
    );
    assert_eq!(
        hover_text(&doc, at(1, 10)).unwrap(),
        "```stone\nmodule geo.shapes\n```"
    );
}

#[test]
fn use_completion_offers_dependencies_and_their_modules() {
    let files = [
        ("/p/main.stn", "use \nuse geo.\nuse mime.\n"),
        APP_MANIFEST,
        GEO_FILES[0],
        GEO_FILES[1],
        GEO_FILES[2],
        JSON_FILES[0],
        JSON_FILES[1],
    ];
    let sources = packaged(&files);
    let doc = packaged_doc("/p/main.stn", &sources);
    let items = |pos: Position| -> Vec<(String, Option<String>)> {
        let mut items: Vec<(String, Option<String>)> = completion(&doc, pos, &sources)
            .into_iter()
            .map(|i| (i.label, i.detail))
            .collect();
        items.sort();
        items
    };
    let first = items(at(1, 5));
    assert!(
        first.contains(&("geo".to_string(), Some("package geo 1.2.0".to_string()))),
        "{first:?}"
    );
    assert!(first.contains(&("mime".to_string(), Some("package mime 1.2.0".to_string()))));
    // a package's modules, and the functions of its lib.stn, which is not a module of its own
    assert_eq!(
        items(at(2, 9)),
        [
            ("shapes".to_string(), None),
            ("unit".to_string(), Some("fn geo.unit() -> int".to_string())),
        ]
    );
    assert_eq!(
        items(at(3, 10)),
        [("v".to_string(), Some("fn mime.v() -> str".to_string()))]
    );
}

#[test]
fn a_file_in_a_librarys_directory_is_checked_with_its_dependencies() {
    let files = [
        (
            "/lib/stone.toml",
            "[package]\nname = \"lib\"\n\n[dependencies]\ngeo = { path = \"../geo\" }\n",
        ),
        (
            "/lib/lib.stn",
            "use parts.sum\npub fn total() -> int:\n    ret sum.two()\n",
        ),
        (
            "/lib/parts/sum.stn",
            "use geo\npub fn two() -> int:\n    ret geo.unit() + geo.unit()\n",
        ),
        GEO_FILES[0],
        GEO_FILES[2],
    ];
    let doc = packaged_doc("/lib/parts/sum.stn", &packaged(&files));
    assert_eq!(diagnostics(&doc), []);
    assert_eq!(
        doc.file,
        doc.sources.find(Path::new("/lib/parts/sum.stn")).unwrap()
    );
}

#[test]
fn a_format_spec_is_a_strings_text() {
    let source = "x = 1.5\nprint(\"{x:>8.2f}\")\n";
    // nothing is offered inside the spec, and hover shows only the type, as in text
    assert_eq!(offered(source, at(2, 12)), Vec::<String>::new());
    assert_eq!(
        hover_text(&doc(source), at(2, 12)).as_deref(),
        Some("```stone\nstr\n```")
    );
    // while its value is still code
    assert!(hover(&doc(source), at(2, 9)).is_some());
}

#[test]
fn the_written_prelude_and_modules_are_recognized_by_path() {
    let builtins = Builtins::new("file:///cache/builtins.stn".parse().unwrap());
    let written = |path: &str| builtins.written(Path::new(path));
    assert_eq!(written("/cache/prelude.stn"), Some(Written::Prelude));
    assert_eq!(written("/cache/net.stn"), Some(Written::Module("net")));
    assert_eq!(
        written("/cache/gui_x11.stn"),
        Some(Written::Module("gui_x11"))
    );
    // a file of the same name elsewhere is the user's own, and other names are not stone's
    assert_eq!(written("/project/prelude.stn"), None);
    assert_eq!(written("/cache/main.stn"), None);
    assert_eq!(written("/cache/builtins.stn"), None);
}

#[test]
fn the_written_prelude_is_analyzed_as_the_prelude() {
    let doc = Document::builtin(Written::Prelude, PRELUDE, Encoding::Utf16).unwrap();
    assert_eq!(doc.file, FileId::PRELUDE);
    assert_eq!(diagnostics(&doc), []);
    // `none` and `some` in `enum option[T]:` are its variants
    let line = PRELUDE.lines().position(|l| l == "    none").unwrap() as u32;
    let none = hover_text(&doc, Position::new(line, 4)).unwrap();
    assert!(none.contains("none"), "{none}");
    let some = hover_text(&doc, Position::new(line + 1, 4)).unwrap();
    assert!(some.contains("some"), "{some}");
    // references stay in the file, and its names belong to the language
    let uri: Uri = "file:///cache/prelude.stn".parse().unwrap();
    let found = references(&doc, &uri, Position::new(line, 4), true);
    assert!(!found.is_empty());
    assert!(found.iter().all(|l| l.uri == uri));
    assert_eq!(prepare_rename(&doc, Position::new(line, 4)), None);
}

#[test]
fn the_written_modules_are_analyzed_as_stones_own() {
    for (module, source) in SOURCE_MODULES.iter().chain(&INTERNAL_SOURCE_MODULES) {
        let doc = Document::builtin(Written::Module(module), source, Encoding::Utf16).unwrap();
        assert!(doc.sources.file(doc.file).is_builtin(), "{module}");
        assert_eq!(diagnostics(&doc), [], "{module}");
    }
}

#[test]
fn an_edited_copy_of_the_prelude_is_checked_as_written() {
    let edited = format!("{PRELUDE}\nx = 1\n");
    assert!(Document::builtin(Written::Prelude, &edited, Encoding::Utf16).is_none());
}

#[test]
fn a_label_becomes_related_information() {
    let doc = project_doc(
        "main.stn",
        &[("main.stn", "fn f(a: int):\n    print(a)\nf(\"x\")\n")],
    );
    let found = diagnostics(&doc);
    assert_eq!(found.len(), 1);
    let related = found[0].related_information.as_ref().expect("a label");
    assert_eq!(related.len(), 1);
    assert_eq!(related[0].message, "expected because of this parameter");
    assert_eq!(related[0].location.uri, uri_of("main.stn"));
    assert_eq!(
        related[0].location.range,
        Range::new(Position::new(0, 8), Position::new(0, 11))
    );
}

#[test]
fn a_label_in_another_file_points_there() {
    let doc = project_doc(
        "main.stn",
        &[
            ("main.stn", "use geo\ngeo.f(\"x\")\n"),
            ("geo.stn", "pub fn f(a: int):\n    print(a)\n"),
        ],
    );
    let found = diagnostics(&doc);
    let related = found[0].related_information.as_ref().expect("a label");
    assert_eq!(related[0].location.uri, uri_of("geo.stn"));
}

#[test]
fn notes_and_help_follow_the_message() {
    let doc = doc("c = args().len() > 0\nif c:\n    x = 1\nprint(x)\n");
    let found = diagnostics(&doc);
    assert_eq!(
        found[0].message,
        "'x' might be used before it is assigned\nnote: a variable must be assigned on every \
         path that reaches a read of it, since a loop's body or an 'if' without an 'else' might \
         not run"
    );
    let doc = project_doc("main.stn", &[("main.stn", "length = 3\nprint(lenght)\n")]);
    let found = diagnostics(&doc);
    let error = found
        .iter()
        .find(|d| d.severity == Some(DiagnosticSeverity::ERROR))
        .expect("an error");
    assert_eq!(
        error.message,
        "undefined name 'lenght'\nhelp: did you mean 'length'?"
    );
}

#[test]
fn a_suggestion_is_a_quick_fix() {
    let source = "fn f(a) -> int:\n    ret a + 1\nprint(f(2))\n";
    let doc = project_doc("main.stn", &[("main.stn", source)]);
    let actions = code_actions(&doc, Range::new(at(1, 6), at(1, 6)));
    assert_eq!(actions.len(), 1);
    let CodeActionOrCommand::CodeAction(action) = &actions[0] else {
        panic!("{actions:?}")
    };
    assert_eq!(action.title, "write the type its calls give it");
    assert_eq!(action.kind, Some(CodeActionKind::QUICKFIX));
    assert_eq!(
        action.edit.as_ref().unwrap().changes.as_ref().unwrap()[&uri_of("main.stn")],
        [TextEdit {
            range: Range::new(at(1, 7), at(1, 7)),
            new_text: ": int".to_string(),
        }]
    );
    // nothing to fix away from the error
    assert_eq!(code_actions(&doc, Range::new(at(3, 1), at(3, 1))), []);
}

#[test]
fn a_trait_value_hovers_as_its_trait_and_completes_its_methods() {
    let source = format!("{TRAITS}v = Shape(q)\nshapes = [v]\nw = v.\n");
    let doc = doc(&source);
    assert_eq!(
        hover_text(&doc, at(17, 1)).unwrap(),
        "```stone\n(global) v: Shape\n```"
    );
    assert_eq!(
        hover_text(&doc, at(18, 1)).unwrap(),
        "```stone\n(global) shapes: list[Shape]\n```"
    );
    let labels: Vec<String> = completion(&doc, at(19, 7), &MapSources::default())
        .into_iter()
        .map(|item| item.label)
        .collect();
    assert_eq!(labels, ["area", "half", "display"]);
}

#[test]
fn completion_where_a_type_is_written_offers_traits_that_hold_values() {
    let source = "trait Shape:\n    fn area(self) -> float\nfn f(x: ";
    let labels = offered(source, at(3, 9));
    for name in ["Shape", "display", "int"] {
        assert!(labels.contains(&name.to_string()), "{labels:?}");
    }
    // the prelude's other traits compare or combine values, so none is a type
    for name in ["eq", "ord", "add"] {
        assert!(!labels.contains(&name.to_string()), "{labels:?}");
    }
}

const LIMITS_MAIN: &str = "\
use limits
use limits.most

const here = most + 1
print(here, limits.most)
";

const LIMITS: &str = "\
pub const most = 100

pub fn twice() -> int:
    ret most * 2
";

#[test]
fn hover_shows_a_constants_value() {
    let doc = doc("const name = \"st\" + \"one\"\nconst pair = (1, 0.5)\nprint(name, pair)\n");
    assert_eq!(
        hover_text(&doc, at(3, 7)).unwrap(),
        "```stone\nconst name: str = \"stone\"\n```"
    );
    assert_eq!(
        hover_text(&doc, at(2, 7)).unwrap(),
        "```stone\nconst pair: tuple[int, float] = (1, 0.5)\n```"
    );
}

#[test]
fn constants_are_outlined_and_completed_as_constants() {
    let doc = doc("const limit = 3\nprint(lim)\n");
    let symbols = document_symbols(&doc);
    assert_eq!(symbols[0].name, "limit");
    assert_eq!(symbols[0].kind, SymbolKind::CONSTANT);
    let items = completion(&doc, at(2, 10), &MapSources::default());
    let item = items
        .iter()
        .find(|item| item.label == "limit")
        .expect("expected the constant");
    assert_eq!(item.kind, Some(CompletionItemKind::CONSTANT));
}

#[test]
fn a_modules_constants_complete_after_its_name() {
    let files = [
        ("main.stn", "use limits\nprint(limits.)\n"),
        ("limits.stn", LIMITS),
    ];
    let doc = project_doc("main.stn", &files);
    let items = completion(&doc, at(2, 14), &MapSources::default());
    let found: Vec<(&str, Option<CompletionItemKind>)> = items
        .iter()
        .map(|item| (item.label.as_str(), item.kind))
        .collect();
    assert!(
        found.contains(&("most", Some(CompletionItemKind::CONSTANT))),
        "{found:?}"
    );
    assert!(
        found.contains(&("twice", Some(CompletionItemKind::FUNCTION))),
        "{found:?}"
    );
}

#[test]
fn a_constant_renames_in_every_file() {
    let files = [("main.stn", LIMITS_MAIN), ("limits.stn", LIMITS)];
    let doc = project_doc("main.stn", &files);
    assert_eq!(
        hover_text(&doc, at(4, 14)).unwrap(),
        "```stone\nconst limits.most: int = 100\n```"
    );
    let edit = rename(&doc, &uri_of("main.stn"), at(4, 14), "largest").unwrap();
    let starts = |path: &str| -> Vec<Position> {
        let mut starts: Vec<Position> = edit.changes.as_ref().unwrap()[&uri_of(path)]
            .iter()
            .map(|e| e.range.start)
            .collect();
        starts.sort_by_key(|p| (p.line, p.character));
        starts
    };
    assert_eq!(
        starts("limits.stn"),
        [Position::new(0, 10), Position::new(3, 8)]
    );
    assert_eq!(
        starts("main.stn"),
        [
            Position::new(1, 11),
            Position::new(3, 13),
            Position::new(4, 19)
        ]
    );
}

#[test]
fn a_task_hovers_completes_and_leads_to_the_thread_module() {
    let builtins = Builtins::new("file:///cache/builtins.stn".parse().unwrap());
    let thread: Uri = "file:///cache/thread.stn".parse().unwrap();
    let program = doc("use thread\nt = thread.spawn(|| 6 * 7)\nprint(t.join())\nt.\n");
    let hovered = hover_text(&program, at(2, 1)).unwrap();
    assert!(hovered.contains("task[int]"), "{hovered}");
    let joined = hover_text(&program, at(3, 9)).unwrap();
    assert!(joined.contains("join(self) -> T"), "{joined}");
    let labels: Vec<String> = completion(&program, at(4, 3), &MapSources::default())
        .into_iter()
        .map(|item| item.label)
        .collect();
    assert!(labels.contains(&"join".to_string()), "{labels:?}");
    assert!(labels.contains(&"is_done".to_string()), "{labels:?}");
    let spawn = definition(&program, &uri(), at(2, 12), Some(&builtins)).unwrap();
    let line = stone::stdlib::thread::SOURCE
        .lines()
        .position(|line| line.starts_with("pub fn spawn["))
        .unwrap() as u32;
    assert_eq!(
        (spawn.uri, spawn.range),
        (
            thread,
            Range::new(Position::new(line, 7), Position::new(line, 12))
        )
    );
    assert_eq!(prepare_rename(&program, at(2, 12)), None);
    let partial = doc("use thread.\n");
    let labels: Vec<String> = completion(&partial, at(1, 12), &MapSources::default())
        .into_iter()
        .map(|item| item.label)
        .collect();
    assert!(labels.contains(&"spawn".to_string()), "{labels:?}");
    assert!(labels.contains(&"map".to_string()), "{labels:?}");
}

const HINTED: &str = "\
fn scale(factor: int, values: list[int]) -> list[int]:
    out = []
    for v in values:
        out.append(v * factor)
    ret out
struct P:
    x: int
count = 3
name = \"a\"
p = P(x=1)
doubled = scale(count, [1, 2])
values = [1]
again = scale(2, values)
add = |a, b: int| a + b
print(add(1, 2), name, p, doubled, again, int(\"4\").unwrap_or(0))
";

/// Returns every inlay hint of `doc` over `lines` (1-based, inclusive) as `line:col label`, with
/// a 1-based position.
fn hint_texts(doc: &Document, lines: (u32, u32), options: &HintOptions) -> Vec<String> {
    let range = Range::new(at(lines.0, 1), at(lines.1 + 1, 1));
    inlay_hints(doc, range, options)
        .into_iter()
        .map(|hint| {
            let InlayHintLabel::String(label) = hint.label else {
                panic!("expected a plain label");
            };
            format!(
                "{}:{} {label}",
                hint.position.line + 1,
                hint.position.character + 1
            )
        })
        .collect()
}

#[test]
fn inlay_hints_show_inferred_types_and_parameter_names() {
    let doc = doc(HINTED);
    assert!(diagnostics(&doc).is_empty(), "{:?}", diagnostics(&doc));
    assert_eq!(
        hint_texts(&doc, (1, 15), &HintOptions::default()),
        [
            "2:8 : list[int]",
            "3:10 : int",
            "11:8 : list[int]",
            "11:17 factor:",
            "11:24 values:",
            "12:7 : list[int]",
            "13:6 : list[int]",
            "13:15 factor:",
            "14:4 : fn(int, int) -> int",
            "14:9 : int",
            "14:18 -> int",
        ]
    );
}

#[test]
fn inlay_hints_keep_to_their_range_and_kinds() {
    let doc = doc(HINTED);
    assert_eq!(
        hint_texts(&doc, (11, 11), &HintOptions::default()),
        ["11:8 : list[int]", "11:17 factor:", "11:24 values:"]
    );
    let only_names = HintOptions {
        variable_types: false,
        lambda_parameter_types: false,
        lambda_return_types: false,
        parameter_names: true,
    };
    assert_eq!(
        hint_texts(&doc, (1, 15), &only_names),
        ["11:17 factor:", "11:24 values:", "13:15 factor:"]
    );
    let only_lambdas = HintOptions {
        variable_types: false,
        lambda_parameter_types: true,
        lambda_return_types: true,
        parameter_names: false,
    };
    assert_eq!(
        hint_texts(&doc, (1, 15), &only_lambdas),
        ["14:9 : int", "14:18 -> int"]
    );
}

#[test]
fn inlay_hints_skip_what_is_already_clear() {
    let doc = doc(
        "enum Shape:\n    Dot\n    Ring(float)\nfn area(s: Shape) -> float:\n    ret 0.0\nfn twice(f: fn(int) -> int, x: int) -> int:\n    ret f(f(x))\nd = Shape.Dot\nr = Shape.Ring(2.0)\nk = -1\nf = 1.5\nb = true\nx = 2\nprint(area(d), area(r), twice(|n| n + k, x), f, b)\n",
    );
    let errors: Vec<_> = diagnostics(&doc)
        .into_iter()
        .filter(|d| d.severity == Some(DiagnosticSeverity::ERROR))
        .collect();
    assert!(errors.is_empty(), "{errors:?}");
    // `d` and `r` are named by their variants, and `x` passes as `x`; a lambda alone in its
    // place still shows its types
    assert_eq!(
        hint_texts(&doc, (1, 14), &HintOptions::default()),
        [
            "14:12 s:",
            "14:21 s:",
            "14:31 f:",
            "14:33 : int",
            "14:34 -> int",
        ]
    );
}

const CALLS: &str = "\
use math
// moves a point
// `dx`: how far across
struct Point:
    x: float
    y: float
impl Point:
    // moves it across
    // `dx`: how far
    fn shift(self, dx: float) -> Point:
        ret Point(x=self.x + dx, y=self.y)
// scales values
// `factor`: what to multiply by
// `values`: the values to scale
fn scale(factor: int, values: list[int]) -> list[int]:
    ret values * factor
fn first[T](xs: list[T]) -> T:
    ret xs[0]
p = Point(x=1.0, y=2.0)
xs = [1]
";

/// Returns the signature help at line `line` of `CALLS` followed by `typed`, at its end, as
/// the active signature's label, the active parameter's label, and the active signature's
/// documentation.
fn help_at(typed: &str) -> Option<(String, String, Option<String>)> {
    let text = format!("{CALLS}{typed}\n");
    let doc = doc(&text);
    let line = text.lines().count() as u32;
    let col = typed.chars().count() as u32 + 1;
    let help = signature_help(&doc, at(line, col), &MapSources::default())?;
    let signature = &help.signatures[help.active_signature.unwrap_or(0) as usize];
    let parameter = help.active_parameter.or(signature.active_parameter)?;
    let label = match &signature.parameters.as_ref()?[parameter as usize].label {
        ParameterLabel::Simple(label) => label.clone(),
        ParameterLabel::LabelOffsets([a, b]) => {
            signature.label[*a as usize..*b as usize].to_string()
        }
    };
    let docs = match &signature.documentation {
        Some(Documentation::MarkupContent(markup)) => Some(markup.value.clone()),
        Some(Documentation::String(text)) => Some(text.clone()),
        None => None,
    };
    Some((signature.label.clone(), label, docs))
}

#[test]
fn signature_help_follows_the_arguments_typed() {
    let (label, param, docs) = help_at("print(scale(2, ").unwrap();
    assert_eq!(
        label,
        "fn scale(factor: int, values: list[int]) -> list[int]"
    );
    assert_eq!(param, "values: list[int]");
    assert_eq!(docs.as_deref(), Some("scales values"));
    let (_, param, _) = help_at("ys = scale(").unwrap();
    assert_eq!(param, "factor: int");
    // a nested call is the one the cursor is in, and a list's commas are its own
    let (label, param, _) = help_at("ys = scale(2, first([[1, 2], ").unwrap();
    assert_eq!(label, "fn first[T](xs: list[T]) -> T");
    assert_eq!(param, "xs: list[T]");
    // past the closing parenthesis there is no call
    assert_eq!(help_at("ys = scale(2, xs) "), None);
    // text inside a string is the string's, which is `print`'s argument
    let (label, _, _) = help_at("print(\"scale(2, ").unwrap();
    assert_eq!(label, "print(values...)");
}

#[test]
fn signature_help_knows_methods_constructors_and_builtins() {
    // a method called on a value has no `self` to fill
    let (label, param, docs) = help_at("q = p.shift(").unwrap();
    assert_eq!(label, "fn Point.shift(self, dx: float) -> Point");
    assert_eq!(param, "dx: float");
    assert_eq!(docs.as_deref(), Some("moves it across"));
    // and inside another call, which the line must close to find the value's type
    let (label, _, _) = help_at("print(p.shift(").unwrap();
    assert_eq!(label, "fn Point.shift(self, dx: float) -> Point");
    let (label, param, _) = help_at("q = Point(x=1.0, y=").unwrap();
    assert_eq!(label, "Point(x: float, y: float)");
    assert_eq!(param, "y: float");
    let (label, param, _) = help_at("q = Point(y=2.0, x=").unwrap();
    assert_eq!(
        (label.as_str(), param.as_str()),
        ("Point(x: float, y: float)", "x: float")
    );
    let (label, param, _) = help_at("r = math.sqrt(").unwrap();
    assert!(label.starts_with("math.sqrt("), "{label}");
    assert!(
        param.starts_with("x: float") || param.contains("float"),
        "{param}"
    );
    let (label, _, _) = help_at("xs.insert(0, ").unwrap();
    assert!(label.contains(".insert("), "{label}");
    let (label, param, docs) = help_at("print(").unwrap();
    assert!(label.starts_with("print("), "{label}");
    assert!(param.starts_with("values"), "{param}");
    assert!(docs.is_some());
}

#[test]
fn signature_help_documents_each_parameter() {
    let text = format!("{CALLS}ys = scale(2, \n");
    let doc = doc(&text);
    let line = text.lines().count() as u32;
    let help = signature_help(&doc, at(line, 15), &MapSources::default()).unwrap();
    let params = help.signatures[0].parameters.as_ref().unwrap();
    let docs: Vec<String> = params
        .iter()
        .map(|p| match &p.documentation {
            Some(Documentation::MarkupContent(markup)) => markup.value.clone(),
            Some(Documentation::String(text)) => text.clone(),
            None => String::new(),
        })
        .collect();
    assert_eq!(docs, ["what to multiply by", "the values to scale"]);
}
