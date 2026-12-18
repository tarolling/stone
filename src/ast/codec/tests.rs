use super::*;
use crate::lexer::Lexer;
use crate::parser::Parser;
use std::path::Path;

fn parse(source: &str, file: FileId) -> Mod {
    let (tokens, _) = Lexer::with_file(source, file).lex_recovering();
    Parser::new(&tokens).parse_recovering().0
}

/// Returns the text of every `.stn` file under `dir`, recursively.
fn stone_files(dir: &Path, found: &mut Vec<(String, String)>) {
    let Ok(entries) = std::fs::read_dir(dir) else {
        return;
    };
    for entry in entries.flatten() {
        let path = entry.path();
        if path.is_dir() {
            stone_files(&path, found);
        } else if path.extension().is_some_and(|e| e == "stn")
            && let Ok(text) = std::fs::read_to_string(&path)
        {
            found.push((path.display().to_string(), text));
        }
    }
}

#[test]
fn every_file_decodes_to_the_parse_it_encodes() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut files = vec![("<prelude>".to_string(), crate::stdlib::PRELUDE.to_string())];
    for dir in [
        "examples",
        "tests/programs",
        "docs/examples",
        "src/stdlib",
        "bench",
    ] {
        stone_files(&root.join(dir), &mut files);
    }
    assert!(files.len() > 100, "found only {} files", files.len());
    for (path, text) in files {
        let module = parse(&text, FileId(7));
        let bytes = encode(&module, FileId(7));
        assert_eq!(decode(&bytes, FileId(7)), Some(module), "{path}");
    }
}

#[test]
fn decoding_for_another_file_moves_its_spans_there() {
    let source = "fn f(x: int) -> int:\n    ret x + 1\nprint(f(2))\n";
    let bytes = encode(&parse(source, FileId(3)), FileId(3));
    assert_eq!(decode(&bytes, FileId(5)), Some(parse(source, FileId(5))));
}

#[test]
fn a_span_in_another_file_keeps_its_file() {
    let mut module = parse("x = 1\n", FileId(3));
    let Mod::Module { body } = &mut module;
    body[0].span.file = FileId(0);
    let bytes = encode(&module, FileId(3));
    let Some(Mod::Module { body }) = decode(&bytes, FileId(9)) else {
        panic!("no decode");
    };
    assert_eq!(body[0].span.file, FileId(0));
}

#[test]
fn damaged_bytes_decode_to_nothing_rather_than_panic() {
    let source = "enum E:\n    A(int)\n    B\nfn f(e: E) -> str:\n    match e:\n        E.A(n):\n            ret \"{n:>5}\"\n        E.B:\n            ret 'b'\n";
    let bytes = encode(&parse(source, FileId(1)), FileId(1));
    for end in 0..bytes.len() {
        assert_eq!(decode(&bytes[..end], FileId(1)), None, "cut at {end}");
    }
    for i in 0..bytes.len() {
        for flip in [0x01, 0x80, 0xff] {
            let mut damaged = bytes.clone();
            damaged[i] ^= flip;
            let _ = decode(&damaged, FileId(1));
        }
    }
}
