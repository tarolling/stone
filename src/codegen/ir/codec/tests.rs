use super::*;
use crate::codegen::ir::inline::inline;
use crate::codegen::ir::lower::lower;
use crate::codegen::ir::opt::optimize;
use crate::codegen::ir::{Program, trig};
use crate::driver;
use crate::project::FsSources;
use std::path::{Path, PathBuf};

/// Returns the program `source` lowers to, before and after optimizing.
fn lowered(path: &Path, source: &str) -> Option<(Program, Program)> {
    let (_, checked) = driver::load(path, source, &FsSources);
    let checked = checked.ok()?;
    let mut program = lower(&checked.module, &checked.analysis).ok()?;
    for function in &mut program.functions {
        trig::share(function);
        trig::expand(function);
    }
    inline(&mut program);
    let before = program.clone();
    optimize(&mut program);
    Some((before, program))
}

fn golden_programs() -> Vec<PathBuf> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut files = Vec::new();
    for dir in ["examples", "tests/programs", "docs/examples"] {
        let Ok(entries) = std::fs::read_dir(root.join(dir)) else {
            continue;
        };
        for entry in entries.flatten() {
            let path = entry.path();
            if path.extension().is_some_and(|e| e == "stn") {
                files.push(path);
            }
        }
    }
    files.sort();
    files
}

fn round_trip(function: &Function) {
    let mut spans = Spans::growing();
    let bytes = encode(function, &mut spans).unwrap();
    let decoded = decode(&bytes, spans.spans()).unwrap();
    assert_eq!(&decoded, function, "{function}");
}

#[test]
fn every_golden_programs_functions_decode_as_they_were_encoded() {
    let mut functions = 0;
    for path in golden_programs() {
        let source = std::fs::read_to_string(&path).unwrap();
        let Some((before, after)) = lowered(&path, &source) else {
            continue;
        };
        for function in before.functions.iter().chain(&after.functions) {
            round_trip(function);
            functions += 1;
        }
    }
    assert!(functions > 1000, "only {functions} functions");
}

fn function<'a>(program: &'a Program, name: &str) -> &'a Function {
    program
        .functions
        .iter()
        .find(|f| f.name.as_deref() == Some(name))
        .unwrap()
}

#[test]
fn a_function_encodes_the_same_after_lines_above_it_move() {
    let path = Path::new("moved.stn");
    let source = "fn f(xs: list[int], i: int) -> int:\n    ret xs[i] * 2\n\
                  fn g(xs: list[int]) -> int:\n    ret f(xs, 0) + xs[1]\nprint(g([1, 2]))\n";
    let moved = format!("\n\n// a comment\n{source}");
    let (first, _) = lowered(path, source).unwrap();
    let (second, _) = lowered(path, &moved).unwrap();
    for name in ["f", "g"] {
        let (a, b) = (function(&first, name), function(&second, name));
        assert_ne!(a, b, "the spans differ");
        let a = encode(a, &mut Spans::growing()).unwrap();
        let b = encode(b, &mut Spans::growing()).unwrap();
        assert_eq!(a, b);
    }
}

#[test]
fn a_fixed_table_refuses_a_span_it_lacks() {
    let path = Path::new("spans.stn");
    let source = "fn f(xs: list[int], i: int) -> int:\n    ret xs[i]\nprint(f([1], 0))\n";
    let (program, _) = lowered(path, source).unwrap();
    let f = function(&program, "f");
    let mut spans = Spans::growing();
    encode(f, &mut spans).unwrap();
    // the same table finds every span again
    assert!(encode(f, &mut spans.clone().fixed()).is_some());
    assert_eq!(encode(f, &mut Spans::growing().fixed()), None);
}

#[test]
fn damaged_bytes_decode_to_nothing_rather_than_panic() {
    let path = Path::new("damaged.stn");
    let source = "fn f(xs: list[float], i: int) -> float:\n    ret xs[i] * 2.0 + float(i)\n\
                  print(f([1.0], 0))\n";
    let (program, _) = lowered(path, source).unwrap();
    let f = function(&program, "f");
    let mut spans = Spans::growing();
    let bytes = encode(f, &mut spans).unwrap();
    for end in 0..bytes.len() {
        assert_eq!(decode(&bytes[..end], spans.spans()), None, "cut at {end}");
    }
    for at in 0..bytes.len() {
        for flip in [0x01, 0x80, 0xff] {
            let mut damaged = bytes.clone();
            damaged[at] ^= flip;
            // anything but a panic
            let _ = decode(&damaged, spans.spans());
        }
    }
    // a run of continuation bytes is no number
    assert_eq!(decode(&[0xff; 32], &[]), None);
}

/// Returns an encoding of `print[list[list[...int]]]` with `depth` lists: no strings, then the
/// call's tag, no results, the callee's tag, the type, and no arguments.
fn nested_print(depth: usize) -> Vec<u8> {
    let mut bytes = vec![0, 45, 0, 2];
    bytes.extend(std::iter::repeat_n(6, depth));
    bytes.extend([0, 0]);
    bytes
}

#[test]
fn deeply_nested_types_are_refused() {
    let bytes = nested_print(MAX_DEPTH - 1);
    let mut reader = Reader::new(&bytes, &[]).unwrap();
    assert!(matches!(reader.inst(), Some(Inst::Call { .. })));
    assert!(reader.done());
    let bytes = nested_print(MAX_DEPTH);
    let mut reader = Reader::new(&bytes, &[]).unwrap();
    assert_eq!(reader.inst(), None);
}

#[test]
fn numbers_round_trip_at_their_extremes() {
    let mut spans = Spans::growing();
    let mut writer = Writer::new(&mut spans);
    let signed = [0, 1, -1, 63, -64, i64::MAX, i64::MIN];
    let wide = [0, -1, i128::MAX, i128::MIN];
    for n in signed {
        writer.signed(n);
    }
    for n in wide {
        writer.wide(n);
    }
    writer.unsigned(u64::MAX);
    let bytes = writer.finish();
    let mut reader = Reader::new(&bytes, &[]).unwrap();
    for n in signed {
        assert_eq!(reader.signed(), Some(n));
    }
    for n in wide {
        assert_eq!(reader.wide(), Some(n));
    }
    assert_eq!(reader.unsigned(), Some(u64::MAX));
    assert!(reader.done());
}
