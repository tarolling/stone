use super::*;
use crate::codegen::Target;
use crate::project::MapSources;
use std::path::{Path, PathBuf};
use std::rc::Rc;

/// Makes an empty directory named `name` under the system's temporary directory, unique to this
/// process.
fn scratch(name: &str) -> PathBuf {
    let dir = std::env::temp_dir()
        .join(format!("stone-asm-cache-{}", std::process::id()))
        .join(name);
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    dir
}

/// Returns the assembly a build of `source` for `target` emits.
fn assembly(source: &str, target: Target) -> String {
    let (sources, checked) =
        crate::driver::load(Path::new("main.stn"), source, &MapSources::default());
    let checked = checked.unwrap();
    let mut generator = target.generator();
    generator.set_sources(sources);
    generator.set_analysis(Rc::clone(&checked.analysis));
    generator.assemble(&checked.module).unwrap()
}

const PROGRAM: &str = "fn area(w: int, h: int) -> int:\n    if w < 0 or h < 0:\n        ret 0\n    ret w * h\n\nfn names(n: int) -> list[str]:\n    xs = []\n    for i in range(n):\n        xs.append(\"n{i}\")\n    ret xs\n\nprint(area(3, 4), names(3))\n";

/// The same program with a function before the others, which shifts every `.L` number after it.
const SHIFTED: &str = "fn first(x: int) -> str:\n    if x > 2:\n        ret \"big\"\n    ret \"small {x}\"\n\nfn area(w: int, h: int) -> int:\n    if w < 0 or h < 0:\n        ret 0\n    ret w * h\n\nfn names(n: int) -> list[str]:\n    xs = []\n    for i in range(n):\n        xs.append(\"n{i}\")\n    ret xs\n\nprint(first(3), area(3, 4), names(3))\n";

#[test]
fn chunks_from_the_cache_give_the_same_object_as_assembling_everything() {
    for target in [Target::X64_LINUX, Target::ARM64_LINUX, Target::X64_WINDOWS] {
        let dir = scratch(&format!("same-{:?}", target.arch));
        let arch = target.arch;
        let (one, two) = (assembly(PROGRAM, target), assembly(SHIFTED, target));
        let cache = Cache::open(&dir, 64 << 20, true);
        assert_eq!(
            assemble(&one, arch, &cache),
            super::super::assemble(&one, arch)
        );
        // every chunk again, then only `first`'s, though the shift renumbered the rest
        assert_eq!(
            assemble(&one, arch, &cache),
            super::super::assemble(&one, arch)
        );
        assert_eq!(
            assemble(&two, arch, &cache),
            super::super::assemble(&two, arch)
        );
        cache.finish();
        let cache = Cache::open(&dir, 64 << 20, true);
        assert_eq!(
            assemble(&two, arch, &cache),
            super::super::assemble(&two, arch)
        );
        cache.finish();
    }
}

#[test]
fn a_shifted_program_takes_every_unchanged_chunk() {
    let target = Target::X64_LINUX;
    let (one, two) = (assembly(PROGRAM, target), assembly(SHIFTED, target));
    let lines = |text: &str| -> Vec<String> {
        let lines: Vec<&str> = text.lines().collect();
        chunks(&lines, "#")
            .into_iter()
            .map(|range| canonical(&lines[range]).0)
            .collect()
    };
    let (before, after) = (lines(&one), lines(&two));
    let kept = after.iter().filter(|chunk| before.contains(chunk)).count();
    // `first` is new, `main` calls it, and `_start` and the tables of strings and failure sites
    // after the runtime grew
    assert!(
        kept + 5 >= after.len(),
        "{kept} of {} chunks kept",
        after.len()
    );
    assert!(after.len() > 20, "only {} chunks", after.len());
}

#[test]
fn names_starting_with_l_are_renamed_outside_strings_only() {
    let (text, names) = canonical(&[
        "\tjmp\t.Lret_7",
        "fn.Lx:",
        "\tlea\trax, [rip + .Lstr_2+8]",
        ".Lret_7:",
        "\t.string \"see .Lret_7\\\" .Lstr_2\"",
        "\t.long .Lstr_2 - .",
    ]);
    assert_eq!(
        text,
        "\tjmp\t.L0\nfn.Lx:\n\tlea\trax, [rip + .L1+8]\n.L0:\n\t.string \"see .Lret_7\\\" .Lstr_2\"\n\t.long .L1 - .\n"
    );
    assert_eq!(names, [".Lret_7", ".Lstr_2"]);
}

#[test]
fn a_label_defined_twice_across_chunks_is_still_an_error() {
    let dir = scratch("twice");
    let body: String = (0..20).map(|_| "\tnop\n").collect();
    let text = format!("\t.text\nf:\n{body}g:\n{body}f:\n{body}");
    let cache = Cache::open(&dir, 64 << 20, false);
    let error = assemble(&text, Architecture::X64, &cache).unwrap_err();
    assert!(error.contains("label 'f' is defined twice"), "{error}");
    assert_eq!(Err(error), super::super::assemble(&text, Architecture::X64));
}

#[test]
fn damaged_chunks_decode_to_nothing_rather_than_panic() {
    let text = assembly(PROGRAM, Target::X64_LINUX);
    let lines: Vec<&str> = text.lines().collect();
    let range = chunks(&lines, "#").into_iter().nth(3).unwrap();
    let (canonical, _) = canonical(&lines[range]);
    let chunk = assemble_chunk(
        &canonical,
        Some(Section::Text),
        &super::super::x64::X64Encoder,
    )
    .unwrap();
    let bytes = encode(&chunk);
    assert_eq!(decode(&bytes).as_ref(), Some(&chunk));
    for end in 0..bytes.len() {
        assert_eq!(decode(&bytes[..end]), None, "cut at {end}");
    }
    for i in 0..bytes.len() {
        let mut damaged = bytes.clone();
        damaged[i] ^= 0x5a;
        let _ = decode(&damaged);
    }
}
