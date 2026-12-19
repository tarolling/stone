use super::*;
use crate::checker::TypeChecker;
use crate::project::{FsSources, Linked, MapSources};
use crate::span::FileId;
use std::collections::HashSet;
use std::path::Path;

/// Returns the files of `linked` whose checked form a build keeps: every stone file but the
/// entry, and the prelude.
fn libraries(linked: &Linked) -> HashSet<FileId> {
    let mut files: HashSet<FileId> = linked
        .sources
        .files()
        .filter(|(id, file)| *id != FileId::ENTRY && !file.is_package_file())
        .map(|(id, _)| id)
        .collect();
    files.insert(FileId::PRELUDE);
    files
}

/// The name a file's facts give another file by.
fn name_of(linked: &Linked) -> impl Fn(FileId) -> Option<String> + '_ {
    |id| match id {
        FileId::PRELUDE => Some("<prelude>".to_string()),
        FileId::ENTRY => None,
        id => Some(linked.sources.file(id).module.clone()),
    }
}

/// Checks `linked` in full, recording every library's facts, then again with those facts, each
/// through its encoding, and returns the first way the two analyses differ.
fn check_twice(linked: &Linked) -> Result<usize, String> {
    let files = libraries(linked);
    let full = TypeChecker::new().analyze_cached(&linked.module, HashMap::new(), files.clone());
    let name = name_of(linked);
    let id = |text: &str| -> Option<FileId> {
        if text == "<prelude>" {
            return Some(FileId::PRELUDE);
        }
        linked
            .sources
            .files()
            .find(|(id, file)| *id != FileId::ENTRY && file.module == text)
            .map(|(id, _)| id)
    };
    let mut cached = HashMap::new();
    for (&file, facts) in &full.facts {
        if full.diagnostics.iter().any(|d| d.span.file == file) {
            continue;
        }
        let bytes = encode(facts, file, &name).ok_or("a fact names the entry file")?;
        let decoded = decode(&bytes, file, &id).ok_or("facts do not decode")?;
        if &decoded != facts {
            return Err(format!("facts of {file:?} do not round-trip"));
        }
        cached.insert(file, decoded);
    }
    let count = cached.len();
    let again = TypeChecker::new().analyze_cached(&linked.module, cached, HashSet::new());
    match difference(&full, &again) {
        Some(field) => Err(format!("`{field}` differs")),
        None => Ok(count),
    }
}

/// Returns every `.stn` file directly in `dir`.
fn programs(dir: &Path) -> Vec<std::path::PathBuf> {
    let mut found: Vec<_> = std::fs::read_dir(dir)
        .into_iter()
        .flatten()
        .flatten()
        .map(|entry| entry.path())
        .filter(|path| path.extension().is_some_and(|e| e == "stn"))
        .collect();
    found.sort();
    found
}

#[test]
fn every_program_checks_the_same_with_its_libraries_cached() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut failures = vec![];
    let mut libraries_cached = 0;
    for dir in ["tests/programs", "examples", "docs/examples"] {
        for path in programs(&root.join(dir)) {
            let Ok(source) = std::fs::read_to_string(&path) else {
                continue;
            };
            let linked = crate::project::link(&path, &source, &FsSources);
            if !linked.diagnostics.is_empty() {
                continue;
            }
            match check_twice(&linked) {
                Ok(count) => libraries_cached += count,
                Err(message) => failures.push(format!("{}: {message}", path.display())),
            }
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n"));
    assert!(libraries_cached > 100, "only {libraries_cached} libraries");
}

#[test]
fn a_cached_library_calls_through_its_bounds_the_impls_of_the_program_using_it() {
    let shapes = "pub trait Shape:\n    fn area(self) -> float\n\npub fn total[T: Shape](xs: list[T]) -> float:\n    sum = 0.0\n    for x in xs:\n        sum += x.area()\n    ret sum\n";
    let first = "use shapes\nstruct Square:\n    side: float\nimpl shapes.Shape for Square:\n    fn area(self) -> float:\n        ret self.side * self.side\nprint(shapes.total([Square(side=2.0)]))\n";
    let second = "use shapes\nstruct Circle:\n    r: float\nimpl shapes.Shape for Circle:\n    fn area(self) -> float:\n        ret 3.0 * self.r * self.r\nprint(shapes.total([Circle(r=1.0)]))\n";
    let link = |main: &str| {
        let mut sources = MapSources::default();
        sources.insert("shapes.stn", shapes);
        crate::project::link(Path::new("main.stn"), main, &sources)
    };
    // the facts of `shapes` recorded with one program serve another with other impls
    let one = link(first);
    let shapes_file = one.sources.find(Path::new("shapes.stn")).unwrap();
    let recorded = TypeChecker::new().analyze_cached(
        &one.module,
        HashMap::new(),
        HashSet::from([shapes_file]),
    );
    assert!(
        recorded.diagnostics.is_empty(),
        "{:?}",
        recorded.diagnostics
    );
    let facts = recorded.facts[&shapes_file].clone();
    let two = link(second);
    let file = two.sources.find(Path::new("shapes.stn")).unwrap();
    let full = TypeChecker::new().analyze(&two.module);
    let cached = TypeChecker::new().analyze_cached(
        &two.module,
        HashMap::from([(file, facts)]),
        HashSet::new(),
    );
    assert_eq!(difference(&full, &cached), None);
    let through_bound = cached
        .methods
        .values()
        .find_map(|m| m.implementations.clone())
        .expect("a call through the bound");
    assert_eq!(through_bound.len(), 1);
    assert_eq!(through_bound[0].ty, "Circle");
}

#[test]
fn damaged_facts_decode_to_nothing_rather_than_panic() {
    let source = "use json\nprint(json.parse(\"[1, 2]\"))\n";
    let linked = crate::project::link(Path::new("main.stn"), source, &MapSources::default());
    let files = libraries(&linked);
    let full = TypeChecker::new().analyze_cached(&linked.module, HashMap::new(), files);
    let name = name_of(&linked);
    let id = |_: &str| Some(FileId(1));
    let (&file, facts) = full
        .facts
        .iter()
        .find(|(_, f)| !f.expr_types.is_empty())
        .unwrap();
    let bytes = encode(facts, file, &name).unwrap();
    for end in (0..bytes.len()).step_by(7) {
        assert_eq!(decode(&bytes[..end], file, &id), None, "cut at {end}");
    }
    for i in (0..bytes.len()).step_by(3) {
        let mut damaged = bytes.clone();
        damaged[i] ^= 0x5a;
        let _ = decode(&damaged, file, &id);
    }
}

#[test]
fn cached_facts_naming_an_undeclared_type_parameter_are_checked_and_recorded_again() {
    let util = "pub fn first[T](xs: list[T]) -> T:\n    ret xs[0]\n";
    let mut sources = MapSources::default();
    sources.insert("util.stn", util);
    let main = "use util\nprint(util.first([1, 2]))\n";
    let linked = crate::project::link(Path::new("main.stn"), main, &sources);
    let file = linked.sources.find(Path::new("util.stn")).unwrap();
    let recorded =
        TypeChecker::new().analyze_cached(&linked.module, HashMap::new(), HashSet::from([file]));
    let mut stale = recorded.facts[&file].clone();
    assert!(!stale.params.is_empty());
    stale.params[0].1 = "U".to_string();
    let full = TypeChecker::new().analyze(&linked.module);
    let again = TypeChecker::new().analyze_cached(
        &linked.module,
        HashMap::from([(file, stale)]),
        HashSet::new(),
    );
    assert_eq!(difference(&full, &again), None);
    // the file was checked in full, so the facts it gives replace the ones the cache had
    assert_eq!(again.facts.get(&file), Some(&recorded.facts[&file]));
}
