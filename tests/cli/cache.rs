//! The tests of `cli.rs` for the build cache: which functions a build takes from it after an
//! edit, which files it parses, checks, and assembles again, that it is shared between programs
//! and between builds that run at once, and that it stays under its cap.

use super::*;
use std::collections::HashMap;

/// Returns an empty directory for the cache of the test `name`.
fn cache_dir(name: &str) -> PathBuf {
    let dir = PathBuf::from(env!("CARGO_TARGET_TMPDIR"))
        .join("cache-tests")
        .join(name);
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    dir
}

/// How many functions a build took from the cache and how many it optimized itself.
#[derive(Debug, PartialEq)]
struct Counts {
    hits: u64,
    misses: u64,
}

/// Builds `source` as the file `name`, with its cache in `cache`, and returns what it printed
/// and how many functions it took from the cache and optimized.
fn build(cache: &Path, name: &str, source: &str) -> (Output, Counts) {
    let exe = cache.parent().unwrap().join(format!("{name}-exe"));
    let (output, _) = stone_with(
        &["build", "--no-gpu", "-o", exe.to_str().unwrap()],
        &[
            ("STONE_CACHE_DIR", cache.as_os_str()),
            ("STONE_TIME", OsStr::new("1")),
            ("STONE_CACHE", OsStr::new("on")),
        ],
        name,
        source,
    );
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(output.status.success(), "{stderr}");
    let count = |what: &str| {
        stderr
            .lines()
            .find_map(|line| line.strip_prefix(&format!("stone time: cache {what} ")))
            .map_or(0, |n| n.parse().unwrap())
    };
    let counts = Counts {
        hits: count("hits"),
        misses: count("misses"),
    };
    (output, counts)
}

/// Runs the executable [`build`] made for `name`.
fn run_built(cache: &Path, name: &str) -> Output {
    Command::new(cache.parent().unwrap().join(format!("{name}-exe")))
        .output()
        .unwrap()
}

/// A program whose functions are never inlined, since each calls a recursive one: `mag` returns
/// a square root, which callers learn is never below zero.
const MAGNITUDES: &str = "\
fn count(n: int) -> int:
    if n <= 0:
        ret 0
    ret 1 + count(n - 1)

fn mag(x: float) -> float:
    ret math.sqrt(x * x + float(count(1)))

fn report(name: str) -> int:
    print(\"hello \" + name)
    ret count(3)

print(mag(2.0))
print(report(\"a\"))
";

#[test]
fn an_edit_optimizes_only_the_function_and_what_learns_from_it() {
    let cache = cache_dir("edits");
    let source = format!("use math\n{MAGNITUDES}");
    let (_, first) = build(&cache, "edits", &source);
    assert_eq!(first.hits, 0);
    let functions = first.misses;
    assert!(functions >= 4, "{first:?}");
    let (_, again) = build(&cache, "edits", &source);
    assert_eq!(
        again,
        Counts {
            hits: functions,
            misses: 0
        }
    );
    // only report changes, and what it promises its callers does not
    let edited = source.replace("\"hello \"", "\"hi \"");
    let (_, counts) = build(&cache, "edits", &edited);
    assert_eq!(counts.misses, 1, "{counts:?}");
    assert_eq!(counts.hits, functions - 1);
    // mag still returns a square root
    let edited = source.replace("count(1)))", "count(2)))");
    let (_, counts) = build(&cache, "edits", &edited);
    assert_eq!(counts.misses, 1, "{counts:?}");
    // mag may now return a negative number, so the top-level code that calls it learns otherwise
    let edited = source.replace("math.sqrt(x * x + float(count(1)))", "x + float(count(1))");
    let (_, counts) = build(&cache, "edits", &edited);
    assert_eq!(counts.misses, 2, "{counts:?}");
    let output = run_built(&cache, "edits");
    assert_eq!(String::from_utf8_lossy(&output.stdout), "3.0\nhello a\n3\n");
}

#[test]
fn moving_code_down_keeps_it_cached_and_errors_point_at_its_new_place() {
    let cache = cache_dir("moved");
    let source = "\
fn at(xs: list[int], i: int) -> int:
    ret xs[i] + at(xs, i - 1) * 0

print(at([1, 2], 5))
";
    let (_, first) = build(&cache, "moved", source);
    assert!(first.misses >= 2, "{first:?}");
    let moved = format!("\n\n// two lines down\n{source}");
    let (_, counts) = build(&cache, "moved", &moved);
    assert_eq!(
        counts,
        Counts {
            hits: first.misses,
            misses: 0
        }
    );
    let output = run_built(&cache, "moved");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("moved.stn:5:9: error: list index out of range (index 5, length 2)"),
        "{stderr}"
    );
    assert!(
        stderr.contains("moved.stn:7:7: called from here"),
        "{stderr}"
    );
}

#[test]
fn a_second_program_takes_the_libraries_functions_from_the_first() {
    let cache = cache_dir("shared");
    let (_, first) = build(
        &cache,
        "shared_one",
        "use json\nprint(json.write(json.parse(\"[1, 2]\").unwrap()))\n",
    );
    assert!(first.misses > 5, "{first:?}");
    let (output, second) = build(
        &cache,
        "shared_two",
        "use json\nv = json.parse(\"{{\\\"a\\\": true}}\").unwrap()\nprint(json.write(v))\n",
    );
    assert!(second.hits > 5, "{second:?}");
    assert!(second.misses < first.misses, "{second:?}");
    assert!(output.status.success());
    let output = run_built(&cache, "shared_two");
    assert_eq!(String::from_utf8_lossy(&output.stdout), "{\"a\":true}\n");
}

#[test]
fn builds_at_once_share_one_cache() {
    let cache = cache_dir("concurrent");
    let builds: Vec<_> = (0..8)
        .map(|i| {
            let name = format!("concurrent_{i}");
            let file = cache.parent().unwrap().join(format!("{name}.stn"));
            std::fs::write(&file, format!("use math\n{MAGNITUDES}print({i})\n")).unwrap();
            let exe = cache.parent().unwrap().join(format!("{name}-exe"));
            Command::new(env!("CARGO_BIN_EXE_stone"))
                .args(["build", "--no-gpu", "-o"])
                .arg(&exe)
                .arg(&file)
                .env("STONE_CACHE_DIR", &cache)
                .env("STONE_CACHE", "on")
                .spawn()
                .unwrap()
        })
        .collect();
    for mut child in builds {
        assert!(child.wait().unwrap().success());
    }
    for i in 0..8 {
        let output = run_built(&cache, &format!("concurrent_{i}"));
        assert!(String::from_utf8_lossy(&output.stdout).ends_with(&format!("\n{i}\n")));
    }
    let (_, counts) = build(
        &cache,
        "concurrent_0",
        &format!("use math\n{MAGNITUDES}print(0)\n"),
    );
    assert_eq!(counts.misses, 0, "{counts:?}");
}

/// Returns how many bytes the files under `dir` hold.
fn size_of(dir: &Path) -> u64 {
    let Ok(entries) = std::fs::read_dir(dir) else {
        return 0;
    };
    entries
        .flatten()
        .map(|entry| match entry.file_type().unwrap().is_dir() {
            true => size_of(&entry.path()),
            false => entry.metadata().unwrap().len(),
        })
        .sum()
}

#[test]
fn the_cache_stays_under_its_cap() {
    let cache = cache_dir("capped");
    for i in 0..4 {
        let file = cache.parent().unwrap().join("capped.stn");
        std::fs::write(&file, format!("use math\n{MAGNITUDES}print({i})\n")).unwrap();
        let built = Command::new(env!("CARGO_BIN_EXE_stone"))
            .args(["build", "--no-gpu", "-o"])
            .arg(cache.parent().unwrap().join("capped-exe"))
            .arg(&file)
            .env("STONE_CACHE_DIR", &cache)
            .env("STONE_CACHE", "on")
            .env("STONE_CACHE_SIZE", "2K")
            .output()
            .unwrap();
        assert!(built.status.success());
        assert!(size_of(&cache) <= 2048, "{} bytes", size_of(&cache));
    }
}

#[test]
fn clean_empties_the_cache_and_no_cache_leaves_it_alone() {
    let cache = cache_dir("cleaned");
    let file = cache.parent().unwrap().join("cleaned.stn");
    std::fs::write(&file, format!("use math\n{MAGNITUDES}")).unwrap();
    let built = Command::new(env!("CARGO_BIN_EXE_stone"))
        .args(["build", "--no-gpu", "--no-cache", "-o"])
        .arg(cache.parent().unwrap().join("cleaned-exe"))
        .arg(&file)
        .env("STONE_CACHE_DIR", &cache)
        .env("STONE_CACHE", "on")
        .output()
        .unwrap();
    assert!(built.status.success());
    assert_eq!(size_of(&cache), 0);
    build(&cache, "cleaned", &format!("use math\n{MAGNITUDES}"));
    assert!(size_of(&cache) > 0);
    // a home of its own, so the GPU measurement it also removes is never this machine's
    let home = cache.parent().unwrap().join("cleaned-home");
    let cleaned = Command::new(env!("CARGO_BIN_EXE_stone"))
        .args(["clean", "--cache"])
        .env("STONE_CACHE_DIR", &cache)
        .env("STONE_HOME", &home)
        .env_remove("STONE_GPU_CACHE_DIR")
        .output()
        .unwrap();
    assert!(cleaned.status.success());
    assert_eq!(
        String::from_utf8_lossy(&cleaned.stdout),
        format!("Emptied {}\n", cache.display())
    );
    assert!(!cache.exists());
}

/// Writes `files`, each a path and its text, into the directory `name` beside `cache`, builds its
/// `main.stn` with its cache in `cache` and every cached result checked against a fresh one, and
/// returns what the built program printed and the counts `STONE_TIME` gave, by name, such as
/// `check cache misses`.
fn build_files(cache: &Path, name: &str, files: &[(&str, &str)]) -> (String, HashMap<String, u64>) {
    let dir = cache.parent().unwrap().join(name);
    std::fs::create_dir_all(&dir).unwrap();
    for (path, text) in files {
        std::fs::write(dir.join(path), text).unwrap();
    }
    let exe = dir.join("main-exe");
    let output = Command::new(env!("CARGO_BIN_EXE_stone"))
        .args(["build", "--no-gpu", "-o"])
        .arg(&exe)
        .arg(dir.join("main.stn"))
        .env("STONE_CACHE_DIR", cache)
        .env("STONE_CACHE", "on")
        .env("STONE_CACHE_VERIFY", "1")
        .env("STONE_TIME", "1")
        .output()
        .unwrap();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(output.status.success(), "{stderr}");
    let counts = stderr
        .lines()
        .filter_map(|line| line.strip_prefix("stone time: "))
        .filter_map(|line| {
            let (what, n) = line.rsplit_once(' ')?;
            Some((what.to_string(), n.parse().ok()?))
        })
        .collect();
    let ran = Command::new(&exe).output().unwrap();
    (String::from_utf8_lossy(&ran.stdout).into_owned(), counts)
}

/// Returns the count `what` of `counts`, or 0 if the build did not give it.
fn count(counts: &HashMap<String, u64>, what: &str) -> u64 {
    counts.get(what).copied().unwrap_or(0)
}

const UTIL: &str = "pub struct Point:\n    x: int\n    y: int\n\npub fn sum(p: Point) -> int:\n    ret p.x + p.y\n";

const SHAPES: &str = "use util\n\npub fn grow(p: util.Point) -> util.Point:\n    ret util.Point(x=p.x * 2, y=p.y * 2)\n";

const MAIN: &str = "use json\nuse shapes\nuse util\n\np = shapes.grow(util.Point(x=1, y=2))\nprint(util.sum(p), json.write(json.parse(\"[1]\").unwrap()))\n";

#[test]
fn a_second_build_parses_checks_and_assembles_only_what_changed() {
    let cache = cache_dir("libraries");
    let files = [
        ("util.stn", UTIL),
        ("shapes.stn", SHAPES),
        ("main.stn", MAIN),
    ];
    let (printed, first) = build_files(&cache, "libraries", &files);
    assert_eq!(printed, "6 [1]\n");
    assert!(count(&first, "check cache misses") >= 4, "{first:?}");
    assert!(count(&first, "asm cache misses") > 20, "{first:?}");
    let (printed, again) = build_files(&cache, "libraries", &files);
    assert_eq!(printed, "6 [1]\n");
    for what in ["parse", "check", "asm"] {
        assert_eq!(
            count(&again, &format!("{what} cache misses")),
            0,
            "{again:?}"
        );
    }
    assert_eq!(
        count(&again, "check cache hits"),
        count(&first, "check cache misses")
    );

    // the entry file is parsed again, and no library is checked again
    let main = MAIN.replace("[1]", "[1, 2]");
    let files = [
        ("util.stn", UTIL),
        ("shapes.stn", SHAPES),
        ("main.stn", main.as_str()),
    ];
    let (printed, counts) = build_files(&cache, "libraries", &files);
    assert_eq!(printed, "6 [1,2]\n");
    assert_eq!(count(&counts, "parse cache misses"), 1, "{counts:?}");
    assert_eq!(count(&counts, "check cache misses"), 0, "{counts:?}");
    assert!(count(&counts, "asm cache misses") <= 6, "{counts:?}");

    // util and shapes, which uses it, are checked again, and json is not
    let util = UTIL.replace("p.x + p.y", "p.x + p.y + 1");
    let files = [
        ("util.stn", util.as_str()),
        ("shapes.stn", SHAPES),
        ("main.stn", main.as_str()),
    ];
    let (printed, counts) = build_files(&cache, "libraries", &files);
    assert_eq!(printed, "7 [1,2]\n");
    assert_eq!(count(&counts, "parse cache misses"), 1, "{counts:?}");
    assert_eq!(count(&counts, "check cache misses"), 2, "{counts:?}");
}

const SHAPE: &str = "pub trait Shape:\n    fn area(self) -> int\n    fn twice(self) -> int:\n        ret self.area() * 2\n\npub fn total[T: Shape](xs: list[T]) -> int:\n    sum = 0\n    for x in xs:\n        sum += x.twice()\n    ret sum\n";

#[test]
fn a_cached_library_calls_the_impls_of_each_program_built_with_it() {
    let cache = cache_dir("impls");
    let square = "use shape\nstruct Square:\n    side: int\nimpl shape.Shape for Square:\n    fn area(self) -> int:\n        ret self.side * self.side\nprint(shape.total([Square(side=3)]))\n";
    let (printed, _) = build_files(
        &cache,
        "impls",
        &[("shape.stn", SHAPE), ("main.stn", square)],
    );
    assert_eq!(printed, "18\n");
    let circle = "use shape\nstruct Circle:\n    r: int\nimpl shape.Shape for Circle:\n    fn area(self) -> int:\n        ret 3 * self.r * self.r\nprint(shape.total([Circle(r=1), Circle(r=2)]))\n";
    let (printed, counts) = build_files(
        &cache,
        "impls",
        &[("shape.stn", SHAPE), ("main.stn", circle)],
    );
    assert_eq!(printed, "30\n");
    assert_eq!(count(&counts, "check cache misses"), 0, "{counts:?}");
}

#[test]
fn an_impl_for_a_library_type_elsewhere_has_the_library_checked_again() {
    let cache = cache_dir("foreign");
    let main = "use util\nuse util.Point\ntrait Named:\n    fn name(self) -> str\nimpl Named for Point:\n    fn name(self) -> str:\n        ret \"point\"\nprint(util.Point(x=1, y=2).name(), util.sum(util.Point(x=1, y=2)))\n";
    let (printed, _) = build_files(&cache, "foreign", &[("util.stn", UTIL), ("main.stn", main)]);
    assert_eq!(printed, "point 3\n");
    let edited = main.replace("\"point\"", "\"spot\"");
    let (printed, counts) = build_files(
        &cache,
        "foreign",
        &[("util.stn", UTIL), ("main.stn", &edited)],
    );
    assert_eq!(printed, "spot 3\n");
    assert_eq!(count(&counts, "check cache misses"), 1, "{counts:?}");
    // an edit elsewhere in the entry file leaves util's facts in the cache
    let edited = edited.replace("x=1, y=2).name()", "x=5, y=2).name()");
    let (_, counts) = build_files(
        &cache,
        "foreign",
        &[("util.stn", UTIL), ("main.stn", &edited)],
    );
    assert_eq!(count(&counts, "check cache misses"), 0, "{counts:?}");
}

#[test]
fn a_cache_turned_off_is_never_written() {
    let cache = cache_dir("off");
    let file = cache.parent().unwrap().join("off.stn");
    std::fs::write(&file, format!("use math\n{MAGNITUDES}")).unwrap();
    let built = Command::new(env!("CARGO_BIN_EXE_stone"))
        .args(["build", "--no-gpu", "-o"])
        .arg(cache.parent().unwrap().join("off-exe"))
        .arg(&file)
        .env("STONE_CACHE_DIR", &cache)
        .env("STONE_CACHE", "off")
        .output()
        .unwrap();
    assert!(built.status.success());
    assert_eq!(size_of(&cache), 0);
}

#[test]
fn a_run_that_fails_to_check_keeps_what_it_parsed_and_checked() {
    let cache = cache_dir("run-error");
    let dir = cache.parent().unwrap().join("run-error-program");
    std::fs::create_dir_all(&dir).unwrap();
    std::fs::write(dir.join("util.stn"), UTIL).unwrap();
    std::fs::write(dir.join("main.stn"), "use util\nprint(util.sum(1))\n").unwrap();
    let ran = Command::new(env!("CARGO_BIN_EXE_stone"))
        .arg("run")
        .arg(dir.join("main.stn"))
        .env("STONE_CACHE_DIR", &cache)
        .env("STONE_CACHE", "on")
        .output()
        .unwrap();
    assert!(!ran.status.success());
    assert!(size_of(&cache) > 0, "the failed run wrote no cache");
}
