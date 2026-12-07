//! The tests of `cli.rs` for the optimizer's cache: which functions a build takes from it after
//! an edit, that it is shared between programs and between builds that run at once, and that it
//! stays under its cap.

use super::*;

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
