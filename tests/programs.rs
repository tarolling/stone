//! Golden-output tests that run every `.stn` program in `examples/`, `tests/programs/`, and
//! `docs/examples/` (the programs the documentation shows) through both backends and compare stdout against the sibling `.out` file.
//!
//! For example, `examples/basics.stn` must print exactly the contents of `examples/basics.out`
//! under both `stone run` and a binary produced by `stone build`.
//!
//! A program that should fail at runtime, such as one indexing past the end of a list, has a
//! sibling `.err` file too. It must then exit with an error under both backends, print the `.out`
//! text first, and print the `.err` text somewhere in its stderr, read with the program's
//! directory left out of every path. So `:3:7: error: division by zero` pins where an error is,
//! and a `.err` starting `chain.stn:2:9: error: division by zero` can go on to pin each
//! `chain.stn:5:9: called from here` frame and its excerpt.
//!
//! A program that writes to stderr with `eprint` has a sibling `.stderr` file holding exactly what
//! its stderr must be under every backend.
//!
//! A program that reads input has a sibling `.in` file, which becomes its stdin (otherwise stdin
//! is empty), and one that reads `args()` has a sibling `.args` file holding one argument per
//! line, passed after the program under `stone run` and to the built binary. One that reads the
//! environment through `os.env` can have a sibling `.env` file holding one `NAME=value` per line,
//! which every backend sets on top of the environment the tests run in.
//!
//! A subdirectory of one of those directories is a program of several files, run from its
//! `main.stn`, whose `.out`, `.err`, `.in`, `.args`, and `.env` files sit next to `main.stn`. For example,
//! `tests/programs/modules/main.stn` uses modules such as `tests/programs/modules/text.stn`.
//!
//! Every backend runs a program in a new empty working directory of its own, so programs that
//! write files never meet. A program that reads files can have a sibling `.files` directory (such
//! as `tests/programs/fs_fixture.files/` beside `fs_fixture.stn`, or `main.files/` beside a
//! `main.stn`), which is copied into the working directory first.
//!
//! The compiler is also tested for the other architecture, such as aarch64 on an x86-64 machine,
//! by cross-compiling each program with `stone build --target` and running it under qemu-user,
//! and on an x86-64 machine with AVX2 for `x86_64v3`, whose arithmetic on lists uses it.
//! `stone build` needs no other tools for any target, but running the program needs qemu (such
//! as `qemu-aarch64`) on `PATH`, so the pass is skipped with a note when it is missing. Compiled
//! programs are static and need no libc, so qemu needs nothing else.
//!
//! Every program is also built for x86-64 Windows with `--target x86_64-windows` and, where a
//! Windows program can run, run as one: natively on Windows, through WSL's interop on Linux
//! under WSL, or under wine when it is on `PATH`. Elsewhere the pass only links each program.
//! A program that uses what Windows programs cannot yet (`net`, `gui`, and `os.run`) fails to
//! build with an error saying so, and is skipped there.
//!
//! A program can opt out of a backend by being listed in [`SKIPS`] along with the reason.

use std::fmt::Write as _;
use std::io::Write as _;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use stone::codegen::Architecture;

const PROGRAM_DIRS: [&str; 3] = ["examples", "tests/programs", "docs/examples"];

/// Programs a backend can't handle yet, as `(file stem, backend name, reason)`.
///
/// For example, `("printing", "build", "...")` skips `printing.stn` under `stone build` only, and
/// `("printing", "build-aarch64", "...")` only when cross-compiling it for aarch64.
const SKIPS: &[(&str, &str, &str)] = &[];

/// Programs about what only other systems have, which no backend runs on Windows, as
/// `(file stem, reason)`.
const NOT_ON_WINDOWS: &[(&str, &str)] = &[
    (
        "gui_no_display",
        "it opens no window for want of DISPLAY, which a Win32 window does not need",
    ),
    (
        "os_run",
        "it runs sh and other Unix programs; os_run_windows is its twin",
    ),
    (
        "thread_os_run",
        "it runs sh from tasks; thread_os_run_windows is its twin",
    ),
    ("thread_wait_handoff", "it waits for a file in a loop of sh"),
];

/// Programs about what only Windows has, which only Windows backends run, as
/// `(file stem, reason)`.
const ONLY_ON_WINDOWS: &[(&str, &str)] = &[
    (
        "os_run_windows",
        "it runs cmd.exe and other Windows programs; os_run is its twin",
    ),
    (
        "thread_os_run_windows",
        "it runs cmd.exe from tasks; thread_os_run is its twin",
    ),
];

/// A way of executing a stone program.
#[derive(Clone, Copy)]
enum Backend {
    Run,
    Build,
    /// `stone build --target` for an architecture other than the host's, run under qemu-user.
    Cross(Architecture),
    /// `stone build --target x86_64-windows`, run by the [`WindowsRunner`].
    Windows(WindowsRunner),
    /// `stone build --target` for a level above the host's baseline, such as
    /// `x86_64v3-<system>`, whose arithmetic on lists uses wider vector instructions.
    Level(Leveled),
    /// `stone build` for the host with `STONE_GPU_DEVICES=sm_75`, whose arithmetic on lists first
    /// tries to launch a kernel and, finding no GPU to launch it on, computes on the processor.
    Gpu,
    /// `stone build` for the host's own NVIDIA GPU, which it finds and measures itself, run with
    /// `STONE_GPU=require`, so every kernel the GPU can run must run there and print what the
    /// processor does.
    GpuDevice,
    /// `stone build` for the host with `STONE_GPU_DEVICES=sm_75` and `STONE_GPU_SIMULATE` set, so
    /// the runtime computes each kernel on the processor as a GPU would, run with
    /// `STONE_GPU=require`, so every kernel is launched and every path a launch takes is reached
    /// without a GPU.
    GpuSimulate,
    /// `stone build` for the host with `STONE_VERIFY_FACTS` set, so every check an optimizer
    /// pass removed on a proof is still made, and fails with `compiler bug` if the proof was
    /// wrong.
    Verify,
    /// `stone build` for the host with `STONE_FORCE_THREADED` set, so each program keeps its
    /// runtime state in a thread block at the bottom of a stack of its own, as one that starts
    /// tasks does.
    Threaded,
    /// `stone build` for the host twice, with the optimizer's cache in a directory every program
    /// of the pass shares and `STONE_CACHE_VERIFY` set, so the second build takes every function
    /// from the cache, each also optimized again and compared with what the cache kept, and runs
    /// the code the cache gave. The functions of the prelude and of libraries are shared between
    /// programs, so many come from other programs' builds.
    Cached,
}

/// A target level the golden programs are built for, and how its programs run.
#[derive(Clone, Copy)]
struct Leveled {
    /// The target's name before its system, such as `x86_64v4`.
    name: &'static str,
    runner: LevelRunner,
}

/// How a program built for a [`Leveled`] target runs.
#[derive(Clone, Copy, PartialEq, Eq)]
enum LevelRunner {
    /// Directly, on a processor that reaches the level.
    Native,
    /// Under Intel's Software Development Emulator as a Sapphire Rapids processor, for AVX-512
    /// on a processor without it.
    Sde,
    /// Under qemu-aarch64, whose default processor has SVE2.
    Qemu,
}

impl Backend {
    fn name(self) -> &'static str {
        match self {
            Backend::Run => "run",
            Backend::Build => "build",
            Backend::Cross(Architecture::X64) => "build-x86_64",
            Backend::Cross(Architecture::Arm64) => "build-aarch64",
            Backend::Windows(_) => "build-x86_64-windows",
            Backend::Level(Leveled {
                name: "x86_64v3", ..
            }) => "build-x86_64v3",
            Backend::Level(Leveled {
                name: "x86_64v4", ..
            }) => "build-x86_64v4",
            Backend::Level(_) => "build-aarch64v9",
            Backend::Gpu => "build-gpu",
            Backend::GpuDevice => "build-gpu-device",
            Backend::GpuSimulate => "build-gpu-simulate",
            Backend::Verify => "build-verify",
            Backend::Threaded => "build-threaded",
            Backend::Cached => "build-cached",
        }
    }
}

/// How the tests run a Windows program on a machine that is not Windows.
#[derive(Clone, Copy, PartialEq, Eq)]
enum WindowsRunner {
    /// Directly, as Linux under WSL runs Windows programs, passing the environment variables a
    /// program needs through `WSLENV`.
    Wsl,
    /// Under wine.
    Wine,
}

impl WindowsRunner {
    /// Returns the way this machine runs Windows programs, if it has one.
    fn find() -> Option<WindowsRunner> {
        let binfmt = Path::new("/proc/sys/fs/binfmt_misc");
        if ["WSLInterop", "WSLInterop-late"]
            .iter()
            .any(|name| binfmt.join(name).exists())
        {
            Some(WindowsRunner::Wsl)
        } else if runs("wine") {
            Some(WindowsRunner::Wine)
        } else {
            None
        }
    }
}

impl WindowsRunner {
    /// Returns why a program cannot run as the runner runs it, if it cannot.
    fn skip_reason(self, program: &Path) -> Option<&'static str> {
        match (self, name_of(program)) {
            (WindowsRunner::Wsl, "os_env") => {
                Some("WSL hands a Windows program no variable whose value is empty")
            }
            _ => None,
        }
    }

    /// Returns the directory the runner's programs work in. WSL's share of Linux files to
    /// Windows refuses to open a file now and then while it is busy with the last close, so
    /// under WSL they work on Windows' own disk, in its temporary directory.
    fn work_root(self) -> PathBuf {
        let target = || Path::new(env!("CARGO_TARGET_TMPDIR")).to_path_buf();
        if self != WindowsRunner::Wsl {
            return target();
        }
        let temp = Command::new("cmd.exe")
            .args(["/c", "echo %TEMP%"])
            .current_dir("/")
            .output()
            .ok()
            .map(|output| String::from_utf8_lossy(&output.stdout).trim().to_string());
        let unix = temp.and_then(|temp| {
            let output = Command::new("wslpath").arg("-u").arg(temp).output().ok()?;
            Some(PathBuf::from(
                String::from_utf8_lossy(&output.stdout).trim(),
            ))
        });
        match unix {
            Some(path) if path.is_dir() => path.join("stone-tests"),
            _ => target(),
        }
    }
}

/// What the error of a program that Windows programs cannot run yet says, which skips it there.
const UNSUPPORTED: &str = "is not supported on Windows yet";

/// Returns the qemu-user emulator for `arch`.
///
/// For example, aarch64 is run by `qemu-aarch64`.
fn emulator(arch: Architecture) -> &'static str {
    match arch {
        Architecture::X64 => "qemu-x86_64",
        Architecture::Arm64 => "qemu-aarch64",
    }
}

/// Returns whether `tool` can be run, checking with `--version`.
fn runs(tool: &str) -> bool {
    Command::new(tool)
        .arg("--version")
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .status()
        .is_ok()
}

/// Returns every `.stn` file directly in [`PROGRAM_DIRS`] and the `main.stn` of each of their
/// subdirectories, sorted so failures are reported in a stable order.
fn programs() -> Vec<PathBuf> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut programs = Vec::new();
    for dir in PROGRAM_DIRS {
        for entry in std::fs::read_dir(root.join(dir)).expect("program directory should exist") {
            let path = entry.unwrap().path();
            if path.extension().is_some_and(|ext| ext == "files") {
                // a program's fixtures, not a program
                continue;
            }
            if path.join(stone::driver::MARKER).is_file() {
                // what `stone build` wrote, such as `examples/build`
                continue;
            }
            if path.is_dir() {
                let main = path.join("main.stn");
                assert!(main.is_file(), "{} has no main.stn", path.display());
                programs.push(main);
            } else if path.extension().is_some_and(|ext| ext == "stn") {
                programs.push(path);
            }
        }
    }
    programs.sort();
    assert!(!programs.is_empty(), "no .stn programs found");
    programs
}

/// Returns a program's name: its file stem, or for a program of several files, its directory's
/// name.
///
/// For example, `tests/programs/lists.stn` is `lists` and `tests/programs/modules/main.stn` is
/// `modules`.
fn name_of(program: &Path) -> &str {
    let path = if program
        .parent()
        .is_some_and(|dir| PROGRAM_DIRS.iter().all(|d| !dir.ends_with(d)))
    {
        program.parent().unwrap()
    } else {
        program
    };
    path.file_stem().and_then(|s| s.to_str()).unwrap_or("")
}

/// Returns the reason the program is skipped under the backend, if it is listed in [`SKIPS`].
fn skip_reason(program: &Path, backend: Backend) -> Option<&'static str> {
    let stem = name_of(program);
    SKIPS
        .iter()
        .find(|(name, skipped, _)| *name == stem && *skipped == backend.name())
        .map(|(_, _, reason)| *reason)
}

/// How a run of a program ended.
struct Outcome {
    stdout: String,
    stderr: String,
    /// The stderr of a run that exited with an error, or `None` if it succeeded.
    error: Option<String>,
}

/// Runs a command to completion with `input` as its stdin, failing only if it cannot be started.
/// Returns `stderr` with the directory of `program` left out of every path in it, so that
/// `tests/programs/chain.stn:2:9: error: ...` reads `chain.stn:2:9: error: ...` whatever
/// directory the program sits in and whichever separator the system writes.
fn without_directory(stderr: &str, program: &Path) -> String {
    let Some(directory) = program.parent().filter(|d| !d.as_os_str().is_empty()) else {
        return stderr.to_string();
    };
    let directory = directory.display().to_string();
    ['/', '\\']
        .iter()
        .fold(stderr.to_string(), |text, separator| {
            text.replace(&format!("{directory}{separator}"), "")
        })
}

fn outcome_of(command: &mut Command, input: &[u8]) -> Result<Outcome, String> {
    let mut child = command
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .map_err(|e| format!("failed to spawn {command:?}: {e}"))?;
    let mut stdin = child.stdin.take().expect("stdin is piped");
    // a program may exit without reading everything, which closes the pipe early
    let _ = stdin.write_all(input);
    drop(stdin);
    let output = child
        .wait_with_output()
        .map_err(|e| format!("failed to wait for {command:?}: {e}"))?;
    let stderr = String::from_utf8_lossy(&output.stderr).into_owned();
    Ok(Outcome {
        stdout: String::from_utf8_lossy(&output.stdout).into_owned(),
        error: (!output.status.success()).then(|| stderr.clone()),
        stderr,
    })
}

/// Copies the directory `from`, and everything in it, to `to`.
fn copy_dir(from: &Path, to: &Path) {
    std::fs::create_dir_all(to).unwrap();
    for entry in std::fs::read_dir(from).unwrap() {
        let path = entry.unwrap().path();
        let target = to.join(path.file_name().unwrap());
        if path.is_dir() {
            copy_dir(&path, &target);
        } else {
            std::fs::copy(&path, &target).unwrap();
        }
    }
}

/// Returns a new working directory for running the program with the backend, holding a copy of
/// the program's `.files` directory if it has one.
///
/// For example, `tests/programs/fs_fixture.stn` runs under `stone run` in
/// `<target tmpdir>/run/fs_fixture.cwd/`, which starts as a copy of `fs_fixture.files/`.
fn working_dir(program: &Path, backend: Backend) -> PathBuf {
    let root = match backend {
        Backend::Windows(runner) => runner.work_root(),
        _ => Path::new(env!("CARGO_TARGET_TMPDIR")).to_path_buf(),
    };
    let dir = root
        .join(backend.name())
        .join(format!("{}.cwd", name_of(program)));
    let _ = std::fs::remove_dir_all(&dir);
    let fixtures = program.with_extension("files");
    if fixtures.is_dir() {
        copy_dir(&fixtures, &dir);
    } else {
        std::fs::create_dir_all(&dir).unwrap();
    }
    dir
}

/// Executes the program with the given backend and returns how it ended.
fn execute(program: &Path, backend: Backend) -> Result<Outcome, String> {
    let stone = env!("CARGO_BIN_EXE_stone");
    let input = std::fs::read(program.with_extension("in")).unwrap_or_default();
    let args: Vec<String> = std::fs::read_to_string(program.with_extension("args"))
        .map(|text| text.lines().map(str::to_string).collect())
        .unwrap_or_default();
    let env: Vec<(String, String)> = std::fs::read_to_string(program.with_extension("env"))
        .map(|text| {
            text.lines()
                .filter_map(|line| line.split_once('='))
                .map(|(name, value)| (name.to_string(), value.to_string()))
                .collect()
        })
        .unwrap_or_default();
    let cwd = working_dir(program, backend);
    match backend {
        Backend::Run => outcome_of(
            Command::new(stone)
                .arg("run")
                .arg(program)
                .arg("--")
                .args(&args)
                .envs(env)
                .current_dir(&cwd),
            &input,
        ),
        Backend::Build
        | Backend::Cross(_)
        | Backend::Windows(_)
        | Backend::Level(_)
        | Backend::Gpu
        | Backend::GpuDevice
        | Backend::GpuSimulate
        | Backend::Verify
        | Backend::Threaded
        | Backend::Cached => {
            let suffix = match backend {
                Backend::Windows(_) => ".exe",
                Backend::Build
                | Backend::Level(_)
                | Backend::Gpu
                | Backend::GpuDevice
                | Backend::GpuSimulate
                | Backend::Verify
                | Backend::Threaded
                | Backend::Cached => std::env::consts::EXE_SUFFIX,
                _ => "",
            };
            let exe = Path::new(env!("CARGO_TARGET_TMPDIR"))
                .join(backend.name())
                .join(format!("{}{suffix}", name_of(program)));
            let mut build = Command::new(stone);
            build.arg("build").arg(program).arg("-o").arg(&exe);
            // every other pass optimizes each function itself, and leaves the home cache alone
            build.env("STONE_CACHE", "off");
            // only the GPU passes carry GPU code, so a machine with a GPU builds what CI does
            if !matches!(
                backend,
                Backend::Gpu | Backend::GpuDevice | Backend::GpuSimulate
            ) {
                build.arg("--no-gpu");
            }
            match backend {
                Backend::Cross(arch) => {
                    build.arg("--target").arg(arch.to_string());
                }
                Backend::Windows(_) => {
                    build.arg("--target").arg("x86_64-windows");
                }
                Backend::Gpu => {
                    build.env("STONE_GPU_DEVICES", "sm_75");
                }
                Backend::GpuDevice => {
                    // the build finds the GPU and measures it, as an ordinary build does
                    build.env_remove("STONE_GPU_DEVICES");
                }
                Backend::GpuSimulate => {
                    // no machine code is needed, so no ptxas runs or warns
                    build
                        .env("STONE_GPU_DEVICES", "sm_75")
                        .env("STONE_GPU_SIMULATE", "1")
                        .env("STONE_PTXAS", "/nonexistent/ptxas");
                }
                Backend::Verify => {
                    build.env("STONE_VERIFY_FACTS", "1");
                }
                Backend::Threaded => {
                    build.env("STONE_FORCE_THREADED", "1");
                }
                Backend::Cached => {
                    let cache = Path::new(env!("CARGO_TARGET_TMPDIR"))
                        .join(backend.name())
                        .join("cache");
                    build
                        .env("STONE_CACHE_DIR", cache)
                        .env("STONE_CACHE_VERIFY", "1")
                        .env_remove("STONE_CACHE");
                    // the first build fills the cache with what the second takes
                    let first = outcome_of(&mut build, &[])?;
                    if let Some(stderr) = first.error {
                        return Err(format!("the first build failed:\n{stderr}"));
                    }
                    build.env("STONE_TIME", "1");
                }
                Backend::Level(level) => {
                    let system = if cfg!(windows) { "windows" } else { "linux" };
                    build
                        .arg("--target")
                        .arg(format!("{}-{system}", level.name));
                }
                _ => {}
            }
            let build = outcome_of(&mut build, &[])?;
            if let Some(stderr) = build.error {
                return Err(format!("build failed:\n{stderr}"));
            }
            if matches!(backend, Backend::Cached) && build.stderr.contains("cache misses") {
                return Err(format!(
                    "the second build optimized functions the first kept:\n{}",
                    build.stderr
                ));
            }
            let mut command = match backend {
                Backend::Cross(arch) => {
                    let mut command = Command::new(emulator(arch));
                    command.arg(&exe);
                    command
                }
                Backend::Level(Leveled {
                    runner: LevelRunner::Sde,
                    ..
                }) => {
                    let mut command = Command::new(SDE);
                    command.args(["-spr", "--"]).arg(&exe);
                    command
                }
                Backend::Level(Leveled {
                    runner: LevelRunner::Qemu,
                    ..
                }) => {
                    let mut command = Command::new(emulator(Architecture::Arm64));
                    command.arg(&exe);
                    command
                }
                Backend::Windows(WindowsRunner::Wine) => {
                    let mut command = Command::new("wine");
                    command.arg(&exe).env("WINEDEBUG", "-all");
                    command
                }
                Backend::Windows(WindowsRunner::Wsl) => {
                    // WSL hands a Windows program only the variables WSLENV names
                    let mut names: Vec<&str> = env.iter().map(|(name, _)| name.as_str()).collect();
                    names.push("STONE_LEAK_CHECK");
                    let mut shared = std::env::var("WSLENV").unwrap_or_default();
                    for name in names {
                        if !shared.is_empty() {
                            shared.push(':');
                        }
                        shared.push_str(name);
                    }
                    let mut command = Command::new(&exe);
                    command.env("WSLENV", shared);
                    command
                }
                Backend::GpuDevice | Backend::GpuSimulate => {
                    let mut command = Command::new(&exe);
                    command.env("STONE_GPU", "require");
                    command
                }
                _ => Command::new(&exe),
            };
            // the binary reports any string or list still allocated when it ends
            outcome_of(
                command
                    .args(&args)
                    .envs(env)
                    .env("STONE_LEAK_CHECK", "1")
                    .current_dir(&cwd),
                &input,
            )
        }
    }
}

/// Runs every program with the backend and panics once, listing every mismatch.
fn check_all(backend: Backend) {
    let mut failures = String::new();
    for program in programs() {
        let runner_skip = match backend {
            Backend::Windows(runner) => runner.skip_reason(&program),
            _ => None,
        };
        let on_windows = cfg!(windows) || matches!(backend, Backend::Windows(_));
        let runner_skip = runner_skip.or_else(|| {
            let listed = if on_windows {
                NOT_ON_WINDOWS
            } else {
                ONLY_ON_WINDOWS
            };
            listed
                .iter()
                .find(|(name, _)| *name == name_of(&program))
                .map(|(_, reason)| *reason)
        });
        if let Some(reason) = skip_reason(&program, backend).or(runner_skip) {
            eprintln!(
                "skipped {} ({}): {reason}",
                program.display(),
                backend.name()
            );
            continue;
        }

        let expected_path = program.with_extension("out");
        let expected = std::fs::read_to_string(&expected_path)
            .unwrap_or_else(|_| panic!("missing expected output {}", expected_path.display()));

        let expected_error = std::fs::read_to_string(program.with_extension("err"))
            .ok()
            .map(|e| e.trim().to_string());
        let expected_stderr = std::fs::read_to_string(program.with_extension("stderr")).ok();

        let outcome = execute(&program, backend);
        // a build that refuses stops with Err, and stone run on Windows exits with the error
        let refused = match &outcome {
            Err(e) => e.contains(UNSUPPORTED),
            Ok(outcome) => outcome
                .error
                .as_ref()
                .is_some_and(|e| e.contains(UNSUPPORTED)),
        };
        let problem = match outcome {
            _ if refused && windows(backend) => {
                eprintln!(
                    "skipped {} ({}): Windows programs cannot run it yet",
                    program.display(),
                    backend.name()
                );
                continue;
            }
            Err(e) => Some(e),
            Ok(outcome) if outcome.stdout != expected => Some(format!(
                "expected:\n{expected:?}\nactual:\n{:?}",
                outcome.stdout
            )),
            Ok(outcome)
                if expected_stderr
                    .as_ref()
                    .is_some_and(|want| *want != outcome.stderr) =>
            {
                Some(format!(
                    "expected stderr:\n{:?}\nactual:\n{:?}",
                    expected_stderr.unwrap_or_default(),
                    outcome.stderr
                ))
            }
            Ok(outcome) => match (
                outcome.error.map(|e| without_directory(&e, &program)),
                &expected_error,
            ) {
                (None, None) => None,
                (Some(stderr), Some(want)) if stderr.contains(want.as_str()) => None,
                (Some(stderr), Some(want)) => Some(format!(
                    "expected stderr to contain {want:?}, got:\n{stderr}"
                )),
                (Some(stderr), None) => Some(format!("exited with an error:\n{stderr}")),
                (None, Some(want)) => Some(format!("expected an error containing {want:?}")),
            },
        };
        if let Some(problem) = problem {
            writeln!(
                failures,
                "--- {} ({})\n{problem}\n",
                program.display(),
                backend.name()
            )
            .unwrap();
        }
    }
    assert!(
        failures.is_empty(),
        "program output mismatches:\n{failures}"
    );
}

/// Returns whether the backend runs programs on Windows.
fn windows(backend: Backend) -> bool {
    matches!(backend, Backend::Windows(_)) || cfg!(windows)
}

#[test]
fn interpreter_matches_expected() {
    check_all(Backend::Run);
}

#[test]
fn compiler_matches_expected() {
    check_all(Backend::Build);
}

/// Builds every program keeping each check an optimizer pass proved never fails, as a failure
/// that says the compiler has a bug, so each proof the programs exercise is tested against the
/// interpreter's output.
#[test]
fn verified_compiler_matches_expected() {
    check_all(Backend::Verify);
}

/// Builds every program as one that starts tasks is built, with each thread's runtime state in
/// a block at the bottom of its own stack, so every runtime routine is tested reaching it there.
#[test]
fn threaded_compiler_matches_expected() {
    check_all(Backend::Threaded);
}

/// Builds every program twice through the optimizer's cache, verifying what it serves, and runs
/// the code the second build took from it.
#[test]
fn cached_compiler_matches_expected() {
    let cache = Path::new(env!("CARGO_TARGET_TMPDIR"))
        .join(Backend::Cached.name())
        .join("cache");
    let _ = std::fs::remove_dir_all(&cache);
    check_all(Backend::Cached);
}

#[test]
fn cross_compiler_matches_expected() {
    // qemu-user runs Linux programs only on Linux
    if !cfg!(target_os = "linux") {
        return;
    }
    let Some(arch) = Architecture::ALL
        .into_iter()
        .find(|arch| *arch != Architecture::host())
    else {
        return;
    };
    let emulator = emulator(arch);
    if !runs(emulator) {
        eprintln!("skipped running programs built for {arch}: {emulator} was not found");
        return;
    }
    check_all(Backend::Cross(arch));
}

/// Builds every program with a launch of each of its kernels on a GPU, and runs it where there is
/// none, so the processor's loop that follows each launch must print what it always has, and the
/// arguments the launch is given must be released.
#[test]
fn gpu_compiler_matches_expected() {
    // Linux and x86-64 Windows programs launch kernels
    if !launches_kernels() {
        return;
    }
    check_all(Backend::Gpu);
}

/// Builds every program with a simulated GPU and runs it with `STONE_GPU=require`, so every
/// kernel is computed from its program as a GPU would and every path around a launch is taken,
/// and each must print what the processor's loop does and free everything.
#[test]
fn gpu_simulated_compiler_matches_expected() {
    if !launches_kernels() {
        return;
    }
    check_all(Backend::GpuSimulate);
}

/// Returns whether programs built for the host launch kernels: on Linux and x86-64 Windows.
fn launches_kernels() -> bool {
    cfg!(any(
        target_os = "linux",
        all(target_os = "windows", target_arch = "x86_64")
    ))
}

/// Builds every program for the host's NVIDIA GPU and runs it with `STONE_GPU=require`, so each
/// kernel runs on the GPU and must print what the processor's loop does. Skips without a driver
/// (`/dev/nvidiactl` on Linux, `nvcuda.dll` on Windows) or a GPU `nvidia-smi` reports, and on
/// Linux without `ptxas` (`STONE_PTXAS`, else on `PATH`), since Linux programs run only machine
/// code; Windows ones carry PTX, which the driver compiles.
#[test]
fn gpu_device_compiler_matches_expected() {
    let windows = cfg!(all(target_os = "windows", target_arch = "x86_64"));
    if !cfg!(all(target_os = "linux", target_arch = "x86_64")) && !windows {
        return;
    }
    let driver = match windows {
        true => {
            let root = std::env::var("SystemRoot").unwrap_or_else(|_| r"C:\Windows".to_string());
            Path::new(&root).join(r"System32\nvcuda.dll")
        }
        false => Path::new("/dev/nvidiactl").to_path_buf(),
    };
    if !driver.exists() {
        eprintln!(
            "skipped running kernels on a GPU: {} was not found",
            driver.display()
        );
        return;
    }
    let Some(capability) = gpu_capability() else {
        eprintln!("skipped running kernels on a GPU: nvidia-smi reported no GPU");
        return;
    };
    let ptxas = std::env::var("STONE_PTXAS").unwrap_or_else(|_| "ptxas".to_string());
    if !windows && !runs(&ptxas) {
        eprintln!("skipped running kernels on a GPU: {ptxas} was not found");
        return;
    }
    // one build measures the GPU first, which every build of the pass then reuses
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR")).join("build-gpu-device");
    std::fs::create_dir_all(&dir).unwrap();
    let file = dir.join("measure.stn");
    std::fs::write(&file, "a = [1.0, 2.0]\nprint(a * 2.0 + a)\n").unwrap();
    let exe = dir.join(format!("measure{}", std::env::consts::EXE_SUFFIX));
    let ptx = dir.join(format!("measure.sm_{capability}.ptx"));
    let _ = std::fs::remove_file(&ptx);
    let built = Command::new(env!("CARGO_BIN_EXE_stone"))
        .arg("build")
        .arg(&file)
        .arg("-o")
        .arg(&exe)
        .env_remove("STONE_GPU_DEVICES")
        .output()
        .unwrap();
    assert!(built.status.success(), "{built:?}");
    if !ptx.exists() {
        eprintln!(
            "skipped running kernels on a GPU: the build found no usable GPU: {}",
            String::from_utf8_lossy(&built.stderr).trim()
        );
        return;
    }
    check_all(Backend::GpuDevice);
}

/// Returns the compute capability of the first GPU `nvidia-smi` lists, as one number, read as
/// `stone build` reads it.
///
/// For example, an RTX 4000 Ada reports `8.9`, which gives `89`.
fn gpu_capability() -> Option<u32> {
    use stone::codegen::gpu::detect;
    let output = Command::new("nvidia-smi")
        .args(detect::SMI_QUERY)
        .output()
        .ok()?;
    let text = String::from_utf8(output.stdout).ok()?;
    Some(detect::parse_smi(text.lines().next()?)?.sm)
}

/// Builds every program for x86-64 `v3` and runs it, on an x86-64 machine that reaches that level,
/// so the AVX2 code it emits must print what the baseline's does.
#[test]
fn leveled_compiler_matches_expected() {
    if !cfg!(target_arch = "x86_64") || cfg!(target_os = "macos") {
        return;
    }
    if !reaches_x86_64_v3() {
        eprintln!("skipped running programs built for x86_64v3: this processor lacks AVX2");
        return;
    }
    check_all(Backend::Level(Leveled {
        name: "x86_64v3",
        runner: LevelRunner::Native,
    }));
}

/// Builds every program for Linux on Armv9 and runs it, directly on an arm64 Linux machine with
/// SVE2 or else under qemu-aarch64, whose default processor has it, so the SVE code it emits
/// must print what NEON's does.
#[test]
fn sve_compiler_matches_expected() {
    if !cfg!(target_os = "linux") {
        return;
    }
    let runner = if reaches_sve2() {
        LevelRunner::Native
    } else if runs(emulator(Architecture::Arm64)) {
        LevelRunner::Qemu
    } else {
        eprintln!(
            "skipped running programs built for aarch64v9: this processor lacks SVE2 and \
             qemu-aarch64 was not found"
        );
        return;
    };
    check_all(Backend::Level(Leveled {
        name: "aarch64v9",
        runner,
    }));
}

/// Returns whether this machine is an arm64 one with SVE and SVE2, which a program built for
/// `aarch64v9-linux` checks for before it runs.
fn reaches_sve2() -> bool {
    #[cfg(target_arch = "aarch64")]
    {
        std::arch::is_aarch64_feature_detected!("sve")
            && std::arch::is_aarch64_feature_detected!("sve2")
    }
    #[cfg(not(target_arch = "aarch64"))]
    false
}

/// Intel's Software Development Emulator, which runs AVX-512 code on any x86-64 processor.
const SDE: &str = "sde64";

/// Builds every program for x86-64 `v4` and runs it, directly on a machine that reaches that
/// level or else under Intel SDE (`sde64`) on Linux, so the AVX-512 code it emits must print what
/// the baseline's does.
#[test]
fn avx512_compiler_matches_expected() {
    if !cfg!(target_arch = "x86_64") || cfg!(target_os = "macos") {
        return;
    }
    let runner = if reaches_x86_64_v4() {
        LevelRunner::Native
    } else if cfg!(target_os = "linux") && sde_runs() {
        LevelRunner::Sde
    } else {
        eprintln!(
            "skipped running programs built for x86_64v4: this processor lacks AVX-512 and \
             {SDE} was not found"
        );
        return;
    };
    check_all(Backend::Level(Leveled {
        name: "x86_64v4",
        runner,
    }));
}

/// Returns whether Intel SDE is on `PATH`, which has no `--version` but answers `-version`.
fn sde_runs() -> bool {
    Command::new(SDE)
        .arg("-version")
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .status()
        .is_ok_and(|status| status.success())
}

/// Returns whether this machine has every feature of x86-64 `v4`, which a program built for it
/// checks for before it runs.
fn reaches_x86_64_v4() -> bool {
    #[cfg(target_arch = "x86_64")]
    {
        use std::arch::is_x86_feature_detected as has;
        reaches_x86_64_v3()
            && has!("avx512f")
            && has!("avx512dq")
            && has!("avx512cd")
            && has!("avx512bw")
            && has!("avx512vl")
    }
    #[cfg(not(target_arch = "x86_64"))]
    false
}

/// Returns whether this machine has every feature of x86-64 `v3`, which a program built for it
/// checks for before it runs.
fn reaches_x86_64_v3() -> bool {
    #[cfg(target_arch = "x86_64")]
    {
        use std::arch::is_x86_feature_detected as has;
        has!("sse3")
            && has!("ssse3")
            && has!("sse4.1")
            && has!("sse4.2")
            && has!("popcnt")
            && has!("cmpxchg16b")
            && has!("avx")
            && has!("avx2")
            && has!("bmi1")
            && has!("bmi2")
            && has!("f16c")
            && has!("fma")
            && has!("lzcnt")
            && has!("movbe")
    }
    #[cfg(not(target_arch = "x86_64"))]
    false
}

/// Builds every program for x86-64 Windows and runs it as a Windows program where one can run
/// (see [`WindowsRunner`]), or else only links it, so a change that breaks the PE linker or the
/// Windows runtime fails everywhere. Windows itself runs every program in
/// [`compiler_matches_expected`] instead.
#[test]
fn windows_compiler_matches_expected() {
    if cfg!(windows) {
        return;
    }
    if let Some(runner) = WindowsRunner::find() {
        return check_all(Backend::Windows(runner));
    }
    eprintln!("only linking programs built for Windows: no way to run them was found");
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR")).join("link-x86_64-windows");
    let mut failures = String::new();
    for program in programs() {
        let output = Command::new(env!("CARGO_BIN_EXE_stone"))
            .arg("build")
            .arg(&program)
            .arg("-o")
            .arg(dir.join(format!("{}.exe", name_of(&program))))
            .args(["--target", "x86_64-windows"])
            .output()
            .expect("stone should run");
        let stderr = String::from_utf8_lossy(&output.stderr);
        if !output.status.success() && !stderr.contains(UNSUPPORTED) {
            failures.push_str(&format!("--- {}\n{stderr}\n", program.display()));
        }
    }
    assert!(failures.is_empty(), "Windows builds failed:\n{failures}");
}

/// Builds every program for arm64 macOS on a machine that cannot run the result, so a change
/// that breaks the Mach-O linker or the macOS runtime fails everywhere, not only on a Mac. A Mac
/// runs every program in [`compiler_matches_expected`] instead.
#[test]
fn every_program_links_for_macos() {
    if cfg!(target_os = "macos") {
        return;
    }
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR")).join("link-aarch64-macos");
    let mut failures = String::new();
    for program in programs() {
        let output = Command::new(env!("CARGO_BIN_EXE_stone"))
            .arg("build")
            .arg(&program)
            .arg("-o")
            .arg(dir.join(name_of(&program)))
            .args(["--target", "aarch64-macos"])
            .output()
            .expect("stone should run");
        if !output.status.success() {
            failures.push_str(&format!(
                "--- {}\n{}\n",
                program.display(),
                String::from_utf8_lossy(&output.stderr)
            ));
        }
    }
    assert!(failures.is_empty(), "macOS builds failed:\n{failures}");
}
