# AGENTS.md

This file provides guidance to coding agents working with code in this repository. Claude Code reads it through the `CLAUDE.md` symlink. It holds what nearly every task needs; the detail of each part of the code base is in `docs/internals/` (indexed under Architecture), read when a task touches that part.

## What this is

stone is a small Python-like language implemented in Rust (edition 2024, only dependency: `clap`, except for the opt-in `self-update` and `fetch` features). One binary provides both a tree-walking interpreter (`stone run`) and a compiler (`stone build`) that assembles and links by itself for x86-64 and arm64 Linux, arm64 macOS, and x86-64 Windows. The syntax is Python's (blocks open with `:`, and `;` is not a token), the semantics Rust's: static types inferred everywhere but in function signatures, value semantics, enums, structs, traits, generics, and `option`/`result` with `?`. The workspace also holds `lsp/`, the `stone-lsp` language server (with its own dependencies), and `editors/vscode/`, the VS Code extension that runs it.

Read `docs/agents/stone.md` before writing stone code, `docs/internals/language.md` for the full summary of every feature, and `docs/philosophy.md` before designing one. `examples/basics.stn` is a sample program.

## Philosophy

`docs/philosophy.md` is the source of truth; read it before designing a feature. In short: Python's simplicity with Rust's memory safety, speed, and error reporting, achieved by moving all complexity into the compiler, and compiled programs that depend on no libc (raw syscalls on Linux, the thinnest system layer on macOS and Windows) and no gcc, since `stone build` assembles and links itself. If the compiler can infer something (types, ownership, laziness, copies), the language never asks the programmer to write it, with one exception: function signatures are written, for readable contracts and errors at the place a mistake is made, and everything inside them is inferred, as in Rust; prefer changing semantics so the fast, safe choice is always valid over adding a keyword. stone has value semantics: assignment, argument passing, and storing in a list behave as copies, implemented with copy on write and in-place updates of uniquely owned values, so a function changes its caller's list only by returning it (`xs = f(xs)`, which both backends turn into an in-place update by moving `xs` into the call, as they move any value at its last use). When goals conflict, rank safety, then programmer simplicity, then clear errors, then speed, then compiler simplicity. Keep the page's "Status" notes current as work lands.

## Commands

- Build: `cargo build`
- Test: `cargo test`. CI also runs `cargo fmt --check` and `cargo clippy --all-targets -- -D warnings`, plus clippy with `--features self-update,fetch` and the package download tests with `cargo test --features fetch --lib --test cli`, and both checks on the fuzz crate (`--manifest-path fuzz/Cargo.toml`)
- Single test: `cargo test <name>` (e.g. `cargo test simple_functions`). More in `docs/internals/testing.md`.
- Golden-output tests: `tests/programs.rs` runs every `.stn` in `examples/`, `tests/programs/`, and `docs/examples/` through both `stone run` and `stone build`, comparing stdout with the sibling `.out` file. More in `docs/internals/testing.md`.
- Fuzzing: the `fuzz/` crate (cargo-fuzz, nightly) has crash targets `lex`, `parse`, `format` (formatting its own output changes nothing), `interpret`, `codegen`, and `structured`, plus `differential`, which compares `stone run` with `stone build` on generated programs. Run one with `cargo +nightly fuzz run parse -- -dict=fuzz/stone.dict`. More in `docs/internals/testing.md`.
- Benchmarks: `cargo run --release --manifest-path bench/Cargo.toml -- [--runs 5] [--filter fib] [--checks]` (more in `docs/internals/testing.md`)
- Docs: `docs/` is a Sphinx site (Furo theme, Markdown pages via MyST). Build it with `pip install -r docs/requirements.txt` then `sphinx-build -W -b html docs docs/_build/html`. More in `docs/internals/testing.md`.
- Start a project: `cargo run -- init [path] [--lib] [--name NAME] [--no-git]` (`src/init.rs`, templates in `src/templates/`) writes `stone.toml`, `main.stn` (or `lib.stn`), and `.gitignore`, and runs `git init` outside a repository. More in `docs/internals/modules-and-packages.md`.
- Interpret a file: `cargo run -- run examples/basics.stn [-- args...]` (or `cargo run -- examples/basics.stn`; program arguments go after `--`, and `main.rs`'s `with_dashes_tip` explains an undashed one). `default-run` picks the `stone` binary, since the workspace also builds `stone-lsp`
- Compile a file: `cargo run -- build examples/basics.stn [more.stn ...] [-o out] [--target x86_64-linux|aarch64-linux|aarch64-macos|x86_64-windows ...] [--no-gpu] [--windows-gui] [--no-cache]` (more in `docs/internals/backends.md`)
- Format: `cargo fmt`
- Build timings: `STONE_TIME=1 cargo run -- build file.stn` (more in `docs/internals/optimizer.md`)
- Lint: `cargo clippy --all-targets`
- Test: `cargo run -- test [paths...] [--build] [--filter TEXT] [-j N]` (more in `docs/internals/testing.md`)
- Check a file without running it: `cargo run -- check examples/basics.stn [--deny warnings]`. Errors print as `file:line:col: error[E0005]: message` with the source line and a caret, and the exit status is 1; warnings as `warning[W0004]: message`, which `--deny warnings` (`lint::deny_warnings`) makes errors. `check` (and the LSP) also warn about unused names (`src/unused.rs`), which `run` and `build` never print
- Format: `cargo run -- fmt [paths...] [--check]` (`src/format.rs`; see Architecture). `tests/format.rs` fails unless every `.stn` in `examples/`, `tests/programs/`, `docs/examples/`, `src/`, and `bench/` is formatted (except its `UNFORMATTED` list), so run it after writing stone code
- Releases: `sh scripts/bump-version.sh <stone|vscode> <major|minor|patch|X.Y.Z>` (more in `docs/internals/releasing.md`)
- Update: `stone update [--check] [--version <tag>]` (more in `docs/internals/releasing.md`)
- Language server: `cargo test -p stone-lsp` runs its tests, and `cargo install --path lsp` installs `stone-lsp`. More in `docs/internals/lsp.md`.

The `debug!` macro (defined in `src/lib.rs`) prints token dumps and parser traces to stderr only in debug builds with `STONE_DEBUG` set (e.g. `STONE_DEBUG=1 cargo run -- run file.stn`), and never under `cargo fuzz`.

## Workflow

- Practice TDD. Write the test first, run it and confirm it fails for the expected reason, then write the implementation that makes it pass.
- After every change, run `cargo fmt` and `cargo clippy`, and address what clippy reports.
- Both backends must agree on everything the checker accepts. Cover new behavior with a golden program and its `.out` (plus `.err` for a runtime failure) so it runs under `stone run` and every `stone build` pass; runtime errors print the same text at the same place under both (`docs/internals/diagnostics.md`).
- Every stage must return an error, never panic, on bad input: `LexError` for bad literals, a `Diagnostic` from `Parser::parse`, `parser::MAX_DEPTH` for nesting, `Limits` in the interpreter, and `Err(String)` from codegen (`AssemblyGenerator::assemble` generates assembly text) and from the assembler and linker.
- Every compile-time error is made with an error `Code` and every warning with a `Lint` (`docs/internals/diagnostics.md`).
- After writing stone code, run `cargo run -- fmt`; `tests/format.rs` fails on unformatted `.stn` files.
- Keep docs current as changes land: `docs/agents/` (whose `stone` blocks `tests/docs.rs` runs), the "Status" notes of `docs/philosophy.md`, the reference pages `tests/docs.rs` checks, `[Unreleased]` in `CHANGELOG.md` (or `editors/vscode/CHANGELOG.md`), and the matching `docs/internals/` file.

## Architecture

The crate is a library (`src/lib.rs`) plus a thin CLI (`src/main.rs`, clap only). Pipelines are wired in `src/driver.rs`:

- **load** (`driver::load`, used by `run` and `build`): `project::link` (`Lexer` → `Parser` for the entry file and every module it uses, then linking) → `TypeChecker`, returning a `Checked` (the linked `Mod`, any warnings, which `run` and `build` print before going on, and the checker's `Calls` (`Analysis::calls`: the `Methods`, every function value with its printed type, and every call of a value), which `run_module` gives the interpreter) and a `SourceMap` for rendering diagnostics from any file
- **run** (`driver::run_module`): load → `Interpreter`. `driver::interpret` does the same for a single source string with no other files
- **build** (`driver::compile_module`, given the `Checked` and a `Target`): load → `Target::generator` (`X64Generator`, or `Arm64Generator` for the target's `Os`), given `Checked::analysis` through `set_analysis` so `Context::check` does not check the module again → `compile` (check, scan pass lowers to IR, inlines small leaf functions (`ir::inline`) and optimizes it (`ir::opt`), generate pass allocates registers and emits, then `codegen::link` writes the `.s` file, and `codegen::executable` encodes it with `asm::assemble` and links it with `elf::link` or `macho::link`)
- **fmt** (`format::format`): a token formatter that keeps comments; see `docs/internals/frontend.md`
- **check** (`driver::check_program`): `project::link` → `TypeChecker` → `unused::find`, returning every `Diagnostic` instead of running. `driver::analyze_linked` is the entry point for editor tooling, and leaves unused warnings out, so `driver::check`, the checker tests, fuzzing, and benchmarks never see them

`docs/ARCHITECTURE.md` is a shorter overview for people, published on the docs site. For detail, read the file of `docs/internals/` for the part a task touches:

- [`language.md`](docs/internals/language.md): the full summary of the language, feature by feature; read before designing or changing one
- [`frontend.md`](docs/internals/frontend.md): spans, lexer, AST, parser, formatter; read before changing syntax
- [`modules-and-packages.md`](docs/internals/modules-and-packages.md): the prelude, `use` and linking, builtin and source modules, packages, `stone init`
- [`checker.md`](docs/internals/checker.md): type inference, name resolution, enums, structs, methods, generics, traits
- [`functions-and-traits.md`](docs/internals/functions-and-traits.md): lambdas, closures, function values, generic and operator traits, conversions, trait values
- [`values.md`](docs/internals/values.md): constants, bytes, format specs, `?`, maps, sets
- [`diagnostics.md`](docs/internals/diagnostics.md): diagnostics, error codes, lints, unused warnings, runtime errors, call chains
- [`interpreter.md`](docs/internals/interpreter.md): how `stone run` evaluates programs
- [`lowering.md`](docs/internals/lowering.md): the IR and lowering: reference counting, flattening, enum layouts, list arithmetic, text
- [`optimizer.md`](docs/internals/optimizer.md): inlining, IR passes, proven checks, contracts, the optimizer cache, `STONE_TIME`
- [`backends.md`](docs/internals/backends.md): targets and levels, `stone build`'s outputs, register allocation, x86-64 and arm64 emission and system layers, assembler, ELF/Mach-O/PE linkers
- [`runtime.md`](docs/internals/runtime.md): compiled memory management, the allocator, builtins
- [`threads.md`](docs/internals/threads.md): per-thread runtime state and `thread` tasks
- [`gpu.md`](docs/internals/gpu.md): GPU kernels, PTX, placement and residency, the CUDA driver
- [`source-modules.md`](docs/internals/source-modules.md): `net`, `json`, the crypto and certificate modules, and `tls` and `http`, written in stone
- [`gui.md`](docs/internals/gui.md): canvases and X11, Wayland, and Win32 windows, HiDPI
- [`lsp.md`](docs/internals/lsp.md): `stone-lsp`, its MCP mode, the VS Code extension's server
- [`testing.md`](docs/internals/testing.md): unit test locations, every golden-program pass, fuzzing, benchmarks, docs tests, `stone test`
- [`releasing.md`](docs/internals/releasing.md): versions, changelogs, release workflows, install scripts, `stone update`

When work lands, record new detail about a subsystem in its `docs/internals/` file, not here; this file keeps only what applies to most tasks. Write everything here, in `docs/internals/`, and in the recipes for every contributor: nothing about one person's machine or setup.

The logo is `docs/_static/logo.svg` (the S in Black Ops One, `#f1c232`), used by the docs and README. The VS Code extension can only package its own directory, so it keeps a copy as `editors/vscode/images/stone.svg` (the `.stn` file icon) and a 256x256 render as `editors/vscode/icon.png` (the Marketplace icon, which must be a PNG).

`build/` is gitignored scratch output.

## Recipes

Step-by-step checklists for recurring changes. Claude Code loads them as skills; other agents can read them directly.

- [`.claude/skills/add-builtin/SKILL.md`](.claude/skills/add-builtin/SKILL.md): add a builtin function, a builtin module's function, or a builtin method
- [`.claude/skills/add-instruction-form/SKILL.md`](.claude/skills/add-instruction-form/SKILL.md): teach the built-in assembler an instruction form a backend now emits
- [`.claude/skills/add-error-code-or-lint/SKILL.md`](.claude/skills/add-error-code-or-lint/SKILL.md): add a compile-time error code or a lint
- [`.claude/skills/release/SKILL.md`](.claude/skills/release/SKILL.md): release stone or the VS Code extension

## Style

These apply to code, comments, docs, and commit messages.

- Never use em dashes.
- Never use emojis.
- Always use American English (e.g. "initialize", "color", "behavior").
- Doc comments (`///`, `//!`) are written in full sentences, and should include examples wherever practical:

  ```rust
  /// Rounds a frame size up to the 16-byte stack alignment required by the System V ABI.
  ///
  /// For example, `align16(20)` returns `32` and `align16(32)` returns `32`.
  fn align16(size: i32) -> i32 {
  ```

- Inline comments (`//`) start lowercase and are almost never full sentences, e.g. `// globals live in main's frame`, not `// Globals live in main's frame.`

## graphify

This project has a knowledge graph at graphify-out/ with god nodes, community structure, and cross-file relationships.

Rules:

- When graphify-out/graph.json exists, run `graphify query "<question>"` before your first grep, search or source-file read for a codebase question, and put this rule in every subagent prompt that explores code. Read raw files only for lines the graph or an earlier read already located. Use `graphify path "<A>" "<B>"` for relationships and `graphify explain "<concept>"` for focused concepts. These return a scoped subgraph, usually much smaller than GRAPH_REPORT.md or raw grep output.
- If graphify-out/wiki/index.md exists, use it for broad navigation instead of raw source browsing.
- Read graphify-out/GRAPH_REPORT.md only for broad architecture review or when query/path/explain do not surface enough context.
- After modifying code, run `graphify update .` to keep the graph current (AST-only, no API cost).
- A committed graphify-out/graph.json is rewritten whole on every build, so a large diff to it in a pull request is expected. Do not flag it as churn or suggest skipping the graph rebuild or its hooks.
