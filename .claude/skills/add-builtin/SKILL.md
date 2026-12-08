---
name: add-builtin
description: Checklist for adding a builtin function (like `print` or `input`), a function of a builtin module (`os`, `math`, `random`, `time`, `fs`), or a builtin method (like `xs.append` or `s.strip`) to stone, through the checker, interpreter, lowering, both backends' runtimes, tests, and docs. Use when adding or changing any builtin, module function, or method.
---

# Add a builtin, a module function, or a method

Background: `docs/internals/runtime.md` (Builtins), `docs/internals/lowering.md`, and `docs/internals/checker.md`. Work test first, as AGENTS.md asks.

## A builtin function

1. Write a golden program in `tests/programs/` with its `.out` (and a `.err` for a runtime failure), and confirm it fails.
2. Add the name to `BUILTINS` and its signature and doc to `BUILTIN_DOCS` in `src/stdlib.rs`.
3. Add its type rule in `Inference::infer_builtin` (`src/checker.rs`), with checker tests in `src/checker/tests.rs` for its errors.
4. Run it in the interpreter's `Interpreter::call`.
5. Lower it in `Lowerer::call` (`src/codegen/ir/lower.rs`). If it is not a runtime call, add an IR instruction and emit it in both backends (`src/codegen/x64/emit.rs`, `src/codegen/arm64/emit.rs`); if it is, add the routine to both backends' runtime under the same label and contract.
6. Add its signature to `docs/reference/builtins.md` (`tests/docs.rs` fails until every `BUILTIN_DOCS` signature is there) and the name to `BUILTINS` in `docs/_ext/stone_lexer.py`.

## A function of a builtin module

Follow the same steps with that module's `DOCS` (in `src/stdlib/os.rs`, `math.rs`, `random.rs`, `time.rs`, or `fs.rs`); a new module also goes in `stdlib::MODULES`. Lower it either as IR or as a `context::MODULE_ROUTINES` entry plus a routine in each backend's runtime for the module. Its golden program cannot be named after a builtin module: `tests/programs/math_module.stn`, not `math.stn`.

## A method

Follow the same steps with `METHODS`, `METHOD_DOCS`, `Inference::infer_method`, `Interpreter::call_method`, and `Lowerer::method`. Both backends evaluate the receiver before the arguments. A method that changes its receiver is also listed in `stdlib::changes_receiver`, and runs through the interpreter's `place_list` and the lowering's `unique_place` instead, evaluating the receiver's indexes, then the arguments, then making the change.

## Before finishing

- Both backends must print the same output and the same runtime errors at the same place: `cargo test --test programs` runs the program under `stone run` and every `stone build` pass.
- `cargo test --test docs`, `cargo fmt`, `cargo clippy --all-targets -- -D warnings`.
- Update `docs/agents/stone.md` if agents should know about it, and add a line under `[Unreleased]` in `CHANGELOG.md`.
