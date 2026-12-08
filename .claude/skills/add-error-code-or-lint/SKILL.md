---
name: add-error-code-or-lint
description: Checklist for adding a new compile-time error code (E0xxx, explain::Code) or a new lint warning (W0xxx, explain::Lint) to stone, with its explanation, examples, generated reference page, and tests. Use when a change reports a new kind of error or warning.
---

# Add an error code or a lint

Background: `docs/internals/diagnostics.md` (Error codes, Lints). Every compile-time error is made with a `Code` and every warning with a `Lint`; tests reject a bare `Diagnostic::error(` or `Diagnostic::warning(` outside the few places allowed.

## An error code

1. Write the checker (or parser, linker) test first, through `errors` or `rendered` in `src/checker/tests.rs`; `errors` requires a code on every error.
2. Add a variant to `Code` in `src/explain.rs` at the end of `Code::ALL`. Ids are numbered in that order and never reused, so never insert in the middle or delete one.
3. Give it an `Explanation`: `id`, `title`, `text`, a `failing` and a `fixed` example as `(path, source)` files, and a `target` if only a build reports it.
4. Report it with `Code::Variant.error(span, message)`, or in the checker `Inference::error(code, span, message)`, `require(code, ..)`, or a `Constraint`'s code. Runtime errors never have a code.
5. Rewrite the reference page: `STONE_UPDATE_DOCS=1 cargo test --test docs error_codes_page_is_current`, which regenerates `docs/reference/errors.md` from `explain::markdown()`.
6. `cargo test explain` and `cargo test --test docs`: `every_error_code_has_examples_that_behave` checks the failing example's first error has the code and the fixed one passes `stone check` with no warning.

## A lint

1. Prefer a lint over an error only when the code may be right or may never run.
2. Add a variant to `Lint` at the end of `Lint::ALL` (ids `W0001` on, never reused) with a `LintExplanation`: snake_case `name`, `title`, `text`, `failing` and `fixed` examples.
3. Find it in `lint::find` (`src/lint/checks.rs`) unless it naturally belongs in the checker or `src/unused.rs`, and make it with `Lint::Variant.warning(span, message)`. Use `same` and `reads_variable` to leave literal-only code alone, and `Finder::text`/`joined` for suggestions.
4. Test it in `src/lint/checks.rs`; `stones_own_modules_get_no_warnings` must still pass, so fix any warning it finds in the prelude or source modules.
5. Rewrite the page: `STONE_UPDATE_DOCS=1 cargo test --test docs lints_page_is_current` regenerates `docs/reference/lints.md`, and `every_lint_has_examples_that_behave` checks the examples.

## Before finishing

`cargo fmt`, `cargo clippy --all-targets -- -D warnings`, and a line under `[Unreleased]` in `CHANGELOG.md`.
