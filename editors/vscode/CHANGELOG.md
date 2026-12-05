<!-- markdownlint-configure-file { "MD024": { "siblings_only": true } } -->

# Changelog

All notable changes to the stone extension for VS Code and the `stone-lsp` language server it
bundles, which share a version. Changes to the language itself are in
[stone's changelog](https://github.com/tarolling/stone/blob/main/CHANGELOG.md). The format
follows [Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and versions follow
[semantic versioning](https://semver.org/).

## [Unreleased]

## [0.5.0] - 2026-12-05

### Added

- Hover shows the `//` comment above every kind of definition: structs, enums, traits, and
  constants too, besides functions, methods, fields, variants, and variables.
- A comment line such as ``// `n`: the number to halve`` documents a function's parameter: the
  function's hover lists its parameters, and the parameter's hover shows its line.
- Completion items show their documentation, for the program's own definitions and for builtins.
- Hovering a call of a generic function or method shows the types it is called with, as
  `// T = int` and `fn first(xs: list[int]) -> int` under `fn first[T](xs: list[T]) -> T`.
- Inlay hints show the types stone infers: a variable's where it is first assigned (unless the
  value shows it), a lambda's parameters' and what it returns, and the name of the parameter
  each argument of a call goes to. The settings `stone.inlayHints.variableTypes`,
  `lambdaParameterTypes`, `lambdaReturnTypes`, and `parameterNames` turn each kind off.
- Signature help shows the signature of the function, method, struct, or builtin a call being
  typed calls, with the parameter at the cursor and its documentation.
- The MCP tool `stone_types` writes the types stone infers into a file's lines, as inlay hints
  show them.

## [0.4.5] - 2026-11-13

### Added

- Highlighting of the bitwise operators (`&`, `^`, `~`, `<<`, `>>`, and their assignments) and
  of hexadecimal, octal, and binary numbers and numbers with `_` between digits.
- Errors point at the other places that explain them, such as the parameter whose type an
  argument does not fit, as related information the editor links to, in any file of the program,
  and show their notes and help after the message.
- Quick fixes: an error that suggests a fix as code, such as the type of a parameter written
  without one, offers it as a code action.
- Each error shows its code, such as `E0005`, linked to its explanation in the documentation.
- The MCP tools `stone_diagnostics` and `stone_check_snippet` show the same labels, notes, and
  help that `stone check` prints.
- Trait values: completion after a value of a trait type, such as an element of `list[Shape]`,
  offers the trait's methods, and completion where a type is written offers the program's
  traits and `display`.
- Constants (`const port = 53`): highlighting of `const`, hover with the constant's value, the
  outline and completion showing constants as constants (after a module's name too), and
  rename across every file.
- Warnings show their lint's id, as `W0004`, linked to its explanation, and the levels of a
  program's `[lints]` table in `stone.toml` apply: an allowed lint shows nothing, and a denied
  one is an error. The new lints' suggested fixes, such as `x = 1` for `x == 1`, are quick fixes.

## [0.4.4] - 2026-11-08

### Added

- `stone-lsp --mcp` serves the Model Context Protocol for coding agents, with tools that check
  files and snippets, run snippets, describe symbols, find definitions and references, outline a
  file, rename across a program, look up builtins, and return the guide to writing stone. On VS
  Code 1.101 and later the extension offers it to VS Code's agents, such as Copilot's agent mode,
  and Claude Code adds it with `claude mcp add stone -- stone-lsp --mcp`.

## [0.4.3] - 2026-11-07

### Added

- Format specs, as `:.2f` in `"{x:.2f}"`, are highlighted, and hover and completion leave
  them alone, as they do a string's text.
- Completion offers `abs` and `floor` after an int or a float.
- Completion offers a set's methods after a set, and `set` among the types, which hover
  documents; `set[T]` is highlighted as a type.

### Fixed

- The prelude and stone's own modules, opened through go to definition, no longer show errors
  such as `expected a variant name, found 'none'`, and hover, references, and go to
  definition work inside them.

## [0.4.2] - 2026-11-06

### Added

- `assert` is highlighted as a keyword, and so is `test` where a test block opens.
- The outline shows each test block as `test "description"`, and unused warnings never name one.

## [0.4.1] - 2026-11-03

### Added

- Packages work in the editor. A program's dependencies, from directories and from the package
  store, are checked with it, go to definition opens their files, and `use` completes their
  names and modules. A package that is not downloaded yet is an error at each `use` of it, with
  the hint to run `stone fetch`.
- Errors in `stone.toml` and `stone.lock` are shown in those files, and editing either, or
  running `stone fetch`, checks every open file again.
- A file inside a package (a directory with a `stone.toml`) is checked as part of the package,
  with its own dependencies, even when the package has no `main.stn`.

### Changed

- A package's functions and types show with the names the program writes, as
  `geo.shapes.area` rather than `geo.1.shapes.area`.
- A package's names cannot be renamed, since other programs use them too.

## [0.4.0] - 2026-10-30

### Added

- The extension for x86-64 Windows (`win32-x64`) bundles `stone-lsp.exe`, so it no longer needs
  the language server on `PATH` there.

## [0.3.6] - 2026-10-27

### Added

- Format Document, and format on save, rewrite a file as `stone fmt` does.
- Unused variables, parameters, functions, methods, types, and imports are underlined with a
  warning and shown faded, as `stone check` reports them. Start a name with `_` to keep it.
- A variable a lambda captures hovers, renames, and goes to its definition as the variable
  itself, from inside the lambda too, and counts as used there.

## [0.3.5] - 2026-10-26

### Added

- Hover shows a generic trait with its type parameters, as `trait add[R]`, and a generic trait's
  method with the signature of its own impl; completion offers such a method once.

- Lambdas such as `|x| x * 2` are highlighted, hover with their type, and offer their
  parameters in completion inside them; the functions linking makes of them are left out of the
  outline and of completion.
- Completion and hover for the string methods `splitlines`, `rfind`, `count`, `replace`,
  `lower`, and `upper`.
- Where a type is written (a parameter's or field's type, after `->`, inside `list[` or `fn(`,
  a lambda's parameter, or a variant's values), completion offers types: the builtin types,
  including `socket`, `listener`, `bytes`, and `fn(...)`, the prelude's `option` and `result`,
  the program's structs and enums, and the type parameters in scope, with `Self` in an `impl`
  or `trait` block. After `[T: `, it offers traits. Brackets and bars in a string's text, as in
  `"|"`, do not confuse it.
- Hover on the `fn` of a function type, as in `fn(int) -> str`, documents it, and go to
  definition opens its line in the builtins reference.
- Completion in a `use` offers `net`, and after `use net.` its functions, before the program
  uses it.
- Completion after a `.` offers the members of any expression's type, not only a variable's, as
  after `xs[0].`, `make().`, `p.items.`, and `[1, 2].`, also inside a string's unfinished value.
- Completion after any value offers `display`, including a struct, a type parameter, a function
  value, and an enum value.
- Suggestions pop up inside a string's `{...}` values as they do in code.

### Fixed

- Hover, completion, and go to definition keep working while a string's `{...}` value is being
  typed, as in `print("{xs.`, which used to hide every name in the file until the string was
  finished.
- A word in a string's text or in a comment, such as `print` in `"print it"`, no longer hovers
  or leads anywhere as a builtin, and completion offers nothing there.

- Hover and go to definition on a builtin type in a signature, such as `int` in `x: int` or
  `list` in `list[str]`, show the type and lead to its line in the builtins reference, rather
  than the conversion function `int(...)`; a name followed by `(` is still the conversion.

### Removed

- Completion and hover for the string methods `parse_int` and `parse_float`, which stone no
  longer has.

## [0.3.4] - 2026-10-24

### Added

- Function values: hover shows a value's function type, such as `fn(int) -> int`, and a function
  named as a value hovers, goes to its definition, and is found by references and rename like a
  call of it. Completion after a list and a `.` offers `map`, `filter`, `any`, `all`,
  `sort_by_key`, `min_by_key`, and `max_by_key`.
- The `net` module: going to the definition of `net` or one of its functions, such as
  `net.connect`, opens the module's stone source, which the server writes beside the prelude,
  and its names cannot be renamed. Completion after a `socket` or `listener` and a `.` offers
  their methods, and `socket` and `listener` are highlighted as types in signatures.
- `bytes`: bytes literals such as `b"\x00"` and the type `bytes` are highlighted, and completion
  after bytes and a `.` offers their methods, as it does the new socket methods `send_bytes`,
  `read_bytes`, `read_exact`, `read_all_bytes`, and `set_timeout`.

## [0.3.3] - 2026-10-21

### Added

- Values in strings are highlighted as code, as `name` in `"hello {name}"`, with `{{` and `}}`
  shown as escapes, and hover, go to definition, and rename work on names inside them.
- Completion offers `display` on every value, and `{` closes itself like `(` and `[`.

## [0.3.2] - 2026-10-19

### Added

- Results in `stone-lsp`: completion offers `ok` and `err` as `result[T, E]`, and a result
  value's methods after a `.`; completion after a `str` offers `parse_int` and `parse_float`.
- Highlighting of `ok`, `err`, `result[...]` types, and the `?` operator.

## [0.3.1] - 2026-10-17

### Added

- Traits in `stone-lsp`: hover shows `trait Shape` with its methods, a trait's method as
  `fn Shape.area(self) -> float`, and a bounded type parameter as `(type parameter) T: Shape`; a
  generic function's signature shows its bounds, as in `fn total[T: Shape](xs: list[T])`. A trait
  is outlined with its methods, a call through a bound leads to the trait's method, and
  completion after a value of a bounded type parameter offers its traits' methods, and after a
  struct value the default methods of the traits it implements.
- Highlighting of `trait`, `Self`, and the prelude's `less`, `equal`, and `greater`.

## [0.3.0] - 2026-10-17

### Added

- Generic functions in `stone-lsp`: hover shows `fn first[T](xs: list[T]) -> T`, a type parameter
  hovers as `(type parameter) T`, renames everywhere in its function, and is outlined under it.
- Generic structs and enums in `stone-lsp`: hover shows `struct Pair[A, B]` and `enum Tree[T]`
  with their fields and variants, and a value's type with its types filled in, as
  `Pair[int, str]`.

### Changed

- `some`, `none`, and `option` lead to the prelude that defines them, which `stone-lsp` writes as
  `prelude.stn` beside its builtins reference. Hover shows `some(T)` and `enum option[T]` with its
  variants, and they cannot be renamed.
- Typing `.` after a value opens completion right away, without Ctrl+Space, and a list, string,
  map, or option offers only the builtin methods of its type.
- Blocks open with `:`, as stone now writes them: a line ending in `:` indents the next line and
  highlights as the start of a block.

## [0.2.7] - 2026-10-15

### Added

- Highlighting of `impl`, of the struct's name after it, and of `self`.
- Hover, go to definition, references, and rename for methods and associated functions through
  `stone-lsp`, shown as `fn Point.shift(self, dx: float)`. It outlines a struct with its methods
  after its fields, offers a variable's methods after its fields following a `.`, and a struct's
  associated functions after its name and a `.`.

## [0.2.6] - 2026-10-13

### Added

- Highlighting of `struct` and of a struct's name where it is defined.
- Hover, go to definition, references, and rename for structs and their fields through
  `stone-lsp`, including the field names in `Point(x=1.0, y=2.0)`. It outlines a struct with its
  fields, and offers a variable's fields after its name and a `.`.

## [0.2.5] - 2026-10-12

### Added

- Highlighting of `enum`, `match`, and `case`, of an enum's name where it is defined, and of
  `option[T]` in signatures.
- Hover, go to definition, references, and rename for enums and their variants through
  `stone-lsp`, which outlines an enum with its variants and offers the variants after an enum's
  name and a `.`, and the option methods after any other value.

### Changed

- `none` is no longer highlighted as a type in signatures, since it is now an option's value.

## [0.2.4] - 2026-10-11

### Added

- Highlighting of tuple types in signatures, such as `tuple[int, list[tuple[str, float]]]`, and
  hover, diagnostics, and completion for tuples through `stone-lsp`.

## [0.2.3] - 2026-10-11

### Added

- Highlighting of escape sequences in strings, such as `\n` and `\"`, so an escaped quote no
  longer ends the string, and of unknown escapes as errors.
- Highlighting of the augmented assignment operators `+=`, `-=`, `*=`, `/=`, `%=`, and `**=`,
  and diagnostics, hover, and rename for them through `stone-lsp`.
- Completion and hover for the string methods `join`, `find`, `startswith`, and `endswith`.

## [0.2.2] - 2026-10-11

### Changed

- The extension opens `.stn` files, stone's new extension, instead of `.st` files, and a
  program's entry file is the nearest `main.stn`.
- Highlighting, hover, and completion follow stone's new `fn` keyword, which replaces `def`.
- Highlighting of the types in function signatures, such as `list[int]` in
  `fn total(xs: list[int]) -> int;`, which stone now requires. Hover shows a function that returns
  `none` without `-> none`, as it is written.

## [0.2.1] - 2026-10-10

### Added

- Support for stone's new builtin `math`, `random`, and `time` modules, which works as it does
  for `os`: hover, completion after `use` and after the module's name, and go to definition in
  the builtins reference.
- Support for stone's new list features: completion after `.` offers `pop`, `insert`, and
  `extend`, hover and go to definition document them, and the editor understands slices such as
  `xs[1:]` and arithmetic on lists such as `a * 2.0 + b`, reporting their errors and the warning
  for `[0] * n`, which multiplies the element instead of repeating it.

## [0.2.0] - 2026-10-10

### Changed

- `stone-lsp` is built on stone 0.2.0, whose lists are values, so the editor reports the
  language's new rules: a warning when a function changes a list parameter it never reads
  again, since the caller cannot see the change, and errors for `append` used as a value
  (`ys = xs.append(1)`) and for a function that changes a global. Hover on `append` explains
  that it changes only the variable it is called on.

## [0.1.6] - 2026-10-09

### Added

- Support for the builtin `os` module: hover shows each function's documentation, completion
  offers `os` after `use` and its functions after `os.`, and go to definition jumps to the
  function's entry in the builtins reference. The same works through `use os as system` and
  `use os.env as getenv`.

## [0.1.5] - 2026-10-06

### Added

- Modules. A file is checked as part of its program, whose entry file is the nearest `main.st`
  in its directory or one above it, so errors, hover, and completion know about every module it
  uses. Go to definition, references, and rename work across files, and hover on a module's name
  shows the comment at the top of its file.
- Highlighting for `use`, `pub`, and `as`.

### Changed

- Editing one file updates the errors shown in every other open file of its program.

### Removed

- `del`, which stone no longer has.

## [0.1.4] - 2026-10-05

### Added

- An icon for the extension and for `.st` files.
- Hover shows the `//` comment lines directly above a function or variable as its
  documentation.
- Hover, completion after a `.`, and go to definition for the builtin methods `len`, `append`,
  `strip`, and `split`, and for the new builtins `str`, `input`, `eof`, and `args`.
- Highlighting for `%` and `**`.

### Changed

- Comments start with `//` instead of `#`, for highlighting and for the Toggle Line Comment
  command, following stone 0.1.1.

## [0.1.3] - 2026-10-04

### Changed

- The display name is "stone language" again.

## [0.1.2] - 2026-10-04

### Changed

- The extension's ID is `tarolling.stone-lang`, and its display name is "stone". Published to
  Open VSX only.

## [0.1.1] - 2026-10-04

### Changed

- The display name is "stone language". Published to Open VSX only.

## [0.1.0] - 2026-10-04

### Added

- The first release: syntax highlighting, errors as you type, the inferred type or
  documentation on hover, go to definition, find references, rename, the document outline, and
  completion for `.st` files.
- `stone-lsp` comes bundled for x86-64 and arm64 Linux and macOS. On other platforms the
  extension runs `stone-lsp` from PATH.
- The `stone.server.path` setting runs another `stone-lsp`, such as a local build.
- Published to Open VSX only, as `tarolling.stone`. The first release on the VS Code
  Marketplace is 0.1.3.
