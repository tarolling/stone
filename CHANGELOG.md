<!-- markdownlint-configure-file { "MD024": { "siblings_only": true } } -->

# Changelog

All notable changes to stone: the language, the `stone` binary, its interpreter, and its
compiler. The VS Code extension and the `stone-lsp` language server it ships have their own
changelog in `editors/vscode/CHANGELOG.md`. The format follows
[Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and versions follow
[semantic versioning](https://semver.org/).

## [Unreleased]

### Added

- `os.random_bytes(n)` returns `n` random bytes from the operating system (`getrandom`,
  `getentropy`, or `BCryptGenRandom`), fit for keys and tokens, which `random.seed` never makes
  repeat.
- The `tls` module makes TLS 1.3 connections (`tls.connect`, `tls.connect_timeout`, and
  `tls.wrap` for a socket already open), checking the server's certificate against the system's
  trusted certificates (`SSL_CERT_FILE` and `SSL_CERT_DIR`, the usual bundle files, or Windows'
  root store) and the host name. A `tls.stream` sends and reads as a socket does. It is written in
  stone, cryptography included, so both backends speak it alike and programs still need no libc.
- The `http` module speaks HTTP/1.1 to `http://` and `https://` URLs: `http.get`, `http.post`,
  and `http.send` for any request, following redirects and reading bodies of a known length, in
  chunks, or to the end of the connection. `http.listen` and `http.serve` answer requests one at
  a time, and `http.parse_url`, `http.quote`, `http.unquote`, `http.encode_query`, and
  `http.parse_query` handle URLs. See the new guide, "HTTP and HTTPS".
- A field whose name starts with `_` is private to the module that defines its struct, and so is
  a method whose name does: another file cannot read or set the field, name it in a pattern,
  call the method, or make a value of the struct (error `E0054`).
- `gui.from_pixels(width, height, pixels)` makes a canvas of given pixels, and `c.pixels()`
  returns a canvas's pixels.
- Built programs on Windows and Linux draw their windows' canvases on the GPU through Vulkan,
  drawing the same pixels as the processor does: on Windows they present each frame with a
  swapchain, and on Linux they read it back and send it as before. `STONE_GUI_GPU`
  chooses: unset, a hardware GPU if there is one; `off`, the processor; `require`, any Vulkan
  device, or `gui.open` fails. A GPU that fails leaves the window drawing on the processor.

### Changed

- Builds reuse more of what earlier builds did, through the same cache as optimized functions:
  each file's parse, each library's checked form (what checking its function bodies found), and
  the machine code of each function and runtime routine. A rebuild after editing only the entry
  file parses and checks only that file and assembles only the functions whose code changed;
  editing a library checks it and the files that use it again. A rebuild of a program that uses
  `gui` now spends about 80 ms parsing and checking where it spent about 145. The
  executable is still byte for byte what a build without the cache writes, `STONE_CACHE_VERIFY=1`
  checks the new kinds too, and `STONE_TIME=1` counts each kind's hits and misses.
- `+=` on a string or bytes field of a struct, such as `self.data += more` in a method, grows
  the field in place instead of copying it, in both backends, so building a body record by
  record takes time in proportion to its length; so does `+=` on a bytes variable under
  `stone run`. Reading 10 MB over `tls` went from 3.8 s to 0.3 s in a built program.
- Programs with GPU code run on any machine with an NVIDIA GPU, whichever machine built them.
  `stone build` no longer looks for a GPU (no `nvidia-smi`, no measuring at build time): a
  build for Linux or Windows of a program with arithmetic on lists carries its kernels as PTX
  for `sm_50`, which the driver of any newer GPU compiles, plus, when `ptxas` runs, machine code
  for `sm_75`, `sm_80`, `sm_86`, `sm_89`, `sm_90`, and `sm_120`. `STONE_GPU_DEVICES` still names
  other GPUs, and `--no-gpu` still writes none.
- Linux executables reach the GPU through NVIDIA's CUDA driver library, `libcuda.so.1`, as
  Windows ones do through `nvcuda.dll`, instead of speaking to the kernel driver themselves. So
  they run on every driver version and GPU generation CUDA supports, WSL's included, rather than
  driver 595 on Ampere and Ada GPUs alone, and keep lists in the GPU's own memory. An executable
  still needs no library to start: the first time it reaches the GPU, it starts the system's
  dynamic loader and glibc inside itself and loads the library then, and a machine without
  glibc computes on the processor. On arm64 too.
- A program measures the GPU the first time it reaches one, and keeps what it found in
  `gpu/measured` under stone's home directory for that GPU and driver, so every later program
  knows which lists are worth a launch from its start. `STONE_GPU_CACHE_DIR` moves the file,
  `STONE_GPU_CACHE=off` keeps none, and `stone clean --cache` removes it.
- A built program no longer passes the fields a method leaves alone in and back out of every
  call that changes `self` (or of any function that returns a parameter unchanged), so methods
  on wide structs cost what their work costs. deflate-stone's compressor got 1.1x to 1.9x faster.
- `out += byte(x)` appends one byte in place through a single runtime call, and
  `out += out[a:b]` with `0 <= a <= b <= out.len()` skips normalizing its bounds, in built
  programs. deflate-stone's decompressor got up to 2.6x faster.
- **Breaking:** a `gui.canvas`'s pixels are private: read them with `c.pixels()` instead of
  `c.pixels`, and make a canvas of pixels with `gui.from_pixels` instead of
  `gui.canvas(width=, height=, pixels=)`. A canvas now keeps the shapes drawn on it and draws
  them when its pixels are needed, so a GPU can draw them; every pixel comes out as before, and
  printing a canvas and `==` are unchanged.
- A built program leaves out the functions of its own file that nothing calls, as it already
  left out unused library functions, along with any runtime routines only they needed.
- A method that changes `self` through a trait value changes the value in place when nothing
  else holds it, instead of making a new object each call.
- A loop whose test bounds how many times it turns, and that appends to a list on every turn,
  gives the list room for all of it before it starts, in built programs, and checks once before
  the loop, rather than on every turn, that nothing else holds the list.
- A loop whose turns each take a square root or divide floats, and whose next turn needs nothing
  the turn before changes, computes two turns at once in built programs when both turns' floats
  fit in registers: both square roots in one instruction, then both divisions, each rounded on
  its own, so results stay the same bits and a division by zero still fails. A long loop of them
  runs about 1.4 times as fast. `nbody` is unchanged, since two of its turns need more registers.
- A loop that sums a list of ints, such as `for x in xs: t += x`, adds two elements at a time in
  built programs (four with AVX2), then the last few one at a time. Ints wrap, so the sum is the
  same. A sum of floats still adds in order.
- `==` and `!=` on lists of ints, bools, or floats, tuples and structs of ints and bools
  included, compare several slots at a time in built programs, stopping at the first group that
  differs.
  Floats still compare as floats, so a list holding nan is not equal to itself.
- `find`, `in`, `count`, `replace`, and `split` with a separator search 16 bytes at a time in
  built programs, comparing the rest of the pattern only where its first byte appears.
- A variable that only reads elements of a list, such as a `for` loop's variable over a list of
  strings, no longer counts references to them in built programs while nothing that could free
  them runs, and neither does a loop over a list the function borrowed.
- A loop that calls nothing keeps values that live across calls elsewhere in registers in built
  programs, floats in vector registers, rather than reading them from memory or moving them into
  vector registers on every turn.
- A value of an enum that holds itself, such as a tree node, lives in the frame of the function
  that makes it in built programs when the function only reads it and lets go of it, never
  storing it, passing it to a call, or returning it, so it costs no allocation.
- A tree that a call builds from numbers alone for one statement, which the rest of the statement
  only reads, is made in a region in built programs and given back at once when the statement
  ends, rather than freed node by node, so `binary_trees` runs about 1.5 times as fast.
- A list that never leaves its function and only ever holds numbers from 0 to 255, such as a
  sieve's flags, keeps one byte for each element in built programs rather than eight, so
  `sieve` uses an eighth of the memory and does its work about 4.5 times as fast.

### Removed

- `STONE_NVIDIA_SMI`, and the build-time GPU measurements kept in `gpu/` under stone's home.

### Fixed

- A type that implements a generic trait more than once, such as `combine[int]` and
  `combine[V]`, no longer makes calls through a bound list its impls in an order that could
  change from one build to the next.
- Building for AArch64 a program with more than 1 MiB of code no longer fails with `'.Lfail_N'
  is too far away to reach`: a check whose error is out of a conditional branch's reach jumps
  through a nearby branch island instead.

## [0.5.0] - 2026-12-05

### Added

- Builds reuse the functions earlier builds optimized. Optimizing is most of a build's time, so
  stone keeps every function it optimizes in a cache in its home directory (`cache/`, or
  `STONE_CACHE_DIR`), shared by every program and by builds that run at once, and takes it from
  there whenever its code and what the functions it calls promise it are unchanged. Editing one
  function optimizes only that function, plus its callers if what it promises them changed, and
  moving code optimizes nothing again, so a program that uses `json` builds in about 70 ms
  instead of half a second, even on its first build once another program has used `json`.
  Executables are byte for byte what a build without
  the cache writes. The cache stays under 64 MiB (`STONE_CACHE_SIZE`), deleting what no build
  has used for longest. `stone build --no-cache` (or `STONE_CACHE=off`) optimizes everything
  again, `stone clean --cache` empties the cache, `STONE_CACHE_VERIFY=1` checks each function it
  gives against one optimized again, and `STONE_TIME=1` prints how long each phase of a build
  took and how many functions came from the cache.
- The `thread` module runs functions on other threads: `thread.spawn(|| total(xs))` starts a
  task and gives a `thread.task[int]` at once, `t.join()` waits for it and gives what it
  returned, and `thread.map(xs, f)` maps a list over every processor. Tasks share nothing either
  could change, since a closure holds copies, and the checker enforces the rest: a task may read
  only globals assigned once before any task starts (`E0051`), takes and gives back no handle
  (`E0052`), and reads no input (`E0053`). What a task prints is written when it is joined, so a
  program prints the same however its threads run, and an error in a task stops the program
  there. Both `stone run` and `stone build` run tasks, on every target, on a pool of threads, one
  per processor plus one while a task waits to sleep, to run a program, or for the network, and
  a join runs a task no thread has taken yet itself, so starting and joining a compiled task
  takes a few microseconds; compiled, an object's reference count changes atomically only once
  a task can reach it, and each thread's stack ends in a guard page.

### Changed

- Compiled code reads a byte of a string or `bytes` in a loop without checking its index when
  the loop's test already keeps it below the length, as in `while j < n: c = b[j]` with
  `n = b.len()`, even when the loop calls functions, since strings never change; a function such
  as `skip(b, i)` that returns a position at least `i` tells its callers so.
- Storing a new key in a map finds where it goes once rather than twice.
- Compiled code writes a float whose exact value has at most 15 significant digits, such as
  `999.75` or `0.000125`, or is a whole number below 2^53, without the big-number arithmetic
  the shortest digits of other floats need.
- `float(s)` and `int(s)` build their result in registers rather than in an object that was
  taken apart again.
- Compiled functions keep more values in registers: a value is only kept through a call it is
  still needed after, and each value a variable holds is placed on its own, so a variable reused
  after a call no longer takes one of the registers calls keep.
- `stone run` grows a string in place for `s = s + t`, as it already did for `s += t`, so
  building a string that way takes time in proportion to its length.

### Fixed

- A compiled copy of a generic function whose type parameter is a tuple, such as
  `length[T](n: Node[T])` called with a `Node[tuple[int, str]]`, could release a string as if
  it were an enum value, depending on the order of a hash table, which made builds of the same
  program differ and could corrupt memory once the string was freed.

## [0.4.8] - 2026-11-29

### Added

- Compiled code keeps a list element's slots in registers across a loop that changes them in
  place, when facts about the indexes prove no other slot the loop reads or writes is one of
  them: a sum into one element, as `out[i] += row[j]` over `j`, adds in a register rather than
  storing and loading `out[i]` on every turn, and in `for j in range(i + 1, n)`, `bodies[i]`'s
  velocity stays in registers while each turn updates `bodies[j]`. Loops summing into one
  element ran about one and a half times as fast in a test.
- An `assert` is a fact the compiler uses: after `assert a.len() == b.len()`, a loop over `a`
  reads `b[i]` with no index check, after `assert x >= 0.0`, `math.sqrt(x)` skips its domain
  check, and an assert that earlier code already proves, such as `assert i < n` in
  `for i in range(n)`, costs nothing. Subtracting an index from a bound, as `xs[n - 1 - i]`, is
  proven in range too.
- The asserts a function starts with are its preconditions. The editor shows them when
  hovering the function, and a new lint, `broken_precondition` (`W0016`), warns about a call
  whose constant arguments always fail one, such as `average(10, 0)` of a function that starts
  with `assert count > 0`.
- A call whose facts prove its callee's preconditions, as `get(xs, i)` inside
  `for i in range(xs.len())` of a `get` that starts with `assert i < xs.len()`, calls a copy of
  the callee that checks none of them; a call that cannot still checks them, and fails exactly
  as before.
- The asserts right before a function's last `ret` are its postconditions: checked once there,
  and known to every caller, along with whatever the compiler proves of every `ret` on its own,
  so after `j = find(xs, x)` of a `find` that returns from 0 to `xs.len()`, `xs[j]` under
  `if j < xs.len():` needs no index check. The editor shows them when hovering the function.
- Printing no longer makes the compiler forget the lengths of lists, so a loop that prints
  keeps the index checks its bounds prove away.

## [0.4.7] - 2026-11-19

### Added

- Linux executables with GPU code run their arithmetic on lists on an NVIDIA GPU, on
  x86-64 and arm64, speaking to NVIDIA's kernel driver through `/dev/nvidia*` themselves with no
  libcuda. They need the machine code `ptxas` makes, and so far know driver version 595 and
  Ampere (`sm_86`) and Ada (`sm_89`) GPUs, computing on the processor anywhere else;
  `STONE_GPU=off` and `STONE_GPU=require` work as on Windows. See the new guide, "Running code
  on the GPU".
- Linux executables with GPU code decide where each piece of arithmetic on lists runs. The
  compiler records what an element costs on the processor and on the GPU, the program measures
  its GPU's launch latency and transfer speed when it starts it (treating a GPU that fails this
  test as unusable), and a list too short to repay a launch never leaves the processor, at the
  cost of one compare. `STONE_GPU=always` launches every kernel whatever its length.
- Lists stay on the GPU across consecutive statements of arithmetic on lists and across the
  turns of a loop that only computes on them, and come back once, where the program next reads
  them; a zero divisor on the way still reports the interpreter's element and position.
  `STONE_GPU_SIMULATE=1 stone build` builds a Linux program whose GPU is simulated on
  the processor, for testing this without one.
- Windows executables with GPU code make the same decisions as Linux ones: they measure
  the GPU, keep short lists on the processor, and keep lists in the GPU's own memory across
  statements and loops that only compute on them. Their driver is now written in stone over
  `nvcuda.dll`, and has run on a GPU (a Turing `sm_75`). `STONE_GPU_SIMULATE=1` works for
  Windows builds too.

- `STONE_VERIFY_FACTS=1 stone build` keeps every check an optimization proved never fails and
  removed, as a check that stops the program with `compiler bug: <pass> removed a check that
  fails` if the proof was wrong, so a mistaken proof shows up rather than reading outside a list.
  The golden programs and the differential fuzzer build this way too.
- `STONE_STATS=1 stone build` prints, for each function and in total, the checks, uniqueness
  checks, reference counting, and allocations its optimized code still makes, each as all of them
  and those inside loops. The benchmark runner's `--checks` shows the checks inside loops.
- The benchmarks have Rust versions: an idiomatic, safe one for each, and a tuned one for
  `binary_trees`, `matmul`, `matmul_float`, `strings`, and `wordcount`, timed beside C when
  `rustc` is on `PATH`.
- `byte(n)` gives `bytes` of the one byte `n`, stopping the program outside 0-255, so
  `out += byte(n)` appends a byte without a list or a result. Compiled, it returns an immortal
  value from a table and allocates nothing.
- `b.u16_le(i)`, `b.u32_le(i)`, and `b.u64_le(i)` read 2, 4, or 8 bytes from `i` on as a
  little-endian int (`u64_le` wrapping to a negative one), stopping the program with
  `u32_le index out of range (index 5, length 8)` when the read does not fit. Compiled, each is
  one unaligned load after one check.
- `n.trailing_zeros()` and `n.leading_zeros()` count an int's zero bits below its lowest set bit
  or above its highest, over 64 bits (64 for 0). Compiled, each is `tzcnt`/`lzcnt` at x86-64
  `v3`, `bsf`/`bsr` before, and `rbit`/`clz` on arm64, and constants fold.

### Changed

- `stone build` finds the machine's NVIDIA GPU itself (through `nvidia-smi`) and writes GPU
  code for it, so `--gpu` is gone; `--no-gpu` builds a program that computes everything on the
  processor. The first build on a machine measures the GPU's launch latency and transfer speed
  once, by running a tiny program, and keeps the result under `STONE_HOME` (`gpu/`), keyed by
  the GPU, its driver, stone's version, and the target. The executable carries the
  measurement and each kernel's shortest list worth a launch, so it decides from its first
  instruction, and a program whose lists are all short never starts the GPU's driver (on
  Windows, a fifth of a second). A build for another machine, or finding no usable GPU (no
  `nvidia-smi`, no driver, on Linux no `ptxas`), has no GPU code. `STONE_GPU_DEVICES=sm_75,sm_89`
  names GPUs to write code for instead, for any target, and such a program measures its GPU
  when it first launches a kernel, as does one run on a GPU of another compute capability.
  `STONE_NVIDIA_SMI` names the `nvidia-smi` to run. GPU images are now version 5, with a 64-byte
  header that holds the measurement.
- Compiled slices with a step of 1 skip a division, and the runtime copies strings and bytes a
  word at a time rather than a byte at a time, so short slices, sums, and appends are faster.
- A `str` or `bytes` parameter that a sum starts from as the whole value of a `ret` or an
  assignment (`ret out + x`) is owned, so a caller passing it at its last use moves it in and the
  sum appends in place, rather than copying the whole value on every call.
- Compiled, `out += src[a:b]` (or `out = out + src[a:b]`) on bytes copies the slice straight onto
  `out` without making it first, in place when nothing else refers to `out`, so decompressors that
  copy runs of their input no longer allocate per run.
- Compiled code removes checks that facts about its values prove never fail: an index from 0 to
  below its list's length (by a `while` loop's test as well as a `range`, and into a list of
  structs, as in `for j in range(i + 1, n)`, or into a list a loop of appends built, which is as
  long as its appends), a branch whose comparison the bounds decide, the
  check that `math.sqrt`'s argument is not negative when it is a sum of squares, and the check of
  a float division by a constant other than zero. `nbody`'s loops now make no index checks.
- A loop nest that reads rows of a list of lists the function never changes, as
  `a[i][k] * b[k][j]` in a matrix product, tests the list's length and its rows' lengths once
  before the nest, and then runs a copy that checks no index, or the nest as it was when a row
  is too short, so errors stay where they were. `matmul` and `matmul_float` run about a fifth
  faster.

## [0.4.6] - 2026-11-13

### Added

- Bitwise operators: `&`, `|`, `^`, `~`, `<<`, and `>>` on ints, with Python's precedence (looser
  than arithmetic and tighter than comparisons, so `a & b == c` is `(a & b) == c`), and their
  assignments `&=`, `|=`, `^=`, `<<=`, and `>>=`. `&`, `|`, and `^` also take two bools, giving a
  bool and always evaluating both. On lists of ints they work element by element, broadcasting
  a number as `+` does, with SIMD for `&`, `|`, `^`, and `~`. A shift's count must be from 0 to
  63 (`shift count out of range (count 64)`), `>>` rounds down as in Python, and `<<` stops the
  program with `integer overflow in shift` when the result does not fit, so `1 << 63` fails
  while `-1 << 63` is the smallest int. The prelude's traits `bitand`, `bitor`, `bitxor`, `shl`,
  `shr`, and `invert` let structs and bounded type parameters take them, as `add` does for `+`.
- Int literals in hexadecimal, octal, and binary (`0xff`, `0o17`, `0b1010`), and `_` between the
  digits of any number (`1_000_000`, `0x_dead_beef`, `1_000.5`).
- Trait values: a trait's name is a type whose values are values of any type that implements
  it, as `dyn Shape` is in Rust, so `list[Shape]` holds circles and squares together. A value
  becomes one wherever one is expected (an argument, a `ret`, a field, an element, `append`, a
  literal whose elements a type or an earlier element makes trait values), or with `Shape(c)`.
  Calls look up the method in a table of the value's type, methods that change `self` change
  it in place, trait values print as what they hold, and a list of them satisfies their trait's
  bound. A trait whose methods need another `Self` (`eq`, `ord`, the operator traits) or that
  takes type parameters is not a type of values (error `E0049`).
- `match` on a trait value tests the type it holds, with patterns like Python's class patterns:
  `case Circle(r):` binds a field, `case Circle(r=0.0):` tests one, `case Circle():` tests the
  type, and `case int(n):` binds a builtin type's value. `p as name` binds the whole value a
  pattern matched, as in `case Circle() as c:`, in any match. A match on a trait value needs a
  case that matches anything.
- `stone init [PATH]` starts a project: a `stone.toml` naming the package (after the directory,
  or `--name`), a `main.stn` with a function, a print, and a test block, and a `.gitignore` of
  `build/`, made a git repository unless it is in one already or `--no-git` is given. `--lib`
  starts a library with a `lib.stn` instead. It never writes over a project that is already
  there.
- A project's `main.stn` is its official entry file: `stone run`, `stone build`, and
  `stone check` with no file use the program the current directory is in, the nearest directory
  at or above it with a `stone.toml` or a `main.stn`, and given a directory they use its
  `main.stn` (`stone check` a library's `lib.stn` too). `stone test`, `clean`, `fetch`, `tree`,
  `add`, and `remove` find the project the same way.

- Errors explain themselves more as rustc's do: they label the other places that explain them
  (the parameter's type an argument does not fit, the `-> T` a `ret` value does not match, a
  variable's first assignment, the definition of a function called with the wrong number of
  arguments, and an assignment that does not happen on every path before a read), add notes on
  the rule involved and help such as `did you mean 'length'?` for a misspelled name, function,
  or method, and the converting help for an int and a float, and suggest a missing parameter
  type as the rewritten line. A label in another file of the program shows in a block of its own.
- Every error the lexer, parser, linker, package reader, and checker report has a code, shown as
  `error[E0005]: expected int, found str`, and `stone explain E0005` explains it with a program
  that fails with it and the same program fixed. `check`, `run`, and `build` end their errors with
  a line naming `stone explain`, the documentation lists every code, and the language server
  gives each error its code and a link to it. Runtime errors and warnings have no code.
- A runtime error shows the calls that led to it after its own excerpt, innermost first, as
  `main.stn:8:7: called from here` and the call's line, from `stone run` and from compiled
  programs alike, calls `stone build` compiled into their callers included. A run of calls from
  one place, as in recursion, is one frame with a count (`called from here (999 times)`), at most
  20 frames are written, then `... and 11 more calls`. Calls inside the prelude and `net`, `gui`,
  and `json` are left out.

- Constants: `const port = 53` at the top level of any file, library modules included, and
  `pub const` to use one from other files (`limits.most`, or `most` after `use limits.most`).
  A constant's value is worked out when the program is built, from literals, other constants,
  `math.pi`, `math.tau`, `math.e`, the operators, and tuples, exactly as it would be computed at
  runtime, so an operation that would fail, such as `1 / 0`, fails the build instead (error
  `E0050`, as are a call, a variable, or a list in one). Code anywhere in the file reads a
  constant, before or after its line, test blocks included; nothing assigns it, and no variable
  takes its name. Every read compiles to the value itself. `stone check` warns about an unused
  private constant, and editors hover a constant with its value.
- Lints: every warning has an id, `W0001` on, shown as `warning[W0004]`, and a name, such as
  `lost_change`, which `stone explain W0004` (or `stone explain lost_change`) explains with an
  example, and the documentation's new Lints page lists, editors linking each warning there. A `[lints]` table in `stone.toml` sets each lint's level by name (`"allow"`, `"warn"`, or
  `"deny"`, which makes its warnings errors that keep their id), `warnings` setting the rest, and
  `stone check --deny warnings` makes every warning an error, for CI. No warning is reported in
  stone's own modules or in the packages a program uses.
- New lints, which `run`, `build`, and `test` print too: code after a statement that always
  leaves (`W0006`), a `result` dropped by a statement (`W0007`), an expression statement that
  calls nothing, such as `x == 1` for `x = 1` (`W0008`), a conversion to the type a value
  already has (`W0009`), `x == true` (`W0010`), a value compared with itself (`W0011`), `x = x`
  (`W0012`), a key given twice in a map or set literal (`W0013`), a condition an `elif` chain
  already tested (`W0014`), and a division, remainder, or shift by a constant that always fails
  (`W0015`). Literals alone, as in `1 == 1` or `1 / 0`, are not reported. The fixes some of them suggest are
  quick fixes in editors.

### Changed

- Arguments for a program that `stone run` (or `stone FILE`) runs now go after `--`, as in
  `stone run sum.stn -- 1 2 3`, so that `stone run -- 1 2 3` can run the current project with
  them. An argument after the file without `--` is an error with a tip that says where to put it.
- `stone build` now names a project's executable after the package, the `name` in its `stone.toml`,
  so `my-app/main.stn` of a package `my_app` builds `my-app/build/my_app`. A `main.stn` with no
  `stone.toml` naming a package is still named after its directory.

- `net` and `gui` keep their fixed values as constants rather than functions returning them.
- `stone explain` without a code it knows names the closest error code, lint id, or lint name.
- The `For more about this error` line after a check names only errors' codes, never a warning's.

### Fixed

- A top-level variable named `result` no longer breaks a `match` on a result, in the program or
  in the builtin `net` module (`'result' is not an enum`).

## [0.4.5] - 2026-11-08

### Fixed

- A macOS program whose globals landed past the last page of its data in the file, with a
  symbol table of a page or more, could start with garbage in those globals and crash: the
  chained fixups told dyld to map those pages from the file, where the symbol table is.

## [0.4.4] - 2026-11-08

### Added

- A builtin `json` module, written in stone: `json.parse(text)` reads strict JSON (RFC 8259)
  into a `json.value`, an enum of `null`, `boolean`, `integer`, `number`, `text`, `array`, and
  `object`, with errors that say what is wrong and at which line and column, and
  `json.write(v)` and `json.pretty(v, indent)` write what Python's `json.dumps` writes. Neither
  recurses, so values nested any number of levels deep are read and written, and reading shares
  one string among repeated keys. `json.get` and `json.at` read an object's value or an array's
  item as an option. A package dependency can no longer be named `json`.
- `s += t` and `s = s + a + b` on a string or bytes now write onto the string in place when
  nothing else refers to it, in both backends, so building text in a loop takes linear time
  instead of quadratic.

### Changed

- Compiled maps of at most eight entries keep no hash index, and find a key by comparing the
  keys in turn, so small maps take less memory and are faster to build and read. Adding an
  entry to a map reserves its slots at once.
- Compiled code reads a byte of `bytes` (`b[i]`, and `for x in b`) inline instead of through a
  call, and checks a nonnegative index once against the length.

- An x86-64 Windows program built with `--gpu` now runs its arithmetic on lists on an NVIDIA
  GPU. It carries the PTX for each GPU it was built for, plus the machine code when `ptxas` is
  there, and loads NVIDIA's `nvcuda.dll` from the system directory only when it runs. It picks
  machine code for the GPU or else PTX for the driver to compile, and computes on the processor
  when it finds no driver, GPU, or code, so the executable still runs anywhere. A zero divisor
  is still reported at the element `stone run` reports. `STONE_GPU=off` keeps a program on the
  processor, and `STONE_GPU=require` makes not using the GPU a runtime error that says why.
- A Linux program built with `--gpu` and a `ptxas` now carries the machine code of its kernels
  for every GPU it was built for, with each kernel's registers, parameter layout, and whether it
  takes a flag for zero divisors, in one table in the executable. Nothing reads it yet, so
  programs still compute on the processor. A cubin whose kernels need data that a program cannot
  place itself (a literal pool in another constant bank, global or local memory) is left out of
  the table with a warning.

### Fixed

- A compiled program whose only file read is `fs.read_bytes` links again, instead of failing with
  `undefined label '.Lfs_open'`.
- A compiled function no longer crashes when it has a variable named like a function of the
  entry file, such as a local `digits` next to `fn digits`. The variable counted as unused after
  its first copy, so the copy took its value. Format specs such as `{m:02}` hit this, since the
  prelude code behind them has a local `digits`.

## [0.4.3] - 2026-11-07

### Added

- Named variant values: `Rect(w: float, h: float)` in an enum names its values, all or none.
  It is made with named values in any order, `Shape.Rect(h=2.0, w=1.0)`, evaluated as written,
  prints as `Shape.Rect(w=1.0, h=2.0)`, and is matched by name: `Shape.Rect(w=0.0)` leaves `h`
  out to match anything, and `Shape.Rect(w, h)` is short for `Shape.Rect(w=w, h=h)`. The
  language server shows the names on hover and renames a shorthand field to `field=variable`.
- Literal and `|` patterns: a `case` can match an int (negative ones too), a string, or a bool,
  and join patterns with `|` at any depth, as `case 1 | 2:` or `case some("a" | "b"):`, each
  alternative binding the same names. `match` takes an int, str, or bool subject, a bool's two
  values covering it while ints and strings need a final `case _:`. An alternative that never
  matches is a warning.
- Methods with type parameters of their own: `impl Box: fn map[U](self, f: fn(T) -> U) ->
  Box[U]` comes after the struct's `T`, each call infers `U`, and associated functions
  (`Box.wrap[U](u: U)`) and a trait's methods (`fn convert[U: ord](self, u: U) -> U`, each
  implementation writing as many parameters with the same bounds) can have them too, bounds
  included. Each set of types gets its own copy, as for a generic function.
- Closures and function values in generic code: a lambda in a generic function may capture a
  value of a type parameter, as `fn has[T: eq](xs: list[T], x: T) -> bool: ret xs.any(|y| y ==
  x)` does, and a generic function may be named as a value there, as `xs.map(identity)`. `stone
  build` compiles the lambda once for each copy of its function, and `print` writes the value's
  type with that copy's types, such as `fn() -> int`.
- A closure may capture a socket, a listener, or a `gui` window. It shares the connection, which
  closes right after the last statement that uses either the variable or the closure, under both
  backends.
- `x.abs()` and `x.floor()` on ints and floats, the methods of `math.abs` and `math.floor`, with
  the same results and errors: `(-2.5).abs()` is 2.5 and `(-2.5).floor()` is -3.
- Format specs: a `:` after a value in a string says how it is written, with Python's format
  specification mini-language, `[[fill]align][sign][#][0][width][grouping][.precision][type]`,
  so `"{x:.2f}"`, `"{n:>5}"`, `"{n:08}"`, `"{x:e}"`, `"{n:,}"`, and `"{n:#x}"` write the same
  text as in Python, floats rounded half to even on their exact value under both backends.
  Fill, alignment, and width pad any value; the checker reports a spec that does not fit its
  value's type, such as `"{name:.2f}"` for a str. A value inside a spec, as in `"{x:.{p}f}"`,
  is not supported yet.
- Sets: `set[T]` of ints, strings, or bools, written `{1, 2, 3}`, kept in insertion order and
  printed as `{1, 2, 3}`. `{}` is an empty map or set, whichever its use makes it, so
  `seen = {}` then `seen.add(x)` is a set. `s.add(x)`, `s.remove(x)` (which returns whether
  `s` had `x`), `x in s`, `s.contains(x)`, `s.len()`, `for x in s`, and `==` in any order, plus
  `union`, `intersection`, `difference`, `is_subset`, `is_superset`, and `is_disjoint`, and the
  conversions `set(xs)` and `list(s)`. A set is a value, as lists and maps are, and compiled
  code stores it as a map whose entries hold no value.
- Operator traits: the prelude's `add[R]`, `sub[R]`, `mul[R]`, `div[R]`, and `rem[R]` back `+`,
  `-`, `*`, `/`, and `%` (and their `+=` forms), and `neg` backs `-x`, so
  `impl add[Vector] for Vector:` with `fn add(self, other: Vector) -> Self` makes `a + b` work
  on vectors, and `impl mul[float] for Vector:` makes `v * 2.0` work. The left operand's type
  picks the impl, by the right operand's type, and the result is the left operand's type.
  `int` and `float` implement every one with their own type, and `str` and `bytes` implement
  `add`, so `fn total[T: add[T]](xs: list[T], zero: T) -> T` adds numbers, joins strings, and
  adds vectors.

### Changed

- `stone build` keeps an enum that does not hold itself, options and results included, as its
  tag and its values side by side, as it keeps a tuple, rather than as a counted object, so
  `some(x)`, `ok(x)`, and `Shape.Circle(1.0)` allocate nothing, a function returns an
  `option[int]` in two registers, and a list of options stores them inline. An enum that holds
  itself, such as a tree, or one that would be wider than 8 values or make a list's element or
  a stored variant hold more than 32, is still an object. A loop of 10 million steps that each
  make and match an `option[int]` ran 2.1x faster.
- A variable a closure's statement uses for the last time moves into the closure instead of
  being copied, so `ret |s: str| prefix + s` counts `prefix` once.
- A program can no longer define a trait named `add`, `sub`, `mul`, `div`, `rem`, or `neg`,
  which are now the prelude's (`trait 'add' is already defined by the prelude`). Functions
  with those names are still fine.

## [0.4.2] - 2026-11-06

### Added

- `stone build --gpu sm_75` (any NVIDIA GPU from `sm_50` to `sm_120`, more than once for several)
  writes a PTX kernel for each piece of arithmetic on whole lists, such as `a * 2.0 + b`, beside
  the executable as `<name>.sm_75.ptx`. The kernels compute each element exactly as the
  processor does, but nothing launches them yet, so programs still compute everything on the
  processor. AMD GPUs are not supported yet.
- With NVIDIA's `ptxas` on `PATH` (or named by `STONE_PTXAS`), `--gpu` also compiles each PTX
  file to machine code, `<name>.sm_75.cubin`, which a program that reaches the GPU's driver
  itself will need. Without `ptxas` the build warns and goes on, and `ptxas` refusing the
  kernels is an error.
- A Linux program built with `--gpu` now asks to launch each such piece of arithmetic before it
  loops, and computes on the processor when the launch says it did not run. No launch can run
  yet, so results are unchanged.
- `==` and `!=` compare lists and maps, and values holding them: lists element by element, and
  maps by their entries, whatever order they were added in, so `[1, 2] == [1, 2]` and
  `{"a": 1, "b": 2} == {"b": 2, "a": 1}` are true. So `in` finds a list in a list of lists, and
  `T: eq` accepts lists and maps.
- `assert test` stops the program with a runtime error unless `test` holds, under `stone run`
  and in built programs alike. A failed comparison shows both sides, as in
  `assertion failed: [1, 2] == [1, 3]`, and `assert n > 0, "n is {n}"` gives a message instead,
  evaluated only when the assertion fails. `assert` is now a keyword, so it cannot name a
  variable or function.
- Test blocks: `test "parses a point":` plus a block, at the top level of any file, holds
  checks that `stone run` and `stone build` never run (and never compile). A test may not read
  a global, directly or through the functions it calls, since tests run without the program's
  top-level code, and no two tests of a file may share a description. A package's tests are
  left out of the programs that use it. `test` stays an ordinary name everywhere else.
- `stone test [PATH...]` runs the test blocks of every file under the paths (the current
  directory by default), each test alone and without the file's top-level code, checking each
  file as part of the program it belongs to. It prints each test as `ok` or `FAILED`, then each
  failure with what the test printed and its error, then a count, and exits with status 1 if
  anything failed. `--filter TEXT` runs only the tests whose description contains `TEXT`,
  `--build` compiles each file and runs its tests as native programs (in `build/test/`), and
  `-j N` tests `N` files at once (one per processor by default).

### Changed

- Compiled programs do less needless work. Operations of constants are computed at compile time
  and branches on constants become jumps, so `if` blocks that can never run are left out;
  arithmetic repeated on every path, such as `p * p` in a test and again in the body, is done
  once; arithmetic a loop computes from values it never changes, such as `i * width` in an inner
  loop, runs once before the loop; and work nothing reads is dropped, including whole loops that
  change nothing later code reads and are sure to end, such as a `for` loop over `range` whose
  results go unused. Anything that could fail, such as reading a list or dividing by a variable,
  still runs, so a program fails where it did before, and a loop that may never end still runs.
- Compiled loops over lists check fewer indexes. In `for i in range(xs.len()):`, `xs[i]` needs
  no check, and a loop whose bound is some other value, such as `for k in range(n):` reading
  `a[i][k]` and `b[k]`, compares `n` with each list's length once before it starts and then runs
  a copy with no checks, or the loop as before when `n` is past a length, so it still fails at the
  same index. A `for` loop's variable and its count also share one register. Multiplying
  matrices of lists is about 40% faster.

### Fixed

- Compiled slices of `bytes` are fast again: a slice of all of them (`data[:]`, or `data[:n]`
  with `n` the length) shares them instead of copying, and any other slice by step 1 copies one
  block. Before, every slice copied a byte at a time, which since 0.4.1's HiDPI scaling nearly
  doubled the time a `gui` window takes to show each frame.

## [0.4.1] - 2026-11-03

### Added

- Packages: a program can depend on other packages through a `stone.toml` next to its entry
  file. A `[dependencies]` entry names a directory (`geo = { path = "../geo" }`) or a release
  (below), and its files use the package by that name: `use geo.shapes`
  loads the package's `shapes.stn`, and `use geo` loads its `lib.stn`. A package's files see
  only their own modules and their own dependencies, and two versions of one package with
  different major versions can both be used.
- Dependencies can name packages from GitHub and GitLab releases
  (`json = { github = "alice/stone-json", version = "1.2.0" }`, or `gitlab` with an optional
  `host`), read from the package store in `$STONE_HOME/packages` (`~/.stone/packages`, or
  `%LOCALAPPDATA%\stone\packages` on Windows). Each dependency gives the oldest version it works
  with, and the newest version any package in the program asks for is used, as Go selects
  them, so the same manifests always give the same versions. `stone.lock`, written next to
  `stone.toml`, records a hash of each package's files, and a package whose files no longer
  match fails to build.
- `stone add github:owner/repo` (or `gitlab:group/project`, a link to either, `--host` for
  another GitLab, and `@1.2` for the newest 1.2.x or `@latest`, the default) adds a package's
  newest release to `stone.toml` and downloads it with everything it uses; `stone remove`,
  `stone fetch [--locked]`, and `stone tree` manage the rest. `run`, `build`, and `check`
  download what a program uses but the store lacks, unless given `--offline`. A version is a
  release whose tag is the version (`v1.2.0` or `1.2.0`), and only the `stone.toml` and `.stn`
  files of its source archive are kept. `GITHUB_TOKEN` and `GITLAB_TOKEN` reach private
  repositories. Downloading needs a build with the `fetch` feature, as release builds are.
- The `gui` module works on Windows, with Win32 windows, under both `stone run` and in built
  programs: the same `gui.window` API, events, and `gui.run` as on Linux and macOS.
  `next_frame` waits for the desktop's next frame, and the window repaints itself from the last
  canvas shown, also while it is dragged or resized, when the program goes on running and
  drawing. Windows need Windows 10 version 1703 or later. A program imports `user32.dll`,
  `gdi32.dll`, and `dwmapi.dll` only if it opens a window. `STONE_GUI` may only be unset or
  `windows` there, and any other value is an error from `gui.open`.
- Windows from `gui` follow the display's scaling on Windows, X11, and Wayland: sizes, points,
  and canvases are in logical pixels, which `gui` shows as one or more of the screen's each (to
  the nearest, so at 150% a canvas pixel is one or two), and the new `w.scale()` gives the
  scale. Windows takes it from the monitor (and follows a window to another monitor), X11 from
  the `Xft.dpi` resource (and follows the desktop's changes to it), and Wayland from the
  compositor's preferred scale, fractional where it has `wp_fractional_scale_v1` and
  `wp_viewporter`, whole otherwise, or, from a compositor that says none, the largest scale of
  the monitors the window is on, with a `redraw` event when it changes. The cursor `gui` draws
  on Wayland is scaled too. `STONE_GUI_SCALE` (0.5 to 8) sets the scale instead.
- `stone build --windows-gui` builds Windows executables that start with no console, so opening
  one from Explorer shows only its window. What such a program prints goes nowhere unless its
  output is redirected.

- A tutorial page on maps, and the documentation brought up to date with the language: Windows
  support in the reference, guides, and agent prompts, a new benchmark baseline that includes
  `trig`, and corrected statements about `str` of any value, map `pop`, function values, and
  more. `stone build --help` lists `x86_64-windows` among the targets.
- `stone build --target x86_64v3` makes arithmetic on whole lists work on four
  elements at a time with AVX2, rather than two with SSE2, which made `y = 0.5 * x + y` on lists
  that fit in the cache about 1.45 times as fast. Results are the same bits as the interpreter's,
  since no fused multiply-add is used, and a zero divisor still stops the program at its own
  element.
- `stone build --target x86_64v4` works on eight elements at a time with AVX-512 and does the
  last few under a mask, so no element is left for a loop over single ones, and it multiplies
  lists of ints in vectors too (`vpmullq`).
- `stone build --target aarch64v9-linux` (and later levels on Linux) uses SVE: as many elements
  at a time as the processor's vectors hold, whatever their length, the last group under a
  partial predicate, and ints multiplied in vectors. macOS keeps NEON at every level, since
  Apple's Armv9 processors have no SVE.
- `math.floor` rounds down with one instruction where the processor has one: `fcvtms` on arm64
  and `roundsd` at x86-64 `v2` and above, with a branch-free step down after truncating at `v1`.
  At `v3` and above, the runtime uses BMI2's shifts and rotations and LZCNT's and BMI1's bit
  counts where they save work (radix sorting, hashing strings, random numbers, printing floats).
- A program built for an x86-64 level above `v1` checks at startup that the processor has every
  feature of the level, and otherwise stops before running anything with
  `error: this program needs an x86-64 v3 processor` (naming its level) and exit status 1,
  rather than dying of an illegal instruction. A Linux program built for `aarch64v9` or later
  does the same with `error: this program needs an aarch64 v9 processor with SVE2`.

### Changed

- Programs that use the `gui` module or the `net` module are no longer rejected for Windows.
  Only `net.connect_unix` still is.
- `os.run` works on Windows, in built programs and under `stone run`. A command without `\` or
  `/` is looked for in each directory of `PATH`, with `.exe` added when its name has no
  extension, and the arguments are quoted onto the command line as Rust quotes them. The status
  is the exit code. A batch file gives `exec format error`; run it through `cmd /c`.
- The `net` module works on Windows, in built programs and under `stone run`, except
  `net.connect_unix`. Built programs import its functions from `ws2_32.dll` only if they use
  it. A name other than `localhost` is looked up by the system's resolver there, unless
  `STONE_HOSTS` or `STONE_RESOLV_CONF` is set. Windows tries a refused connection again for
  about two seconds before it reports it.

### Removed

- The interactive session: `stone` with no file now prints its usage and exits with status 2.
  Run a file with `stone FILE` or `stone run FILE` instead.

## [0.4.0] - 2026-10-30

### Added

- Windows: `stone build --target x86_64-windows` (or `x86_64-pc-windows-msvc`) writes a console
  `.exe` for x86-64 Windows, from any machine, linked by stone itself and importing only from
  the system's `kernel32.dll` and `bcrypt.dll`, so it needs no C runtime or Visual Studio. The
  runtime works as on Linux, through shims that call `kernel32.dll` and return Linux's error
  numbers, so `fs` errors are worded the same on every system; text written to a console goes
  through `WriteConsoleW`, so it shows correctly whatever the code page; arguments are split by
  the rules Rust's standard library follows; and `os.env` finds names without regard to case.
  The `net` and `gui` modules and `os.run` are not supported on Windows yet: building a program
  that uses them for Windows, or running or checking it on Windows, is an error at each use.
- stone itself runs on x86-64 Windows: the interpreter, `stone build` (for the host by
  default), the REPL (Ctrl+Z then Enter ends it), and `stone-lsp`. Releases include
  `stone-x86_64-windows.zip`, which `install.ps1`
  (`irm https://raw.githubusercontent.com/tarolling/stone/main/install.ps1 | iex`) installs
  into `%LOCALAPPDATA%\Programs\stone\bin` and adds to the user's `PATH`, and which
  `stone update` downloads. `stone uninstall` renames the running binary aside and deletes it
  once stone exits, since Windows cannot delete a running program.

- `w.next_frame()` on a `gui` window waits until the screen has shown the last image and
  returns the events meanwhile: Wayland's frame callbacks, and on X11 the Present extension,
  which also puts each image on the window at the vblank, so it never tears. `gui.run` paces
  itself with it at the screen's own rate rather than sleeping for a 60th of a second. A hidden
  window still gets a frame each second, and a display that cannot tell gets 60 a second.
- `examples/spin.stn`, a 3D demo: a torus, a rippled torus, and two torus knots built with
  `math.sin` and `math.cos`, turned, lit, sorted far to near, and filled pixel by pixel in a
  `gui` window, all in stone. Drag to turn, scroll to zoom, `1` to `4` or `tab` to change the
  shape, `space` to pause. `--snapshot` prints each shape as text instead, identical under
  `stone run` and in built programs.
- Trigonometry in the `math` module: `math.sin`, `math.cos`, `math.tan`, `math.asin`,
  `math.acos`, `math.atan`, and `math.atan2(y, x)`, plus the constants `math.pi`, `math.tau`,
  and `math.e`, which are read without parentheses (`use math.pi` binds `pi` alone). Every
  function is within one ulp of the exact value for any argument, `math.sin(1e22)` included,
  whose reduction by pi/2 uses the exact bits of 2/pi it needs, and gives the same bits under
  `stone run` and in built programs on every target, since neither calls the system's math
  library. As in Python, `sin`, `cos`, and `tan` of an infinity and `asin` and `acos` outside
  [-1, 1] stop the program with `math domain error`, and `atan2` never fails.
- Built programs compute these functions inline, keeping the values around them in registers,
  and compute each value once: a repeated `math.sin(x)` reuses the first, and a `math.sin(x)`
  and a `math.cos(x)` of the same `x` reduce it once between them, as C's `sincos` does. The new
  `bench/programs/trig` runs in 170 ms, against 204 ms for `gcc -O2` with glibc and 1089 ms for
  Python.

### Changed

- Built float code on x86-64 reads its constants from memory rather than building each in a
  general register first, takes a float's absolute value or negation with one instruction, and
  converts with `int` without checking the range twice. On arm64, a float constant that `fmov`
  can hold is one instruction, and any other is read from memory with two, rather than built
  with up to five.

## [0.3.6] - 2026-10-27

### Added

- `stone fmt [PATH...] [--check]` rewrites files in one standard layout: four-space blocks,
  spaces around operators and after commas, comments kept and indented with their block, and
  runs of blank lines collapsed. It only ever changes whitespace, leaves a file that does not
  parse alone, and with `--check` lists the files that need formatting instead.
- `stone check` warns about unused variables, parameters, functions, methods, structs, enums,
  traits, and imports. A name starting with `_` is never reported, nor are `pub` definitions or
  functions a trait fixes. `stone run` and `stone build` do not print these warnings.
- Closures: a lambda may use the variables around it, the parameters and variables of its
  function, an enclosing lambda's parameters, and globals, and captures a copy of each where it
  is written, so `xs.filter(|x| x > limit)` works and later changes to `limit` do not reach the
  lambda. A closure passed straight to a function is called directly, its copies passed as
  arguments, so it allocates nothing; one kept as a value is a counted object. A closure cannot
  change its copies, nor capture a socket, a listener, or a value of a type parameter yet.

### Changed

- Built programs are faster, on x86-64 and arm64 alike. Against 0.3.5, `bench/programs/`
  takes 60 ms rather than 100 ms for `fib`, 183 ms rather than 330 ms for `wordcount` (now
  faster than `gcc -O2`'s 233 ms), 85 ms rather than 103 ms for `collatz`, and about 13% less
  for `strings`, 5 to 10% less for `nbody`, `vector`, and `matmul`. In detail:
  - A function whose first step tests its parameters and returns one of them, as `fib`'s base
    case does, returns before setting up its frame.
  - The counter of a `for` loop over `range` is known never to be negative, so indexing a list
    with it checks only the length, and it stays in its own register.
  - `x % 2**k == 0` (or `!= 0`) tests the low bits with one instruction, multiplying by a power
    of two is a shift (by one more than a power of two, a shift and an add), and comparing
    with 0 needs no constant.
  - `xs.append(v)` stores in place without a call when the list has room.
  - `s.len()` reads the length inline, and comparing two characters of strings in a condition,
    as `s[i] == s[j]` or `s[i] == "a"`, compares their bytes without making strings.
  - `==`, `startswith`, and `endswith` on strings compare their lengths first and then eight
    bytes at a time, and printing an int or converting one with `str` writes its digits
    without dividing.
  - `m.get(k).unwrap_or(d)` and `m.get(k).unwrap()` make no option. Map keys hash eight bytes
    at a time, and the index keeps part of each key's hash, so a lookup compares almost only
    the key it is after.
  - The most recently freed block over 64 KiB stays mapped and is used again by the next
    allocation that fits it.

## [0.3.5] - 2026-10-26

### Added

- `gui` windows on Wayland, spoken in stone like X11, and used first when `WAYLAND_DISPLAY`
  names a compositor (`STONE_GUI=x11` or `STONE_GUI=wayland` picks one). Where the compositor
  draws no frames, as GNOME and WSLg do not, `gui` draws a title bar with a close button, which
  moves the window when dragged and maximizes it when clicked twice, and edges to resize it by.
  Keys follow the compositor's XKB keymap, read in stone with a keysym table generated from
  xorgproto's `keysymdef.h` (`scripts/gen-keysyms.py`), and repeat at its rate.

- X11 windows type the characters of keysyms outside Latin-1 and Unicode, such as Cyrillic and
  Greek ones, through the same table.

- `gui` windows show images through shared memory when the X server is on the same Linux
  machine and has MIT-SHM 1.2, sending the memory as a descriptor (`memfd_create` and
  `SCM_RIGHTS`) and waiting for the server to finish an image before drawing over it. At
  1280x720 a built program shows about 25% more frames a second and `stone run` about six
  times as many. Other servers get images through the socket as before.

- The `gui` module, written in stone: canvases to draw on and windows that show them. A
  `gui.canvas` from `gui.blank(width, height, color)` draws rectangles, lines, circles, other
  canvases, and text in an 8 by 8 font, reads pixels back with `get`, and saves itself as a PPM
  image with `ppm()`. `gui.open(title, width, height)` opens a window that `show`s a canvas and
  reports the keyboard, mouse, resizing, and the close button as `gui.event` values through
  `events()` (without waiting) or `wait()`. `gui.run(title, width, height, state)` runs a value
  whose type implements the trait `gui.app` (`update`, `draw`, and `done`) about 60 times a
  second. Windows speak the X11 protocol themselves over a socket, so built programs still need
  no C library: any Linux desktop, XWayland included, and XQuartz on macOS can show them.

- `net.connect_unix(path)` connects to a Unix socket, and `net.ready(s, seconds)` says whether a
  read of a socket would not wait, waiting at most `seconds` for data to arrive. Connecting to
  a file that is not a socket is `connection refused` on every system, though macOS calls it
  `ENOTSOCK`.

- Generic traits: a trait may have type parameters, as `trait add[R]:`, which a type implements
  once for each set of type arguments, as `impl add[int] for V:` and `impl add[V] for V:`. A
  call such as `v.add(2)` calls the impl its arguments fit, and a bound gives the trait its
  arguments, which may name other type parameters, as `fn plus[T: add[U], U](x: T, y: U) -> T:`.
  Blocks whose arguments could be the same are an error.

- Conversions through the prelude's traits `from[T]` (`fn from(value: T) -> Self`) and
  `try_from[T]` (`fn try_from(value: T) -> result[Self, str]`): a type called with one value,
  `T(x)`, converts it, as `Fahrenheit(c)` after `impl from[Celsius] for Fahrenheit:`, giving a
  `T` through `from` or a `result[T, str]` through `try_from`. A builtin type may convert from a
  struct in the struct's file (`impl from[Celsius] for float:`), and a bound lets generic code
  convert to its type parameter, as `T(text)?` with `[T: try_from[str]]`. The builtin
  conversions `int`, `float`, `str`, and `bytes` are impls of the same traits.

- The methods `a.min(b)`, `a.max(b)`, and `x.clamp(lo, hi)` on every type that implements
  `ord`: `int`, `float`, `str`, `bytes`, a struct with an `impl ord` block, and a type parameter
  bounded by `ord`. `min` and `max` keep the receiver of equal values and compare with `<` and
  `>`, as `math.min` and `math.max` do, and `clamp` stops the program if `lo` is greater than
  `hi` or either is nan, as Rust's does. A struct's own method of the same name wins.

- Lambdas: a function written where it is used, as `xs.map(|x| x * 2)`,
  `people.sort_by_key(|p| p.age)`, or `|a: int, b| a + b`, its parameters between bars and its
  body one expression on the same line. Its types are inferred from where it is used, and a
  parameter may still be given one. A lambda is a function value like a named function, which
  `stone build` calls directly when it is passed to `map` and the other list helpers, but it may
  use only its own parameters: a variable from outside it, global or local, is an error, since
  lambdas capture nothing yet. A lambda inside a generic function cannot have a type that depends
  on the function's type parameters yet.

- The string methods `replace(old, new)` and `replace(old, new, count)`, `count`, `rfind`
  (an option, as `find` is), `splitlines` (at `\n`, `\r\n`, or `\r`, without the endings), and
  `lower` and `upper`, as Python has them, except that `lower` and `upper` change only ASCII
  letters. An empty text matches between every two characters and at both ends, as in Python, so
  `"ab".replace("", "-")` is `"-a-b-"` and `"ab".count("")` is 3.

### Changed

- `stone build` compiles only the library functions a program reaches, not all of `gui`,
  `net`, the prelude, and imported modules, and checks the program once rather than twice:
  `tests/programs/gui_canvas.stn` builds in 57 ms rather than 140 ms. Debug builds of stone
  are optimized (`opt-level = 1`), so `cargo run -- build` is about 10 times faster.

- The parser is about five times faster and allocates about 20 times less: it no longer
  allocates while trying a rule that fails, and it tries only the statements a line's first
  tokens and its `=` allow, parsing a failed statement again with every alternative so syntax
  errors read as before. `tests/programs/gui_canvas.stn` now builds in 39 ms.

- **Breaking:** every conversion that can fail returns a `result[T, str]` instead of stopping
  the program: `int(x)` of a float (nan or out of range) or a `str`, `float(s)` of a `str`, and
  `bytes(xs)` of a `list[int]` (a value outside 0 to 255). Write `int(s)?` to pass the error on,
  or `int(s).unwrap()`, which stops with `cannot unwrap err:` and the old message. `float(n)`
  of an int, `str(x)`, and a type converted to itself give the value as before.
- An error in lexing a line, such as a string that never ends, no longer stops `stone check`,
  `run`, and `build` at that line: the rest of the line is skipped and every later syntax error
  is reported too, as after an error in parsing.
- `stone run` is 2 to 2.7 times faster: each function's variables live in slots rather than a
  table of names, and every call is resolved once, when its function is defined, rather than
  each time it runs. Recursive `fib(30)` takes 0.61 s instead of 1.31 s.

### Removed

- **Breaking:** the string methods `parse_int` and `parse_float`; `int(s)` and `float(s)` return
  the same results.

### Fixed

- A struct, enum, or trait of the entry file no longer reaches into modules and the prelude,
  which cannot see the entry file's names. Defining `struct keys:` used to make every program fail to
  check, since the prelude's `sort_by_key` has a variable `keys`, and a type named like a
  variable of `net`, `gui`, or a library of the program broke that module the same way. A
  module that names such a type or trait, in a signature, a bound, or an `impl` block, is told
  there is no type or trait of that name.

## [0.3.4] - 2026-10-24

### Added

- Functions are values. A function's name without parentheses, as in `apply(double, 3)`, is a
  value of its type, written `fn(int) -> int` (or `fn(str)` for one that returns no value), which
  can be passed, returned, kept in lists, maps, structs, and enums, and called: `f(x)`,
  `fs[0](x)`, or `p.run(x)` for a struct field that holds one. A generic function takes its types
  from where it is used, and `print` writes a function value as its type. Builtins, methods, and
  variants are not values yet, and closures are not supported yet.
- Lists' methods that take a function, written in stone in the prelude: `map`, `filter`, `any`,
  `all`, `sort_by_key` (in place and stable, calling the key once per element), and `min_by_key`
  and `max_by_key`, which return options. A call that passes a function by its name compiles to a
  copy that calls it directly.
- `eprint(values...)` writes its values to standard error exactly as `print` writes them to
  standard output, so a script's messages stay out of its output when that is piped into another
  program. Each line is written at once, so with `2>&1` lines appear in the order the program
  wrote them, under both `stone run` and a built program.
- The `net` module makes TCP connections: `net.connect(host, port)`, `net.listen(host, port)`,
  and `net.resolve(host)`. A connection is a `socket`, with `send`, `read_line`, `read`,
  `read_all`, and `close`, and a server a `listener`, with `accept`, `port`, and `close`; both
  are types a signature can name. Each closes by itself right after the last statement that
  uses it, at the same point under `stone run` and in a built program. Names are found in
  `/etc/hosts` and then from the DNS servers in `/etc/resolv.conf`, by stone itself rather than
  the C library, so both backends agree. `net` is the first builtin module written in stone,
  which an editor can open from `use net`. TLS is not supported.
- `bytes`, a type for data that is not text: literals such as `b"GET\x00\xff"`, which may hold
  any byte, `b[i]` giving an int, slices, `+`, `==`, `<`, `in`, `for` over its values, and
  `sort`. `print` writes bytes as Python does, as `b'GET\x00\xff'`. `"text".bytes()`,
  `data.text()` (a result, since the bytes may not be UTF-8 text), and `bytes([104, 105])`
  convert. `fs.read_bytes`, `fs.write_bytes`, and `fs.append_bytes` read and write any file.
- Sockets send and read bytes: `send_bytes`, `read_bytes(max)`, `read_exact(n)`, and
  `read_all_bytes()`, sharing one buffer with the text reads, so a protocol can read a line of
  headers and then a body.
- Timeouts: `set_timeout(seconds)` on a socket or listener makes each later wait give up with
  `err("timed out")`, and `net.connect_timeout(host, port, seconds)` connects the same way.

### Changed

- A map's `pop` takes constant time on average, under `stone run` and in built programs, instead
  of moving every later entry and rebuilding the map's hash index: popping half of 400,000 keys,
  which took minutes, takes a few hundredths of a second. The entries left keep their order.
- Built programs run faster:
  - Division and remainder by any constant multiply by a magic number instead of dividing.
  - A global that the program assigns one literal, once, at its top level reads as that literal,
    so `x % modulus` with `modulus = 2147483648` shifts like `x % 2147483648`. The `globals`
    benchmark runs about four times as fast.
  - An index check or a check that a list is not shared, repeated in a function, is done once,
    and one that every turn of a loop repeats moves before the loop, failing exactly where the
    loop would.
  - Small functions that call no others are inlined, so `bodies[i].drift(dt)` changes the
    struct's fields in place.
  - The fields of a list element are read and written at fixed offsets from where it starts.
  - Floats stay in the processor's floating-point registers (`xmm` on x86-64, `d` on arm64)
    instead of moving through general registers for every operation, which makes the `nbody`
    benchmark more than twice as fast.
  - A loop reads an element that does not change across its turns, such as `a[i]` in
    `for k in range(n): s += a[i][k]`, once before it starts, loads where a list's elements are
    once rather than for every element, and tests whether to go on at the bottom of each turn.
- **Breaking:** `input()` returns a `result[str, str]`: `ok` of the line, or
  `err("end of input")` once the input is over, instead of `""`, which an empty line also gave.
  Write `input().unwrap()` where a line must be there (after checking `eof()`), `input()?` in a
  function that returns a `result[T, str]`, or `match` it.
- A failed `unwrap()` of an `err` shows the error, as in
  `cannot unwrap err: invalid literal for int() with base 10: 'x'`, written as `print` writes it,
  and a failed `unwrap_err()` of an `ok` shows the value, as in `cannot unwrap_err ok: 12`.

### Fixed

- `stone update` installs the newest release. It used to stop at the newest patch of the
  installed minor version, so 0.2.6 updated only to 0.2.7 while 0.3.1 was out, though
  `stone update --check` named 0.3.1.

## [0.3.3] - 2026-10-21

### Added

- `os.run(cmd, args)` runs another program and waits for it, returning a
  `result[output, str]`: `ok` of an `output`, a new prelude struct holding the program's
  `status` (minus the signal's number if one stopped it), `stdout`, and `stderr`, or `err` of a
  message such as `no such file or directory: 'gti'` if it cannot start. A nonzero status is
  still `ok`. No shell is involved: a `cmd` without `/` is looked for in each directory of
  `PATH`, the arguments reach the program as written, and its stdin is empty. Output that is
  not UTF-8 text is an `err`, as for `fs.read`. Values may still be named `output`.

- `in` and `not in`: `k in m` tests whether a map has the key `k`, `x in xs` whether a list has
  an element equal to `x` (compared as `==` compares, from the first, stopping at the first
  match, so a struct with its own `eq` uses it), and `t in s` whether the string `s` has the
  text `t` in it. Unlike in Python, they never chain with other comparisons: `x in xs == b` is
  an error that suggests `(x in xs) == b`.
- `contains` works on lists and strings too, as `xs.contains(x)` and `s.contains(t)`, making the
  same test as `in`.
- Values in strings: every string writes the value of each expression in braces inside it, as
  `"{name} has {xs.len()} items: {xs}"`, with no prefix. A value is any expression, including
  fields, method calls, indexes, and strings of its own, and is written as `print` writes it.
  The values are evaluated left to right before any is written. `{{` and `}}` write braces, and a
  lone `}`, an empty `{}`, and a format spec such as `{x:.2f}` (not supported yet) are errors.
- `str(x)` takes any value, giving the text `print` writes for it, so `str([1, 2])` is
  `"[1, 2]"`, and `x.display()` is the same.
- The prelude trait `display`, which `print`, `str`, and values in strings use. Every type
  implements it, and a struct can implement it itself, as `impl display for Money:` with
  `fn display(self) -> str`, to say how it is written wherever it appears, inside lists, maps,
  options, and other structs too.

### Changed

- `print` builds its whole line before writing it, so a print that fails, such as one whose
  value is nested too deeply, writes nothing rather than part of its line, and compiled code
  writes each line with one system call rather than one for each value and separator.

## [0.3.2] - 2026-10-19

### Added

- More of maps: `for k in m` goes through a map's keys in insertion order, over the map as it
  was when the loop started; `m.keys()`, `m.values()`, and `m.items()` return new lists, the
  last of `(key, value)` tuples, which compiled code makes without copying anything until one of
  them changes; and `m.pop(k)` removes an entry, returning `some` of its value or `none`, and
  keeps the other entries in order.
- A map entry changes in place like a list element, through any place that starts at a
  variable: `m[k] += 1`, `m[k].append(x)`, `m[k][i] = v`, `m[k].x = v`, `m[a][b] = v`, a
  struct's field such as `p.counts[k] += 1` or `p.counts.pop(k)`, and a method that changes
  `self.counts`. A plain `m[k] = v` adds a missing key; anywhere else the key must exist, or the
  program stops with `key not found` at its subscript, in both backends.
- `result[T, E]`, a prelude enum like `option[T]` whose variants `ok(x)` and `err(e)` are written
  alone, with the methods `is_ok`, `is_err`, `unwrap`, `unwrap_or`, `unwrap_err`, `ok()`, and
  `err()`, the last two turning it into an option.
- `?` after a result gives the value an `ok` holds, and on an `err` returns it from the function
  at once, anywhere in an expression, freeing what the statement made so far. It needs a function
  that returns a result with the same error type; on an option, it returns `none` from a function
  that returns an option. `x = f(x)?` moves `x` into the call, as `x = f(x)` does.
- `s.parse_int()` and `s.parse_float()` return a `result[int, str]` and a `result[float, str]`,
  whose error is the message `int(s)` and `float(s)` stop the program with.
- The builtin module `fs` reads and writes files: `fs.read(path)`, `fs.read_lines(path)`,
  `fs.write(path, text)`, `fs.append(path, text)`, `fs.list_dir(path)` (sorted names),
  `fs.exists(path)`, `fs.remove(path)`, and `fs.make_dir(path)`. Each but `exists` returns a
  result whose error is a message naming the path, such as
  `no such file or directory: 'notes.txt'`, worded the same under `stone run` and a built
  program, so errors pass on with `?`. A file that is not UTF-8 text, or holds a null byte, is
  an error too.

### Changed

- `ok` and `err` are reserved, like `some` and `none`, so a program that used them as names must
  rename them. A variable, parameter, or function may now be named `result`, `option`, or
  `ordering`, since their variants never follow their names; types in signatures still mean the
  enums.
- `pop`, and a method that changes `self` and returns a value, may be inside any expression,
  not only a statement of its own or the whole value of an assignment: `xs.pop().unwrap()`,
  `while xs.pop().is_some():`, `ret self.items.pop().unwrap_or(0)`, and `m.pop(k).unwrap_or(0)`
  all work. Nothing else in the same statement may use what the call changes, so
  `print(xs, xs.pop())` is an error pointing at the other `xs`, while `self.offset` beside
  `self.items.pop()` is fine.

## [0.3.1] - 2026-10-17

### Added

- Prompts for coding agents in `docs/agents/`: `stone.md` teaches an agent to write stone, and
  `python-to-stone.md` guides one through converting Python, with a translation of each idiom,
  the differences that change output without an error, and a worked example. The README links
  them for people coming from Python, and a test checks and runs every program in them.
- `xs.sort()` puts a list of `int`, `float`, or `str` in ascending order, in place. Strings
  compare byte by byte, and floats in a total order, `-inf`, the negative numbers, `-0.0`, `0.0`,
  the positive numbers, `inf`, then every `nan`, so the result is the same in `stone run` and
  `stone build` on every target. Like `append`, it is a statement of its own. Compiled programs
  sort a list already in order, or in reverse order, in one pass, and sort long lists of ints
  and floats by radix, one pass per byte in which the values differ after subtracting the
  smallest, splitting large lists by their highest byte first so each part is sorted in cache;
  other lists use a quicksort that falls back to heapsort, so it never takes more than
  `n log n` time. The new `sort` benchmark, which sorts 2 million ints and 2 million floats,
  runs 2.3 to 3.4 times faster than the same program in C with `qsort`.
- Traits: `trait Shape:` lists methods, written without a body (`fn area(self) -> float`), or
  with one as a default, and `impl Shape for Circle:` implements them for a struct, or for
  `int`, `float`, `bool`, or `str`. Bounds give a generic function's type parameters the methods
  of traits, as in `fn total[T: Shape](xs: list[T]) -> float:`, and each call checks that its
  types implement them. `stone build` compiles a copy per type, so a call through a bound calls
  the type's method directly. Inside a trait and any `impl` block, `Self` names the type. A
  trait's method changes `self` only if its default body does, and a type's method then changes
  its receiver in place too. A library's `pub trait` is imported like a struct.
- The prelude's traits `eq` and `ord`, and its enum `ordering`, whose variants `less`, `equal`,
  and `greater` are written and printed alone. Every type `==` compares part by part implements
  `eq`, and a struct can implement it itself with `fn eq(self, other: Self) -> bool`, which then
  decides `==` and `!=` for it wherever it is compared, and lets a struct holding a list be
  compared. `int`, `float`, and `str` implement `ord`, and a struct can with
  `fn cmp(self, other: Self) -> ordering`, which `<`, `<=`, `>`, `>=`, and `sort` then use;
  sorting a list of a struct keeps equal values in their order. `[T: eq]` and `[T: ord]` let a
  generic function compare and order its values. The methods `x.eq(y)` and `x.cmp(y)` work on
  every type that implements them, with floats in the order `sort` uses.

### Changed

- `trait` is a keyword, and `less`, `equal`, and `greater` are reserved, like `some`. A module
  cannot be named `prelude`.

## [0.3.0] - 2026-10-17

### Added

- Generic functions: type parameters in brackets after a function's name, as in
  `fn first[T](xs: list[T]) -> T:`. Each call infers its own types for them, and the body is
  checked once, with `T` standing for any type, so a value of type `T` can be moved, stored in
  lists, tuples, options, and map values, and printed, but not used in arithmetic, compared, or
  given methods. `stone build` compiles a copy of the function for each set of types it is
  called with. A library's `pub fn` can be generic too.
- Generic structs and enums: `struct Pair[A, B]:` and `enum Tree[T]:` take type parameters, which
  their fields and variants use and a value fills in from what it holds, so
  `Pair(first=1, second="a")` is a `Pair[int, str]`. Their types are written with their types
  filled in, as in `Tree[str]`. An `impl` block of a generic struct uses its type parameters
  without brackets, and `stone build` compiles its methods once for each set of types.
- `m.get(k)` reads a map's value for `k` as an option: `some` of the value, or `none` if the map
  has no entry for `k`, where `m[k]` stops the program.
- Benchmarks of strings (`strings`), maps (`wordcount`), structs and methods (`nbody`), and enums
  (`binary_trees`). Every benchmark reads its workload size from a `.args` file that the runner
  passes to each version, and the existing programs use `%` and `+=`.

### Changed

- `option[T]` is an ordinary generic enum, `pub enum option[T]:` with the variants `none` and
  `some(T)`, defined in stone by a prelude that every program is linked with, rather than a type
  the compiler special-cases. Programs are unchanged: `some(x)` and `none` are still written
  without `option.`, which is now an error to write (`option.some(1)`), and `some` is a variant
  rather than a builtin function.
- `%` by a constant power of two compiles to shifts instead of `idiv`, as `/` already did, which
  makes the `lcg` benchmark about 3.7 times as fast.
- An index into a list of structs or tuples is checked without dividing the list's length by the
  element's width, which makes the `nbody` benchmark about 3.9 times as fast.
- Blocks open with `:`, as in Python, instead of `;`: `if x:`, `fn add(a: int, b: int) -> int:`,
  `enum Shape:`, `struct Point:`, `impl Point:`, `match s:`, and `case Shape.Circle(r):`. `;` is
  no longer valid anywhere and reports `unexpected character ';'`. Since `;` only ever opened a
  block, `sed -i 's/;\( *\/\/.*\)\?$/:\1/' *.stn` converts most programs; a block
  written on the same line, as in `if done; break`, needs its `;` changed by hand.
- Builtins that could find nothing return an option instead of a value that means "missing":
  `s.find(t)` is `option[int]`, `none` rather than `-1` when `t` never appears; `xs.pop()` is
  `option[T]`, `none` rather than stopping the program when the list is empty (`xs.pop(i)` still
  returns the element and still stops the program on an empty list or an index out of range);
  and `os.env(name)` is `option[str]`, `none` rather than `""` when the variable is not set.

### Fixed

- `some` of a value with more than 32 values, such as a tuple of 34 ints, is a checker error, as
  it is for any enum's variant. `stone run` used to accept it and `stone build` to crash.
- `stone build` no longer fails to assemble a program that prints an option holding a map, such
  as `print(some({"a": 1}))`.
- `stone build` no longer fails with `undefined label 'stone.print_list_int'` for a program that
  prints an enum or option that may hold a list but never makes a list itself.
- `stone build` no longer fails with `undefined label 'stone.str_eq'` for a program that
  compares options or enums that may hold a string, such as two `option[str]` parameters, but
  never makes a string itself.
- The differential fuzzer generates structs with `impl` methods, enums, `match`, options, maps,
  and `==` on them, which found the three bugs above.

## [0.2.7] - 2026-10-15

### Added

- Methods: an `impl Point;` block, in the struct's own file, holds functions for a struct. One
  whose first parameter is `self`, written without a type, is a method, called on a value as
  `p.norm()`; any other is an associated function, called on the struct as `Point.origin()` or
  `geo.Point.origin()`. A method that changes `self` changes the value it is called on, as
  `append` changes a list, with no keyword: `s.push(1)` and `ps[i].shift(1.0)` change `s` and
  `ps[i]` in place, and a call of one is a statement of its own or the whole value of an
  assignment, as in `x = s.pop_top()`. Methods belong to their struct, so one can be named like a
  builtin method, and they can be used wherever their struct can, with no `pub`.
- `impl` is a keyword.
- `==` and `!=` compare tuples, structs, options, and enum values, part by part: tuples and
  structs value by value, and enum values by variant and then by the values they hold, so
  `(1, "a") == t`, `p != Point(x=0.0, y=0.0)`, `x == none`, and `s == Shape.Circle(1.0)` work.
  Floats inside compare as they do alone, so `(nan, 1) != (nan, 1)`. A value holding a list or a
  map anywhere still cannot be compared, and the error names the struct field that holds it.
  Comparing enum values nested more than 10,000 deep stops the program with
  `value is nested too deeply to compare (more than 10000 levels)`.

### Changed

- `driver::load` returns a `Checked` program, holding the module, its warnings, and how its method
  calls were resolved, which `driver::run_module` takes too.

## [0.2.6] - 2026-10-13

### Added

- Maps: `map[K, V]` with `int`, `str`, or `bool` keys, written `{"a": 1, "b": 2}`, or `{}` for an
  empty one. `m[k]` reads an entry, failing with `key not found: 'k'` if there is none,
  `m[k] = v` adds or changes one, `m.len()` counts them, and `m.contains(k)` tests for a key.
  Maps keep their entries in insertion order, print like Python's dicts, and are values like
  lists. Compiled maps are lists of entries with a hash table beside them.
- Structs, like Rust's: `struct Point;` lists its fields, one per line, each with its type, as in
  `x: float`. `Point(x=1.0, y=2.0)` makes a value, naming a value for every field once, in any
  order, and the values run in the order they are written. `p.x` reads a field, and `p.x = v`,
  `p.x += v`, `ps[i].x = v`, and `p.items.append(v)` change one in a variable. Structs are values,
  like lists: assigning or passing one copies it, so a function changes its caller's struct only
  by returning it, and `p.items = f(p.items)` changes the list in place. A struct prints with its
  fields named, as in `Point(x=1.0, y=2.0)`, can hold itself through a list, an option, or an
  enum, and a library module shares one with `pub struct`, imported with `use shapes.Point`.
- Compiled structs are never allocated: the compiler keeps each field as a variable of its own and
  stores the fields of a list's structs side by side in the list, as it does for tuples. Freeing
  lists nested any number of levels deep, as a struct holding a list of itself makes them, takes
  constant stack, and `print` counts struct values toward its limit of 10,000 levels.

### Changed

- `struct` is a keyword, so it can no longer name a variable or function.

## [0.2.5] - 2026-10-12

### Added

- Enums, like Rust's: `enum Shape;` lists its variants, one per line, each holding values of the
  types in its parentheses, as in `Circle(float)`, or none, as in `Empty`. `Shape.Circle(1.0)`
  and `Shape.Empty` make values, which never change and print as they are written. A variant can
  hold any type, including its own enum, so enums make trees and linked lists, and a library
  module shares one with `pub enum`, imported with `use shapes.Shape`.
- `match`, which runs the first `case` whose pattern fits a value: a variant with a pattern for
  each of its values, as in `case Shape.Rect(w, _);` or `case some(Shape.Circle(r));`, a name,
  which binds the value, or `_`. The checker requires the cases to cover every value, naming
  one they miss, and warns about a case that can never run.
- Options: `option[T]` is either `some(x)` or `none`, so a value that may be missing has a type
  that says so. Options have the methods `is_some`, `is_none`, `unwrap`, which stops the program
  with `cannot unwrap none` on `none`, and `unwrap_or(default)`.
- `match`, `case`, and `enum` are keywords, and names may start with `_`.
- Compiled enum values are counted like strings and lists, and freeing one, however long the
  chain of values it holds, takes constant stack. `print` stops at an enum value nested more
  than 10,000 deep, with `value is nested too deeply to print`, in both backends.

### Changed

- `none` is now only the option that holds no value, of type `option[T]`, rather than a value of
  a type of its own. A function without `->` returns no value, so a call to it can only be a
  statement of its own: `x = f()` and `print(f())` are errors, and `-> none` is no longer a
  type.
- `==` and `!=` no longer compare `none`; use `is_none()` or `match`.

## [0.2.4] - 2026-10-11

### Added

- Tuples, stone's first record type: `(1, "a")` holds two or more values of their own types,
  written `tuple[int, str]` in a signature, so a function can return several values, as in
  `ret (q, r)`. Names separated by commas unpack one, as in `q, r = divide(7, 2)`,
  `a, (b, c) = t`, and `for name, score in pairs;`, and `a, b = (b, a)` swaps. `t[0]` and
  `t[-1]` read a value with a constant index. Tuples never change, print as Python prints them,
  and cannot be compared, iterated, or used in arithmetic.
- Compiled code never allocates a tuple: each value lives in a register or spill slot of its
  own, a tuple argument is passed as its values, a tuple result comes back in several registers
  (three on x86-64 and eight on arm64, then on the stack), and a list of tuples stores the
  values of each element side by side, as many as 32 of them.
- Values separated by commas without parentheses, as in `x = 1, 2` or `ret a, b`, are an error
  that suggests the parentheses, as are `()`, `(x,)`, and `tuple[int]`.

### Changed

- Conditions must be `bool`. `if`, `elif`, `while`, and the operands of `and`, `or`, and `not`
  no longer accept an `int`, so `if 1 or 0;` and `while n;` are errors (`a condition must be
  bool, found int`); write `n != 0` or `while true;` instead. `a and b` and `a or b` are always
  `bool`.
- A compiled program's `list index out of range` and `string index out of range` errors give
  the index and the length, as in `list index out of range (index 5, length 2)`, and
  `lists have different lengths` gives both lengths, as in `(3 and 2)`, the same text
  `stone run` prints.

## [0.2.3] - 2026-10-11

### Added

- String literals take escape sequences: `\"`, `\'`, `\\`, `\n`, `\t`, `\r`, and `\xhh` for an
  ASCII character, so `print("say \"hi\"")` prints a quote. Any other escape is an error, as is
  `\x00`.
- Strings can be indexed and sliced like lists, as in `s[0]`, `s[-1]`, `s[1:]`, and `s[::-1]`.
  Indexes count bytes, as `len` does, and a result that would cut a character outside ASCII in
  two stops the program with `cannot cut a string inside a character`. An index past either end
  is `string index out of range`.
- `<`, `<=`, `>`, and `>=` compare strings, byte by byte, which orders characters by code point
  as Python does.
- The string methods `join`, `find`, `startswith`, and `endswith`, as in `", ".join(words)`,
  `line.find("=")`, which returns a byte index or -1, `name.startswith("#")`, and
  `path.endswith(".stn")`.
- A `for` loop walks a string one character at a time, as in `for c in "naïve";`, where each
  character is a string of the one to four bytes that make it up.
- Augmented assignment: `x += 1`, `total -= cost`, `xs[i] *= 2`, `grid[r][c] **= 2`, and `/=`
  and `%=`, each meaning `x = x op v`. An element's indexes are evaluated once, then the element
  is read, then the value. On lists, `+=` adds element by element as `+` does, never appending,
  and writes over the list in place when nothing else holds it.

### Changed

- A compiled string records its length, so `len`, comparing strings of different lengths with
  `==`, and the bounds check of `s[i]` take the same time for a string of any length, and a loop
  over `range(s.len())` that indexes `s` is no longer quadratic.
- A string inside a printed list is written as Python's `repr` writes it, so `["it's", "a\nb"]`
  prints as `["it's", 'a\nb']` rather than splitting the line.

## [0.2.2] - 2026-10-11

### Changed

- Runtime errors print like checker errors, with the file, line, and column, then the source
  line with carets under the expression that failed, under both `stone run` and a compiled
  executable, which prints exactly the same text. `recursion is too deep` points at the call
  that went one level too deep, and a change such as `grid[i][j] = v` at the subscript whose
  index is out of range.

- Source files use the extension `.stn` instead of `.st`, which Smalltalk already uses. A
  program's entry file is `main.stn`, and `use a.b` loads `a/b.stn`. Rename existing files with
  `for f in *.st; do mv "$f" "${f%.st}.stn"; done`.
- Functions are defined with `fn` instead of `def`, as in `fn add(a: int, b: int) -> int;`. `fn`
  is a keyword, and `def` is now an ordinary name.
- Every function parameter has a type, and a function that returns a value writes its type after
  `->`, as in `fn mean(xs: list[float]) -> float;`. A function without `->` returns `none`. Types
  are `int`, `float`, `bool`, `str`, `none`, and `list[T]`, and they are written only in
  signatures: variables are still inferred. A call is checked against the signature, so a wrong
  argument is an error at that argument. A parameter without a type is an error that suggests
  the type the checker infers for it, and returning a value from a function without `->` is an
  error that suggests the `->` to add.

## [0.2.1] - 2026-10-10

### Added

- The builtin `math` module: `math.abs`, `math.min`, `math.max`, `math.sqrt`, and `math.floor`.
  `min` and `max` take two or more numbers or one list of them. Since they live in a module,
  programs can still name their own variables `min` and `max`. `math.sqrt` of a negative number
  stops the program with `math domain error`, as in Python, and `math.floor` returns an int.
- The builtin `random` module: `random.seed`, `random.random`, `random.randint`, and
  `random.choice`. After `random.seed(n)`, `stone run` and a built program draw exactly the same
  numbers on every machine. Without a seed, each run seeds itself from the system's entropy.
- The builtin `time` module: `time.now`, `time.clock`, and `time.sleep`, which waits for a number
  of seconds that may have a fraction.
- Slices, as in Python: `xs[1:3]`, `xs[:2]`, `xs[-2:]`, `xs[::-1]`, and `xs[a:b:step]` give a
  new list. A step of 0 stops the program with `slice step cannot be zero`.
- The list methods `pop`, `insert`, and `extend`. `x = xs.pop()` takes the last element off `xs`,
  `xs.pop(i)` the one at `i`, `xs.insert(i, x)` puts `x` at `i`, and `xs.extend(ys)` adds every
  element of `ys`. Unlike Python's, `insert` stops the program when the index is out of range.
- Arithmetic on lists of ints or floats, element by element, as with numpy's arrays:
  `a * 2.0 + b` multiplies each element of `a` by 2 and adds the matching element of `b`. Both
  lists must have the same length, or the program stops with `lists have different lengths`.
  Compiled programs compute each such expression in one loop with no intermediate lists, two
  elements at a time with SSE2 or NEON where the operations allow, and in place when the result
  replaces a list nothing else holds. The checker warns about `[0] * n`, which multiplies the
  element rather than repeating it as Python does.
- The benchmark runner takes `--numpy PYTHON` and times a benchmark's numpy version, such as the
  new `vector` benchmark's `vector.np.py`, alongside the others.

### Changed

- `os.time()` and `os.clock()` moved to the new `time` module as `time.now()` and
  `time.clock()`, and the `os` module no longer has them.
- A program can no longer have a module of its own named `math`, `random`, or `time`, since
  `use math` always means the builtin module. Rename a `math.st`, `random.st`, or `time.st` next
  to the entry file.

## [0.2.0] - 2026-10-10

### Added

- Warnings. The first one points out a function that changes a parameter and never uses it
  afterward, since the caller cannot see the change. `stone run` and `stone build` print
  warnings and still run or build the program.
- `stone build` writes executables for arm64 macOS, the default on an Apple silicon Mac, and
  `--target aarch64-macos` builds one from any machine. stone writes and signs the Mach-O file
  itself, and the program calls the system only through `libSystem`, so it needs nothing
  installed to build or run.
- `--target` takes a processor level, such as `x86_64v3-linux` or `aarch64v8.2-macos`, naming
  the features a program may assume (stone does not use them yet), and accepts Rust's names for
  the same machines, such as `x86_64-unknown-linux-musl`.
- `stone build` takes several files, building each into its own executable, and `--target` can
  be given more than once to build for several targets in one run.
- `stone clean [PATH]` removes the build directory of the program in `PATH` (an entry file or a
  directory, the current one by default). It only removes a `build` directory that
  `stone build` made.

### Changed

- `stone build` writes to a `build` directory next to the entry file instead of `build/out` in
  the current directory, and names the executable after the file, so
  `stone build examples/basics.st` writes `examples/build/basics`. A `main.st` is named after
  its directory, and a target other than the machine stone runs on builds into
  `build/<target>/`, such as `build/aarch64-macos/basics`. `-o` still picks a path.
- Targets display by their full names, `x86_64-linux` and `aarch64-linux`, in messages and help.
  The short names `x86_64` and `aarch64` still work.
- Release archives are named by stone's target names, such as `stone-x86_64-linux.tar.gz` and
  `stone-aarch64-macos.tar.gz`, instead of Rust's. `install.sh` and `stone update` look for the
  new names, so `stone update` from an earlier version cannot find this release; reinstall with
  `install.sh` instead.
- stone has a new design philosophy, described in the documentation's Philosophy page: Python's
  simplicity with Rust's memory safety, speed, and error reporting, with the complexity moved
  into the compiler, and compiled programs that need no libc. The syntax is unchanged.
- Lists are values. Assigning a list, passing it to a function, or putting it in another list
  behaves as a copy, so after `b = a`, `b.append(3)` leaves `a` unchanged. Compiled code copies a
  list only when it is about to change while something else still refers to it, so a list held
  by one variable is still changed in place.
- `xs = f(xs)` and `ret f(xs)` change the list in place: stone moves `xs` into the call instead
  of copying it, unless `f` could read `xs` as a global, so building a list through a
  function no longer copies it on every call.
- More generally, a list moves at its last use instead of being copied, in both `stone run` and
  `stone build`: `ys = add(xs, 1)`, `ys = xs`, and `rows.append(row)` hand over the list itself
  when nothing reads `xs` or `row` afterward, so a later change to it happens in place.
- A function changes its caller's list by returning it, as in `xs = add(xs, 1)`, and can read
  a global but no longer change it with `append` or an index.
- `append` is a statement of its own (`ys = xs.append(1)` is an error), and it and `xs[i] = v`
  must change a variable or an element of one (`f().append(1)` is an error).
- A `for` loop walks its list as it was when the loop started, so appending to the list inside
  the loop no longer makes the loop run longer.
- A change such as `grid[i][j] = v` evaluates every index before checking any against the
  lists, so an out-of-range `i` now stops the program after `j` is evaluated.
- Compiled programs no longer need a C library. They start at their own entry point and call
  the Linux kernel directly, with their own memory allocator, input buffering, and float
  formatting and parsing, so `stone build` makes a static executable that runs on any Linux
  machine with the same processor.
- `stone build` no longer needs gcc. It assembles and links programs itself, so installing
  stone is all it takes to build them, for either processor from any machine:
  `--target aarch64` on x86-64 (or `x86_64` on arm64) needs no cross compiler. The machine
  code is the same, byte for byte, as GNU's assembler makes, and the executable's symbol table
  names each function, so tools such as `gdb`, `perf`, and `objdump` show `fn.area` and `main`,
  though `gdb` can no longer step through the lines of the `.s` file.
- Compiled programs print floats several times faster.

### Fixed

- A compiled program that called `strip` but used no lists, or `eof` but never `input`, failed
  to link.
- A compiled program that used lists but never printed anything failed to link.

## [0.1.3] - 2026-10-09

### Added

- An interactive session: `stone` with no file reads entries one at a time, runs each as soon as
  it is complete, and prints the value of an expression on its own. Variables, functions, and
  modules from earlier entries stay available, and a function can be defined again.
- `stone build` compiles for arm64 Linux as well as x86-64, targeting the host by default.
  `--target x86_64` or `--target aarch64` (also `x64` and `arm64`) cross-compiles, using
  `x86_64-linux-gnu-gcc` or `aarch64-linux-gnu-gcc` to assemble and link. Both backends print the
  same output and runtime errors as `stone run`.
- The builtin `os` module, which needs no file: `os.env`, `os.has_env`, `os.platform`, `os.arch`,
  `os.hostname`, `os.cpu_count`, `os.pid`, `os.cwd`, `os.exit`, `os.time`, and `os.clock`. Use it
  as `use os`, `use os.env`, or `use os as system`.
- `stone uninstall` deletes the `stone` binary after asking `[y/N]`, or right away with `--yes`
  (required without a terminal). A `stone` installed with `cargo install` is left alone, with a
  pointer to `cargo uninstall stone`.

### Changed

- `stone self-update` is now `stone update`, with the same `--check` and `--version` options.
- A program can no longer have a module of its own named `os`. An `os.st` in the program's
  directory is the error `'os' is a builtin module, so rename os.st`.

## [0.1.2] - 2026-10-06

### Added

- Modules. A program's entry file can `use` other `.st` files, found from its directory, so
  `use geometry.shapes` loads `geometry/shapes.st` and `shapes.area()` calls its `area`.
  `use geometry.shapes.area` binds a single function, `as` renames either, and only `pub def`
  functions can be used from another file. Library modules hold only `use` and `def`, so using one
  runs nothing, and modules may use each other in a cycle. Comment lines at the top of a module's
  file, followed by a blank line, document it.
- `stone run`, `stone build`, and `stone check` read and check every module the entry file uses,
  and report errors in any of them with that file's name.

### Changed

- Compiled programs free strings and lists when they are no longer used, through reference
  counting, instead of keeping every allocation until the program exits.

### Removed

- The undocumented `del` statement, which only unbound a name in the interpreter.

## [0.1.1] - 2026-10-05

### Added

- The `%` and `**` operators on ints and floats. `%` takes the dividend's sign, like `/`, and
  `**` takes an int exponent and groups right to left. `x % 0` is `division by zero`, and an int
  raised to a negative power is the runtime error `negative exponent`.
- Input and output: `input()` reads a line from standard input, `eof()` says whether it has
  ended, and `args()` returns the program's command-line arguments, as `stone run file.st a b` or
  a built `./file a b`.
- `str(x)` converts an int, float, or bool to a string, and `int(s)` and `float(s)` parse one,
  stopping the program with Python's error message if the text is not a number.
- The string methods `s.strip()` and `s.split()` (on whitespace) or `s.split(sep)`.
- A logo.

### Changed

- Comments start with `//` instead of `#`.
- `len` and `append` are methods: write `xs.len()` and `xs.append(x)` instead of `len(xs)` and
  `append(xs, x)`. `s.len()` works on strings too.

## [0.1.0] - 2026-10-04

### Added

- The first release of stone, a statically checked language with Python-like syntax that
  minimizes Shift-key use: blocks open with `;`, functions return with `ret`, and loops skip
  ahead with `cont`.
- Types `int`, `float`, `bool`, `str`, `none`, and `list[T]`, all inferred, with builtins
  `print`, `len`, `range`, `append`, `int`, and `float`.
- `stone run` interprets a program, and `stone build` compiles it to a native x86-64 Linux
  executable through an IR and a linear-scan register allocator, with `gcc` assembling and
  linking it. Both print the same output, including float formatting and runtime error messages.
- `stone check` reports every syntax and type error without running the program, as
  `file:line:col: error: message` with the source line and a caret.
- `stone self-update` replaces the binary with a newer release after verifying its checksum.
- Prebuilt binaries for x86-64 and arm64 Linux and macOS, and an `install.sh` that installs the
  right one into `~/.local/bin`.
- Documentation, with a tutorial and a language reference, at
  [tarolling.github.io/stone](https://tarolling.github.io/stone/).
