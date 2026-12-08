---
name: add-instruction-form
description: Checklist for teaching stone's built-in assembler (src/codegen/asm/x64.rs or arm64.rs) an instruction form that a backend change now emits, matching GNU as byte for byte. Use when a build fails with an assembler error naming an instruction, or when a backend starts emitting a new instruction or operand form.
---

# Teach the built-in assembler a new instruction form

Background: `docs/internals/backends.md` (`src/codegen/asm.rs`). `stone build` assembles with its own encoder, which must produce exactly the bytes GNU as produces, so `tests/assembler.rs` can compare whole sections.

1. Get the bytes from GNU as for the target: `as` for the host, plus `aarch64-linux-gnu-as` or `x86_64-linux-gnu-as` for the other processor (Debian and Ubuntu package them as `binutils-aarch64-linux-gnu` and `binutils-x86-64-linux-gnu`). For example, assemble a one-line file with `.intel_syntax noprefix` (x86-64) and read the bytes with `objdump -d`. For SVE or SVE2 forms pass `-march=armv9-a`.
2. Add the line and its bytes to the encoder's table test in `src/codegen/asm/x64.rs` or `src/codegen/asm/arm64.rs` (tests such as `moves_match_gnu_as`, which call `check(&[("mov rax, rbx", "48 89 d8"), ...])`), and confirm it fails.
3. Implement the form in the encoder. Where several encodings exist, pick the one GNU as picks (for example, store-form `89` for `mov reg, reg`, `83` for small immediates, `ldur` for unscaled offsets).
4. Run `cargo test --test assembler`. It assembles every golden program with the built-in assembler and with GNU as plus GNU ld at every level (`x86_64_matches_gnu_as` through `x86_64_v4_matches_gnu_as`, `aarch64_matches_gnu_as`, `aarch64_v9_matches_gnu_as`), and requires identical `.text`, `.rodata`, and `.data` bytes. A target whose tools are missing is skipped, so make sure both processors' tools are installed before trusting a pass.
5. `cargo fmt` and `cargo clippy --all-targets -- -D warnings`.
