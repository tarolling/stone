//! The helper program through which a Linux program with GPU code loads NVIDIA's CUDA driver
//! library.
//!
//! A stone program is static and has no C library, but `libcuda.so.1` is a shared library that
//! needs the system's dynamic loader and glibc. So the first time a program reaches for the GPU,
//! `gpu_load.stn` does in the program itself what the kernel's `execve` does for a dynamically
//! linked program: it maps the system's dynamic loader (`ld-linux-x86-64.so.2`) and this helper,
//! builds a stack whose auxiliary vector names the helper as the program, and jumps to the
//! loader. The loader relocates the helper, loads glibc, and starts the helper, whose `main`
//! calls back into the stone program with the addresses of `dlopen`, `dlsym`, and `dlerror`;
//! the callback (`stone.gpu_loaded`) then returns to where the program was, which goes on with
//! glibc in its address space.
//!
//! The helper is a position-independent executable of two segments: the first readable and
//! executable (headers, the dynamic symbol and string tables, relocations, and code), the
//! second, at [`WRITABLE`], readable and writable: the callback's address at [`CALLBACK`] (which
//! the program writes before starting the loader), the dynamic section, and the four slots the
//! loader fills with the functions' addresses. Its `_start` does what C's `crt1.o` does, calling
//! `__libc_start_main`, so glibc starts as it does for any program.

use crate::codegen::Architecture;

/// Where the writable segment starts in memory, a multiple of the largest page any Linux
/// system uses (64 KiB on some arm64 kernels), so the two segments never share a page.
pub const WRITABLE: u64 = 0x10000;

/// Where the address the helper calls back is kept, the first word of the writable segment.
/// `gpu_load.stn` writes the address of `stone.gpu_loaded` there after mapping the helper.
pub const CALLBACK: u64 = WRITABLE;

/// The functions the helper imports, in the order of their slots: the first starts glibc, and
/// the others are what the callback receives.
const IMPORTS: [&str; 4] = ["__libc_start_main", "dlopen", "dlsym", "dlerror"];

/// The libraries the helper needs: glibc, and `libdl.so.2`, which holds `dlopen` before glibc
/// 2.34 and is an empty stub after it.
const NEEDED: [&str; 2] = ["libc.so.6", "libdl.so.2"];

const HEADER_SIZE: usize = 64;
const PHDR_SIZE: usize = 56;
const PHDRS: usize = 6;
const SYM_SIZE: usize = 24;
const RELA_SIZE: usize = 24;
const DYN_SIZE: usize = 16;

const PT_LOAD: u32 = 1;
const PT_DYNAMIC: u32 = 2;
const PT_INTERP: u32 = 3;
const PT_PHDR: u32 = 6;
const PT_GNU_STACK: u32 = 0x6474_e551;
const PF_X: u32 = 1;
const PF_W: u32 = 2;
const PF_R: u32 = 4;

const DT_NULL: u64 = 0;
const DT_NEEDED: u64 = 1;
const DT_HASH: u64 = 4;
const DT_STRTAB: u64 = 5;
const DT_SYMTAB: u64 = 6;
const DT_RELA: u64 = 7;
const DT_RELASZ: u64 = 8;
const DT_RELAENT: u64 = 9;
const DT_STRSZ: u64 = 10;
const DT_SYMENT: u64 = 11;
const DT_DEBUG: u64 = 21;
const DT_FLAGS_1: u64 = 0x6fff_fffb;
/// `DF_1_NOW | DF_1_PIE`: every symbol bound at once, in a position-independent executable.
const FLAGS_1: u64 = 0x0800_0001;

/// The machine's number, its dynamic loader's path, and the relocation that fills a slot with a
/// symbol's address.
fn machine(arch: Architecture) -> (u16, &'static str, u32) {
    match arch {
        // R_X86_64_GLOB_DAT
        Architecture::X64 => (62, "/lib64/ld-linux-x86-64.so.2", 6),
        // R_AARCH64_GLOB_DAT
        Architecture::Arm64 => (183, "/lib/ld-linux-aarch64.so.1", 1025),
    }
}

/// Returns the helper for `arch`, as the bytes of its file.
///
/// For example, `helper(Architecture::X64)` starts with `\x7fELF` and names `libc.so.6` as a
/// library it needs.
pub fn helper(arch: Architecture) -> Vec<u8> {
    let (machine, interpreter, glob_dat) = machine(arch);
    let mut out = vec![0u8; HEADER_SIZE + PHDR_SIZE * PHDRS];

    let interp_at = out.len();
    out.extend_from_slice(interpreter.as_bytes());
    out.push(0);
    let interp_size = out.len() - interp_at;
    pad(&mut out, 8);

    // names: the libraries, then the imports
    let mut strings = vec![0u8];
    let mut name_at = |name: &str| {
        let at = strings.len();
        strings.extend_from_slice(name.as_bytes());
        strings.push(0);
        at as u64
    };
    let needed: Vec<u64> = NEEDED.iter().map(|name| name_at(name)).collect();
    let imported: Vec<u64> = IMPORTS.iter().map(|name| name_at(name)).collect();

    // one bucket, chaining every symbol from the last down
    let symbols = 1 + IMPORTS.len();
    let hash_at = out.len();
    put32(&mut out, 1);
    put32(&mut out, symbols as u32);
    put32(&mut out, (symbols - 1) as u32);
    for symbol in 0..symbols {
        put32(&mut out, symbol.saturating_sub(1) as u32);
    }
    pad(&mut out, 8);

    let symtab_at = out.len();
    out.extend_from_slice(&[0; SYM_SIZE]);
    for &name in &imported {
        put32(&mut out, name as u32);
        // STB_GLOBAL, STT_FUNC, default visibility, undefined
        out.push(0x12);
        out.push(0);
        put16(&mut out, 0);
        put64(&mut out, 0);
        put64(&mut out, 0);
    }

    let strtab_at = out.len();
    out.extend_from_slice(&strings);
    pad(&mut out, 8);

    // the writable segment's layout is fixed, so the relocations can name its slots now
    let dynamic = CALLBACK + 8;
    let entries = NEEDED.len() + 11;
    let slots = dynamic + (DYN_SIZE * entries) as u64;
    let slot = |i: usize| slots + 8 * i as u64;

    let rela_at = out.len();
    for (i, _) in IMPORTS.iter().enumerate() {
        put64(&mut out, slot(i));
        put64(&mut out, ((i as u64 + 1) << 32) | u64::from(glob_dat));
        put64(&mut out, 0);
    }
    let rela_size = out.len() - rela_at;

    pad(&mut out, 16);
    let start = out.len() as u64;
    match arch {
        Architecture::X64 => x64_code(&mut out, start, slot),
        Architecture::Arm64 => arm64_code(&mut out, start, slot),
    }
    let text_end = out.len();

    pad(&mut out, 8);
    let writable_at = out.len();
    put64(&mut out, 0);
    let tag = |out: &mut Vec<u8>, key: u64, value: u64| {
        put64(out, key);
        put64(out, value);
    };
    for &name in &needed {
        tag(&mut out, DT_NEEDED, name);
    }
    tag(&mut out, DT_HASH, hash_at as u64);
    tag(&mut out, DT_STRTAB, strtab_at as u64);
    tag(&mut out, DT_SYMTAB, symtab_at as u64);
    tag(&mut out, DT_STRSZ, strings.len() as u64);
    tag(&mut out, DT_SYMENT, SYM_SIZE as u64);
    tag(&mut out, DT_RELA, rela_at as u64);
    tag(&mut out, DT_RELASZ, rela_size as u64);
    tag(&mut out, DT_RELAENT, RELA_SIZE as u64);
    tag(&mut out, DT_FLAGS_1, FLAGS_1);
    tag(&mut out, DT_DEBUG, 0);
    tag(&mut out, DT_NULL, 0);
    debug_assert_eq!(
        (out.len() - writable_at) as u64,
        slots - WRITABLE,
        "the dynamic section ends where the slots start"
    );
    for _ in IMPORTS {
        put64(&mut out, 0);
    }
    let writable_size = (out.len() - writable_at) as u64;

    // the header
    out[..4].copy_from_slice(b"\x7fELF");
    // 64-bit, little-endian, version 1, System V
    out[4..8].copy_from_slice(&[2, 1, 1, 0]);
    let mut header = Vec::new();
    put16(&mut header, 3); // ET_DYN
    put16(&mut header, machine);
    put32(&mut header, 1);
    put64(&mut header, start);
    put64(&mut header, HEADER_SIZE as u64);
    put64(&mut header, 0);
    put32(&mut header, 0);
    put16(&mut header, HEADER_SIZE as u16);
    put16(&mut header, PHDR_SIZE as u16);
    put16(&mut header, PHDRS as u16);
    put16(&mut header, 64);
    put16(&mut header, 0);
    put16(&mut header, 0);
    out[16..HEADER_SIZE].copy_from_slice(&header);

    let phdrs_size = (PHDR_SIZE * PHDRS) as u64;
    let text_size = text_end as u64;
    let writable_offset = writable_at as u64;
    let dynamic_size = (DYN_SIZE * entries) as u64;
    let interp_size = interp_size as u64;
    let interp_at = interp_at as u64;
    let phdrs: [(u32, u32, u64, u64, u64, u64); PHDRS] = [
        (PT_PHDR, PF_R, 64, 64, phdrs_size, 8),
        (PT_INTERP, PF_R, interp_at, interp_at, interp_size, 1),
        (PT_LOAD, PF_R | PF_X, 0, 0, text_size, WRITABLE),
        (
            PT_LOAD,
            PF_R | PF_W,
            writable_offset,
            WRITABLE,
            writable_size,
            WRITABLE,
        ),
        (
            PT_DYNAMIC,
            PF_R | PF_W,
            writable_offset + 8,
            dynamic,
            dynamic_size,
            8,
        ),
        (PT_GNU_STACK, PF_R | PF_W, 0, 0, 0, 16),
    ];
    let mut table = Vec::new();
    for (kind, flags, offset, address, size, align) in phdrs {
        put32(&mut table, kind);
        put32(&mut table, flags);
        put64(&mut table, offset);
        put64(&mut table, address);
        put64(&mut table, address);
        put64(&mut table, size);
        put64(&mut table, size);
        put64(&mut table, align);
    }
    out[HEADER_SIZE..HEADER_SIZE + table.len()].copy_from_slice(&table);
    out
}

/// Writes the x86-64 code at `start`: `_start`, which calls `__libc_start_main` as `crt1.o`
/// does, then `main`, which calls back with `dlopen`, `dlsym`, and `dlerror`.
fn x64_code(out: &mut Vec<u8>, start: u64, slot: impl Fn(usize) -> u64) {
    // a 32-bit displacement from the end of an instruction to `target`
    let relative = |out: &mut Vec<u8>, target: u64| {
        let next = out.len() as u64 + 4;
        put32(out, target.wrapping_sub(next) as u32);
    };
    debug_assert_eq!(out.len() as u64, start);
    out.extend_from_slice(&[0x31, 0xed]); // xor ebp, ebp
    out.extend_from_slice(&[0x49, 0x89, 0xd1]); // mov r9, rdx (the loader's fini)
    out.push(0x5e); // pop rsi (argc)
    out.extend_from_slice(&[0x48, 0x89, 0xe2]); // mov rdx, rsp (argv)
    out.extend_from_slice(&[0x48, 0x83, 0xe4, 0xf0]); // and rsp, -16
    out.push(0x50); // push rax
    out.push(0x54); // push rsp (the stack's end)
    out.extend_from_slice(&[0x45, 0x31, 0xc0]); // xor r8d, r8d
    out.extend_from_slice(&[0x31, 0xc9]); // xor ecx, ecx
    out.extend_from_slice(&[0x48, 0x8d, 0x3d]); // lea rdi, [rip + main]
    let main_at = out.len();
    put32(out, 0);
    out.extend_from_slice(&[0xff, 0x15]); // call [rip + __libc_start_main]
    relative(out, slot(0));
    out.push(0xf4); // hlt
    let main = out.len() as u64;
    let next = main_at as u64 + 4;
    out[main_at..main_at + 4].copy_from_slice(&(main.wrapping_sub(next) as u32).to_le_bytes());
    out.extend_from_slice(&[0x48, 0x83, 0xec, 0x08]); // sub rsp, 8
    out.extend_from_slice(&[0x48, 0x8b, 0x3d]); // mov rdi, [rip + dlopen]
    relative(out, slot(1));
    out.extend_from_slice(&[0x48, 0x8b, 0x35]); // mov rsi, [rip + dlsym]
    relative(out, slot(2));
    out.extend_from_slice(&[0x48, 0x8b, 0x15]); // mov rdx, [rip + dlerror]
    relative(out, slot(3));
    out.extend_from_slice(&[0xff, 0x15]); // call [rip + callback]
    relative(out, CALLBACK);
    out.push(0xf4); // hlt
}

/// Writes the arm64 code at `start`, doing what [`x64_code`] does.
fn arm64_code(out: &mut Vec<u8>, start: u64, slot: impl Fn(usize) -> u64) {
    let word = |out: &mut Vec<u8>, w: u32| put32(out, w);
    // `adrp xd, target` then `ldr xd, [xd, :lo12:target]`, loading the word at `target`
    let load = |out: &mut Vec<u8>, register: u32, target: u64| {
        let here = out.len() as u64;
        let pages = ((target >> 12) as i64 - (here >> 12) as i64) as u32;
        let (low, high) = (pages & 3, (pages >> 2) & 0x7ffff);
        word(out, 0x9000_0000 | (low << 29) | (high << 5) | register);
        let offset = ((target & 0xfff) / 8) as u32;
        word(
            out,
            0xf940_0000 | (offset << 10) | (register << 5) | register,
        );
    };
    debug_assert_eq!(out.len() as u64, start);
    word(out, 0xd280_001d); // mov x29, #0
    word(out, 0xd280_001e); // mov x30, #0
    word(out, 0xaa00_03e5); // mov x5, x0 (the loader's fini)
    word(out, 0xf940_03e1); // ldr x1, [sp] (argc)
    word(out, 0x9100_23e2); // add x2, sp, #8 (argv)
    word(out, 0x9100_03e6); // mov x6, sp (the stack's end)
    word(out, 0xd280_0003); // mov x3, #0
    word(out, 0xd280_0004); // mov x4, #0
    // adr x0, main, whose distance is written once main's place is known
    let adr_at = out.len();
    word(out, 0);
    load(out, 16, slot(0));
    word(out, 0xd63f_0200); // blr x16
    word(out, 0xd420_0000); // brk #0
    let distance = (out.len() - adr_at) as u32;
    let adr = 0x1000_0000 | ((distance & 3) << 29) | ((distance >> 2) << 5);
    out[adr_at..adr_at + 4].copy_from_slice(&adr.to_le_bytes());
    load(out, 0, slot(1));
    load(out, 1, slot(2));
    load(out, 2, slot(3));
    load(out, 16, CALLBACK);
    word(out, 0xd63f_0200); // blr x16
    word(out, 0xd420_0000); // brk #0
}

fn pad(out: &mut Vec<u8>, to: usize) {
    while !out.len().is_multiple_of(to) {
        out.push(0);
    }
}

fn put16(out: &mut Vec<u8>, value: u16) {
    out.extend_from_slice(&value.to_le_bytes());
}

fn put32(out: &mut Vec<u8>, value: u32) {
    out.extend_from_slice(&value.to_le_bytes());
}

fn put64(out: &mut Vec<u8>, value: u64) {
    out.extend_from_slice(&value.to_le_bytes());
}

/// Returns the assembly that puts the helper for `arch` in `.rodata` at `stone.gpu_helper`.
pub fn assembly(arch: Architecture) -> String {
    format!(
        "\t.section .rodata\n\t.balign\t16\nstone.gpu_helper:\n\t.string \"{}\"\n\t.text\n",
        crate::codegen::context::escape_bytes(&helper(arch))
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    fn u16_at(bytes: &[u8], at: usize) -> u16 {
        u16::from_le_bytes(bytes[at..at + 2].try_into().unwrap())
    }

    fn u32_at(bytes: &[u8], at: usize) -> u32 {
        u32::from_le_bytes(bytes[at..at + 4].try_into().unwrap())
    }

    fn u64_at(bytes: &[u8], at: usize) -> u64 {
        u64::from_le_bytes(bytes[at..at + 8].try_into().unwrap())
    }

    /// Returns each program header as (type, flags, offset, address, size).
    fn phdrs(bytes: &[u8]) -> Vec<(u32, u32, u64, u64, u64)> {
        let count = u16_at(bytes, 56) as usize;
        (0..count)
            .map(|i| {
                let p = 64 + 56 * i;
                (
                    u32_at(bytes, p),
                    u32_at(bytes, p + 4),
                    u64_at(bytes, p + 8),
                    u64_at(bytes, p + 16),
                    u64_at(bytes, p + 32),
                )
            })
            .collect()
    }

    /// Reads the word at `address` in memory, through the segment that holds it.
    fn word(bytes: &[u8], address: u64) -> u64 {
        for (kind, _, offset, at, size) in phdrs(bytes) {
            if kind == PT_LOAD && (at..at + size).contains(&address) {
                return u64_at(bytes, (offset + address - at) as usize);
            }
        }
        panic!("{address:#x} is in no segment")
    }

    fn string(bytes: &[u8], at: usize) -> String {
        let end = bytes[at..].iter().position(|&b| b == 0).unwrap();
        String::from_utf8(bytes[at..at + end].to_vec()).unwrap()
    }

    #[test]
    fn the_helper_is_a_position_independent_executable_for_its_machine() {
        for (arch, machine, interpreter) in [
            (Architecture::X64, 62, "/lib64/ld-linux-x86-64.so.2"),
            (Architecture::Arm64, 183, "/lib/ld-linux-aarch64.so.1"),
        ] {
            let bytes = helper(arch);
            assert_eq!(&bytes[..8], b"\x7fELF\x02\x01\x01\x00");
            assert_eq!(u16_at(&bytes, 16), 3, "ET_DYN");
            assert_eq!(u16_at(&bytes, 18), machine);
            let headers = phdrs(&bytes);
            assert_eq!(headers[0], (PT_PHDR, PF_R, 64, 64, 6 * 56));
            let (_, _, at, _, _) = headers[1];
            assert_eq!(string(&bytes, at as usize), interpreter);
            let loads: Vec<_> = headers.iter().filter(|h| h.0 == PT_LOAD).collect();
            assert_eq!(loads.len(), 2);
            assert_eq!((loads[0].1, loads[0].3), (PF_R | PF_X, 0));
            assert_eq!((loads[1].1, loads[1].3), (PF_R | PF_W, WRITABLE));
            // the entry is in the code
            let entry = u64_at(&bytes, 24);
            assert!(entry < loads[0].4, "{entry:#x}");
            assert_eq!(word(&bytes, CALLBACK), 0, "the callback is written later");
        }
    }

    #[test]
    fn the_helper_needs_glibc_and_fills_a_slot_for_each_import() {
        for arch in [Architecture::X64, Architecture::Arm64] {
            let (_, _, glob_dat) = machine(arch);
            let bytes = helper(arch);
            let (_, _, _, dynamic, size) = phdrs(&bytes)
                .into_iter()
                .find(|h| h.0 == PT_DYNAMIC)
                .unwrap();
            let mut tags = std::collections::HashMap::new();
            let mut needed = Vec::new();
            for i in 0..size / 16 {
                let key = word(&bytes, dynamic + 16 * i);
                let value = word(&bytes, dynamic + 16 * i + 8);
                if key == DT_NEEDED {
                    needed.push(value);
                } else {
                    tags.insert(key, value);
                }
            }
            assert_eq!(word(&bytes, dynamic + size - 16), DT_NULL);
            let strtab = tags[&DT_STRTAB] as usize;
            let names: Vec<String> = needed
                .iter()
                .map(|&at| string(&bytes, strtab + at as usize))
                .collect();
            assert_eq!(names, ["libc.so.6", "libdl.so.2"]);
            assert_eq!(tags[&DT_RELAENT], 24);
            let rela = tags[&DT_RELA] as usize;
            let symtab = tags[&DT_SYMTAB] as usize;
            let mut slots = Vec::new();
            let relocations = (tags[&DT_RELASZ] / 24) as usize;
            assert_eq!(relocations, IMPORTS.len());
            for (i, import) in IMPORTS.iter().enumerate() {
                let at = rela + 24 * i;
                let info = u64_at(&bytes, at + 8);
                assert_eq!(info & 0xffff_ffff, u64::from(glob_dat));
                let symbol = (info >> 32) as usize;
                let name = u32_at(&bytes, symtab + 24 * symbol) as usize;
                let slot = u64_at(&bytes, at);
                assert_eq!(word(&bytes, slot), 0);
                slots.push(slot);
                assert_eq!(string(&bytes, strtab + name), *import);
            }
            // the slots follow the dynamic section, one word apart
            assert_eq!(slots[0], dynamic + size);
            assert!(slots.windows(2).all(|w| w[1] == w[0] + 8));
            // one bucket that reaches every symbol
            let hash = tags[&DT_HASH] as usize;
            assert_eq!(u32_at(&bytes, hash), 1);
            assert_eq!(u32_at(&bytes, hash + 4), 5);
        }
    }

    #[test]
    fn the_x64_helper_starts_glibc_and_calls_back_through_its_slots() {
        let bytes = helper(Architecture::X64);
        let entry = u64_at(&bytes, 24) as usize;
        // the first `call [rip + d]`, to __libc_start_main, reaches the first slot
        let call = bytes[entry..]
            .windows(2)
            .position(|w| w == [0xff, 0x15])
            .unwrap()
            + entry;
        let target = (call + 6) as i64 + i64::from(u32_at(&bytes, call + 2) as i32);
        let first_slot = CALLBACK + 8 + 16 * 13;
        assert_eq!(target as u64, first_slot);
        // the callback's call reads the callback's slot
        let back = bytes[entry..]
            .windows(2)
            .rposition(|w| w == [0xff, 0x15])
            .unwrap()
            + entry;
        let target = (back + 6) as i64 + i64::from(u32_at(&bytes, back + 2) as i32);
        assert_eq!(target as u64, CALLBACK);
    }
}
