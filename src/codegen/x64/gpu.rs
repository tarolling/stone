//! The routines behind the internal `gpu_sys` module, the thin native help through which the GPU
//! driver written in stone, `gpu_cuda.stn`, reaches NVIDIA's CUDA driver library: on Linux,
//! `libcuda.so.1` through the system's dynamic loader, which `gpu_load.stn` starts with the
//! routines here, and on Windows `nvcuda.dll` (whose routines are in
//! [`gpu_windows`](super::gpu_windows)); plus reads and writes of raw memory, mappings, and slots
//! in `.bss` for their state and the planner's.

use super::system::{Sys, system_call};
use crate::codegen::{AssemblyGenerator, Os};

/// Emits the `gpu_sys` routines among `labels`, each taking its arguments as a System V call
/// does and giving its result in `rax`. The system calls give a negative error number on failure,
/// as Linux returns it; `mmap` and `munmap` go through [`system_call`], so they work on Windows
/// too. The routines that reach `nvcuda.dll` exist only on Windows, and give 0 elsewhere, where
/// nothing calls them.
///
/// The table of each of the program's `records` shortest lists worth a launch
/// ([`min_length_table`](crate::codegen::gpu::min_length_table)), which the planner fills, comes with
/// `stone.gpu_min_lengths_address`, and the planner's block with `stone.gpu_plan_address`.
pub fn gpu_sys_runtime(r#gen: &mut dyn AssemblyGenerator, labels: &[&str], records: usize) {
    let uses = |label: &str| labels.contains(&label);
    if uses("stone.gpu_get_slot") || uses("stone.gpu_set_slot") {
        r#gen.emit("\t.bss");
        r#gen.emit("\t.p2align\t3");
        r#gen.emit("stone.gpu_slot:");
        r#gen.emit("\t.zero\t8");
        r#gen.emit("\t.text");
    }
    if uses("stone.gpu_get_gui_slot") || uses("stone.gpu_set_gui_slot") {
        // the state of `gui_vk`, apart from the CUDA driver's, since a program may use both
        r#gen.emit("\t.bss");
        r#gen.emit("\t.p2align\t3");
        r#gen.emit("stone.gpu_gui_slot:");
        r#gen.emit("\t.zero\t8");
        r#gen.emit("\t.text");
    }
    if uses("stone.gpu_gui_shaders_address") {
        for line in crate::codegen::gui::shaders::assembly().lines() {
            r#gen.emit(line);
        }
    }
    if uses("stone.gpu_plan_address") {
        r#gen.emit("\t.bss");
        r#gen.emit("\t.p2align\t3");
        r#gen.emit("stone.gpu_plan:");
        r#gen.emit("\t.zero\t4096");
        r#gen.emit("\t.text");
    }
    if uses("stone.gpu_min_lengths_address") {
        for line in crate::codegen::gpu::min_length_table(records).lines() {
            r#gen.emit(line);
        }
    }
    let windows = r#gen.target().os == Os::Windows;
    if windows {
        super::gpu_windows::gpu_windows_runtime(r#gen, labels);
    } else {
        loader_runtime(r#gen, labels);
    }
    for &label in labels {
        if label == "stone.gpu_mmap" || label == "stone.gpu_munmap" {
            r#gen.emit(&format!("{label}:"));
            if label == "stone.gpu_mmap" {
                // the fourth argument of a system call goes in r10
                r#gen.emit("\tmov\tr10, rcx");
                system_call(r#gen, Sys::Mmap);
            } else {
                system_call(r#gen, Sys::Munmap);
            }
            r#gen.emit("\tret");
            continue;
        }
        if label == "stone.gpu_bytes_at" {
            // rdi is the address and rsi the count, which rbx and r12 keep across
            // stone.str_new, and r13 the new bytes; the third push aligns the stack
            r#gen.emit(&format!("{label}:"));
            for reg in ["rbx", "r12", "r13"] {
                r#gen.emit(&format!("\tpush\t{reg}"));
            }
            r#gen.emit("\tmov\trbx, rdi");
            r#gen.emit("\tmov\tr12, rsi");
            r#gen.emit("\ttest\tr12, r12");
            r#gen.emit("\tjns\t.Lgpu_bytes_at_sized");
            r#gen.emit("\txor\tr12d, r12d");
            r#gen.emit(".Lgpu_bytes_at_sized:");
            r#gen.emit("\tmov\trdi, r12");
            r#gen.emit("\tcall\tstone.str_new");
            r#gen.emit("\tmov\tr13, rax");
            r#gen.emit("\tmov\trdi, rax");
            r#gen.emit("\tmov\trsi, rbx");
            r#gen.emit("\tmov\trcx, r12");
            r#gen.emit("\trep\tmovsb");
            r#gen.emit("\tmov\trax, r13");
            for reg in ["r13", "r12", "rbx"] {
                r#gen.emit(&format!("\tpop\t{reg}"));
            }
            r#gen.emit("\tret");
            continue;
        }
        if label == "stone.gpu_library" && !windows {
            // only Windows loads a library this way; Linux loads through gpu_load
            r#gen.emit(&format!("{label}:"));
            r#gen.emit("\txor\teax, eax");
            r#gen.emit("\tret");
            continue;
        }
        if super::gpu_windows::ROUTINES.contains(&label) || LOADER_ROUTINES.contains(&label) {
            if windows && !super::gpu_windows::ROUTINES.contains(&label) {
                // a Windows program loads nvcuda.dll instead, and never reaches these
                r#gen.emit(&format!("{label}:"));
                r#gen.emit("\txor\teax, eax");
                r#gen.emit("\tret");
            }
            continue;
        }
        let body: &[&str] = match label {
            "stone.gpu_open_read" => &[
                "\tmov\trsi, rdi",
                "\tmov\trdi, -100",   // AT_FDCWD
                "\tmov\tedx, 524288", // O_RDONLY | O_CLOEXEC
                "\txor\tr10d, r10d",
                "\tmov\teax, 257", // sys_openat
                "\tsyscall",
            ],
            "stone.gpu_protect" => &["\tmov\teax, 10", "\tsyscall"],
            "stone.gpu_close" => &["\tmov\teax, 3", "\tsyscall"],

            "stone.gpu_peek32" => &["\tmov\teax, DWORD PTR [rdi]"],
            // a float travels as its bits, in the same registers as an int
            "stone.gpu_peek64" | "stone.gpu_peek_float" => &["\tmov\trax, QWORD PTR [rdi]"],
            "stone.gpu_poke32" => &["\tmov\tDWORD PTR [rdi], esi"],
            "stone.gpu_poke64" | "stone.gpu_poke_float" => &["\tmov\tQWORD PTR [rdi], rsi"],
            "stone.gpu_copy" => &["\tmov\trcx, rdx", "\trep\tmovsb"],
            "stone.gpu_get_slot" => &["\tmov\trax, QWORD PTR [rip + stone.gpu_slot]"],
            "stone.gpu_set_slot" => &["\tmov\tQWORD PTR [rip + stone.gpu_slot], rdi"],
            "stone.gpu_get_gui_slot" => &["\tmov\trax, QWORD PTR [rip + stone.gpu_gui_slot]"],
            "stone.gpu_set_gui_slot" => &["\tmov\tQWORD PTR [rip + stone.gpu_gui_slot], rdi"],
            // rdi is the address, rsi the list, rdx the first value, rcx how many, r8 the width
            "stone.gpu_store_ints" => &[
                "\tmov\tr9, QWORD PTR [rsi + 16]",
                "\tlea\tr9, [r9 + rdx * 8]",
                "\txor\teax, eax",
                ".Lgpu_store_ints:",
                "\tcmp\trax, rcx",
                "\tjae\t.Lgpu_store_ints_done",
                "\tmov\tr10, QWORD PTR [r9 + rax * 8]",
                "\tcmp\tr8, 4",
                "\tjne\t.Lgpu_store_ints_wide",
                "\tmov\tDWORD PTR [rdi + rax * 4], r10d",
                "\tjmp\t.Lgpu_store_ints_next",
                ".Lgpu_store_ints_wide:",
                "\tmov\tQWORD PTR [rdi + rax * 8], r10",
                ".Lgpu_store_ints_next:",
                "\tinc\trax",
                "\tjmp\t.Lgpu_store_ints",
                ".Lgpu_store_ints_done:",
            ],
            "stone.gpu_image_address" => &["\tlea\trax, [rip + stone.gpu_image]"],
            "stone.gpu_gui_shaders_address" => &["\tlea\trax, [rip + stone.gui_shaders]"],
            "stone.gpu_plan_address" => &["\tlea\trax, [rip + stone.gpu_plan]"],
            "stone.gpu_min_lengths_address" => &["\tlea\trax, [rip + stone.gpu_min_len]"],
            _ => continue,
        };
        r#gen.emit(&format!("{label}:"));
        for line in body {
            r#gen.emit(line);
        }
        r#gen.emit("\tret");
    }
}

/// The Linux routines through which `gpu_load.stn` starts the system's dynamic loader and then
/// calls into the libraries it loads (see [`crate::codegen::gpu::helper`]), which
/// [`loader_runtime`] emits; a Windows program, which loads `nvcuda.dll` instead, gets stubs.
pub const LOADER_ROUTINES: [&str; 7] = [
    "stone.gpu_environment",
    "stone.gpu_helper_address",
    "stone.gpu_loaded_address",
    "stone.gpu_enter",
    "stone.gpu_dlopen",
    "stone.gpu_symbol",
    "stone.gpu_call",
];

/// The most values `gpu_sys.call` passes on Linux; a call with more gives -1 without calling.
pub const MAX_ARGS: usize = 16;

/// Emits each Linux routine of [`LOADER_ROUTINES`] among `labels`:
///
/// - `stone.gpu_environment` (`gpu_sys.environment()`) gives the environment `main` saved,
///   after which the auxiliary vector starts.
/// - `stone.gpu_helper_address` (`gpu_sys.helper()`) gives the address of the helper program.
/// - `stone.gpu_enter` (`gpu_sys.enter(entry, stack)`) saves the registers a call keeps and the
///   stack pointer, then jumps to `entry` with `stack` as the stack, as the kernel starts a
///   program; it returns 1 when the helper calls `stone.gpu_loaded` (whose address
///   `stone.gpu_loaded_address`, `gpu_sys.loaded()`, gives), which keeps the addresses of
///   `dlopen`, `dlsym`, and `dlerror` and restores what `enter` saved.
/// - `stone.gpu_dlopen` (`gpu_sys.dlopen(name)`) gives `dlopen(name, RTLD_NOW)`, or -1 before
///   the loader started.
/// - `stone.gpu_symbol` (`gpu_sys.symbol(library, name)`) gives `dlsym(library, name)`, or 0.
/// - `stone.gpu_call` (`gpu_sys.call(function, args)`) calls a C function: the first six of
///   `args` in `rdi`, `rsi`, `rdx`, `rcx`, `r8`, and `r9`, the rest on a 16-byte aligned stack,
///   at most [`MAX_ARGS`] in all, giving all 64 bits of `rax`.
///
/// Each calls C code from a 16-byte aligned stack, and a C function changes only what a call in
/// stone code may change.
fn loader_runtime(r#gen: &mut dyn AssemblyGenerator, labels: &[&str]) {
    use super::gui_windows::{enter, leave};
    let uses = |label: &str| labels.contains(&label);
    let switches = uses("stone.gpu_enter") || uses("stone.gpu_loaded_address");
    let calls = uses("stone.gpu_dlopen") || uses("stone.gpu_symbol");
    if switches || calls {
        r#gen.emit("\t.bss");
        r#gen.emit("\t.p2align\t3");
        // the addresses of dlopen, dlsym, and dlerror, then what enter saves
        r#gen.emit("stone.gpu_dl:");
        r#gen.emit("\t.zero\t24");
        r#gen.emit("stone.gpu_saved:");
        r#gen.emit("\t.zero\t56");
        r#gen.emit("\t.text");
    }
    if uses("stone.gpu_environment") {
        r#gen.emit("stone.gpu_environment:");
        r#gen.emit("\tmov\trax, QWORD PTR [rip + stone.envp]");
        r#gen.emit("\tret");
    }
    if uses("stone.gpu_helper_address") {
        let helper = crate::codegen::gpu::helper::assembly(crate::codegen::Architecture::X64);
        for line in helper.lines() {
            r#gen.emit(line);
        }
        r#gen.emit("stone.gpu_helper_address:");
        r#gen.emit("\tlea\trax, [rip + stone.gpu_helper]");
        r#gen.emit("\tret");
    }
    let kept = ["rbx", "rbp", "r12", "r13", "r14", "r15", "rsp"];
    if switches {
        r#gen.emit("stone.gpu_enter:");
        r#gen.emit("\tlea\trax, [rip + stone.gpu_saved]");
        for (i, register) in kept.iter().enumerate() {
            r#gen.emit(&format!("\tmov\tQWORD PTR [rax + {}], {register}", 8 * i));
        }
        r#gen.emit("\tmov\trsp, rsi");
        // the kernel starts a program with rdx 0, no function for it to register at exit
        r#gen.emit("\txor\tedx, edx");
        // jump to the entry, leaving rsp at the stack's start
        r#gen.emit("\tpush\trdi");
        r#gen.emit("\tret");
        r#gen.emit("stone.gpu_loaded:");
        r#gen.emit("\tlea\trax, [rip + stone.gpu_dl]");
        r#gen.emit("\tmov\tQWORD PTR [rax], rdi");
        r#gen.emit("\tmov\tQWORD PTR [rax + 8], rsi");
        r#gen.emit("\tmov\tQWORD PTR [rax + 16], rdx");
        r#gen.emit("\tlea\trax, [rip + stone.gpu_saved]");
        for (i, register) in kept.iter().enumerate() {
            r#gen.emit(&format!("\tmov\t{register}, QWORD PTR [rax + {}]", 8 * i));
        }
        r#gen.emit("\tmov\teax, 1");
        r#gen.emit("\tret");
        r#gen.emit("stone.gpu_loaded_address:");
        r#gen.emit("\tlea\trax, [rip + stone.gpu_loaded]");
        r#gen.emit("\tret");
    }
    if uses("stone.gpu_dlopen") {
        r#gen.emit("stone.gpu_dlopen:");
        r#gen.emit("\tmov\trax, QWORD PTR [rip + stone.gpu_dl]");
        r#gen.emit("\ttest\trax, rax");
        r#gen.emit("\tjz\t.Lgpu_dlopen_none");
        enter(r#gen, &[]);
        r#gen.emit("\tmov\tesi, 2"); // RTLD_NOW
        r#gen.emit("\tcall\trax");
        leave(r#gen, &[]);
        r#gen.emit(".Lgpu_dlopen_none:");
        r#gen.emit("\tmov\trax, -1");
        r#gen.emit("\tret");
    }
    if uses("stone.gpu_symbol") {
        r#gen.emit("stone.gpu_symbol:");
        r#gen.emit("\tlea\trax, [rip + stone.gpu_dl]");
        r#gen.emit("\tmov\trax, QWORD PTR [rax + 8]");
        r#gen.emit("\ttest\trax, rax");
        r#gen.emit("\tjz\t.Lgpu_symbol_none");
        enter(r#gen, &[]);
        r#gen.emit("\tcall\trax");
        leave(r#gen, &[]);
        r#gen.emit(".Lgpu_symbol_none:");
        r#gen.emit("\tret");
    }
    if uses("stone.gpu_call") {
        let saved = ["rbx", "r12"];
        r#gen.emit("stone.gpu_call:");
        enter(r#gen, &saved);
        // a slot for each value past the sixth, keeping the stack aligned
        r#gen.emit(&format!(
            "\tsub\trsp, {}",
            8 * (MAX_ARGS - 6).next_multiple_of(2)
        ));
        r#gen.emit("\tmov\tr11, rdi");
        r#gen.emit("\tmov\trbx, QWORD PTR [rsi + 16]");
        r#gen.emit("\tmov\tr12, QWORD PTR [rsi]");
        r#gen.emit("\tmov\trax, -1");
        r#gen.emit(&format!("\tcmp\tr12, {MAX_ARGS}"));
        r#gen.emit("\tja\t.Lgpu_call_done");
        // value i past the sixth goes at [rsp + 8 * (i - 6)]
        r#gen.emit("\tmov\tr10, rsp");
        r#gen.emit("\tsub\tr10, 48");
        r#gen.emit("\tmov\tecx, 6");
        r#gen.emit(".Lgpu_call_stack:");
        r#gen.emit("\tcmp\trcx, r12");
        r#gen.emit("\tjae\t.Lgpu_call_registers");
        r#gen.emit("\tmov\trax, QWORD PTR [rbx + rcx * 8]");
        r#gen.emit("\tmov\tQWORD PTR [r10 + rcx * 8], rax");
        r#gen.emit("\tinc\trcx");
        r#gen.emit("\tjmp\t.Lgpu_call_stack");
        // a register with no value holds 0
        r#gen.emit(".Lgpu_call_registers:");
        for register in ["edi", "esi", "edx", "ecx", "r8d", "r9d"] {
            r#gen.emit(&format!("\txor\t{register}, {register}"));
        }
        let registers = ["rdi", "rsi", "rdx", "rcx", "r8", "r9"];
        for (index, register) in registers.into_iter().enumerate() {
            r#gen.emit(&format!("\tcmp\tr12, {index}"));
            r#gen.emit("\tjbe\t.Lgpu_call_go");
            r#gen.emit(&format!(
                "\tmov\t{register}, QWORD PTR [rbx + {}]",
                8 * index
            ));
        }
        r#gen.emit(".Lgpu_call_go:");
        // no values in vector registers, for a function that takes any number of them
        r#gen.emit("\txor\teax, eax");
        r#gen.emit("\tcall\tr11");
        r#gen.emit(".Lgpu_call_done:");
        leave(r#gen, &saved);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::codegen::x64::X64Generator;

    #[test]
    fn the_gpu_sys_routines_make_raw_system_calls() {
        let mut generator = X64Generator::default();
        let labels = crate::codegen::context::MODULE_ROUTINES
            .iter()
            .map(|(_, label)| *label)
            .filter(|label| label.starts_with("stone.gpu_"))
            .collect::<Vec<_>>();
        assert_eq!(labels.len(), 30);
        gpu_sys_runtime(&mut generator, &labels, 2);
        let text = &generator.output;
        for piece in [
            "stone.gpu_open_read:\n\tmov\trsi, rdi\n\tmov\trdi, -100\n\tmov\tedx, 524288\n",
            "\tmov\teax, 257\n\tsyscall\n",
            "stone.gpu_protect:\n\tmov\teax, 10\n\tsyscall\n\tret\n",
            "stone.gpu_mmap:\n\tmov\tr10, rcx\n\tmov\teax, 9\n\tsyscall\n\tret\n",
            "stone.gpu_peek32:\n\tmov\teax, DWORD PTR [rdi]\n\tret\n",
            "\tcall\tstone.str_new\n\tmov\tr13, rax\n\tmov\trdi, rax\n\tmov\trsi, rbx\n\tmov\trcx, r12\n\trep\tmovsb\n",
            "stone.gpu_poke64:\n\tmov\tQWORD PTR [rdi], rsi\n\tret\n",
            "stone.gpu_copy:\n\tmov\trcx, rdx\n\trep\tmovsb\n\tret\n",
            "stone.gpu_get_slot:\n\tmov\trax, QWORD PTR [rip + stone.gpu_slot]\n",
            "stone.gpu_get_gui_slot:\n\tmov\trax, QWORD PTR [rip + stone.gpu_gui_slot]\n",
            "stone.gpu_gui_slot:\n\t.zero\t8\n",
            // each value goes out as its low 4 bytes or all 8
            "\tmov\tDWORD PTR [rdi + rax * 4], r10d\n",
            "\tmov\tQWORD PTR [rdi + rax * 8], r10\n",
            "stone.gpu_image_address:\n\tlea\trax, [rip + stone.gpu_image]\n",
            "stone.gpu_gui_shaders_address:\n\tlea\trax, [rip + stone.gui_shaders]\n",
            "\t.balign\t16\nstone.gui_shaders:\n\t.string \"STONEGUI",
            "stone.gpu_slot:\n\t.zero\t8\n",
        ] {
            assert!(text.contains(piece), "{piece} in {text}");
        }
        // the built-in assembler encodes every line
        crate::codegen::asm::assemble(text, crate::codegen::Architecture::X64).unwrap();
    }

    #[test]
    fn windows_maps_memory_through_its_shim_and_reaches_nvcuda() {
        let mut generator = X64Generator::for_target(crate::codegen::Target::X64_WINDOWS);
        let labels = ["stone.gpu_mmap", "stone.gpu_munmap", "stone.gpu_call"];
        gpu_sys_runtime(&mut generator, &labels, 0);
        let text = &generator.output;
        assert!(
            text.contains("stone.gpu_mmap:\n\tmov\tr10, rcx\n\tcall\tstone.sys_mmap\n\tret\n"),
            "{text}"
        );
        assert!(text.contains("\tcall\tstone.sys_munmap\n"), "{text}");
        assert!(text.contains(".Lgpu_call_go:\n\tcall\tr11\n"), "{text}");
        // Linux calls with the System V convention, the values past the sixth on the stack
        let mut generator = X64Generator::default();
        gpu_sys_runtime(&mut generator, &labels, 0);
        let text = &generator.output;
        assert!(
            text.contains(".Lgpu_call_go:\n\txor\teax, eax\n\tcall\tr11\n"),
            "{text}"
        );
        assert!(text.contains("\tmov\tr9, QWORD PTR [rbx + 40]\n"), "{text}");
        assert!(text.contains("\tmov\teax, 9\n\tsyscall\n"), "{text}");
    }

    #[test]
    fn only_the_routines_called_are_emitted() {
        let mut generator = X64Generator::default();
        gpu_sys_runtime(&mut generator, &["stone.gpu_peek32"], 0);
        let text = &generator.output;
        assert!(text.contains("stone.gpu_peek32:"), "{text}");
        assert!(!text.contains("stone.gpu_open_read:"), "{text}");
        assert!(!text.contains("stone.gpu_helper:"), "{text}");
        assert!(!text.contains("stone.gpu_slot:"), "{text}");
    }

    #[test]
    fn the_table_of_shortest_lists_is_zero_until_the_planner_fills_it() {
        let labels = ["stone.gpu_min_lengths_address"];
        let mut generator = X64Generator::default();
        gpu_sys_runtime(&mut generator, &labels, 2);
        let text = &generator.output;
        let table = "\t.bss\n\t.p2align\t3\nstone.gpu_min_len:\nstone.gpu_min_len.0:\n\t.zero\t8\n\
                     stone.gpu_min_len.1:\n\t.zero\t8\n";
        assert!(text.contains(table), "{text}");
        crate::codegen::asm::assemble(text, crate::codegen::Architecture::X64).unwrap();
    }
}
