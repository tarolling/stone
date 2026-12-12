//! [`gpu_sys_runtime`] emits the routines behind the internal `gpu_sys` module on Linux, as
//! [`x64::gpu::gpu_sys_runtime`](crate::codegen::x64::gpu::gpu_sys_runtime) does.

use super::{pop_frame, push_frame};
use crate::codegen::AssemblyGenerator;

/// Emits the `gpu_sys` routines among `labels`, each taking its arguments in `x0`-`x5` and giving
/// its result in `x0`. The system calls give a negative error number on failure, as Linux returns
/// it, so these routines are for Linux only.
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
    loader_runtime(r#gen, labels);
    for &label in labels {
        let body: &[&str] = match label {
            "stone.gpu_close" => &["\tmov\tx8, #57", "\tsvc\t#0"],
            "stone.gpu_mmap" => &["\tmov\tx8, #222", "\tsvc\t#0"],
            "stone.gpu_munmap" => &["\tmov\tx8, #215", "\tsvc\t#0"],
            "stone.gpu_peek32" => &["\tldr\tw0, [x0]"],
            // a float travels as its bits, in the same registers as an int
            "stone.gpu_peek64" | "stone.gpu_peek_float" => &["\tldr\tx0, [x0]"],
            "stone.gpu_poke32" => &["\tstr\tw1, [x0]"],
            "stone.gpu_poke64" | "stone.gpu_poke_float" => &["\tstr\tx1, [x0]"],
            "stone.gpu_bytes_at" => {
                // x0 is the address and x1 the count, which x19 and x20 keep across
                // stone.str_new, and x21 the new bytes
                let saved = ["x19", "x20", "x21", "x22"];
                r#gen.emit(&format!("{label}:"));
                push_frame(r#gen, &saved);
                r#gen.emit("\tmov\tx19, x0");
                r#gen.emit("\tcmp\tx1, #0");
                r#gen.emit("\tcsel\tx20, x1, xzr, gt");
                r#gen.emit("\tmov\tx0, x20");
                r#gen.emit("\tbl\tstone.str_new");
                r#gen.emit("\tmov\tx21, x0");
                r#gen.emit("\tmov\tx9, x0");
                super::builtins::copy_bytes(r#gen, "x9", "x19", "x20", ".Lgpu_bytes_at");
                r#gen.emit("\tmov\tx0, x21");
                pop_frame(r#gen, &saved);
                continue;
            }
            "stone.gpu_copy" => {
                r#gen.emit(&format!("{label}:"));
                super::builtins::copy_bytes(r#gen, "x0", "x1", "x2", ".Lgpu_copy");
                r#gen.emit("\tret");
                continue;
            }
            "stone.gpu_get_slot" => &[
                "\tadrp\tx16, stone.gpu_slot",
                "\tldr\tx0, [x16, :lo12:stone.gpu_slot]",
            ],
            "stone.gpu_set_slot" => &[
                "\tadrp\tx16, stone.gpu_slot",
                "\tstr\tx0, [x16, :lo12:stone.gpu_slot]",
            ],
            "stone.gpu_get_gui_slot" => &[
                "\tadrp\tx16, stone.gpu_gui_slot",
                "\tldr\tx0, [x16, :lo12:stone.gpu_gui_slot]",
            ],
            "stone.gpu_set_gui_slot" => &[
                "\tadrp\tx16, stone.gpu_gui_slot",
                "\tstr\tx0, [x16, :lo12:stone.gpu_gui_slot]",
            ],
            // x0 is the address, x1 the list, x2 the first value, x3 how many, x4 the width
            "stone.gpu_store_ints" => &[
                "\tldr\tx9, [x1, #16]",
                "\tadd\tx9, x9, x2, lsl #3",
                "\tmov\tx10, #0",
                ".Lgpu_store_ints:",
                "\tcmp\tx10, x3",
                "\tb.hs\t.Lgpu_store_ints_done",
                "\tldr\tx11, [x9, x10, lsl #3]",
                "\tcmp\tx4, #4",
                "\tb.ne\t.Lgpu_store_ints_wide",
                "\tstr\tw11, [x0, x10, lsl #2]",
                "\tb\t.Lgpu_store_ints_next",
                ".Lgpu_store_ints_wide:",
                "\tstr\tx11, [x0, x10, lsl #3]",
                ".Lgpu_store_ints_next:",
                "\tadd\tx10, x10, #1",
                "\tb\t.Lgpu_store_ints",
                ".Lgpu_store_ints_done:",
            ],
            "stone.gpu_image_address" => &[
                "\tadrp\tx0, stone.gpu_image",
                "\tadd\tx0, x0, :lo12:stone.gpu_image",
            ],
            "stone.gpu_gui_shaders_address" => &[
                "\tadrp\tx0, stone.gui_shaders",
                "\tadd\tx0, x0, :lo12:stone.gui_shaders",
            ],
            "stone.gpu_plan_address" => &[
                "\tadrp\tx0, stone.gpu_plan",
                "\tadd\tx0, x0, :lo12:stone.gpu_plan",
            ],
            "stone.gpu_min_lengths_address" => &[
                "\tadrp\tx0, stone.gpu_min_len",
                "\tadd\tx0, x0, :lo12:stone.gpu_min_len",
            ],
            "stone.gpu_open_read" => &[
                "\tmov\tx1, x0",
                "\tmov\tx0, #-100", // AT_FDCWD
                "\tmov\tx2, #0",    // O_RDONLY | O_CLOEXEC
                "\tmovk\tx2, #8, lsl #16",
                "\tmov\tx3, #0",
                "\tmov\tx8, #56", // openat
                "\tsvc\t#0",
            ],
            "stone.gpu_protect" => &["\tmov\tx8, #226", "\tsvc\t#0"],
            "stone.gpu_environment" => &[
                "\tadrp\tx16, stone.envp",
                "\tldr\tx0, [x16, :lo12:stone.envp]",
            ],
            // only an x86-64 Windows program loads a library this way
            "stone.gpu_library" => &["\tmov\tx0, #0"],
            _ if LOADER.contains(&label) => continue,
            _ => continue,
        };
        r#gen.emit(&format!("{label}:"));
        for line in body {
            r#gen.emit(line);
        }
        r#gen.emit("\tret");
    }
}

/// The routines [`loader_runtime`] emits.
const LOADER: [&str; 6] = [
    "stone.gpu_helper_address",
    "stone.gpu_loaded_address",
    "stone.gpu_enter",
    "stone.gpu_dlopen",
    "stone.gpu_symbol",
    "stone.gpu_call",
];

/// The most values `gpu_sys.call` passes; a call with more gives -1 without calling.
pub const MAX_ARGS: usize = 16;

/// Emits each routine of [`LOADER`] among `labels`, through which `gpu_load.stn` starts the
/// system's dynamic loader and calls into the libraries it loads, as
/// [`x64::gpu`](crate::codegen::x64::gpu)'s `loader_runtime` describes. `stone.gpu_call` passes
/// the first eight values in `x0`-`x7` and the rest on the stack, as the arm64 procedure call
/// standard does on Linux (for a function of any number of arguments too). The stack pointer
/// is always 16-byte aligned on arm64, and stone code never uses `x18` or `d8`-`d15`, which C
/// code keeps.
fn loader_runtime(r#gen: &mut dyn AssemblyGenerator, labels: &[&str]) {
    let uses = |label: &str| labels.contains(&label);
    let emit = |r#gen: &mut dyn AssemblyGenerator, lines: &[&str]| {
        for line in lines {
            r#gen.emit(line);
        }
    };
    let switches = uses("stone.gpu_enter") || uses("stone.gpu_loaded_address");
    let calls = uses("stone.gpu_dlopen") || uses("stone.gpu_symbol");
    if switches || calls {
        emit(
            r#gen,
            &[
                "\t.bss",
                "\t.p2align\t3",
                // the addresses of dlopen, dlsym, and dlerror, then what enter saves
                "stone.gpu_dl:",
                "\t.zero\t24",
                "stone.gpu_saved:",
                "\t.zero\t104",
                "\t.text",
            ],
        );
    }
    if uses("stone.gpu_helper_address") {
        let helper = crate::codegen::gpu::helper::assembly(crate::codegen::Architecture::Arm64);
        for line in helper.lines() {
            r#gen.emit(line);
        }
        emit(
            r#gen,
            &[
                "stone.gpu_helper_address:",
                "\tadrp\tx0, stone.gpu_helper",
                "\tadd\tx0, x0, :lo12:stone.gpu_helper",
                "\tret",
            ],
        );
    }
    let saved = [
        "\tadrp\tx16, stone.gpu_saved",
        "\tadd\tx16, x16, :lo12:stone.gpu_saved",
    ];
    let pairs = [
        ("x19", "x20", 0),
        ("x21", "x22", 16),
        ("x23", "x24", 32),
        ("x25", "x26", 48),
        ("x27", "x28", 64),
        ("x29", "x30", 80),
    ];
    if switches {
        r#gen.emit("stone.gpu_enter:");
        emit(r#gen, &saved);
        for (a, b, at) in pairs {
            r#gen.emit(&format!("\tstp\t{a}, {b}, [x16, #{at}]"));
        }
        emit(
            r#gen,
            &[
                "\tmov\tx17, sp",
                "\tstr\tx17, [x16, #96]",
                "\tmov\tsp, x1",
                // the kernel starts a program with x0 0, no function for it to register at exit
                "\tmov\tx30, x0",
                "\tmov\tx0, #0",
                "\tret",
                "stone.gpu_loaded:",
                "\tadrp\tx16, stone.gpu_dl",
                "\tadd\tx16, x16, :lo12:stone.gpu_dl",
                "\tstp\tx0, x1, [x16]",
                "\tstr\tx2, [x16, #16]",
            ],
        );
        emit(r#gen, &saved);
        for (a, b, at) in pairs {
            r#gen.emit(&format!("\tldp\t{a}, {b}, [x16, #{at}]"));
        }
        emit(
            r#gen,
            &[
                "\tldr\tx17, [x16, #96]",
                "\tmov\tsp, x17",
                "\tmov\tx0, #1",
                "\tret",
                "stone.gpu_loaded_address:",
                "\tadrp\tx0, stone.gpu_loaded",
                "\tadd\tx0, x0, :lo12:stone.gpu_loaded",
                "\tret",
            ],
        );
    }
    // calls the function in x16 from a frame of its own, keeping x30
    let call_x16 = [
        "\tstp\tx29, x30, [sp, #-16]!",
        "\tmov\tx29, sp",
        "\tblr\tx16",
        "\tldp\tx29, x30, [sp], #16",
        "\tret",
    ];
    if uses("stone.gpu_dlopen") {
        emit(
            r#gen,
            &[
                "stone.gpu_dlopen:",
                "\tadrp\tx16, stone.gpu_dl",
                "\tldr\tx16, [x16, :lo12:stone.gpu_dl]",
                "\tcbz\tx16, .Lgpu_dlopen_none",
                "\tmov\tx1, #2", // RTLD_NOW
            ],
        );
        emit(r#gen, &call_x16);
        emit(r#gen, &[".Lgpu_dlopen_none:", "\tmov\tx0, #-1", "\tret"]);
    }
    if uses("stone.gpu_symbol") {
        emit(
            r#gen,
            &[
                "stone.gpu_symbol:",
                "\tadrp\tx16, stone.gpu_dl",
                "\tadd\tx16, x16, :lo12:stone.gpu_dl",
                "\tldr\tx16, [x16, #8]",
                "\tcbz\tx16, .Lgpu_symbol_none",
            ],
        );
        emit(r#gen, &call_x16);
        emit(r#gen, &[".Lgpu_symbol_none:", "\tmov\tx0, #0", "\tret"]);
    }
    if uses("stone.gpu_call") {
        let stack = 8 * (MAX_ARGS - 8);
        emit(
            r#gen,
            &[
                "stone.gpu_call:",
                "\tstp\tx29, x30, [sp, #-16]!",
                "\tmov\tx29, sp",
                "\tstp\tx19, x20, [sp, #-16]!",
            ],
        );
        r#gen.emit(&format!("\tsub\tsp, sp, #{stack}"));
        emit(
            r#gen,
            &[
                "\tmov\tx17, x0",
                "\tldr\tx19, [x1, #16]",
                "\tldr\tx20, [x1]",
                "\tmov\tx0, #-1",
            ],
        );
        r#gen.emit(&format!("\tcmp\tx20, #{MAX_ARGS}"));
        emit(
            r#gen,
            &[
                "\tb.hi\t.Lgpu_call_done",
                // value i past the eighth goes at [sp + 8 * (i - 8)]
                "\tmov\tx9, #8",
                ".Lgpu_call_stack:",
                "\tcmp\tx9, x20",
                "\tb.hs\t.Lgpu_call_registers",
                "\tldr\tx10, [x19, x9, lsl #3]",
                "\tsub\tx11, x9, #8",
                "\tstr\tx10, [sp, x11, lsl #3]",
                "\tadd\tx9, x9, #1",
                "\tb\t.Lgpu_call_stack",
                // a register with no value holds 0
                ".Lgpu_call_registers:",
            ],
        );
        for i in 0..8 {
            r#gen.emit(&format!("\tmov\tx{i}, #0"));
        }
        for i in 0..8 {
            r#gen.emit(&format!("\tcmp\tx20, #{i}"));
            r#gen.emit("\tb.ls\t.Lgpu_call_go");
            r#gen.emit(&format!("\tldr\tx{i}, [x19, #{}]", 8 * i));
        }
        emit(
            r#gen,
            &[
                ".Lgpu_call_go:",
                "\tblr\tx17",
                ".Lgpu_call_done:",
                "\tldp\tx19, x20, [x29, #-16]",
                "\tmov\tsp, x29",
                "\tldp\tx29, x30, [sp], #16",
                "\tret",
            ],
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::codegen::arm64::Arm64Generator;

    #[test]
    fn the_gpu_sys_routines_make_raw_system_calls() {
        let mut generator = Arm64Generator::default();
        let labels = crate::codegen::context::MODULE_ROUTINES
            .iter()
            .map(|(_, label)| *label)
            .filter(|label| label.starts_with("stone.gpu_"))
            .collect::<Vec<_>>();
        assert_eq!(labels.len(), 30);
        gpu_sys_runtime(&mut generator, &labels, 2);
        let text = &generator.output;
        for piece in [
            "stone.gpu_mmap:\n\tmov\tx8, #222\n\tsvc\t#0\n\tret\n",
            "stone.gpu_munmap:\n\tmov\tx8, #215\n\tsvc\t#0\n\tret\n",
            "stone.gpu_close:\n\tmov\tx8, #57\n\tsvc\t#0\n\tret\n",
            "stone.gpu_peek32:\n\tldr\tw0, [x0]\n\tret\n",
            "\tbl\tstone.str_new\n\tmov\tx21, x0\n\tmov\tx9, x0\n.Lgpu_bytes_at:\n",
            "stone.gpu_poke64:\n\tstr\tx1, [x0]\n\tret\n",
            "stone.gpu_get_slot:\n\tadrp\tx16, stone.gpu_slot\n",
            "stone.gpu_get_gui_slot:\n\tadrp\tx16, stone.gpu_gui_slot\n",
            "stone.gpu_image_address:\n\tadrp\tx0, stone.gpu_image\n",
            "stone.gpu_gui_shaders_address:\n\tadrp\tx0, stone.gui_shaders\n",
            "\t.balign\t16\nstone.gui_shaders:\n\t.string \"STONEGUI",
            "stone.gpu_slot:\n\t.zero\t8\n",
            "stone.gpu_gui_slot:\n\t.zero\t8\n",
            // each value goes out as its low 4 bytes or all 8
            "\tstr\tw11, [x0, x10, lsl #2]\n",
            "\tstr\tx11, [x0, x10, lsl #3]\n",
        ] {
            assert!(text.contains(piece), "{piece} in {text}");
        }
        // the built-in assembler encodes every line
        crate::codegen::asm::assemble(text, crate::codegen::Architecture::Arm64).unwrap();
    }

    #[test]
    fn only_the_routines_called_are_emitted() {
        let mut generator = Arm64Generator::default();
        gpu_sys_runtime(&mut generator, &["stone.gpu_peek32"], 0);
        let text = &generator.output;
        assert!(text.contains("stone.gpu_peek32:"), "{text}");
        assert!(!text.contains("stone.gpu_close:"), "{text}");
        assert!(!text.contains("stone.gpu_slot:"), "{text}");
    }
}
