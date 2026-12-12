//! The internal modules behind GPU kernels.
//!
//! A program built with GPU code runs its list arithmetic on an NVIDIA GPU when it can. The
//! planner, `gpu_plan.stn`, decides where each piece runs and which lists stay on the GPU, and
//! drives the driver, `gpu_cuda.stn`, written in stone and linked with every such build, which
//! calls NVIDIA's CUDA driver interface: `nvcuda.dll` on Windows, and on Linux `libcuda.so.1`,
//! which `gpu_load.stn` loads by starting the system's dynamic loader inside the static program.
//! They reach the system and raw memory through the internal module `gpu_sys`, and
//! `gpu_sys.on_windows()` is a constant, so a program lowers only its own system's way of
//! loading the library. The interpreter never runs kernels, so it never calls them.

use super::BuiltinDoc;

/// The name of the driver module written in stone, over NVIDIA's CUDA driver library.
pub const CUDA_MODULE: &str = "gpu_cuda";

/// The driver's stone source, which a build with GPU code links with the program.
pub const CUDA_SOURCE: &str = include_str!("gpu_cuda.stn");

/// The name of the module, written in stone, that decides where each kernel runs and calls the
/// driver.
pub const PLAN_MODULE: &str = "gpu_plan";

/// The planner's stone source, which a build with GPU code links with the program.
pub const PLAN_SOURCE: &str = include_str!("gpu_plan.stn");

/// The name of the module, written in stone, that computes kernels on the processor as a GPU
/// would, for a build that simulates its GPU.
pub const SIM_MODULE: &str = "gpu_sim";

/// The simulator's stone source.
pub const SIM_SOURCE: &str = include_str!("gpu_sim.stn");

/// The name of the internal module through which a Linux program loads NVIDIA's CUDA driver
/// library, starting the system's dynamic loader inside the program first.
pub const LOAD_MODULE: &str = "gpu_load";

/// The source of [`LOAD_MODULE`].
pub const LOAD_SOURCE: &str = include_str!("gpu_load.stn");

/// The name of the internal module through which the GPU modules reach the system.
pub const SYS_MODULE: &str = "gpu_sys";

/// What the internal module is for.
pub const SYS_MODULE_DOC: &str = "The system calls and raw memory behind GPU kernels.";

pub static SYS_DOCS: [BuiltinDoc; 31] = [
    BuiltinDoc {
        name: "gpu_sys.close",
        signature: "gpu_sys.close(fd: int)",
        description: "Closes the descriptor `fd`.",
    },
    BuiltinDoc {
        name: "gpu_sys.mmap",
        signature: "gpu_sys.mmap(address: int, length: int, protection: int, flags: int, fd: \
                    int, offset: int) -> int",
        description: "Maps `length` bytes as the system call does, returning the address, or \
                      the negative error number.",
    },
    BuiltinDoc {
        name: "gpu_sys.munmap",
        signature: "gpu_sys.munmap(address: int, length: int)",
        description: "Unmaps the `length` bytes at `address`.",
    },
    BuiltinDoc {
        name: "gpu_sys.peek32",
        signature: "gpu_sys.peek32(address: int) -> int",
        description: "Returns the 32-bit word at `address`, from 0 to 4294967295.",
    },
    BuiltinDoc {
        name: "gpu_sys.peek64",
        signature: "gpu_sys.peek64(address: int) -> int",
        description: "Returns the 64-bit word at `address`.",
    },
    BuiltinDoc {
        name: "gpu_sys.poke32",
        signature: "gpu_sys.poke32(address: int, value: int)",
        description: "Writes the low 32 bits of `value` at `address`.",
    },
    BuiltinDoc {
        name: "gpu_sys.poke64",
        signature: "gpu_sys.poke64(address: int, value: int)",
        description: "Writes `value` at `address`.",
    },
    BuiltinDoc {
        name: "gpu_sys.copy",
        signature: "gpu_sys.copy(target: int, source: int, count: int)",
        description: "Copies `count` bytes from `source` to `target`, which do not overlap.",
    },
    BuiltinDoc {
        name: "gpu_sys.state",
        signature: "gpu_sys.state() -> int",
        description: "Returns the word the driver keeps for the whole run, 0 at first.",
    },
    BuiltinDoc {
        name: "gpu_sys.set_state",
        signature: "gpu_sys.set_state(value: int)",
        description: "Sets the word `state` returns.",
    },
    BuiltinDoc {
        name: "gpu_sys.image",
        signature: "gpu_sys.image() -> int",
        description: "Returns the address of the program's GPU image, the kernels it was \
                      built with.",
    },
    BuiltinDoc {
        name: "gpu_sys.peek_float",
        signature: "gpu_sys.peek_float(address: int) -> float",
        description: "Returns the float at `address`.",
    },
    BuiltinDoc {
        name: "gpu_sys.poke_float",
        signature: "gpu_sys.poke_float(address: int, value: float)",
        description: "Writes the float `value` at `address`.",
    },
    BuiltinDoc {
        name: "gpu_sys.simulated",
        signature: "gpu_sys.simulated() -> bool",
        description: "Returns whether the build simulates its GPU for tests (`STONE_GPU_SIMULATE` \
                      set when it was built), a constant, so an `if` on it lowers one branch.",
    },
    BuiltinDoc {
        name: "gpu_sys.plan",
        signature: "gpu_sys.plan() -> int",
        description: "Returns the address of the 4096 bytes `gpu_plan` keeps for the whole \
                      run, zero at first.",
    },
    BuiltinDoc {
        name: "gpu_sys.min_lengths",
        signature: "gpu_sys.min_lengths() -> int",
        description: "Returns the address of the table of each record's shortest list worth \
                      a launch, 8 bytes per record and zero at first, which compiled code \
                      reads before each launch.",
    },
    BuiltinDoc {
        name: "gpu_sys.on_windows",
        signature: "gpu_sys.on_windows() -> bool",
        description: "Returns whether the program runs on Windows, a constant, so an `if` on \
                      it lowers one branch: `gpu_cuda` loads `nvcuda.dll` there and \
                      `libcuda.so.1` through `gpu_load` elsewhere.",
    },
    BuiltinDoc {
        name: "gpu_sys.library",
        signature: "gpu_sys.library(name: str) -> int",
        description: "Loads the DLL `name`, in ASCII and at most 259 characters, from the \
                      system directory alone and returns its handle, or 0 if it is missing \
                      (Windows only, as `nvcuda.dll` or `vulkan-1.dll`).",
    },
    BuiltinDoc {
        name: "gpu_sys.gui_state",
        signature: "gpu_sys.gui_state() -> int",
        description: "Returns the word `gui_vk` keeps its state's address in, zero at first, \
                      apart from the CUDA driver's `state`.",
    },
    BuiltinDoc {
        name: "gpu_sys.set_gui_state",
        signature: "gpu_sys.set_gui_state(value: int)",
        description: "Sets the word `gui_state` returns.",
    },
    BuiltinDoc {
        name: "gpu_sys.store_ints",
        signature: "gpu_sys.store_ints(address: int, values: list[int], start: int, count: \
                    int, width: int)",
        description: "Writes the `count` values of `values` from `start`, which must be within \
                      it, from `address` on: each its low 4 bytes if `width` is 4, or all 8.",
    },
    BuiltinDoc {
        name: "gpu_sys.bytes_at",
        signature: "gpu_sys.bytes_at(address: int, count: int) -> bytes",
        description: "Returns the `count` bytes from `address` on, or none if `count` is not \
                      positive.",
    },
    BuiltinDoc {
        name: "gpu_sys.symbol",
        signature: "gpu_sys.symbol(library: int, name: str) -> int",
        description: "Returns the address of the function `name` of the loaded `library`, or \
                      0.",
    },
    BuiltinDoc {
        name: "gpu_sys.call",
        signature: "gpu_sys.call(function: int, args: list[int]) -> int",
        description: "Calls the function at `function` with the system's C convention \
                      (Microsoft's on Windows), passing `args` (at most 16), and returns all 64 \
                      bits of what it gives.",
    },
    BuiltinDoc {
        name: "gpu_sys.open_read",
        signature: "gpu_sys.open_read(path: str) -> int",
        description: "Opens the file at `path` to read, closed on `exec`, and returns its \
                      descriptor, or the negative error number (Linux only).",
    },
    BuiltinDoc {
        name: "gpu_sys.protect",
        signature: "gpu_sys.protect(address: int, length: int, protection: int) -> int",
        description: "Sets the protection of the `length` bytes at `address`, as `mprotect` \
                      does, returning 0 or the negative error number (Linux only).",
    },
    BuiltinDoc {
        name: "gpu_sys.environment",
        signature: "gpu_sys.environment() -> int",
        description: "Returns the address of the environment the program started with, the \
                      array the auxiliary vector follows (Linux only).",
    },
    BuiltinDoc {
        name: "gpu_sys.helper",
        signature: "gpu_sys.helper() -> int",
        description: "Returns the address of the helper program through which `gpu_load` \
                      starts the system's dynamic loader (Linux only).",
    },
    BuiltinDoc {
        name: "gpu_sys.loaded",
        signature: "gpu_sys.loaded() -> int",
        description: "Returns the address the helper program calls back once glibc started, \
                      which returns from `enter` (Linux only).",
    },
    BuiltinDoc {
        name: "gpu_sys.enter",
        signature: "gpu_sys.enter(entry: int, stack: int) -> int",
        description: "Starts the code at `entry` with `stack` as its stack, as the kernel \
                      starts a program, and returns 1 once it calls back (Linux only).",
    },
    BuiltinDoc {
        name: "gpu_sys.dlopen",
        signature: "gpu_sys.dlopen(name: str) -> int",
        description: "Loads the shared library `name` with `dlopen` and returns its handle, 0 \
                      if it cannot be loaded, or -1 before the dynamic loader started (Linux \
                      only).",
    },
];

#[cfg(test)]
mod tests {
    use crate::interpreter::{Interpreter, Limits, Value};
    use crate::project::MapSources;
    use std::path::Path;

    /// Calls the planner's function `name` with `args` in the interpreter.
    fn call_plan(name: &str, args: Vec<Value>) -> Value {
        let linked = crate::project::link_with(
            Path::new("main.stn"),
            "print(1)\n",
            &MapSources::default(),
            &[super::PLAN_MODULE],
        );
        let analysis = crate::driver::analyze_linked(&linked);
        assert!(analysis.diagnostics.is_empty());
        let mut out = Vec::new();
        let mut interpreter =
            Interpreter::with_output(&mut out, Limits::DEFAULT).with_calls(analysis.calls());
        interpreter
            .call_function(&linked.module, &format!("gpu_plan.{name}"), args)
            .unwrap()
    }

    /// Calls the planner's function `name` with the ints `args`.
    fn call_ints(name: &str, args: &[i64]) -> Value {
        call_plan(name, args.iter().map(|&arg| Value::Int(arg)).collect())
    }

    fn int(value: Value) -> i64 {
        match value {
            Value::Int(n) => n,
            other => panic!("not an int: {other:?}"),
        }
    }

    #[test]
    fn a_kernel_is_launched_only_for_lists_long_enough_to_repay_reaching_the_gpu() {
        const NEVER: i64 = i64::MAX;
        // cpu, gpu, bytes in, bytes out, latency, up, down, all in femtoseconds
        let shortest = |args: [i64; 7]| int(call_ints("min_length", &args));
        // saving 1 ns an element repays a 10 us launch from 10 000 elements on
        assert_eq!(
            shortest([1_200_000, 200_000, 0, 0, 10_000_000_000, 0, 0]),
            10_000
        );
        // a part of an element still needs a whole one
        assert_eq!(
            shortest([1_200_000, 200_000, 0, 0, 10_000_000_001, 0, 0]),
            10_001
        );
        // moving 24 bytes an element at 80 000 each costs more than computing it saves
        assert_eq!(
            shortest([1_680_000, 60_000, 16, 8, 10_000_000_000, 80_000, 80_000]),
            NEVER
        );
        // a kernel heavy enough to repay the bus too
        assert_eq!(
            shortest([20_000_000, 400_000, 16, 8, 10_000_000_000, 80_000, 80_000]),
            566
        );
        // never fewer than one element
        assert_eq!(shortest([1_200_000, 200_000, 0, 0, 0, 0, 0]), 1);
    }

    #[test]
    fn a_probe_that_finds_a_slow_or_absent_gpu_makes_it_unusable() {
        let plausible = |args: [i64; 3]| match call_ints("plausible", &args) {
            Value::Bool(b) => b,
            other => panic!("not a bool: {other:?}"),
        };
        assert!(plausible([20_000_000_000, 90_000, 90_000]));
        // a launch that took nothing, or longer than 50 ms
        assert!(!plausible([0, 90_000, 90_000]));
        assert!(!plausible([60_000_000_000_000, 90_000, 90_000]));
        // transfers slower than 100 MB/s
        assert!(!plausible([20_000_000_000, 20_000_000, 90_000]));
        assert!(!plausible([20_000_000_000, 90_000, 0]));
    }

    #[test]
    fn stone_gpu_names_a_mode() {
        let mode = |setting: &str| {
            let setting = Value::Str(std::rc::Rc::new(setting.to_string()));
            int(call_plan("mode_of", vec![setting]))
        };
        // the costs decide unless the setting is one of the others
        assert_eq!(mode(""), 0);
        assert_eq!(mode("on"), 0);
        assert_eq!(mode("off"), 1);
        assert_eq!(mode("always"), 2);
        assert_eq!(mode("require"), 3);
    }

    #[test]
    fn the_planner_and_the_windows_driver_read_the_images_layout() {
        use crate::codegen::gpu::image::{DEVICE_SIZE, HEADER_SIZE, SHAPE_SIZE, VERSION};
        for source in [super::PLAN_SOURCE, super::CUDA_SOURCE] {
            assert!(source.contains(&format!("const image_version = {VERSION}\n")));
        }
        for source in [super::PLAN_SOURCE, super::CUDA_SOURCE, super::SIM_SOURCE] {
            assert!(source.contains(&format!("const shape_size = {SHAPE_SIZE}\n")));
            assert!(source.contains(&format!("const header_size = {HEADER_SIZE}\n")));
        }
        // every module finds the records and shapes after the header
        for source in [super::PLAN_SOURCE, super::CUDA_SOURCE, super::SIM_SOURCE] {
            assert!(
                !source.contains("image + 32"),
                "a module reads past the old header"
            );
            assert!(
                !source.contains("align(32 +"),
                "a module reads past the old header"
            );
            assert!(
                !source.contains("(32 + 4"),
                "a module reads past the old header"
            );
        }
        let source = super::CUDA_SOURCE;
        assert!(source.contains(&format!("const device_size = {DEVICE_SIZE}\n")));
        let max = crate::codegen::gpu::kernel::Shape::MAX_PARAMS;
        assert!(source.contains(&format!("const max_params = {max}\n")));
    }

    /// Builds `source`, which may use stone's internal modules, for `target` and runs it, under
    /// `qemu` with its sysroot if given, giving what it prints.
    #[cfg(target_os = "linux")]
    fn run_internal(
        source: &str,
        target: crate::codegen::Target,
        qemu: Option<(&str, &Path)>,
    ) -> String {
        let linked = crate::project::link_internal(
            Path::new("main.stn"),
            source,
            &MapSources::default(),
            &[super::LOAD_MODULE],
        );
        let (sources, checked) = crate::driver::check_linked(linked, &MapSources::default());
        let checked = checked.unwrap_or_else(|error| {
            let rendered: Vec<String> = error.0.iter().map(|d| sources.render(d)).collect();
            panic!("{}", rendered.join(""))
        });
        let dir =
            std::env::temp_dir().join(format!("stone-gpu-load-{}-{}", std::process::id(), target));
        std::fs::create_dir_all(&dir).unwrap();
        let exe = dir.join("main");
        crate::driver::compile_module(
            &checked,
            &sources,
            &exe,
            target,
            crate::codegen::pe::Subsystem::Console,
            &crate::driver::Gpu::default(),
            false,
        )
        .unwrap();
        let output = match qemu {
            Some((qemu, sysroot)) => std::process::Command::new(qemu)
                .arg("-L")
                .arg(sysroot)
                .arg(&exe)
                .output()
                .unwrap(),
            None => std::process::Command::new(&exe).output().unwrap(),
        };
        let _ = std::fs::remove_dir_all(&dir);
        assert!(output.status.success(), "{output:?}");
        String::from_utf8(output.stdout).unwrap()
    }

    #[test]
    #[cfg(target_os = "linux")]
    fn a_static_program_starts_glibc_and_calls_into_the_libraries_it_loads() {
        use crate::codegen::{Architecture, Target};
        let source = "use gpu_load\nuse gpu_sys\n\n\
            libc = gpu_load.load(\"libc.so.6\")\n\
            print(libc != 0)\n\
            snprintf = gpu_sys.symbol(libc, \"snprintf\")\n\
            print(snprintf != 0)\n\
            memory = gpu_sys.mmap(0, 4096, 3, 0x22, -1, 0)\n\
            format = memory + 256\n\
            i = 0\n\
            for c in \"%ld %ld %ld %ld %ld %ld %ld\".bytes():\n    \
                gpu_sys.poke32(format + i, c)\n    \
                i += 1\n\
            gpu_sys.poke32(format + i, 0)\n\
            n = gpu_sys.call(snprintf, [memory, 64, format, 1, 2, 3, 4, 5, 6, 7])\n\
            print(n)\n\
            text = []\n\
            for j in range(n):\n    \
                text.append(gpu_sys.peek32(memory + j) & 0xFF)\n\
            print(bytes(text).unwrap().text().unwrap())\n\
            print(gpu_load.load(\"libm.so.6\") != 0)\n\
            print(gpu_load.load(\"libnothing.so.0\"))\n";
        // four values past the sixth, and two past the eighth, go on the stack
        let expected = "true\ntrue\n13\n1 2 3 4 5 6 7\ntrue\n0\n";
        let host = Target::host().unwrap();
        let loader = match host.arch {
            Architecture::X64 => "/lib64/ld-linux-x86-64.so.2",
            Architecture::Arm64 => "/lib/ld-linux-aarch64.so.1",
        };
        if Path::new(loader).exists() {
            assert_eq!(run_internal(source, host, None), expected);
        } else {
            eprintln!("skipped on this machine: it has no glibc dynamic loader");
        }
        // an x86-64 machine runs an arm64 build under qemu, given an arm64 glibc
        let sysroot = std::env::var_os("STONE_AARCH64_SYSROOT")
            .map_or_else(|| "/usr/aarch64-linux-gnu".into(), std::path::PathBuf::from);
        let qemu_runs = std::process::Command::new("qemu-aarch64")
            .arg("--version")
            .output()
            .is_ok_and(|output| output.status.success());
        if host.arch == Architecture::X64
            && qemu_runs
            && sysroot.join("lib/ld-linux-aarch64.so.1").exists()
        {
            let output = run_internal(
                source,
                Target::ARM64_LINUX,
                Some(("qemu-aarch64", &sysroot)),
            );
            assert_eq!(output, expected);
        } else {
            eprintln!(
                "skipped arm64: no qemu-aarch64, or no arm64 glibc in {}",
                sysroot.display()
            );
        }
    }

    #[test]
    fn the_driver_module_checks_without_errors_or_warnings() {
        let linked = crate::project::link_with(
            Path::new("main.stn"),
            "print(1)\n",
            &MapSources::default(),
            &[super::PLAN_MODULE, super::CUDA_MODULE, super::LOAD_MODULE],
        );
        let rendered: Vec<String> = linked
            .diagnostics
            .iter()
            .chain(crate::driver::analyze_linked(&linked).diagnostics.iter())
            .filter(|d| d.span.file != crate::span::FileId(0))
            .map(|d| linked.sources.render(d))
            .collect();
        assert!(rendered.is_empty(), "{}", rendered.join(""));
    }
}
