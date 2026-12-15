//! The arm64 backend, which compiles a stone AST to GNU assembler source for AArch64 Linux or
//! macOS.
//!
//! It shares everything up to register allocation with the x86-64 backend: the AST is lowered to
//! [`ir`](crate::codegen::ir), each function's vregs are assigned registers by linear scan, and
//! `arm64/emit.rs` selects instructions. For example, `x = 42` in a function becomes
//! `mov x19, #42` if `x` was given `x19`. The runtime in `arm64/builtins.rs` mirrors
//! `x64/builtins.rs` routine for routine, under the same labels.
//!
//! Generated code follows AAPCS64 between stone functions and the runtime, except that the inline
//! release of a string or list calls a free routine that preserves every allocatable register
//! (see [`builtins::memory_runtime`]), so that it does not count as a call. The stack pointer
//! stays 16-byte aligned at every instruction, as AArch64 requires, so frames are saved in pairs.

pub mod builtins;
pub mod bytes;
pub mod cpu;
mod emit;
pub mod floats;
pub mod fs;
pub mod gpu;
mod islands;
pub mod net;
pub mod process;
pub mod sort;
pub mod thread;

use crate::ast::Mod;
use crate::codegen::context::{
    BYTES_ROUTINES, CallKind, Context, LIST_ROUTINES, MAP_ROUTINES, NET_ROUTINES, REDUCE_PIO2,
    STRING_METHOD_ROUTINES, escape, function_statics, global_label, immortal_bytes,
    immortal_string, tables, variant_statics,
};
use crate::codegen::{Architecture, AssemblyGenerator, Os, Subsystem, Target};
use crate::diagnostic::{CALLED_FROM, MAX_FRAMES};
use crate::project::SourceMap;
use crate::span::Span;
use crate::stdlib::CUT_CHARACTER;
use builtins::{Sys, system_call};
use std::path::Path;

/// Registers that carry arguments under AAPCS64, in order.
///
/// Calls between stone functions pass the first eight arguments in these registers, and store any
/// past the eighth at the bottom of the caller's frame, first argument lowest. So argument
/// `i >= 8` is at `[x29, #16 + 8 * (i - 8)]` in the callee.
const ARG_REGS: [&str; 8] = ["x0", "x1", "x2", "x3", "x4", "x5", "x6", "x7"];

/// Code generator for arm64 that emits GNU assembler source for AArch64 Linux or macOS. Only the
/// runtime's calls into the system differ between the two (see [`builtins::system_call`]).
///
/// For example, `a + b` with `a` and `b` in registers becomes one `add`.
pub struct Arm64Generator {
    output: String,
    /// What the backends share about the program being compiled.
    ctx: Context,
    /// Whether some float `%` calls `stone.fmod`, emitted after the code that uses it.
    uses_fmod: bool,
    /// The processor and system the program runs on: the system decides how the runtime calls
    /// it, and the processor's level which instructions it may use.
    target: Target,
    /// The span of the instruction being emitted, which its runtime errors point at.
    span: Span,
}

impl AssemblyGenerator for Arm64Generator {
    fn compile(&mut self, module: &Mod, output: &Path) -> std::io::Result<()> {
        let text = self.assemble(module).map_err(std::io::Error::other)?;
        crate::codegen::link(&text, output, self.target(), Subsystem::Console)
    }

    fn assemble(&mut self, module: &Mod) -> Result<String, String> {
        self.ctx.check(module)?;
        // first pass lowers to IR, and the second allocates registers and emits
        self.scan(module)?;
        crate::timing::time("emit", || {
            self.generate(module)?;
            let text = if self.ctx.threaded {
                super::thread_block::rewrite(&self.output, Architecture::Arm64)?
            } else {
                self.output.clone()
            };
            Ok(islands::islands(text, |name| self.ctx.new_label(name)))
        })
    }

    fn scan(&mut self, module: &Mod) -> Result<(), String> {
        let os = self.target().os;
        self.ctx.lower(module, os)
    }

    fn generate(&mut self, module: &Mod) -> Result<(), String> {
        self.emit("\t.text");

        // only emit the print routines if the program prints
        let prints = self.ctx.needs_print(module);
        if prints {
            self.emit("\t// Standard Library Functions");
            let strings = self.ctx.needs_strings();
            let eprints = self.ctx.uses(&["stone.text_eprint"]);
            let tasks = self.ctx.uses(&["stone.task_spawn"]);
            builtins::print(self, strings, eprints, tasks);
            if self.ctx.needs_bytes() {
                bytes::print_bytes(self);
            }
        }

        // stone functions first, then main, which the lowering puts last
        for function in std::mem::take(&mut self.ctx.program.functions) {
            self.emit_function(&function)?;
        }
        let program_tables = std::mem::take(&mut self.ctx.program.tables);
        tables(self, &program_tables, "b");

        let threaded = self.ctx.threaded;
        builtins::start_runtime(self, threaded);
        self.emit_io_runtime();
        self.emit_failures();
        self.emit_list_runtime()?;
        let formats_floats = self.ctx.prints_floats || self.ctx.uses(&["stone.str_float"]);
        let parses_floats = self.ctx.uses(&["stone.parse_float"]);
        let spec_floats = self
            .ctx
            .uses(&["stone.print_float_fixed", "stone.print_float_exp"]);
        if formats_floats {
            floats::float_runtime(self);
        }
        if spec_floats {
            floats::float_spec_runtime(self);
        }
        if parses_floats {
            floats::decimal_runtime(self);
        }
        if formats_floats || parses_floats || spec_floats {
            floats::bignum_runtime(self);
        }
        if self.ctx.uses(&["stone.str_float"]) {
            builtins::str_float_runtime(self);
        }
        if self.ctx.uses(&[REDUCE_PIO2]) {
            floats::reduce_pio2_runtime(self);
        }
        if self.uses_fmod {
            floats::fmod_runtime(self);
        }
        if self.ctx.needs_strings() {
            let appends = self.ctx.uses(&["stone.str_append"]);
            builtins::string_runtime(self, appends);
        }
        if self.ctx.counts_references {
            let enums = self.ctx.needs_enums();
            builtins::memory_runtime(self, enums);
            if enums {
                let sockets =
                    self.ctx
                        .uses(&["stone.net_connect", "stone.net_listen", "stone.net_accept"]);
                let tasks = self.ctx.uses(&["stone.task_spawn"]);
                let unique = self.ctx.uses(&["stone.enum_unique"]);
                builtins::enum_runtime(self, sockets, tasks, unique);
                if self.ctx.uses(&["stone.region_begin"]) {
                    builtins::region_runtime(self);
                }
                if tasks {
                    let features = crate::codegen::x64::thread::Features {
                        walks: self.ctx.walks_calls(),
                        counts: true,
                        random: self.ctx.uses(&[
                            "stone.random_seed",
                            "stone.random_float",
                            "stone.random_below",
                        ]),
                        prints,
                        compacts: self.ctx.uses(&["stone.map_take"]),
                    };
                    thread::thread_runtime(self, features);
                }
            }
        } else if prints {
            // the text print builds
            builtins::allocator(self);
        }
        if self.ctx.needs_env() {
            builtins::env_runtime(self);
        }
        if self.target.os == Os::MacOs {
            self.emit("\t.text");
            let text = self.output.clone();
            builtins::system_shims(self, &text);
        }

        self.emit_string_literals();
        self.emit_globals();
        // last, once all code has asked for its constants
        let ctx = std::mem::take(&mut self.ctx);
        ctx.emit_constants(self);
        self.ctx = ctx;

        if self.target.os == Os::Linux {
            // suppress the linker's executable stack warning
            self.emit("\t.section\t.note.GNU-stack,\"\",@progbits");
        }

        Ok(())
    }

    fn emit(&mut self, code: &str) {
        self.output.push_str(code);
        self.output.push('\n');
    }

    fn target(&self) -> Target {
        self.target
    }

    fn threaded(&self) -> bool {
        self.ctx.threaded
    }

    fn pooled(&self) -> bool {
        self.ctx.uses(&["stone.task_spawn"])
    }

    fn set_sources(&mut self, sources: SourceMap) {
        self.ctx.set_sources(sources);
    }

    fn set_analysis(&mut self, analysis: std::rc::Rc<crate::checker::Analysis>) {
        self.ctx.set_analysis(analysis);
    }

    fn device_kernels(&self) -> &[crate::codegen::ir::DeviceKernel] {
        &self.ctx.program.device_kernels
    }

    fn set_gpu_launch(&mut self, launch: crate::codegen::gpu::Launch) {
        self.ctx.gpu_launch = launch;
    }

    fn set_tests(&mut self, tests: Vec<String>) {
        self.ctx.tests = Some(tests);
    }

    fn set_optimizer(&mut self, options: crate::codegen::ir::opt::Options) {
        self.ctx.optimizer = options;
    }

    fn set_cache(&mut self, cache: crate::codegen::cache::Cache) {
        self.ctx.cache = Some(cache);
    }
}

impl Default for Arm64Generator {
    fn default() -> Self {
        Self::new()
    }
}

impl Arm64Generator {
    /// Returns a generator for AArch64 Linux at the baseline level.
    pub fn new() -> Self {
        Self::for_target(Target::ARM64_LINUX)
    }

    /// Returns a generator for `target`, an AArch64 target. stone writes no arm64 Windows
    /// programs ([`ARM64_WINDOWS`](crate::codegen::ARM64_WINDOWS)), so the runtime treats every
    /// system but Linux as macOS. Only Linux at Armv9 and above changes the code, using SVE
    /// ([`Self::sve`]).
    pub fn for_target(target: Target) -> Self {
        Self {
            output: String::new(),
            ctx: Context::default(),
            uses_fmod: false,
            target,
            span: Span::default(),
        }
    }

    /// Returns whether the target assumes SVE and SVE2, as Armv9 requires: on Linux at `v9` and
    /// above. macOS never does, since Apple's Armv9 processors have neither, so there `v9` emits
    /// what the baseline does.
    ///
    /// For example, it is true for `aarch64v9-linux` and false for `aarch64v9-macos` and
    /// `aarch64v8.6-linux`.
    pub fn sve(&self) -> bool {
        self.target.os == Os::Linux && self.target.level.major >= 9
    }

    /// Emits the code behind every [`Context::fail_label`] and [`Context::fail_at`], plus
    /// `stone.fail`, which writes the location of the site in `stone.site` if there is one,
    /// `error: `, the string in `x0`, a newline, and the site's excerpt to stderr, then exits
    /// with status 1. A failure with a site records it in `stone.site` first, and so does a call
    /// to one of the
    /// [`FALLIBLE_ROUTINES`](crate::codegen::context::FALLIBLE_ROUTINES), whose own failures have none.
    ///
    /// A failure whose message has holes jumps to `stone.fail_detail` instead, with `x0`
    /// pointing at the three pieces of text around them, one after another, and the ints for the
    /// holes in [`FAIL_VALUES`](emit::FAIL_VALUES), so `(index {}, length {})` prints as
    /// `(index 5, length 2)` without allocating.
    fn emit_failures(&mut self) {
        let Some(failures) = self.ctx.failures() else {
            return;
        };
        let mut pieces = Vec::new();
        for failure in failures {
            self.emit(&format!("{}:", failure.label));
            for line in &failure.setup {
                self.emit(line);
            }
            if let Some(site) = &failure.site {
                self.record_site(site);
            }
            match failure.pieces() {
                Some(texts) => {
                    let label = self.ctx.new_label("fail_pieces");
                    address(self, "x0", &label);
                    match texts.len() {
                        2 => self.emit("\tb\tstone.fail_detail1"),
                        _ => self.emit("\tb\tstone.fail_detail"),
                    }
                    let texts: Vec<String> = texts.into_iter().map(escape).collect();
                    pieces.push((label, texts));
                }
                None => {
                    let text = self.ctx.intern_string(&failure.message);
                    address(self, "x0", &text);
                    self.emit("\tb\tstone.fail");
                }
            }
        }
        let prefix = self.ctx.intern_string("error: ");
        let newline = self.ctx.intern_string("\n");
        let no_location = self.ctx.new_label("fail_message");
        let common = self.ctx.new_label("fail_common");
        let [first, second] = emit::FAIL_VALUES;
        // x21 is 0, or the number of holes of a detailed message whose pieces x0 starts and
        // whose values wait in x22 and x23, x19 and x20 hold the message and the site record,
        // x25 its excerpt, and x29 is still the frame of the code that failed, where the walk up
        // the calls starts
        self.emit("stone.fail_detail1:");
        self.emit("\tmov\tx21, #1");
        let detailed = self.ctx.new_label("fail_detailed");
        self.emit(&format!("\tb\t{detailed}"));
        self.emit("stone.fail_detail:");
        self.emit("\tmov\tx21, #2");
        self.emit(&format!("{detailed}:"));
        self.emit(&format!("\tmov\tx22, {first}"));
        self.emit(&format!("\tmov\tx23, {second}"));
        // room to write an int's digits in
        self.emit("\tsub\tsp, sp, #32");
        self.emit(&format!("\tb\t{common}"));
        self.emit("stone.fail:");
        self.emit("\tmov\tx21, #0");
        self.emit(&format!("{common}:"));
        let tasks = self.ctx.uses(&["stone.task_spawn"]);
        if tasks {
            // a task's failure is written by whoever joins it, which goes on here
            self.emit("\tadrp\tx16, stone.task");
            self.emit("\tldr\tx16, [x16, :lo12:stone.task]");
            self.emit("\tcbnz\tx16, .Lfail_in_task");
            if self.ctx.walks_calls() {
                self.emit("\tadrp\tx16, stone.main_frame");
                self.emit("\tldr\tx9, [x16, :lo12:stone.main_frame]");
                self.emit("\tadrp\tx16, stone.walk_end");
                self.emit("\tstr\tx9, [x16, :lo12:stone.walk_end]");
                self.emit("\tadrp\tx16, stone.walk_next");
                self.emit("\tstr\txzr, [x16, :lo12:stone.walk_next]");
            }
            self.emit("stone.fail_resume:");
        }
        self.emit("\tmov\tx19, x0");
        self.emit("\tadrp\tx16, stone.site");
        self.emit("\tldr\tx20, [x16, :lo12:stone.site]");
        self.emit(&format!("\tcbz\tx20, {no_location}"));
        // a site record starts with the distance to its text, the location then the excerpt
        self.emit("\tldrsw\tx9, [x20]");
        self.emit("\tadd\tx1, x20, x9");
        self.write_stderr();
        self.emit("\tadd\tx25, x1, x2");
        self.emit("\tadd\tx25, x25, #1");
        self.emit(&format!("{no_location}:"));
        address(self, "x1", &prefix);
        self.write_stderr();
        self.emit("\tmov\tx1, x19");
        self.write_stderr();
        let plain = self.ctx.new_label("fail_plain");
        self.emit(&format!("\tcbz\tx21, {plain}"));
        for value in ["x22", "x23"] {
            if value == "x23" {
                self.emit("\tcmp\tx21, #1");
                self.emit(&format!("\tb.eq\t{plain}"));
            }
            // the next piece follows the last one's terminating zero
            self.emit("\tadd\tx24, x1, x2");
            self.emit("\tadd\tx24, x24, #1");
            self.emit(&format!("\tmov\tx9, {value}"));
            self.write_int_stderr();
            self.emit("\tmov\tx1, x24");
            self.write_stderr();
        }
        self.emit(&format!("{plain}:"));
        address(self, "x1", &newline);
        self.write_stderr();
        let done = self.ctx.new_label("fail_done");
        self.emit(&format!("\tcbz\tx20, {done}"));
        self.emit("\tmov\tx1, x25");
        self.write_stderr();
        if self.ctx.walks_calls() {
            self.walk_calls(&done);
        }
        self.emit(&format!("{done}:"));
        self.emit("\tmov\tx0, #1");
        system_call(self, Sys::Exit);
        if tasks {
            let walks = self.ctx.walks_calls();
            thread::fail_in_task(self, walks);
        }

        if !pieces.is_empty() {
            self.emit("\t.section\t.rodata");
            for (label, texts) in pieces {
                self.emit(&format!("{label}:"));
                for text in texts {
                    self.emit(&format!("\t.string \"{text}\""));
                }
            }
            self.emit("\t.text");
        }
        if self.ctx.walks_calls() {
            for line in self.ctx.site_lines() {
                self.emit(&line);
            }
        }
    }

    /// Emits the end of `stone.fail` that writes the calls that led to the error, with the site
    /// record in `x20` and the frame of the code that failed in `x29`, then goes to `done`, as
    /// x86-64's `walk_calls` does: the record's inlined calls, then each return address up the
    /// frames to `main`'s that `stone.calls` lists, a run of calls from one site as one frame
    /// with a count, at most [`MAX_FRAMES`] frames, and a count of the calls past them.
    ///
    /// The walk keeps whether a stone function was entered since the last frame in `x26`, how
    /// many frames it wrote in `x27`, the frame it has not written yet in `x24` (a site record,
    /// or 0) with its count in `x23`, and the calls past the last frame in `x28`. A frame's text
    /// and count go to the routine that writes it in `x14` and `x15`.
    fn walk_calls(&mut self, done: &str) {
        let frame = self.ctx.new_label("fail_frame");
        let flush = self.ctx.new_label("fail_flush");
        let push = self.ctx.new_label("fail_push");
        let inlined = self.ctx.new_label("fail_inlined");
        let called = self.ctx.intern_string(CALLED_FROM);
        let open = self.ctx.intern_string(" (");
        let times = self.ctx.intern_string(" times)");
        let newline = self.ctx.intern_string("\n");
        let and = self.ctx.intern_string("... and ");
        let more_one = self.ctx.intern_string(" more call\n");
        let more_many = self.ctx.intern_string(" more calls\n");
        let walk = self.ctx.new_label("fail_walk");
        let scan = self.ctx.new_label("fail_scan");
        let found = self.ctx.new_label("fail_found");
        let next = self.ctx.new_label("fail_next");
        let end = self.ctx.new_label("fail_walked");
        let many = self.ctx.new_label("fail_many_more");

        self.emit("\tsub\tsp, sp, #64");
        self.emit("\tmov\tx26, #0");
        self.emit("\tmov\tx27, #0");
        self.emit("\tmov\tx23, #0");
        self.emit("\tmov\tx28, #0");
        // the calls the code that failed was inlined through
        self.emit("\tmov\tx14, x20");
        self.emit(&format!("\tbl\t{inlined}"));
        self.emit("\tmov\tx24, #0");
        self.emit(&format!("{walk}:"));
        self.emit(&format!("\tcbz\tx29, {end}"));
        let tasks = self.ctx.uses(&["stone.task_spawn"]);
        // the calls go on through each task that failed, then its joiner
        let stop = if tasks {
            "stone.walk_end"
        } else {
            "stone.main_frame"
        };
        self.emit(&format!("\tadrp\tx9, {stop}"));
        self.emit(&format!("\tldr\tx9, [x9, :lo12:{stop}]"));
        self.emit("\tcmp\tx29, x9");
        self.emit(&format!("\tb.eq\t{end}"));
        // the return address, looked up among the calls
        self.emit("\tldr\tx12, [x29, #8]");
        address(self, "x10", "stone.calls");
        self.emit("\tldr\tx11, [x10]");
        self.emit("\tadd\tx10, x10, #8");
        self.emit(&format!("{scan}:"));
        self.emit(&format!("\tcbz\tx11, {next}"));
        self.emit("\tldrsw\tx9, [x10]");
        self.emit("\tadd\tx9, x9, x10");
        self.emit("\tcmp\tx9, x12");
        self.emit(&format!("\tb.eq\t{found}"));
        self.emit("\tadd\tx10, x10, #12");
        self.emit("\tsub\tx11, x11, #1");
        self.emit(&format!("\tb\t{scan}"));
        self.emit(&format!("{found}:"));
        // x14 is the call's site record, or 0
        let no_site = self.ctx.new_label("fail_no_site");
        self.emit("\tldrsw\tx14, [x10, #8]");
        self.emit(&format!("\tcbz\tx14, {no_site}"));
        self.emit("\tadd\tx14, x14, x10");
        self.emit("\tadd\tx14, x14, #8");
        self.emit(&format!("{no_site}:"));
        self.emit("\tldr\tw9, [x10, #4]");
        let helper = self.ctx.new_label("fail_helper");
        let entered = self.ctx.new_label("fail_entered");
        let events = self.ctx.new_label("fail_events");
        self.emit(&format!("\tcmp\tw9, #{}", CallKind::Helper as u8));
        self.emit(&format!("\tb.eq\t{helper}"));
        self.emit(&format!("\tcmp\tw9, #{}", CallKind::Entered as u8));
        self.emit(&format!("\tb.eq\t{entered}"));
        self.emit(&format!("\tcmp\tw9, #{}", CallKind::Silent as u8));
        self.emit(&format!("\tb.eq\t{events}"));
        // a frame
        self.emit("\tstr\tx14, [sp]");
        self.emit(&format!("\tbl\t{push}"));
        self.emit("\tldr\tx14, [sp]");
        self.emit(&format!("\tb\t{events}"));
        // a helper's call shows only if it entered a stone function
        self.emit(&format!("{helper}:"));
        self.emit(&format!("\tcbz\tx26, {events}"));
        self.emit("\tstr\tx14, [sp]");
        self.emit(&format!("\tbl\t{push}"));
        self.emit("\tldr\tx14, [sp]");
        self.emit(&format!("\tb\t{events}"));
        self.emit(&format!("{entered}:"));
        self.emit("\tmov\tx26, #1");
        self.emit(&format!("{events}:"));
        self.emit(&format!("\tbl\t{inlined}"));
        self.emit(&format!("{next}:"));
        // up to the caller's frame, which is always higher on the stack
        self.emit("\tldr\tx9, [x29]");
        self.emit("\tcmp\tx9, x29");
        self.emit(&format!("\tb.ls\t{end}"));
        self.emit("\tmov\tx29, x9");
        self.emit(&format!("\tb\t{walk}"));
        self.emit(&format!("{end}:"));
        if tasks {
            use crate::codegen::thread_block::task::{SEGMENT_END, SEGMENT_FRAME, SEGMENT_NEXT};
            let last = self.ctx.new_label("fail_last");
            self.emit("\tadrp\tx16, stone.walk_next");
            self.emit("\tldr\tx9, [x16, :lo12:stone.walk_next]");
            self.emit(&format!("\tcbz\tx9, {last}"));
            self.emit(&format!("\tldr\tx29, [x9, #{SEGMENT_FRAME}]"));
            self.emit(&format!("\tldr\tx10, [x9, #{SEGMENT_END}]"));
            self.emit("\tadrp\tx16, stone.walk_end");
            self.emit("\tstr\tx10, [x16, :lo12:stone.walk_end]");
            self.emit(&format!("\tldr\tx10, [x9, #{SEGMENT_NEXT}]"));
            self.emit("\tadrp\tx16, stone.walk_next");
            self.emit("\tstr\tx10, [x16, :lo12:stone.walk_next]");
            self.emit(&format!("\tb\t{walk}"));
            self.emit(&format!("{last}:"));
        }
        self.emit(&format!("\tbl\t{flush}"));
        self.emit(&format!("\tcbz\tx28, {done}"));
        address(self, "x1", &and);
        self.write_stderr();
        self.emit("\tmov\tx9, x28");
        self.write_int_stderr();
        address(self, "x1", &more_one);
        self.emit("\tcmp\tx28, #1");
        self.emit(&format!("\tb.eq\t{many}"));
        address(self, "x1", &more_many);
        self.emit(&format!("{many}:"));
        self.write_stderr();
        self.emit(&format!("\tb\t{done}"));

        // writes the frame whose text x14 points at, of x15 calls, unless MAX_FRAMES are written
        let write = self.ctx.new_label("fail_frame_write");
        let single = self.ctx.new_label("fail_frame_single");
        self.emit(&format!("{frame}:"));
        self.emit(&format!("\tcmp\tx27, #{MAX_FRAMES}"));
        self.emit(&format!("\tb.lo\t{write}"));
        self.emit("\tadd\tx28, x28, x15");
        self.emit("\tret");
        self.emit(&format!("{write}:"));
        self.emit("\tstp\tx29, x30, [sp, #-16]!");
        self.emit("\tsub\tsp, sp, #32");
        self.emit("\tadd\tx27, x27, #1");
        self.emit("\tmov\tx1, x14");
        self.write_stderr();
        self.emit("\tadd\tx14, x1, x2");
        self.emit("\tadd\tx14, x14, #1");
        address(self, "x1", &called);
        self.write_stderr();
        self.emit("\tcmp\tx15, #1");
        self.emit(&format!("\tb.ls\t{single}"));
        address(self, "x1", &open);
        self.write_stderr();
        self.emit("\tmov\tx9, x15");
        self.write_int_stderr();
        address(self, "x1", &times);
        self.write_stderr();
        self.emit(&format!("{single}:"));
        address(self, "x1", &newline);
        self.write_stderr();
        self.emit("\tmov\tx1, x14");
        self.write_stderr();
        self.emit("\tadd\tsp, sp, #32");
        self.emit("\tldp\tx29, x30, [sp], #16");
        self.emit("\tret");

        // writes the frame not written yet, if there is one
        let flushed = self.ctx.new_label("fail_flushed");
        self.emit(&format!("{flush}:"));
        self.emit(&format!("\tcbz\tx23, {flushed}"));
        self.emit("\tstp\tx29, x30, [sp, #-16]!");
        self.emit("\tldrsw\tx9, [x24]");
        self.emit("\tadd\tx14, x24, x9");
        self.emit("\tmov\tx15, x23");
        self.emit(&format!("\tbl\t{frame}"));
        self.emit("\tmov\tx23, #0");
        self.emit("\tmov\tx24, #0");
        self.emit("\tldp\tx29, x30, [sp], #16");
        self.emit(&format!("{flushed}:"));
        self.emit("\tret");

        // shows the call of the site record x14: one more call of the frame not written yet if
        // it is that site's and no inlined call follows, else that frame, then this one's
        let again = self.ctx.new_label("fail_again");
        let alone = self.ctx.new_label("fail_alone");
        self.emit(&format!("{push}:"));
        self.emit("\tmov\tx26, #0");
        self.emit("\tldr\tw9, [x14, #4]");
        self.emit(&format!("\tcbnz\tw9, {alone}"));
        self.emit("\tcmp\tx14, x24");
        self.emit(&format!("\tb.eq\t{again}"));
        self.emit("\tstp\tx14, x30, [sp, #-16]!");
        self.emit(&format!("\tbl\t{flush}"));
        self.emit("\tldp\tx14, x30, [sp], #16");
        self.emit("\tmov\tx24, x14");
        self.emit("\tmov\tx23, #1");
        self.emit("\tret");
        self.emit(&format!("{again}:"));
        self.emit("\tadd\tx23, x23, #1");
        self.emit("\tret");
        self.emit(&format!("{alone}:"));
        self.emit("\tstp\tx14, x30, [sp, #-16]!");
        self.emit(&format!("\tbl\t{flush}"));
        self.emit("\tldp\tx14, x30, [sp], #16");
        self.emit("\tldrsw\tx9, [x14]");
        self.emit("\tadd\tx14, x14, x9");
        self.emit("\tmov\tx15, #1");
        self.emit(&format!("\tb\t{frame}"));

        // goes through the inlined calls of the site record x14 (or 0): a frame for each that
        // shows, and otherwise a stone function entered
        let loop_ = self.ctx.new_label("fail_inlined_loop");
        let shown = self.ctx.new_label("fail_inlined_shown");
        let step = self.ctx.new_label("fail_inlined_step");
        let out = self.ctx.new_label("fail_inlined_out");
        let none = self.ctx.new_label("fail_inlined_none");
        self.emit(&format!("{inlined}:"));
        self.emit(&format!("\tcbz\tx14, {none}"));
        self.emit("\tstp\tx29, x30, [sp, #-16]!");
        self.emit("\tldr\tw21, [x14, #4]");
        self.emit("\tadd\tx22, x14, #8");
        self.emit(&format!("{loop_}:"));
        self.emit(&format!("\tcbz\tx21, {out}"));
        self.emit("\tldr\tw9, [x22]");
        self.emit(&format!("\tcbz\tw9, {shown}"));
        self.emit("\tmov\tx26, #1");
        self.emit(&format!("\tb\t{step}"));
        self.emit(&format!("{shown}:"));
        self.emit(&format!("\tbl\t{flush}"));
        self.emit("\tldrsw\tx9, [x22, #4]");
        self.emit("\tadd\tx14, x22, x9");
        self.emit("\tadd\tx14, x14, #4");
        self.emit("\tmov\tx15, #1");
        self.emit(&format!("\tbl\t{frame}"));
        self.emit("\tmov\tx26, #0");
        self.emit(&format!("{step}:"));
        self.emit("\tadd\tx22, x22, #8");
        self.emit("\tsub\tx21, x21, #1");
        self.emit(&format!("\tb\t{loop_}"));
        self.emit(&format!("{out}:"));
        self.emit("\tldp\tx29, x30, [sp], #16");
        self.emit(&format!("{none}:"));
        self.emit("\tret");
    }

    /// Writes the zero-terminated string at `x1` to stderr, leaving its length in `x2` and `x1`
    /// unchanged.
    fn write_stderr(&mut self) {
        self.emit("\tmov\tx2, #0");
        let length = self.ctx.new_label("fail_length");
        let write = self.ctx.new_label("fail_write");
        self.emit(&format!("{length}:"));
        self.emit("\tldrb\tw9, [x1, x2]");
        self.emit(&format!("\tcbz\tw9, {write}"));
        self.emit("\tadd\tx2, x2, #1");
        self.emit(&format!("\tb\t{length}"));
        self.emit(&format!("{write}:"));
        self.emit("\tmov\tx0, #2"); // stderr
        system_call(self, Sys::Write);
    }

    /// Writes the int in `x9` to stderr in decimal, as `print` writes it, into the 32 bytes at
    /// `sp`. Clobbers `x0`-`x2` and `x9`-`x13`.
    ///
    /// For example, `-12` writes `-12`.
    fn write_int_stderr(&mut self) {
        let digits = self.ctx.new_label("fail_digits");
        let digit = self.ctx.new_label("fail_digit");
        let write = self.ctx.new_label("fail_int_write");
        // digits are written backwards from the end of the room
        self.emit("\tadd\tx1, sp, #32");
        self.emit("\tmov\tx10, #0"); // negative flag
        self.emit("\tcmp\tx9, #0");
        self.emit(&format!("\tb.ge\t{digits}"));
        // negating the minimum leaves it unchanged, which unsigned division still reads correctly
        self.emit("\tneg\tx9, x9");
        self.emit("\tmov\tx10, #1");
        self.emit(&format!("{digits}:"));
        self.emit("\tmov\tx11, #10");
        self.emit(&format!("{digit}:"));
        self.emit("\tudiv\tx12, x9, x11");
        self.emit("\tmsub\tx13, x12, x11, x9");
        self.emit("\tadd\tx13, x13, #48"); // '0'
        self.emit("\tstrb\tw13, [x1, #-1]!");
        self.emit("\tmov\tx9, x12");
        self.emit(&format!("\tcbnz\tx9, {digit}"));
        self.emit(&format!("\tcbz\tx10, {write}"));
        self.emit("\tmov\tx13, #45"); // '-'
        self.emit("\tstrb\tw13, [x1, #-1]!");
        self.emit(&format!("{write}:"));
        self.emit("\tadd\tx2, sp, #32");
        self.emit("\tsub\tx2, x2, x1");
        self.emit("\tmov\tx0, #2"); // stderr
        system_call(self, Sys::Write);
    }

    /// Records the site record `site` in `stone.site`, for `stone.fail` to point at, using only
    /// `x16` and `x17`.
    fn record_site(&mut self, site: &str) {
        address(self, "x16", site);
        self.emit("\tadrp\tx17, stone.site");
        self.emit("\tstr\tx16, [x17, :lo12:stone.site]");
    }

    /// Emits the routines behind input, `args`, the `os` module, parsing, `str`, and the string
    /// methods that the program calls, before the failures, since some of them fail through `stone.fail`.
    fn emit_io_runtime(&mut self) {
        let input: Vec<&str> = ["stone.input", "stone.eof"]
            .into_iter()
            .filter(|label| self.ctx.uses(&[label]))
            .collect();
        if !input.is_empty() {
            builtins::io_runtime(self, &input);
        }
        if self.ctx.uses(&["stone.args"]) {
            builtins::args_runtime(self);
        }
        // os.run shares the fs routines' pieces, so it comes with them
        let (run, os): (Vec<&str>, Vec<&str>) = self
            .ctx
            .module_routines("stone.os_")
            .into_iter()
            .partition(|label| *label == "stone.os_run");
        if !os.is_empty() {
            let cwd_failure = self
                .ctx
                .failure_of("stone.os_cwd", crate::stdlib::os::CWD_FAILURE);
            let random_failure = self
                .ctx
                .failure_of("stone.os_random_bytes", crate::stdlib::os::RANDOM_FAILED);
            let tasks = self.ctx.uses(&["stone.task_spawn"]);
            builtins::os_runtime(self, &os, (&cwd_failure, &random_failure), tasks);
        }
        let mut fs = self.ctx.module_routines("stone.fs_");
        fs.extend(run);
        fs.extend(
            NET_ROUTINES
                .into_iter()
                .filter(|label| self.ctx.uses(&[label])),
        );
        if self.ctx.uses(&["stone.bytes_text"]) {
            fs.push("stone.bytes_text");
        }
        if !fs.is_empty() {
            fs::fs_runtime(self, &fs);
        }
        let gpu = self.ctx.module_routines("stone.gpu_");
        if !gpu.is_empty() {
            let records = self.ctx.program.device_kernels.len();
            gpu::gpu_sys_runtime(self, &gpu, records);
        }
        let random: Vec<&str> = [
            "stone.random_seed",
            "stone.random_float",
            "stone.random_below",
        ]
        .into_iter()
        .filter(|label| self.ctx.uses(&[label]))
        .collect();
        if !random.is_empty() {
            builtins::random_runtime(self, &random);
        }
        let time = self.ctx.module_routines("stone.time_");
        if !time.is_empty() {
            let negative = self
                .ctx
                .failure_of("stone.time_sleep", crate::stdlib::time::SLEEP_NEGATIVE);
            let too_large = self
                .ctx
                .failure_of("stone.time_sleep", crate::stdlib::time::SLEEP_TOO_LARGE);
            builtins::time_runtime(self, &time, (&negative, &too_large));
        }
        let parsing: Vec<&str> = [
            "stone.parse_int",
            "stone.parse_float",
            "stone.map_missing_str",
        ]
        .into_iter()
        .filter(|label| self.ctx.uses(&[label]))
        .collect();
        if !parsing.is_empty() {
            builtins::parse_runtime(self, &parsing);
            self.ctx.needs_fail = true;
        }
        if self.ctx.uses(&["stone.str_int", "stone.str_bool"]) {
            builtins::conversion_runtime(self);
        }
        let methods: Vec<&str> = STRING_METHOD_ROUTINES
            .iter()
            .copied()
            .filter(|label| self.ctx.uses(&[label]))
            .collect();
        if !methods.is_empty() {
            let empty_separator = self.ctx.failure_of("stone.str_split", "empty separator");
            let cut_character = match self.ctx.uses(&["stone.str_at", "stone.str_slice_of"]) {
                true => self.ctx.fail_label(CUT_CHARACTER),
                false => String::new(),
            };
            builtins::string_methods(self, &methods, &empty_separator, &cut_character);
        }
        let bytes: Vec<&str> = BYTES_ROUTINES
            .iter()
            .copied()
            .filter(|label| self.ctx.uses(&[label]))
            .collect();
        if !bytes.is_empty() {
            bytes::bytes_runtime(self, &bytes);
        }
    }

    /// Emits the list runtime and every list printer `print` asked for, if the program uses lists.
    fn emit_list_runtime(&mut self) -> Result<(), String> {
        if !self.ctx.needs_lists() {
            return Ok(());
        }
        let maps_shrink = self.ctx.uses(&["stone.map_take"]);
        let threaded = self.ctx.threaded;
        builtins::list_runtime(self, maps_shrink, threaded);
        let methods: Vec<&str> = LIST_ROUTINES
            .iter()
            .copied()
            .filter(|label| self.ctx.uses(&[label]))
            .collect();
        builtins::list_methods(self, &methods, threaded);
        if self.ctx.uses(MAP_ROUTINES) {
            let strings = self.ctx.needs_strings();
            let tasks = self.ctx.uses(&["stone.task_spawn"]);
            builtins::map_runtime(self, strings, tasks);
        }
        for (label, element) in self.ctx.list_printers()? {
            builtins::print_list(self, &label, &element);
        }
        Ok(())
    }

    /// Emits every interned string literal as an immortal string (see [`immortal_string`]), in
    /// `.data`, since retaining and releasing a string writes its count.
    fn emit_string_literals(&mut self) {
        let literals = self.ctx.string_literals();
        let bytes = self.ctx.bytes_literals();
        let statics = std::mem::take(&mut self.ctx.variant_statics);
        let functions = std::mem::take(&mut self.ctx.function_statics);
        if literals.is_empty() && bytes.is_empty() && statics.is_empty() && functions.is_empty() {
            return;
        }

        self.emit("");
        self.emit("\t.data");
        for (label, text) in literals {
            immortal_string(self, &label, &text);
        }
        for (label, bytes) in bytes {
            immortal_bytes(self, &label, &bytes);
        }
        variant_statics(self, &statics);
        function_statics(self, &functions);
        self.emit("");
    }

    /// Emits the `.bss` data: the count of active calls, the count of live objects if the program
    /// has strings or lists, and a zeroed 8-byte slot for each global variable, plus a flag that
    /// is set once the global is assigned.
    ///
    /// For example, `total = 1` at the top level produces `g.total` and `g.total.set`.
    fn emit_globals(&mut self) {
        self.emit("\t.bss");
        self.emit("\t.p2align\t3");
        self.emit("stone.call_depth:");
        self.emit("\t.zero\t8");
        if self.ctx.walks_calls() {
            // the frame of `main`, where a runtime error's walk up the calls stops
            self.emit("stone.main_frame:");
            self.emit("\t.zero\t8");
        }
        if self.ctx.failures().is_some() {
            // the site a runtime error points at, or 0
            self.emit("stone.site:");
            self.emit("\t.zero\t8");
        }
        if self.ctx.counts_references {
            self.emit("stone.live:");
            self.emit("\t.zero\t8");
            // the lists waiting to be freed, linked through their capacities, and whether
            // `stone.free_list` is freeing them
            self.emit("stone.lists_pending:");
            self.emit("\t.zero\t8");
            self.emit("stone.freeing_lists:");
            self.emit("\t.zero\t8");
        }
        if self.ctx.counts_references && self.ctx.needs_enums() {
            // the enum values waiting to be freed, linked through their tags, and whether
            // `stone.free_enum` is freeing them
            self.emit("stone.free_pending:");
            self.emit("\t.zero\t8");
            self.emit("stone.freeing:");
            self.emit("\t.zero\t8");
        }
        if self.ctx.uses(&["stone.args"]) {
            // main saves its argc and argv here for args()
            self.emit("stone.argc:");
            self.emit("\t.zero\t8");
            self.emit("stone.argv:");
            self.emit("\t.zero\t8");
        }
        if self.ctx.needs_env() {
            // and its environment here for stone.getenv
            self.emit("stone.envp:");
            self.emit("\t.zero\t8");
        }
        for name in self.ctx.program.globals.clone() {
            let label = global_label(&name);
            self.emit(&format!("{label}:"));
            self.emit("\t.zero\t8");
            self.emit(&format!("{label}.set:"));
            self.emit("\t.zero\t8");
        }
        self.emit("\t.text");
    }
}

/// Emits code that puts the address of `symbol` in `reg`, which works wherever the executable is
/// loaded.
///
/// For example, `address(gen, "x0", ".Lstone_true")` emits `adrp x0, .Lstone_true` and
/// `add x0, x0, :lo12:.Lstone_true`.
fn address(r#gen: &mut dyn AssemblyGenerator, reg: &str, symbol: &str) {
    r#gen.emit(&format!("\tadrp\t{reg}, {symbol}"));
    r#gen.emit(&format!("\tadd\t{reg}, {reg}, :lo12:{symbol}"));
}

/// Emits the start of a frame: it saves the frame pointer and link register, points `x29` at
/// them, and saves `saved` below them in pairs, so the stack stays 16-byte aligned. An odd
/// register out gets 16 bytes of its own.
///
/// For example, `push_frame(gen, &["x19", "x20", "x21"])` emits three stores: the frame record,
/// `x19` and `x20` together, then `x21`.
fn push_frame(r#gen: &mut dyn AssemblyGenerator, saved: &[&str]) {
    r#gen.emit("\tstp\tx29, x30, [sp, #-16]!");
    r#gen.emit("\tmov\tx29, sp");
    for pair in saved.chunks(2) {
        match pair {
            [a, b] => r#gen.emit(&format!("\tstp\t{a}, {b}, [sp, #-16]!")),
            _ => r#gen.emit(&format!("\tstr\t{}, [sp, #-16]!", pair[0])),
        }
    }
}

/// Emits the end of a frame that [`push_frame`] started with the same `saved`, restoring every
/// register it saved, then returns.
fn pop_frame(r#gen: &mut dyn AssemblyGenerator, saved: &[&str]) {
    let pairs = saved.len().div_ceil(2);
    if pairs == 0 {
        r#gen.emit("\tmov\tsp, x29");
    } else {
        r#gen.emit(&format!("\tsub\tsp, x29, #{}", 16 * pairs));
    }
    for pair in saved.chunks(2).rev() {
        match pair {
            [a, b] => r#gen.emit(&format!("\tldp\t{a}, {b}, [sp], #16")),
            _ => r#gen.emit(&format!("\tldr\t{}, [sp], #16", pair[0])),
        }
    }
    r#gen.emit("\tldp\tx29, x30, [sp], #16");
    r#gen.emit("\tret");
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::codegen::context::function_label;
    use crate::driver::parse_program;

    /// Parses and assembles `source`.
    fn assemble(source: &str) -> Result<String, String> {
        let module = parse_program(source).map_err(|e| e.to_string())?;
        Arm64Generator::new().assemble(&module)
    }

    /// Returns the assembly of stone function `name`, from its label to the next function's.
    fn function_text(assembly: &str, name: &str) -> String {
        let start = assembly
            .find(&format!("{}:\n", function_label(name)))
            .unwrap();
        let rest = &assembly[start..];
        let end = ["\nfn.", "\n\t.globl\tmain"]
            .iter()
            .filter_map(|next| rest.find(next))
            .min()
            .unwrap_or(rest.len());
        rest[..end].to_string()
    }

    const LCG: &str = "fn lcg(rounds: int) -> int:\n    x = 1\n    total = 0\n    i = 0\n    \
                       while i < rounds:\n        x = x * 1103515245 + 12345\n        \
                       x = x - (x / 2147483648) * 2147483648\n        \
                       total = total + x / 65536\n        i = i + 1\n    ret total\n\
                       print(lcg(20))\n";

    const FIB: &str = "fn fib(n: int) -> int:\n    if n < 2:\n        ret n\n    \
                       ret fib(n - 1) + fib(n - 2)\nprint(fib(10))\n";

    #[test]
    fn a_base_case_returns_before_the_frame_is_made() {
        let fib = function_text(&assemble(FIB).unwrap(), "fib");
        let lines: Vec<&str> = fib.lines().collect();
        // the test on n and the return of n come first, from the argument register
        assert_eq!(lines[1], "\tcmp\tx0, #2", "{fib}");
        assert!(lines[2].starts_with("\tb.ge\t.Lframe_"), "{fib}");
        assert_eq!(lines[3], "\tret", "{fib}");
        assert!(lines[4].starts_with(".Lframe_"), "{fib}");
    }

    #[test]
    fn an_append_with_room_stores_without_a_call() {
        let fill = function_text(&assemble("fn fill(n: int) -> list[int]:\n    xs = []\n    for i in range(n):\n        xs.append(i)\n    ret xs\nprint(fill(3))\n").unwrap(), "fill");
        // the call only grows the list, after the store is skipped
        let store = fill.find("\tstr\tx1, [x10, x9, lsl #3]").expect(&fill);
        let call = fill.find("\tbl\tstone.list_append").expect(&fill);
        assert!(fill[..store].contains("\tb.ge\t.Lappend_grow"), "{fill}");
        assert!(store < call, "{fill}");
    }

    /// Parses and assembles `source` for `target`, such as `aarch64v9-linux`.
    fn assemble_for(source: &str, target: &str) -> String {
        let module = parse_program(source).unwrap();
        Arm64Generator::for_target(target.parse().unwrap())
            .assemble(&module)
            .unwrap()
    }

    const LIST_ARITHMETIC: &str = "fn f(a: float, x: list[float], y: list[float]) -> \
                                   list[float]:\n    ret -(a * x) / y\n\
                                   fn g(x: list[int], y: list[int]) -> list[int]:\n    \
                                   ret -(x * y) + 3\n\
                                   print(f(2.0, [1.0], [2.0]), g([1], [2]))\n";

    #[test]
    fn arithmetic_on_lists_uses_sve_on_linux_from_armv9() {
        let sve = assemble_for(LIST_ARITHMETIC, "aarch64v9-linux");
        assert!(!sve.contains(".2d"), "{sve}");
        let f = function_text(&sve, "f");
        // one loop for the whole list, the last group under a partial predicate
        assert_eq!(f.matches("\twhilelo\tp0.d, x10, x11").count(), 2, "{f}");
        assert!(
            f.contains("\tincd\tx10\n\twhilelo\tp0.d, x10, x11\n\tb.mi\t"),
            "{f}"
        );
        assert!(f.contains("\tdup\tz"), "{f}");
        assert!(f.contains("p0/z, ["), "{f}");
        assert!(f.contains("\tst1d\t{z"), "{f}");
        // a zero divisor stops the group before it divides
        let compare = f.find("\tfcmeq\tp1.d, p0/z, z").unwrap();
        let test = f.find("\tptest\tp0, p1.b\n\tb.ne\t").unwrap();
        let divide = f.find("\tfdiv").unwrap();
        assert!(compare < test && test < divide, "{f}");
        assert!(f.contains("\tfneg\tz"), "{f}");
        // ints multiply in vectors, which NEON cannot
        let g = function_text(&sve, "g");
        assert!(g.contains("\tmul\tz"), "{g}");
        assert!(g.contains("\tneg\tz"), "{g}");
        // and the program checks for SVE2 before main
        let start = &sve[sve.find("_start:").unwrap()..];
        let check = start.find("\ttbz\tx12, #1, ").unwrap();
        assert!(check < start.find("\tbl\tmain").unwrap(), "{start}");
        assert!(sve.contains("needs an aarch64 v9 processor with SVE2"));
    }

    #[test]
    fn apple_and_older_processors_keep_neon() {
        for target in ["aarch64-linux", "aarch64v8.6-linux", "aarch64v9-macos"] {
            let neon = assemble_for(LIST_ARITHMETIC, target);
            for sve in ["whilelo", "ld1d", "st1d", "ptest", "incd", "\tdup\tz"] {
                assert!(!neon.contains(sve), "{sve} for {target}");
            }
            assert!(!neon.contains("SVE2"), "{target}");
            assert!(function_text(&neon, "f").contains(".2d"), "{target}");
            // nothing multiplies ints two at a time, so the single loop does everything
            let g = function_text(&neon, "g");
            assert!(
                !g.contains(".2d") && !g.contains("lsr\tx11"),
                "{target}: {g}"
            );
        }
    }

    #[test]
    fn assemble_returns_assembly_text() {
        let assembly = assemble("print(1)\n").unwrap();
        assert!(assembly.contains("main:"), "{assembly}");
        assert!(assembly.contains("\tbl\tstone.print_int"), "{assembly}");
        assert!(!assembly.contains("intel_syntax"), "{assembly}");
    }

    #[test]
    fn invalid_programs_are_rejected_before_code_generation() {
        assert_eq!(
            assemble("x = 1 + \"a\"\n"),
            Err("1:9: error[E0005]: expected int, found str".to_string())
        );
    }

    #[test]
    fn arguments_past_the_eighth_go_on_the_stack() {
        // recursive, so the call is not inlined
        let source = "fn f(a: int, b: int, c: int, d: int, e: int, g: int, h: int, i: int, j: int, k: int) -> int:\n    \
                      if a > 1:\n        ret f(a - 1, b, c, d, e, g, h, i, j, k)\n    ret k - j\n\
                      print(f(1, 2, 3, 4, 5, 6, 7, 8, 9, 10))\n";
        let assembly = assemble(source).unwrap();
        let f = function_text(&assembly, "f");
        assert!(f.contains("[x29, #16]"), "{f}");
        assert!(f.contains("[x29, #24]"), "{f}");
        assert!(assembly.contains("[sp, #8]"), "{assembly}");
    }

    #[test]
    fn division_by_a_power_of_two_shifts_instead_of_dividing() {
        let assembly = assemble("x = int(\"7\").unwrap()\nprint(x / 8, x / -2)\n").unwrap();
        assert!(!assembly.contains("sdiv"), "{assembly}");
        assert!(assembly.contains(", #3\n"), "{assembly}");
        assert!(!assembly.contains("division by zero"), "{assembly}");
    }

    #[test]
    fn modulo_by_a_power_of_two_shifts_instead_of_dividing() {
        let assembly = assemble("x = int(\"7\").unwrap()\nprint(x % 8, x % -2, x % 1)\n").unwrap();
        assert!(!assembly.contains("sdiv"), "{assembly}");
        assert!(assembly.contains("\tlsl\tx9, x9, #3"), "{assembly}");
        assert!(!assembly.contains("division by zero"), "{assembly}");
    }

    #[test]
    fn division_by_a_variable_keeps_both_checks() {
        for divisor in ["y", "0", "-1"] {
            let source = format!(
                "x = int(\"7\").unwrap()\ny = int(\"2\").unwrap()\nprint(x / {divisor}, x % {divisor})\n"
            );
            let assembly = assemble(&source).unwrap();
            assert!(assembly.contains("\tsdiv\t"), "{divisor}");
            assert!(assembly.contains("division by zero"), "{divisor}");
            assert!(
                assembly.contains("integer overflow in division"),
                "{divisor}"
            );
        }
        let constant = assemble("x = int(\"7\").unwrap()\nprint(x / 10, x % 10)\n").unwrap();
        assert!(constant.contains("\tmsub\t"), "{constant}");
        assert!(constant.contains("\tsmulh\t"), "{constant}");
        assert!(!constant.contains("\tsdiv\t"), "{constant}");
        assert!(!constant.contains("division by zero"), "{constant}");
    }

    #[test]
    fn a_float_that_crosses_calls_gets_a_vector_register_in_a_loop_that_calls_nothing() {
        let source = "fn scale(xs: list[float], k: float, m: float) -> float:\n    print(\"start\")\n    \
                      t = 0.0\n    for x in xs:\n        t += x * k + m\n    print(\"end\")\n    \
                      ret t * k + m\n\
                      print(scale([1.0, 2.0], 2.0, 0.5))\n";
        let scale = function_text(&assemble(source).unwrap(), "scale");
        // the loop's block, from its label to the next, reads `k`, `m`, and `t` from vector
        // registers, so it moves no float in from a general register
        let lines: Vec<&str> = scale.lines().collect();
        let at = lines
            .iter()
            .position(|line| line.contains("\tfmul"))
            .unwrap();
        let start = (0..at).rev().find(|&i| lines[i].ends_with(':')).unwrap();
        let end = (at..lines.len())
            .find(|&i| lines[i].ends_with(':'))
            .unwrap_or(lines.len());
        let body = lines[start..end].join("\n");
        let moves_in = body
            .lines()
            .any(|line| line.contains("\tfmov\td") && line.contains(", x"));
        assert!(!moves_in, "{scale}");
    }

    #[test]
    fn float_comparisons_use_conditions_that_are_false_for_nan() {
        let assembly = assemble(
            "a = 1.5\nc = float(\"1.5\").unwrap()\nb = -c * 2.0 + c / c\nprint(a < b, a <= b)\n",
        )
        .unwrap();
        for instruction in [
            "\tfmul\t", "\tfadd\t", "\tfdiv\t", "\tfcmp\t", "mi\n", "ls\n",
        ] {
            assert!(assembly.contains(instruction), "{instruction}");
        }
        // a float divisor that may be zero is checked
        assert!(assembly.contains("division by zero"));
    }

    #[test]
    fn float_constants_load_from_rodata_unless_fmov_encodes_them() {
        let source = "fn f(x: float) -> float:\n    ret x * 0.1 + x * 0.5 - 0.1\nprint(f(2.0))\n";
        let assembly = assemble(source).unwrap();
        let f = function_text(&assembly, "f");
        // 0.1 needs every bit, so it is read once from the pool for each use
        let label = ".Lf64_3fb999999999999a";
        assert_eq!(
            f.matches(&format!("[x16, :lo12:{label}]")).count(),
            2,
            "{f}"
        );
        assert!(assembly.contains(&format!("{label}:\n\t.quad\t4591870180066957722")));
        assert!(f.contains("\tfmov\td"), "{f}");
        assert!(f.contains(", #0.5\n"), "{f}");
        assert!(!f.contains("\tmovk\t"), "{f}");
    }

    #[test]
    fn float_remainders_call_the_register_preserving_fmod() {
        let assembly = assemble("x = 2.5\nprint(x % 0.75, x ** 3)\n").unwrap();
        assert!(assembly.contains("\tbl\tstone.fmod"), "{assembly}");
        assert!(assembly.contains("stone.fmod:"), "{assembly}");
        assert!(!assembly.contains("\tbl\tpow"), "{assembly}");
    }

    #[test]
    fn converting_a_float_to_an_int_is_checked() {
        let assembly = assemble(
            "x = float(\"2.5\").unwrap()\nn = int(\"2\").unwrap()\nprint(int(x), float(n))\n",
        )
        .unwrap();
        assert!(assembly.contains("\tfcvtzs\t"), "{assembly}");
        assert!(assembly.contains("\tscvtf\t"), "{assembly}");
        assert!(assembly.contains("cannot convert float to int"));
    }

    #[test]
    fn list_indexing_checks_bounds_inline() {
        let assembly = assemble("xs = [1, 2]\nxs[0] = xs[-1]\nprint(xs[1])\n").unwrap();
        assert!(assembly.contains("list index out of range"), "{assembly}");
        assert!(assembly.contains("lsl #3]"), "{assembly}");
    }

    #[test]
    fn a_call_free_loop_keeps_its_variables_in_registers() {
        let lcg = function_text(&assemble(LCG).unwrap(), "lcg");
        let spills = lcg
            .lines()
            .filter(|line| line.starts_with("\tldr\t") || line.starts_with("\tstr\t"))
            .filter(|line| line.contains("[sp, #"));
        assert_eq!(spills.count(), 0, "{lcg}");
    }

    #[test]
    fn arguments_are_computed_in_their_argument_registers() {
        let fib = function_text(&assemble(FIB).unwrap(), "fib");
        // each call checks the depth just before it, which only uses x16 and x17
        let fib: String = fib
            .lines()
            .filter(|line| {
                !line.contains("stone.call_depth")
                    && !line.starts_with("\tb.ge\t.Lfail")
                    && !line.starts_with("\tcmp\tx17, ")
            })
            .map(|line| format!("{line}\n"))
            .collect();
        assert!(fib.contains(", #1\n\tbl\tfn.fib"), "{fib}");
        assert!(fib.contains(", #2\n\tbl\tfn.fib"), "{fib}");
        assert!(fib.contains("\tsub\tx0, "), "{fib}");
    }

    #[test]
    fn functions_save_exactly_the_callee_saved_registers_they_use() {
        let fib = function_text(&assemble(FIB).unwrap(), "fib");
        let mut saved = 0;
        for n in 19..=28 {
            let reg = format!("x{n}");
            let used = fib.contains(&format!(", {reg}")) || fib.contains(&format!("\t{reg},"));
            let pushed = fib.contains(&format!("\tstp\t{reg}, "))
                || fib.contains(&format!(", {reg}, [sp, #-16]!"))
                || fib.contains(&format!("\tstr\t{reg}, [sp, #-16]!"));
            assert_eq!(used, pushed, "{reg} in\n{fib}");
            saved += used as usize;
        }
        // n and the first call's result both live across a call
        assert!(saved >= 2, "{fib}");
    }

    #[test]
    fn the_stack_pointer_only_moves_by_multiples_of_sixteen() {
        let source = "fn f(a: int, b: int, c: int, d: int, e: int, g: int, h: int, i: int, j: int) -> int:\n    s = \"x\" + str(j)\n    \
                      print(s, a + b + c + d + e + g + h + i)\n    ret 0\n\
                      f(1, 2, 3, 4, 5, 6, 7, 8, 9)\nprint(input(\"?\"), args(), 1.5 % 1.0)\n";
        let assembly = assemble(source).unwrap();
        for line in assembly.lines() {
            let moves_sp = line.starts_with("\tsub\tsp, sp, #")
                || line.starts_with("\tadd\tsp, sp, #")
                || line.contains("[sp, #-")
                || line.contains("[sp], #");
            if !moves_sp {
                continue;
            }
            let amount: i64 = line
                .rsplit('#')
                .next()
                .and_then(|n| n.trim_end_matches('!').trim_end_matches(']').parse().ok())
                .unwrap_or_else(|| panic!("no amount in {line}"));
            assert_eq!(amount % 16, 0, "{line}");
        }
    }

    /// Links and assembles `source`, so that it can `use os`.
    fn assemble_linked(source: &str) -> String {
        let (_, module) = crate::driver::load(
            Path::new("main.stn"),
            source,
            &crate::project::MapSources::default(),
        );
        Arm64Generator::new()
            .assemble(&module.unwrap().module)
            .unwrap()
    }

    #[test]
    fn fs_routines_are_only_emitted_when_used() {
        let plain = assemble_linked("use fs\nprint(1)\n");
        assert!(!plain.contains("stone.fs_"), "{plain}");

        // exists cannot fail, so it needs none of the error tables
        let exists = assemble_linked("use fs\nprint(fs.exists(\"a\"))\n");
        assert!(exists.contains("stone.fs_exists:"), "{exists}");
        assert!(!exists.contains(".Lfs_err:"), "{exists}");
        assert!(!exists.contains("stone.fs_read:"), "{exists}");

        let read = assemble_linked("use fs\nprint(fs.read(\"a\"))\n");
        for label in [
            "stone.fs_read:",
            ".Lfs_err:",
            ".Lfs_utf8:",
            "stone.str_int:",
        ] {
            assert!(read.contains(label), "{label} in {read}");
        }
        assert!(!read.contains("stone.fs_list_dir:"), "{read}");

        let list = assemble_linked("use fs\nprint(fs.list_dir(\".\"))\n");
        for label in ["stone.fs_list_dir:", "stone.list_sort_str:"] {
            assert!(list.contains(label), "{label} in {list}");
        }
    }

    #[test]
    fn os_run_is_only_emitted_when_used_and_shares_the_fs_pieces() {
        let plain = assemble_linked("use os\nprint(os.pid())\n");
        assert!(!plain.contains("stone.os_run:"), "{plain}");
        assert!(!plain.contains(".Lfs_err:"), "{plain}");

        let run = assemble_linked("use os\nprint(os.run(\"ls\", []))\n");
        for label in [
            "stone.os_run:",
            ".Lfs_err:",
            ".Lfs_utf8:",
            ".Lfs_check_path:",
            "stone.getenv:",
            "stone.str_int:",
        ] {
            assert!(run.contains(label), "{label} in {run}");
        }
        assert!(!run.contains("stone.fs_read:"), "{run}");
        // with fs.read too, the shared pieces are emitted once
        let both = assemble_linked("use os\nuse fs\nprint(os.run(\"ls\", []), fs.read(\"a\"))\n");
        assert_eq!(both.matches(".Lfs_utf8:").count(), 1, "{both}");
    }

    #[test]
    fn os_routines_are_only_emitted_when_used() {
        let plain = assemble_linked("use os\nprint(1)\n");
        assert!(!plain.contains("stone.os_"), "{plain}");

        let pid = assemble_linked("use os\nprint(os.pid())\n");
        assert!(pid.contains("stone.os_pid:"), "{pid}");
        assert!(!pid.contains("stone.os_cwd:"), "{pid}");
        assert!(!pid.contains("stone.fail:"), "{pid}");

        let env = assemble_linked("use os\nprint(os.env(\"A\"), os.has_env(\"B\"))\n");
        for label in ["stone.os_env:", "stone.os_has_env:", "stone.os_getenv:"] {
            assert!(env.contains(label), "{label} in {env}");
        }

        let cwd = assemble_linked("use os\nprint(os.cwd())\n");
        assert!(cwd.contains("stone.os_cwd:"), "{cwd}");
        assert!(
            cwd.contains("could not read the current directory"),
            "{cwd}"
        );

        let arch = assemble_linked("use os\nprint(os.arch(), os.platform())\n");
        assert!(arch.contains("\t.string \"aarch64\""), "{arch}");
        assert!(arch.contains("\t.string \"linux\""), "{arch}");

        let rest = "use os\nprint(os.hostname(), os.cpu_count())\nos.exit(0)\n";
        let rest = assemble_linked(rest);
        for label in [
            "stone.os_hostname:",
            "stone.os_cpu_count:",
            "stone.os_exit:",
        ] {
            assert!(rest.contains(label), "{label} in {rest}");
        }
    }

    #[test]
    fn random_routines_are_only_emitted_when_used() {
        let plain = assemble_linked("use random\nprint(1)\n");
        assert!(!plain.contains("stone.random_"), "{plain}");

        let seed = assemble_linked("use random\nrandom.seed(1)\n");
        for label in [
            "stone.random_state:",
            "stone.random_seed:",
            "stone.random_next:",
        ] {
            assert!(seed.contains(label), "{label} in {seed}");
        }
        for label in ["stone.random_float:", "stone.random_below:"] {
            assert!(!seed.contains(label), "{label} in {seed}");
        }

        let draws = assemble_linked(
            "use random\nn = int(\"2\").unwrap()\nprint(random.random(), random.randint(1, n), random.choice(args()))\n",
        );
        for label in ["stone.random_float:", "stone.random_below:"] {
            assert!(draws.contains(label), "{label} in {draws}");
        }
        for message in [
            crate::stdlib::random::EMPTY_RANGE,
            crate::stdlib::random::EMPTY_CHOICE,
        ] {
            assert!(draws.contains(message), "{message} in {draws}");
        }
    }

    #[test]
    fn time_routines_are_only_emitted_when_used() {
        let now = assemble_linked("use time\nprint(time.now())\n");
        assert!(now.contains("stone.time_now:"), "{now}");
        assert!(!now.contains("stone.time_clock:"), "{now}");
        assert!(!now.contains("stone.fail:"), "{now}");

        let sleep = assemble_linked("use time\ntime.sleep(1)\nprint(time.clock())\n");
        for label in ["stone.time_sleep:", "stone.time_clock:"] {
            assert!(sleep.contains(label), "{label} in {sleep}");
        }
        assert!(!sleep.contains("stone.time_now:"), "{sleep}");
        for message in [
            crate::stdlib::time::SLEEP_NEGATIVE,
            crate::stdlib::time::SLEEP_TOO_LARGE,
        ] {
            assert!(sleep.contains(message), "{message} in {sleep}");
        }
    }

    #[test]
    fn io_and_string_routines_are_only_emitted_when_used() {
        let plain = assemble("print(1)\n").unwrap();
        for label in [
            "stone.input:",
            "stone.args:",
            "stone.parse_int:",
            "stone.format_float:",
            "stone.alloc:",
            "stone.fmod:",
        ] {
            assert!(!plain.contains(label), "{label} in {plain}");
        }
        let reading = assemble("while not eof():\n    x = input(\"> \")\n").unwrap();
        assert!(reading.contains("stone.input:"), "{reading}");
        assert!(reading.contains("stone.stdin_fill:"), "{reading}");
        let peeking = assemble("print(eof())\n").unwrap();
        assert!(peeking.contains("stone.eof:"), "{peeking}");
        assert!(!peeking.contains("stone.input:"), "{peeking}");
        let arguments = assemble("x = args()\n").unwrap();
        assert!(arguments.contains("stone.args:"), "{arguments}");
        let splitting = assemble("x = \"a b\".split(\" \")\n").unwrap();
        assert!(splitting.contains("empty separator"), "{splitting}");
    }

    #[test]
    fn a_threaded_program_touches_each_page_of_a_large_frame() {
        use crate::codegen::thread_block::PROBE_FRAME;
        let bytes = 3 * PROBE_FRAME as i64 + 16;
        let mut threaded = Arm64Generator::new();
        threaded.ctx.threaded = true;
        threaded.lower_stack(bytes);
        let probes = threaded
            .output
            .matches("\tsub\tsp, sp, #4096\n\tstr\txzr, [sp]\n");
        assert_eq!(
            probes.count() as i64,
            (bytes - 1) / 4096,
            "{}",
            threaded.output
        );
        crate::codegen::asm::assemble(
            &format!("\t.text\n{}", threaded.output),
            crate::codegen::Architecture::Arm64,
        )
        .unwrap();
        let mut single = Arm64Generator::new();
        single.lower_stack(bytes);
        assert!(!single.output.contains("xzr"), "{}", single.output);
    }
}
