//! The arm64 runtime of the `thread` module's tasks, the same routines as x86-64's
//! [`thread`](crate::codegen::x64::thread) under the same labels and contracts: on Linux a
//! worker's thread is a `clone` onto the runtime's stack, and on macOS a `pthread_create` whose
//! start moves to it at once. A parked worker and a sleeping joiner wait with `futex` on Linux
//! and `__ulock_wait` on macOS.

use super::builtins::{Sys, system_call};
use super::{address, pop_frame, push_frame};
use crate::codegen::thread_block::task::*;
use crate::codegen::thread_block::{
    POOLED, STACK_LINK, STACK_SIZE, WORKER_IDLE, WORKER_STACK, WORKER_WAKE,
};
use crate::codegen::x64::thread::Features;
use crate::codegen::{AssemblyGenerator, Os};

/// The flags of the `clone` that starts a worker's thread, as on x86-64.
const CLONE_FLAGS: i64 = 0x50f00;

/// The text written when the system cannot start another thread.
const NO_THREAD: &str = "error: could not start a thread\\n";

/// Emits code that loads the running thread's `label`, a piece of its block's state, into `reg`,
/// through `x16`.
fn load(r#gen: &mut dyn AssemblyGenerator, reg: &str, label: &str) {
    r#gen.emit(&format!("\tadrp\tx16, {label}"));
    r#gen.emit(&format!("\tldr\t{reg}, [x16, :lo12:{label}]"));
}

/// Emits code that stores `reg` in the running thread's `label`, through `x16`.
fn store(r#gen: &mut dyn AssemblyGenerator, reg: &str, label: &str) {
    r#gen.emit(&format!("\tadrp\tx16, {label}"));
    r#gen.emit(&format!("\tstr\t{reg}, [x16, :lo12:{label}]"));
}

/// Emits the task runtime, as x86-64's `thread_runtime` does: `stone.share` of `x0` counted as
/// `x1` says, `stone.task_spawn` of the function value `x0` through the helper `x1`,
/// `stone.task_join` and `stone.task_done` of the task `x0`, `.Lfree_task` of the task `x9`,
/// `.Lworker`, and `.Ltask_end`, where a task ends with the task in `x19`.
pub fn thread_runtime(r#gen: &mut dyn AssemblyGenerator, features: Features) {
    let macos = r#gen.target().os == Os::MacOs;
    r#gen.emit("\t.bss");
    r#gen.emit("\t.p2align\t3");
    r#gen.emit("stone.task:");
    r#gen.emit("\t.zero\t8");
    if features.walks {
        r#gen.emit("stone.walk_end:");
        r#gen.emit("\t.zero\t8");
        r#gen.emit("stone.walk_next:");
        r#gen.emit("\t.zero\t8");
    }
    for label in [
        "stone.pool_lock",
        "stone.stacks",
        "stone.queue_head",
        "stone.queue_tail",
        "stone.idle",
        "stone.workers",
        "stone.blocked",
        "stone.worker_limit",
    ] {
        r#gen.emit(&format!("{label}:"));
        r#gen.emit("\t.zero\t8");
    }
    r#gen.emit("\t.text");
    share(r#gen, features);
    spawn(r#gen, features);
    start_worker(r#gen, macos);
    worker(r#gen, macos);
    run(r#gen, features, macos);
    stacks(r#gen);
    join(r#gen, features);
    waits(r#gen);
}

/// Emits `stone.share`, which walks what `x0` reaches with a worklist of (object, kind) pairs at
/// `x21`, `x22` of them and room for `x23`, negating the count of each object not shared yet.
fn share(r#gen: &mut dyn AssemblyGenerator, features: Features) {
    let saved = ["x19", "x20", "x21", "x22", "x23", "x24"];
    r#gen.emit("stone.share:");
    r#gen.emit("\tcbz\tx0, .Lshare_none");
    push_frame(r#gen, &saved);
    r#gen.emit("\tmov\tx19, x0");
    r#gen.emit("\tmov\tx20, x1");
    r#gen.emit("\tmov\tx0, #512");
    r#gen.emit("\tbl\tstone.mem_alloc");
    r#gen.emit("\tmov\tx21, x0");
    r#gen.emit("\tmov\tx23, #32");
    r#gen.emit("\tstp\tx19, x20, [x21]");
    r#gen.emit("\tmov\tx22, #1");
    r#gen.emit(".Lshare_next:");
    r#gen.emit("\tcbz\tx22, .Lshare_done");
    r#gen.emit("\tsub\tx22, x22, #1");
    r#gen.emit("\tadd\tx9, x21, x22, lsl #4");
    r#gen.emit("\tldp\tx19, x20, [x9]");
    r#gen.emit("\tldur\tx10, [x19, #-8]");
    r#gen.emit("\tcmp\tx10, #0");
    r#gen.emit("\tb.le\t.Lshare_next"); // shared already
    // an immortal object's count starts at 1 << 62, far above any other
    r#gen.emit("\tmov\tx11, #0x2000000000000000");
    r#gen.emit("\tcmp\tx10, x11");
    r#gen.emit("\tb.ge\t.Lshare_next");
    r#gen.emit("\tneg\tx10, x10");
    r#gen.emit("\tstur\tx10, [x19, #-8]");
    r#gen.emit("\tcmp\tx20, #2");
    r#gen.emit("\tb.eq\t.Lshare_list");
    r#gen.emit("\tcmp\tx20, #3");
    r#gen.emit("\tb.ne\t.Lshare_next"); // a string reaches nothing
    // an enum value's slots, as its kinds count them; a handle's count nothing
    r#gen.emit("\tldr\tx10, [x19]");
    r#gen.emit("\ttbnz\tx10, #63, .Lshare_next");
    r#gen.emit("\tldr\tx12, [x19, #8]");
    r#gen.emit("\tadd\tx13, x19, #16");
    r#gen.emit(".Lshare_slot:");
    r#gen.emit("\tcbz\tx12, .Lshare_next");
    r#gen.emit("\tand\tx1, x12, #3");
    r#gen.emit("\tlsr\tx12, x12, #2");
    r#gen.emit("\tldr\tx0, [x13], #8");
    r#gen.emit("\tcbz\tx1, .Lshare_slot");
    r#gen.emit("\tbl\t.Lshare_push");
    r#gen.emit("\tb\t.Lshare_slot");
    // a list's elements, each as many slots as its width, counted as its kinds say: x13 is the
    // slot, x14 how many fields of the element are left, and x15 their kinds
    r#gen.emit(".Lshare_list:");
    if features.compacts {
        r#gen.emit("\tldr\tx9, [x19, #40]");
        r#gen.emit("\tcbz\tx9, .Lshare_closed");
        r#gen.emit("\tldr\tx9, [x9, #8]");
        r#gen.emit("\tcbz\tx9, .Lshare_closed");
        r#gen.emit("\tmov\tx0, x19");
        r#gen.emit("\tbl\tstone.map_compact");
        r#gen.emit(".Lshare_closed:");
    }
    r#gen.emit("\tldr\tx12, [x19, #24]");
    r#gen.emit("\tcbz\tx12, .Lshare_next");
    r#gen.emit("\tmov\tx13, #0");
    r#gen.emit("\tmov\tx14, #0");
    r#gen.emit(".Lshare_element:");
    r#gen.emit("\tldr\tx9, [x19]");
    r#gen.emit("\tcmp\tx13, x9");
    r#gen.emit("\tb.ge\t.Lshare_next");
    r#gen.emit("\tcbnz\tx14, .Lshare_field");
    r#gen.emit("\tldr\tx14, [x19, #32]");
    r#gen.emit("\tmov\tx15, x12");
    r#gen.emit(".Lshare_field:");
    r#gen.emit("\tand\tx1, x15, #3");
    r#gen.emit("\tlsr\tx15, x15, #2");
    r#gen.emit("\tsub\tx14, x14, #1");
    r#gen.emit("\tldr\tx9, [x19, #16]");
    r#gen.emit("\tldr\tx0, [x9, x13, lsl #3]");
    r#gen.emit("\tadd\tx13, x13, #1");
    r#gen.emit("\tcbz\tx1, .Lshare_element");
    r#gen.emit("\tbl\t.Lshare_push");
    r#gen.emit("\tb\t.Lshare_element");
    r#gen.emit(".Lshare_done:");
    r#gen.emit("\tmov\tx9, x21");
    r#gen.emit("\tbl\tstone.mem_free");
    pop_frame(r#gen, &saved);
    r#gen.emit(".Lshare_none:");
    r#gen.emit("\tret");

    // pushes the object x0 of kind x1 unless it is null, growing the worklist when it is full,
    // and keeps x12 to x15
    r#gen.emit(".Lshare_push:");
    r#gen.emit("\tcbz\tx0, .Lshare_pushed");
    r#gen.emit("\tcmp\tx22, x23");
    r#gen.emit("\tb.lo\t.Lshare_room");
    r#gen.emit("\tstp\tx0, x1, [sp, #-16]!");
    r#gen.emit("\tstr\tx30, [sp, #-16]!");
    r#gen.emit("\tmov\tx0, x21");
    r#gen.emit("\tlsl\tx1, x23, #5");
    r#gen.emit("\tbl\tstone.mem_realloc");
    r#gen.emit("\tmov\tx21, x0");
    r#gen.emit("\tadd\tx23, x23, x23");
    r#gen.emit("\tldr\tx30, [sp], #16");
    r#gen.emit("\tldp\tx0, x1, [sp], #16");
    r#gen.emit(".Lshare_room:");
    r#gen.emit("\tadd\tx9, x21, x22, lsl #4");
    r#gen.emit("\tstp\tx0, x1, [x9]");
    r#gen.emit("\tadd\tx22, x22, #1");
    r#gen.emit(".Lshare_pushed:");
    r#gen.emit("\tret");
}

/// The `futex` operations the runtime waits and wakes with, private to the process.
const FUTEX_WAIT: i64 = 128;
const FUTEX_WAKE: i64 = 129;

/// Emits a `futex` call of `op` on the word `x0`, with `x2` already set.
fn futex(r#gen: &mut dyn AssemblyGenerator, op: i64) {
    r#gen.emit(&format!("\tmov\tx1, #{op}"));
    r#gen.emit("\tmov\tx3, #0");
    system_call(r#gen, Sys::Futex);
}

/// Emits `stone.task_spawn`, which shares the function value `x0`, makes the task, and puts it
/// in the queue, then wakes a parked worker or starts a new one, as on x86-64.
fn spawn(r#gen: &mut dyn AssemblyGenerator, features: Features) {
    let saved = ["x19", "x20", "x21", "x22"];
    r#gen.emit("stone.task_spawn:");
    push_frame(r#gen, &saved);
    r#gen.emit("\tmov\tx20, x0");
    r#gen.emit("\tmov\tx21, x1");
    r#gen.emit("\tmov\tx1, #3");
    r#gen.emit("\tbl\tstone.share");
    // the task's own reference, which it releases when its function returns
    r#gen.emit("\tldur\tx9, [x20, #-8]");
    r#gen.emit("\tadd\tx9, x9, #1");
    r#gen.emit("\tstur\tx9, [x20, #-8]");
    r#gen.emit(&format!("\tmov\tx0, #{TAG}"));
    r#gen.emit("\tmov\tx1, #0");
    r#gen.emit(&format!("\tmov\tx2, #{SLOTS}"));
    r#gen.emit("\tbl\tstone.enum_new");
    r#gen.emit("\tmov\tx19, x0");
    r#gen.emit("\tadd\tx9, x19, #16");
    r#gen.emit(&format!("\tmov\tx10, #{SLOTS}"));
    r#gen.emit(".Lspawn_zero:");
    r#gen.emit("\tstr\txzr, [x9], #8");
    r#gen.emit("\tsub\tx10, x10, #1");
    r#gen.emit("\tcbnz\tx10, .Lspawn_zero");
    r#gen.emit(&format!("\tstr\tx20, [x19, #{FUNCTION}]"));
    r#gen.emit(&format!("\tstr\tx21, [x19, #{ENTRY}]"));
    if features.random {
        address(r#gen, "x9", "stone.random_state");
        r#gen.emit("\tldr\tx10, [x9, #32]");
        r#gen.emit("\tcbz\tx10, .Lspawn_unseeded");
        r#gen.emit("\tbl\tstone.random_next");
        r#gen.emit(&format!("\tstr\tx0, [x19, #{SEED}]"));
        r#gen.emit("\tmov\tx9, #1");
        r#gen.emit(&format!("\tstr\tx9, [x19, #{SEEDED}]"));
        r#gen.emit(".Lspawn_unseeded:");
    }
    // the pool holds a worker per processor, counted at the first spawn
    address(r#gen, "x9", "stone.worker_limit");
    r#gen.emit("\tldr\tx10, [x9]");
    r#gen.emit("\tcbnz\tx10, .Lspawn_limited");
    r#gen.emit("\tbl\tstone.os_cpu_count");
    address(r#gen, "x9", "stone.worker_limit");
    r#gen.emit("\tstr\tx0, [x9]");
    r#gen.emit(".Lspawn_limited:");
    r#gen.emit("\tbl\t.Ltask_lock");
    address(r#gen, "x10", "stone.queue_tail");
    r#gen.emit("\tldr\tx9, [x10]");
    r#gen.emit(&format!("\tstr\tx9, [x19, #{QUEUE_PREV}]"));
    r#gen.emit("\tstr\tx19, [x10]");
    address(r#gen, "x11", "stone.queue_head");
    r#gen.emit("\tcbz\tx9, .Lspawn_first");
    r#gen.emit(&format!("\tadd\tx11, x9, #{QUEUE_NEXT}"));
    r#gen.emit(".Lspawn_first:");
    r#gen.emit("\tstr\tx19, [x11]");
    address(r#gen, "x10", "stone.idle");
    r#gen.emit("\tldr\tx0, [x10]");
    r#gen.emit("\tcbz\tx0, .Lspawn_no_idle");
    r#gen.emit(&format!("\tldr\tx9, [x0, #{WORKER_IDLE}]"));
    r#gen.emit("\tstr\tx9, [x10]");
    r#gen.emit("\tbl\t.Ltask_unlock");
    r#gen.emit(&format!("\tadd\tx0, x0, #{WORKER_WAKE}"));
    r#gen.emit("\tmov\tx9, #1");
    r#gen.emit("\tstlr\tx9, [x0]");
    r#gen.emit("\tmov\tx2, #1");
    futex(r#gen, FUTEX_WAKE);
    r#gen.emit("\tb\t.Lspawn_done");
    r#gen.emit(".Lspawn_no_idle:");
    busy_below_limit(r#gen, ".Lspawn_unlock");
    r#gen.emit("\tadd\tx9, x9, #1");
    r#gen.emit("\tstr\tx9, [x10]");
    r#gen.emit("\tbl\t.Ltask_unlock");
    r#gen.emit("\tbl\t.Ltask_start_worker");
    r#gen.emit("\ttbnz\tx0, #63, .Ltask_no_thread");
    r#gen.emit("\tb\t.Lspawn_done");
    r#gen.emit(".Lspawn_unlock:");
    r#gen.emit("\tbl\t.Ltask_unlock");
    r#gen.emit(".Lspawn_done:");
    r#gen.emit("\tmov\tx0, x19");
    pop_frame(r#gen, &saved);
    r#gen.emit(".Ltask_no_thread:");
    r#gen.emit("\tmov\tx0, #2"); // stderr
    address(r#gen, "x1", ".Ltask_no_thread_text");
    r#gen.emit(&format!("\tmov\tx2, #{}", NO_THREAD.len() - 1));
    system_call(r#gen, Sys::Write);
    r#gen.emit("\tmov\tx0, #1");
    system_call(r#gen, Sys::Exit);
    r#gen.emit("\t.section\t.rodata");
    r#gen.emit(".Ltask_no_thread_text:");
    r#gen.emit(&format!("\t.string \"{NO_THREAD}\""));
    r#gen.emit("\t.text");
}

/// Emits code that branches to `full` unless fewer workers are busy than there may be, under the
/// pool's lock, as on x86-64, leaving `stone.workers` in `x9` and its address in `x10`. Changes
/// `x9` to `x12`.
fn busy_below_limit(r#gen: &mut dyn AssemblyGenerator, full: &str) {
    address(r#gen, "x10", "stone.workers");
    r#gen.emit("\tldr\tx9, [x10]");
    address(r#gen, "x11", "stone.blocked");
    r#gen.emit("\tldr\tx11, [x11]");
    r#gen.emit("\tsub\tx12, x9, x11");
    address(r#gen, "x11", "stone.worker_limit");
    r#gen.emit("\tldr\tx11, [x11]");
    r#gen.emit("\tcmp\tx12, x11");
    r#gen.emit(&format!("\tb.ge\t{full}"));
}

/// Emits `.Ltask_start_worker`, which starts a worker's thread on a stack of its own, already
/// counted in `stone.workers`, returning a negative number in `x0` if the system cannot, with
/// the stack's top in `x12` to give back, as on x86-64. It changes `x0` to `x4`, `x9` to `x12`,
/// `x16`, and `x17`.
fn start_worker(r#gen: &mut dyn AssemblyGenerator, macos: bool) {
    r#gen.emit(".Ltask_start_worker:");
    r#gen.emit("\tstr\tx30, [sp, #-16]!");
    r#gen.emit("\tbl\t.Ltask_stack");
    r#gen.emit("\tmov\tx12, x0");
    if macos {
        r#gen.emit("\tmov\tx1, x0");
        address(r#gen, "x0", ".Lworker_thread");
        system_call(r#gen, Sys::ThreadStart);
    } else {
        r#gen.emit("\tsub\tx1, x0, #16");
        r#gen.emit(&format!("\tmov\tx0, #{:#x}", CLONE_FLAGS & 0xffff));
        r#gen.emit(&format!("\tmovk\tx0, #{:#x}, lsl #16", CLONE_FLAGS >> 16));
        r#gen.emit("\tmov\tx2, #0");
        r#gen.emit("\tmov\tx3, #0");
        r#gen.emit("\tmov\tx4, #0");
        system_call(r#gen, Sys::Clone);
        // the new thread, on its own stack
        r#gen.emit("\tcbz\tx0, .Lworker");
    }
    r#gen.emit("\tldr\tx30, [sp], #16");
    r#gen.emit("\tret");
}

/// The registers `.Lpool_wait` keeps: every general register a call may change, in pairs.
const WAIT_SAVED: [&str; 20] = [
    "x0", "x1", "x2", "x3", "x4", "x5", "x6", "x7", "x8", "x9", "x10", "x11", "x12", "x13", "x14",
    "x15", "x16", "x17", "x29", "x30",
];

/// Emits `.Lpool_wait` and `.Lpool_woke`, which go around each call into the system that may
/// wait ([`wait_begin`](super::builtins::wait_begin)) and keep every register but the flags, as
/// on x86-64: on a worker's stack, `.Lpool_wait` counts the worker in `stone.blocked` and starts
/// another worker if a task is queued, none is parked, and fewer than one per processor are
/// busy, and `.Lpool_woke` counts it as busy again.
fn waits(r#gen: &mut dyn AssemblyGenerator) {
    r#gen.emit(".Lpool_wait:");
    for pair in WAIT_SAVED.chunks(2) {
        r#gen.emit(&format!("\tstp\t{}, {}, [sp, #-16]!", pair[0], pair[1]));
    }
    r#gen.emit("\tmov\tx9, sp");
    r#gen.emit(&format!("\tand\tx9, x9, #-{STACK_SIZE}"));
    r#gen.emit(&format!("\tldr\tx9, [x9, #{POOLED}]"));
    r#gen.emit("\tcbz\tx9, .Lpool_wait_done");
    r#gen.emit("\tbl\t.Ltask_lock");
    address(r#gen, "x10", "stone.blocked");
    r#gen.emit("\tldr\tx9, [x10]");
    r#gen.emit("\tadd\tx9, x9, #1");
    r#gen.emit("\tstr\tx9, [x10]");
    address(r#gen, "x10", "stone.queue_head");
    r#gen.emit("\tldr\tx9, [x10]");
    r#gen.emit("\tcbz\tx9, .Lpool_wait_unlock");
    address(r#gen, "x10", "stone.idle");
    r#gen.emit("\tldr\tx9, [x10]");
    r#gen.emit("\tcbnz\tx9, .Lpool_wait_unlock");
    busy_below_limit(r#gen, ".Lpool_wait_unlock");
    r#gen.emit("\tadd\tx9, x9, #1");
    r#gen.emit("\tstr\tx9, [x10]");
    r#gen.emit("\tbl\t.Ltask_unlock");
    r#gen.emit("\tbl\t.Ltask_start_worker");
    r#gen.emit("\ttbz\tx0, #63, .Lpool_wait_done");
    // no thread, so the worker and its stack are given back
    r#gen.emit("\tbl\t.Ltask_lock");
    address(r#gen, "x10", "stone.workers");
    r#gen.emit("\tldr\tx9, [x10]");
    r#gen.emit("\tsub\tx9, x9, #1");
    r#gen.emit("\tstr\tx9, [x10]");
    r#gen.emit("\tbl\t.Ltask_unlock");
    r#gen.emit("\tmov\tx0, x12");
    r#gen.emit("\tbl\t.Ltask_unstack");
    r#gen.emit("\tb\t.Lpool_wait_done");
    r#gen.emit(".Lpool_wait_unlock:");
    r#gen.emit("\tbl\t.Ltask_unlock");
    r#gen.emit(".Lpool_wait_done:");
    for pair in WAIT_SAVED.chunks(2).rev() {
        r#gen.emit(&format!("\tldp\t{}, {}, [sp], #16", pair[0], pair[1]));
    }
    r#gen.emit("\tret");

    let woke_saved = [["x9", "x10"], ["x16", "x17"], ["x29", "x30"]];
    r#gen.emit(".Lpool_woke:");
    for pair in woke_saved {
        r#gen.emit(&format!("\tstp\t{}, {}, [sp, #-16]!", pair[0], pair[1]));
    }
    r#gen.emit("\tmov\tx9, sp");
    r#gen.emit(&format!("\tand\tx9, x9, #-{STACK_SIZE}"));
    r#gen.emit(&format!("\tldr\tx9, [x9, #{POOLED}]"));
    r#gen.emit("\tcbz\tx9, .Lpool_woke_done");
    r#gen.emit("\tbl\t.Ltask_lock");
    address(r#gen, "x10", "stone.blocked");
    r#gen.emit("\tldr\tx9, [x10]");
    r#gen.emit("\tsub\tx9, x9, #1");
    r#gen.emit("\tstr\tx9, [x10]");
    r#gen.emit("\tbl\t.Ltask_unlock");
    r#gen.emit(".Lpool_woke_done:");
    for pair in woke_saved.iter().rev() {
        r#gen.emit(&format!("\tldp\t{}, {}, [sp], #16", pair[0], pair[1]));
    }
    r#gen.emit("\tret");
}

/// Emits code that moves a worker's thread on macOS from the runtime's stack back to the
/// system's, which `.Lworker_thread` left, leaving the block of the stack it left in `x19`.
fn back_to_system_stack(r#gen: &mut dyn AssemblyGenerator) {
    r#gen.emit("\tmov\tx19, sp");
    r#gen.emit(&format!("\tand\tx19, x19, #-{STACK_SIZE}"));
    r#gen.emit(&format!("\tldr\tx9, [x19, #{WORKER_STACK}]"));
    r#gen.emit("\tmov\tsp, x9");
}

/// Emits code that returns from `.Lworker_thread` on the system's stack, which ends the thread,
/// with the registers it saved.
fn system_stack_return(r#gen: &mut dyn AssemblyGenerator) {
    for pair in SAVED.chunks(2).rev() {
        r#gen.emit(&format!("\tldp\t{}, {}, [sp], #16", pair[0], pair[1]));
    }
    r#gen.emit("\tldp\tx29, x30, [sp], #16");
    r#gen.emit("\tmov\tx0, #0");
    r#gen.emit("\tret");
}

/// The registers the platform's convention has a thread's start routine keep, which a worker's
/// thread saves on the system's stack on macOS: stone code changes no `d8` to `d15`.
const SAVED: [&str; 10] = [
    "x19", "x20", "x21", "x22", "x23", "x24", "x25", "x26", "x27", "x28",
];

/// Emits `.Lworker`, the loop a worker's thread runs on its own stack, as on x86-64, and on macOS
/// `.Lworker_thread`, the start routine `pthread_create` calls with the top of the stack in `x0`.
fn worker(r#gen: &mut dyn AssemblyGenerator, macos: bool) {
    if macos {
        r#gen.emit(".Lworker_thread:");
        r#gen.emit("\tstp\tx29, x30, [sp, #-16]!");
        for pair in SAVED.chunks(2) {
            r#gen.emit(&format!("\tstp\t{}, {}, [sp, #-16]!", pair[0], pair[1]));
        }
        r#gen.emit(&format!("\tsub\tx9, x0, #{STACK_SIZE}"));
        r#gen.emit("\tmov\tx10, sp");
        r#gen.emit(&format!("\tstr\tx10, [x9, #{WORKER_STACK}]"));
        r#gen.emit("\tsub\tsp, x0, #16");
    }
    r#gen.emit(".Lworker:");
    // back to the top of the thread's stack, wherever the last task left it, which is a
    // worker's
    r#gen.emit("\tmov\tx9, sp");
    r#gen.emit(&format!("\tand\tx9, x9, #-{STACK_SIZE}"));
    r#gen.emit("\tmov\tx10, #1");
    r#gen.emit(&format!("\tstr\tx10, [x9, #{POOLED}]"));
    r#gen.emit(&format!("\tadd\tx9, x9, #{STACK_SIZE}"));
    r#gen.emit("\tsub\tsp, x9, #16");
    r#gen.emit("\tbl\t.Ltask_lock");
    address(r#gen, "x10", "stone.queue_head");
    r#gen.emit("\tldr\tx0, [x10]");
    r#gen.emit("\tcbz\tx0, .Lworker_idle");
    r#gen.emit("\tbl\t.Ltask_unqueue");
    r#gen.emit("\tbl\t.Ltask_unlock");
    r#gen.emit("\tb\t.Ltask_run");
    // with nothing queued, a worker leaves if more are busy or parked than there are
    // processors, once workers that waited go on, and parks otherwise
    r#gen.emit(".Lworker_idle:");
    address(r#gen, "x10", "stone.workers");
    r#gen.emit("\tldr\tx9, [x10]");
    address(r#gen, "x11", "stone.blocked");
    r#gen.emit("\tldr\tx11, [x11]");
    r#gen.emit("\tsub\tx12, x9, x11");
    address(r#gen, "x11", "stone.worker_limit");
    r#gen.emit("\tldr\tx11, [x11]");
    r#gen.emit("\tcmp\tx12, x11");
    r#gen.emit("\tb.gt\t.Lworker_leave");
    r#gen.emit("\tmov\tx9, sp");
    r#gen.emit(&format!("\tand\tx9, x9, #-{STACK_SIZE}"));
    r#gen.emit(&format!("\tstr\txzr, [x9, #{WORKER_WAKE}]"));
    address(r#gen, "x10", "stone.idle");
    r#gen.emit("\tldr\tx11, [x10]");
    r#gen.emit(&format!("\tstr\tx11, [x9, #{WORKER_IDLE}]"));
    r#gen.emit("\tstr\tx9, [x10]");
    r#gen.emit(&format!("\tadd\tx19, x9, #{WORKER_WAKE}"));
    r#gen.emit("\tbl\t.Ltask_unlock");
    r#gen.emit(".Lworker_sleep:");
    r#gen.emit("\tldar\tx9, [x19]");
    r#gen.emit("\tcbnz\tx9, .Lworker");
    r#gen.emit("\tmov\tx0, x19");
    r#gen.emit("\tmov\tx2, #0");
    futex(r#gen, FUTEX_WAIT);
    r#gen.emit("\tb\t.Lworker_sleep");

    // a worker the pool has too many of ends its thread, under the lock with stone.workers in
    // x9 and its address in x10, giving its stack to the next worker or task
    r#gen.emit(".Lworker_leave:");
    r#gen.emit("\tsub\tx9, x9, #1");
    r#gen.emit("\tstr\tx9, [x10]");
    if macos {
        r#gen.emit("\tbl\t.Ltask_unlock");
        back_to_system_stack(r#gen);
        r#gen.emit("\tbl\t.Ltask_lock");
        address(r#gen, "x10", "stone.stacks");
        r#gen.emit("\tldr\tx9, [x10]");
        r#gen.emit(&format!("\tstr\tx9, [x19, #{STACK_LINK}]"));
        r#gen.emit("\tstr\tx19, [x10]");
        r#gen.emit("\tbl\t.Ltask_unlock");
        system_stack_return(r#gen);
    } else {
        // nothing touches the stack once it is listed, so another thread may take it at once
        r#gen.emit("\tmov\tx11, sp");
        r#gen.emit(&format!("\tand\tx11, x11, #-{STACK_SIZE}"));
        address(r#gen, "x10", "stone.stacks");
        r#gen.emit("\tldr\tx9, [x10]");
        r#gen.emit(&format!("\tstr\tx9, [x11, #{STACK_LINK}]"));
        r#gen.emit("\tstr\tx11, [x10]");
        r#gen.emit("\tbl\t.Ltask_unlock");
        r#gen.emit("\tmov\tx0, #0");
        system_call(r#gen, Sys::ExitThread);
    }

    // takes the task x0 out of the queue, under the lock, marking it running; changes x9 to x11
    r#gen.emit(".Ltask_unqueue:");
    r#gen.emit(&format!("\tmov\tx9, #{RUNNING}"));
    r#gen.emit(&format!("\tstr\tx9, [x0, #{STATE}]"));
    r#gen.emit(&format!("\tldr\tx9, [x0, #{QUEUE_PREV}]"));
    r#gen.emit(&format!("\tldr\tx10, [x0, #{QUEUE_NEXT}]"));
    address(r#gen, "x11", "stone.queue_head");
    r#gen.emit("\tcbz\tx9, .Ltask_unqueue_first");
    r#gen.emit(&format!("\tadd\tx11, x9, #{QUEUE_NEXT}"));
    r#gen.emit(".Ltask_unqueue_first:");
    r#gen.emit("\tstr\tx10, [x11]");
    address(r#gen, "x11", "stone.queue_tail");
    r#gen.emit("\tcbz\tx10, .Ltask_unqueue_last");
    r#gen.emit(&format!("\tadd\tx11, x10, #{QUEUE_PREV}"));
    r#gen.emit(".Ltask_unqueue_last:");
    r#gen.emit("\tstr\tx9, [x11]");
    r#gen.emit("\tret");
}

/// Emits `.Ltask_run`, where a task starts on a stack of its own with the task in `x0`, and
/// `.Ltask_end`, where it ends with the task in `x19`, as on x86-64.
fn run(r#gen: &mut dyn AssemblyGenerator, features: Features, macos: bool) {
    r#gen.emit(".Ltask_run:");
    // the outermost frame, where a failure's walk up the task's calls stops
    r#gen.emit("\tmov\tx29, #0");
    r#gen.emit("\tmov\tx30, #0");
    r#gen.emit("\tstp\tx29, x30, [sp, #-16]!");
    r#gen.emit("\tmov\tx29, sp");
    r#gen.emit("\tmov\tx19, x0");
    store(r#gen, "x19", "stone.task");
    store(r#gen, "xzr", "stone.call_depth");
    if features.walks {
        store(r#gen, "x29", "stone.main_frame");
    }
    if features.counts {
        store(r#gen, "xzr", "stone.live");
    }
    if features.random {
        address(r#gen, "x9", "stone.random_state");
        r#gen.emit("\tstr\txzr, [x9, #32]");
        r#gen.emit(&format!("\tldr\tx10, [x19, #{SEEDED}]"));
        r#gen.emit("\tcbz\tx10, .Ltask_unseeded");
        r#gen.emit(&format!("\tldr\tx0, [x19, #{SEED}]"));
        r#gen.emit("\tbl\tstone.random_seed");
        r#gen.emit(".Ltask_unseeded:");
    }
    r#gen.emit(&format!("\tldr\tx0, [x19, #{FUNCTION}]"));
    r#gen.emit(&format!("\tldr\tx9, [x19, #{ENTRY}]"));
    r#gen.emit("\tblr\tx9");
    load(r#gen, "x19", "stone.task");
    r#gen.emit(&format!("\tstr\tx0, [x19, #{RESULT}]"));
    r#gen.emit(&format!("\tldr\tx9, [x19, #{FUNCTION}]"));
    r#gen.emit("\tldur\tx10, [x9, #-8]");
    r#gen.emit("\tsubs\tx10, x10, #1");
    r#gen.emit("\tstur\tx10, [x9, #-8]");
    r#gen.emit("\tb.ne\t.Ltask_released");
    r#gen.emit("\tbl\tstone.free_enum");
    r#gen.emit(".Ltask_released:");
    r#gen.emit(&format!("\tmov\tx9, #{VALUE}"));
    r#gen.emit(&format!("\tstr\tx9, [x19, #{STATE}]"));
    r#gen.emit(".Ltask_end:");
    if features.counts {
        load(r#gen, "x9", "stone.live");
        r#gen.emit(&format!("\tstr\tx9, [x19, #{LIVE}]"));
    }
    // read first, since a joiner that sees the task done may free it
    r#gen.emit(&format!("\tldr\tx20, [x19, #{RETURN}]"));
    r#gen.emit(&format!("\tldr\tx21, [x19, #{STATE}]"));
    // what the task wrote reaches its joiner before it reads that the task is done
    r#gen.emit(&format!("\tadd\tx10, x19, #{DONE}"));
    r#gen.emit("\tmov\tx11, #1");
    r#gen.emit(".Ltask_end_swap:");
    r#gen.emit("\tldaxr\tx9, [x10]");
    r#gen.emit("\tstlxr\tw17, x11, [x10]");
    r#gen.emit("\tcbnz\tw17, .Ltask_end_swap");
    r#gen.emit("\tcmp\tx9, #2");
    r#gen.emit("\tb.ne\t.Ltask_told");
    r#gen.emit("\tmov\tx0, x10");
    r#gen.emit("\tmov\tx2, #1");
    futex(r#gen, FUTEX_WAKE);
    r#gen.emit(".Ltask_told:");
    r#gen.emit("\tcbnz\tx20, .Ltask_return");
    r#gen.emit(&format!("\tcmp\tx21, #{VALUE}"));
    r#gen.emit("\tb.eq\t.Lworker");
    // a worker whose task stopped keeps its stack as it is and leaves the pool
    r#gen.emit("\tbl\t.Ltask_lock");
    address(r#gen, "x10", "stone.workers");
    r#gen.emit("\tldr\tx9, [x10]");
    r#gen.emit("\tsub\tx9, x9, #1");
    r#gen.emit("\tstr\tx9, [x10]");
    r#gen.emit("\tbl\t.Ltask_unlock");
    if macos {
        back_to_system_stack(r#gen);
        system_stack_return(r#gen);
    } else {
        r#gen.emit("\tmov\tx0, #0");
        system_call(r#gen, Sys::ExitThread);
    }
    // the joiner that ran the task, back on its own stack
    r#gen.emit(".Ltask_return:");
    r#gen.emit("\tmov\tsp, x20");
    r#gen.emit("\tldr\tx30, [sp], #16");
    r#gen.emit("\tret");
}

/// The registers a joiner keeps around running a task itself: every general register a free
/// routine keeps that `.Lfree_task` does not save, and the floats it keeps, `d2` included to
/// make pairs.
const INLINE_SAVED: [&str; 10] = [
    "x19", "x20", "x21", "x22", "x23", "x24", "x25", "x26", "x27", "x28",
];
const INLINE_FLOATS: [&str; 22] = [
    "d2", "d3", "d4", "d5", "d6", "d7", "d16", "d17", "d18", "d19", "d20", "d21", "d22", "d23",
    "d24", "d25", "d26", "d27", "d28", "d29", "d30", "d31",
];

/// Emits `.Ltask_stack`, which returns in `x0` the top of a stack for a task a joiner runs, and
/// `.Ltask_unstack`, which keeps the stack whose top is `x0` for the next, both under the pool's
/// lock. Each changes only `x0`, `x9` to `x11`, `x16`, and `x17`.
fn stacks(r#gen: &mut dyn AssemblyGenerator) {
    r#gen.emit(".Ltask_stack:");
    r#gen.emit("\tstr\tx30, [sp, #-16]!");
    r#gen.emit("\tbl\t.Ltask_lock");
    address(r#gen, "x10", "stone.stacks");
    r#gen.emit("\tldr\tx0, [x10]");
    r#gen.emit("\tcbz\tx0, .Ltask_stack_new");
    r#gen.emit(&format!("\tldr\tx9, [x0, #{STACK_LINK}]"));
    r#gen.emit("\tstr\tx9, [x10]");
    r#gen.emit("\tbl\t.Ltask_unlock");
    r#gen.emit(&format!("\tadd\tx0, x0, #{STACK_SIZE}"));
    r#gen.emit("\tldr\tx30, [sp], #16");
    r#gen.emit("\tret");
    r#gen.emit(".Ltask_stack_new:");
    r#gen.emit("\tbl\t.Ltask_unlock");
    r#gen.emit("\tbl\tstone.thread_stack");
    r#gen.emit("\tmov\tx0, x16");
    r#gen.emit("\tldr\tx30, [sp], #16");
    r#gen.emit("\tret");

    r#gen.emit(".Ltask_unstack:");
    r#gen.emit("\tstr\tx30, [sp, #-16]!");
    r#gen.emit("\tbl\t.Ltask_lock");
    r#gen.emit(&format!("\tsub\tx11, x0, #{STACK_SIZE}"));
    address(r#gen, "x10", "stone.stacks");
    r#gen.emit("\tldr\tx9, [x10]");
    r#gen.emit(&format!("\tstr\tx9, [x11, #{STACK_LINK}]"));
    r#gen.emit("\tstr\tx11, [x10]");
    r#gen.emit("\tbl\t.Ltask_unlock");
    r#gen.emit("\tldr\tx30, [sp], #16");
    r#gen.emit("\tret");

    // takes the pool's lock, changing x9, x16, and x17
    r#gen.emit(".Ltask_lock:");
    address(r#gen, "x16", "stone.pool_lock");
    r#gen.emit(".Ltask_lock_retry:");
    r#gen.emit("\tldaxr\tx9, [x16]");
    r#gen.emit("\tcbnz\tx9, .Ltask_lock_retry");
    r#gen.emit("\tmov\tx9, #1");
    r#gen.emit("\tstxr\tw17, x9, [x16]");
    r#gen.emit("\tcbnz\tw17, .Ltask_lock_retry");
    r#gen.emit("\tret");
    // gives it back, changing x16
    r#gen.emit(".Ltask_unlock:");
    address(r#gen, "x16", "stone.pool_lock");
    r#gen.emit("\tstlr\txzr, [x16]");
    r#gen.emit("\tret");
}

/// Emits `stone.task_join`, `stone.task_done`, `.Lfree_task`, and `.Ltask_settle`, which joins
/// the task in `x19` the first time, with `x29` the frame of the code joining it, as on x86-64.
fn join(r#gen: &mut dyn AssemblyGenerator, features: Features) {
    r#gen.emit("stone.task_join:");
    push_frame(r#gen, &["x19", "x20"]);
    r#gen.emit("\tmov\tx19, x0");
    r#gen.emit("\tbl\t.Ltask_settle");
    r#gen.emit(&format!("\tldr\tx0, [x19, #{RESULT}]"));
    pop_frame(r#gen, &["x19", "x20"]);

    r#gen.emit("stone.task_done:");
    r#gen.emit(&format!("\tadd\tx9, x0, #{DONE}"));
    r#gen.emit("\tldar\tx9, [x9]");
    r#gen.emit("\tcmp\tx9, #1");
    r#gen.emit("\tcset\tx0, eq");
    r#gen.emit("\tret");

    // a task nothing holds is joined, then what it kept is released; this keeps every register
    // a free routine keeps
    let saved = [
        "x0", "x1", "x2", "x3", "x4", "x5", "x6", "x7", "x9", "x12", "x13", "x14", "x15", "x19",
        "x20", "x21",
    ];
    r#gen.emit(".Lfree_task:");
    r#gen.emit("\tstp\tx29, x30, [sp, #-16]!");
    for pair in saved.chunks(2) {
        r#gen.emit(&format!("\tstp\t{}, {}, [sp, #-16]!", pair[0], pair[1]));
    }
    r#gen.emit("\tmov\tx19, x9");
    r#gen.emit("\tbl\t.Ltask_settle");
    r#gen.emit(&format!("\tldr\tx9, [x19, #{RESULT}]"));
    r#gen.emit("\tcbz\tx9, .Lfree_task_done");
    r#gen.emit("\tldur\tx10, [x9, #-8]");
    r#gen.emit("\tsubs\tx10, x10, #1");
    r#gen.emit("\tstur\tx10, [x9, #-8]");
    r#gen.emit("\tb.ne\t.Lfree_task_done");
    r#gen.emit("\tbl\tstone.free_enum");
    r#gen.emit(".Lfree_task_done:");
    for pair in saved.chunks(2).rev() {
        r#gen.emit(&format!("\tldp\t{}, {}, [sp], #16", pair[0], pair[1]));
    }
    r#gen.emit("\tldp\tx29, x30, [sp], #16");
    r#gen.emit("\tret");

    r#gen.emit(".Ltask_settle:");
    r#gen.emit(&format!("\tldr\tx9, [x19, #{JOINED}]"));
    r#gen.emit("\tcbnz\tx9, .Ltask_settled");
    r#gen.emit("\tstr\tx30, [sp, #-16]!");
    r#gen.emit("\tmov\tx9, #1");
    r#gen.emit(&format!("\tstr\tx9, [x19, #{JOINED}]"));
    // a task no thread has taken is this thread's to run
    r#gen.emit(&format!("\tldr\tx9, [x19, #{STATE}]"));
    r#gen.emit("\tcbnz\tx9, .Ltask_wait");
    r#gen.emit("\tbl\t.Ltask_lock");
    r#gen.emit(&format!("\tldr\tx9, [x19, #{STATE}]"));
    r#gen.emit("\tcbnz\tx9, .Ltask_taken");
    r#gen.emit("\tmov\tx0, x19");
    r#gen.emit("\tbl\t.Ltask_unqueue");
    r#gen.emit("\tbl\t.Ltask_unlock");
    r#gen.emit("\tbl\t.Ltask_inline");
    r#gen.emit("\tb\t.Ltask_waited");
    r#gen.emit(".Ltask_taken:");
    r#gen.emit("\tbl\t.Ltask_unlock");
    // marks that a joiner sleeps before sleeping, so the task's end wakes it; a task that was
    // done already is marked done again
    r#gen.emit(".Ltask_wait:");
    r#gen.emit(&format!("\tadd\tx10, x19, #{DONE}"));
    r#gen.emit("\tldar\tx9, [x10]");
    r#gen.emit("\tcmp\tx9, #1");
    r#gen.emit("\tb.eq\t.Ltask_waited");
    // a worker that sleeps here is not busy, so the pool may start another
    r#gen.emit("\tbl\t.Lpool_wait");
    r#gen.emit(".Ltask_sleep:");
    r#gen.emit(&format!("\tadd\tx10, x19, #{DONE}"));
    r#gen.emit("\tldar\tx9, [x10]");
    r#gen.emit("\tcmp\tx9, #1");
    r#gen.emit("\tb.eq\t.Ltask_woke");
    r#gen.emit("\tmov\tx11, #2");
    r#gen.emit(".Ltask_wait_swap:");
    r#gen.emit("\tldaxr\tx9, [x10]");
    r#gen.emit("\tstlxr\tw17, x11, [x10]");
    r#gen.emit("\tcbnz\tw17, .Ltask_wait_swap");
    r#gen.emit("\tcmp\tx9, #1");
    r#gen.emit("\tb.eq\t.Ltask_ended");
    r#gen.emit("\tmov\tx0, x10");
    r#gen.emit("\tmov\tx2, #2");
    futex(r#gen, FUTEX_WAIT);
    r#gen.emit("\tb\t.Ltask_sleep");
    r#gen.emit(".Ltask_ended:");
    r#gen.emit("\tmov\tx9, #1");
    r#gen.emit("\tstr\tx9, [x10]");
    r#gen.emit(".Ltask_woke:");
    r#gen.emit("\tbl\t.Lpool_woke");
    r#gen.emit(".Ltask_waited:");
    // the task's writes, before reading what it left
    r#gen.emit("\tdmb\tish");
    if features.counts {
        r#gen.emit(&format!("\tldr\tx9, [x19, #{LIVE}]"));
        load(r#gen, "x10", "stone.live");
        r#gen.emit("\tadd\tx10, x10, x9");
        store(r#gen, "x10", "stone.live");
    }
    if features.prints {
        replay(r#gen);
    }
    r#gen.emit(&format!("\tldr\tx9, [x19, #{STATE}]"));
    r#gen.emit(&format!("\tcmp\tx9, #{FAILED}"));
    r#gen.emit("\tb.eq\t.Ltask_failed");
    r#gen.emit(&format!("\tcmp\tx9, #{EXITED}"));
    r#gen.emit("\tb.eq\t.Ltask_exited");
    r#gen.emit(&format!("\tldr\tx0, [x19, #{STACK}]"));
    r#gen.emit("\tcbz\tx0, .Ltask_unstacked");
    r#gen.emit("\tbl\t.Ltask_unstack");
    r#gen.emit(".Ltask_unstacked:");
    r#gen.emit("\tldr\tx30, [sp], #16");
    r#gen.emit(".Ltask_settled:");
    r#gen.emit("\tret");

    // runs the task x19, which this thread took from the queue, on a stack of its own, keeping
    // x19 to x30 and the floats a free routine keeps, and returns when the task ends
    r#gen.emit(".Ltask_inline:");
    r#gen.emit("\tstp\tx29, x30, [sp, #-16]!");
    for pair in INLINE_SAVED.chunks(2) {
        r#gen.emit(&format!("\tstp\t{}, {}, [sp, #-16]!", pair[0], pair[1]));
    }
    for pair in INLINE_FLOATS.chunks(2) {
        r#gen.emit(&format!("\tstp\t{}, {}, [sp, #-16]!", pair[0], pair[1]));
    }
    r#gen.emit("\tbl\t.Ltask_stack");
    r#gen.emit(&format!("\tstr\tx0, [x19, #{STACK}]"));
    r#gen.emit("\tbl\t.Ltask_switch");
    for pair in INLINE_FLOATS.chunks(2).rev() {
        r#gen.emit(&format!("\tldp\t{}, {}, [sp], #16", pair[0], pair[1]));
    }
    for pair in INLINE_SAVED.chunks(2).rev() {
        r#gen.emit(&format!("\tldp\t{}, {}, [sp], #16", pair[0], pair[1]));
    }
    r#gen.emit("\tldp\tx29, x30, [sp], #16");
    r#gen.emit("\tret");
    // the task's end returns to where this was called, through the stack kept in RETURN
    r#gen.emit(".Ltask_switch:");
    r#gen.emit("\tstr\tx30, [sp, #-16]!");
    // a worker running the task is still a worker, and the main thread is not one
    r#gen.emit("\tmov\tx9, sp");
    r#gen.emit(&format!("\tand\tx9, x9, #-{STACK_SIZE}"));
    r#gen.emit(&format!("\tldr\tx9, [x9, #{POOLED}]"));
    r#gen.emit(&format!("\tsub\tx10, x0, #{STACK_SIZE}"));
    r#gen.emit(&format!("\tstr\tx9, [x10, #{POOLED}]"));
    r#gen.emit("\tmov\tx9, sp");
    r#gen.emit(&format!("\tstr\tx9, [x19, #{RETURN}]"));
    r#gen.emit("\tsub\tsp, x0, #16");
    r#gen.emit("\tmov\tx0, x19");
    r#gen.emit("\tb\t.Ltask_run");

    r#gen.emit(".Ltask_exited:");
    r#gen.emit(&format!("\tldr\tx0, [x19, #{STATUS}]"));
    load(r#gen, "x9", "stone.task");
    r#gen.emit("\tcbz\tx9, .Ltask_exit");
    r#gen.emit(&format!("\tstr\tx0, [x9, #{STATUS}]"));
    r#gen.emit(&format!("\tmov\tx10, #{EXITED}"));
    r#gen.emit(&format!("\tstr\tx10, [x9, #{STATE}]"));
    r#gen.emit("\tmov\tx19, x9");
    r#gen.emit("\tb\t.Ltask_end");
    r#gen.emit(".Ltask_exit:");
    system_call(r#gen, Sys::Exit);

    r#gen.emit(".Ltask_failed:");
    r#gen.emit(&format!("\tldr\tx11, [x19, #{ROOT}]"));
    load(r#gen, "x9", "stone.task");
    r#gen.emit("\tcbz\tx9, .Ltask_report");
    r#gen.emit(&format!("\tstr\tx9, [x19, #{SEGMENT_NEXT}]"));
    r#gen.emit(&format!("\tstr\tx29, [x9, #{SEGMENT_FRAME}]"));
    if features.walks {
        load(r#gen, "x10", "stone.main_frame");
        r#gen.emit(&format!("\tstr\tx10, [x9, #{SEGMENT_END}]"));
    }
    r#gen.emit(&format!("\tstr\txzr, [x9, #{SEGMENT_NEXT}]"));
    r#gen.emit(&format!("\tstr\tx11, [x9, #{ROOT}]"));
    r#gen.emit(&format!("\tmov\tx10, #{FAILED}"));
    r#gen.emit(&format!("\tstr\tx10, [x9, #{STATE}]"));
    r#gen.emit("\tmov\tx19, x9");
    r#gen.emit("\tb\t.Ltask_end");
    r#gen.emit(".Ltask_report:");
    r#gen.emit("\tmov\tx20, x11");
    if features.walks {
        r#gen.emit(&format!("\tmov\tx0, #{}", ROOT + 8));
        r#gen.emit("\tbl\tstone.mem_alloc");
        r#gen.emit(&format!("\tstr\tx29, [x0, #{SEGMENT_FRAME}]"));
        load(r#gen, "x10", "stone.main_frame");
        r#gen.emit(&format!("\tstr\tx10, [x0, #{SEGMENT_END}]"));
        r#gen.emit(&format!("\tstr\txzr, [x0, #{SEGMENT_NEXT}]"));
        r#gen.emit(&format!("\tstr\tx0, [x19, #{SEGMENT_NEXT}]"));
        r#gen.emit(&format!("\tldr\tx10, [x20, #{SEGMENT_END}]"));
        store(r#gen, "x10", "stone.walk_end");
        r#gen.emit(&format!("\tldr\tx10, [x20, #{SEGMENT_NEXT}]"));
        store(r#gen, "x10", "stone.walk_next");
        r#gen.emit(&format!("\tldr\tx29, [x20, #{SEGMENT_FRAME}]"));
    }
    r#gen.emit(&format!("\tldr\tx10, [x20, #{SITE}]"));
    store(r#gen, "x10", "stone.site");
    r#gen.emit(&format!("\tldr\tx0, [x20, #{MESSAGE}]"));
    r#gen.emit(&format!("\tldr\tx21, [x20, #{DETAILED}]"));
    r#gen.emit(&format!("\tldr\tx22, [x20, #{FIRST}]"));
    r#gen.emit(&format!("\tldr\tx23, [x20, #{SECOND}]"));
    r#gen.emit("\tcbz\tx21, .Ltask_plain");
    r#gen.emit("\tsub\tsp, sp, #32");
    r#gen.emit(".Ltask_plain:");
    r#gen.emit("\tb\tstone.fail_resume");
}

/// Emits the part of `.Ltask_settle` that writes what the task in `x19` printed through
/// `.Lwrite_fd`, then frees the records, keeping `x19`.
fn replay(r#gen: &mut dyn AssemblyGenerator) {
    r#gen.emit("\tstp\tx20, x21, [sp, #-16]!");
    r#gen.emit(&format!("\tldr\tx20, [x19, #{OUTPUT}]"));
    r#gen.emit("\tcbz\tx20, .Ltask_replayed");
    r#gen.emit("\tmov\tx21, #0");
    r#gen.emit(".Ltask_replay:");
    r#gen.emit(&format!("\tldr\tx9, [x19, #{OUTPUT_USED}]"));
    r#gen.emit("\tcmp\tx21, x9");
    r#gen.emit("\tb.hs\t.Ltask_replay_done");
    r#gen.emit("\tadd\tx9, x20, x21");
    r#gen.emit("\tldp\tx3, x2, [x9]");
    r#gen.emit("\tadd\tx1, x9, #16");
    r#gen.emit("\tbl\t.Lwrite_fd");
    r#gen.emit("\tadd\tx9, x20, x21");
    r#gen.emit("\tldr\tx2, [x9, #8]");
    r#gen.emit("\tadd\tx21, x21, x2");
    r#gen.emit("\tadd\tx21, x21, #23");
    r#gen.emit("\tand\tx21, x21, #-8");
    r#gen.emit("\tb\t.Ltask_replay");
    r#gen.emit(".Ltask_replay_done:");
    r#gen.emit("\tmov\tx9, x20");
    r#gen.emit("\tbl\tstone.mem_free");
    r#gen.emit(&format!("\tstr\txzr, [x19, #{OUTPUT}]"));
    r#gen.emit(".Ltask_replayed:");
    r#gen.emit("\tldp\tx20, x21, [sp], #16");
}

/// Emits `.Ltask_keep`, where `.Lwrite_fd` goes on a task's thread: it keeps the `x2` bytes at
/// `x1` for the file `x3` with the running task, changing only what a write may.
pub fn keep_output(r#gen: &mut dyn AssemblyGenerator) {
    let saved = ["x19", "x20", "x21", "x22"];
    r#gen.emit(".Ltask_keep:");
    push_frame(r#gen, &saved);
    load(r#gen, "x19", "stone.task");
    r#gen.emit("\tmov\tx20, x1");
    r#gen.emit("\tmov\tx21, x2");
    r#gen.emit("\tmov\tx22, x3");
    r#gen.emit(&format!("\tldr\tx9, [x19, #{OUTPUT_USED}]"));
    r#gen.emit("\tadd\tx10, x9, x21");
    r#gen.emit("\tadd\tx10, x10, #23");
    r#gen.emit("\tand\tx10, x10, #-8");
    r#gen.emit(&format!("\tldr\tx11, [x19, #{OUTPUT_ROOM}]"));
    r#gen.emit("\tcmp\tx10, x11");
    r#gen.emit("\tb.ls\t.Ltask_keep_room");
    r#gen.emit("\tadd\tx1, x11, x11");
    r#gen.emit("\tcmp\tx1, x10");
    r#gen.emit("\tcsel\tx1, x1, x10, hs");
    r#gen.emit("\tmov\tx9, #256");
    r#gen.emit("\tcmp\tx1, x9");
    r#gen.emit("\tcsel\tx1, x1, x9, hs");
    r#gen.emit(&format!("\tstr\tx1, [x19, #{OUTPUT_ROOM}]"));
    r#gen.emit(&format!("\tldr\tx0, [x19, #{OUTPUT}]"));
    r#gen.emit("\tcbnz\tx0, .Ltask_keep_grow");
    r#gen.emit("\tmov\tx0, x1");
    r#gen.emit("\tbl\tstone.mem_alloc");
    r#gen.emit("\tb\t.Ltask_keep_made");
    r#gen.emit(".Ltask_keep_grow:");
    r#gen.emit("\tbl\tstone.mem_realloc");
    r#gen.emit(".Ltask_keep_made:");
    r#gen.emit(&format!("\tstr\tx0, [x19, #{OUTPUT}]"));
    r#gen.emit(".Ltask_keep_room:");
    r#gen.emit(&format!("\tldr\tx9, [x19, #{OUTPUT}]"));
    r#gen.emit(&format!("\tldr\tx10, [x19, #{OUTPUT_USED}]"));
    r#gen.emit("\tadd\tx9, x9, x10");
    r#gen.emit("\tstp\tx22, x21, [x9], #16");
    r#gen.emit("\tmov\tx10, x21");
    r#gen.emit(".Ltask_keep_byte:");
    r#gen.emit("\tcbz\tx10, .Ltask_keep_kept");
    r#gen.emit("\tldrb\tw11, [x20], #1");
    r#gen.emit("\tstrb\tw11, [x9], #1");
    r#gen.emit("\tsub\tx10, x10, #1");
    r#gen.emit("\tb\t.Ltask_keep_byte");
    r#gen.emit(".Ltask_keep_kept:");
    r#gen.emit(&format!("\tldr\tx10, [x19, #{OUTPUT_USED}]"));
    r#gen.emit("\tadd\tx10, x10, x21");
    r#gen.emit("\tadd\tx10, x10, #23");
    r#gen.emit("\tand\tx10, x10, #-8");
    r#gen.emit(&format!("\tstr\tx10, [x19, #{OUTPUT_USED}]"));
    pop_frame(r#gen, &saved);
}

/// Emits `.Lfail_in_task`, the part of `stone.fail` that runs on a task's thread: it records the
/// message in `x0`, its holes in `x21` and values in `x22` and `x23`, the site, and the frame
/// `x29`, then ends the task's thread, for its joiner to write the error.
pub fn fail_in_task(r#gen: &mut dyn AssemblyGenerator, walks: bool) {
    r#gen.emit(".Lfail_in_task:");
    load(r#gen, "x19", "stone.task");
    r#gen.emit(&format!("\tstr\tx0, [x19, #{MESSAGE}]"));
    r#gen.emit(&format!("\tstr\tx21, [x19, #{DETAILED}]"));
    r#gen.emit(&format!("\tstr\tx22, [x19, #{FIRST}]"));
    r#gen.emit(&format!("\tstr\tx23, [x19, #{SECOND}]"));
    load(r#gen, "x9", "stone.site");
    r#gen.emit(&format!("\tstr\tx9, [x19, #{SITE}]"));
    r#gen.emit(&format!("\tstr\tx29, [x19, #{SEGMENT_FRAME}]"));
    if walks {
        load(r#gen, "x9", "stone.main_frame");
        r#gen.emit(&format!("\tstr\tx9, [x19, #{SEGMENT_END}]"));
    }
    r#gen.emit(&format!("\tstr\txzr, [x19, #{SEGMENT_NEXT}]"));
    r#gen.emit(&format!("\tstr\tx19, [x19, #{ROOT}]"));
    r#gen.emit(&format!("\tmov\tx9, #{FAILED}"));
    r#gen.emit(&format!("\tstr\tx9, [x19, #{STATE}]"));
    r#gen.emit("\tb\t.Ltask_end");
}
