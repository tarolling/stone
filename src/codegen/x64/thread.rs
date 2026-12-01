//! The x86-64 runtime of the `thread` module's tasks.
//!
//! A task is a handle laid out as [`task`](crate::codegen::thread_block::task) says, made by
//! `stone.task_spawn` and freed, once nothing holds it, by joining it first. A spawn puts the task
//! at the end of a queue that every thread shares, then wakes a parked worker, or starts a new
//! one while fewer workers are busy than the machine has processors. A worker that waits for the
//! system (`.Lpool_wait`, around each such call) is not busy meanwhile, and one that finds the
//! queue empty while more are busy or parked than there are processors leaves the pool, so the
//! pool grows while tasks wait and shrinks back after. A worker is a thread on
//! a stack of the runtime's whose bottom holds its thread block
//! ([`thread_block`](crate::codegen::thread_block)): on Linux a thread `clone` starts on that
//! stack, and on Windows one `CreateThread` starts, which moves to it at once. It runs the first
//! queued task, then the next, and parks on a word of its block with `futex` (`WaitOnAddress` on
//! Windows) when the queue is empty.
//!
//! A thread that joins a task no worker has taken yet takes it from the queue and runs it itself,
//! on a stack of its own, so it never waits for a task nothing runs: a task that waits for tasks
//! it started runs them if no worker is free, and a pool of one thread per processor never
//! deadlocks. Otherwise the joiner marks the task's `DONE` word and sleeps on it until the
//! task's end wakes it.
//!
//! What a task reaches that another thread may reach too is shared: `stone.share` marks every
//! object a value reaches by making its count negative, minus its references, which the
//! thread block's rewrite of every count's change then changes atomically. What a task writes is
//! kept with it ([`task::OUTPUT`]) until it is joined. A task that fails records what
//! `stone.fail` had and ends, leaving its stack as it was: its worker leaves the pool, and the
//! thread that joins it writes the error, walking the task's calls and then its own; a task that
//! calls `os.exit` records its status for its joiner to exit with.

use super::system::{Sys, system_call};
use crate::codegen::thread_block::task::*;
use crate::codegen::thread_block::{
    POOLED, STACK_LINK, STACK_SIZE, WORKER_BASE, WORKER_IDLE, WORKER_LIMIT, WORKER_STACK,
    WORKER_WAKE,
};
use crate::codegen::{AssemblyGenerator, Os};

/// What a program's task runtime needs to work with the rest of its runtime.
#[derive(Clone, Copy, Debug, Default)]
pub struct Features {
    /// Whether runtime errors write the calls that led to them.
    pub walks: bool,
    /// Whether the program counts references, and so counts its live objects.
    pub counts: bool,
    /// Whether it draws random numbers, which a task's generator starts from one of.
    pub random: bool,
    /// Whether it writes output, which a task keeps until it is joined.
    pub prints: bool,
    /// Whether its maps can have removed entries, which sharing one closes up first.
    pub compacts: bool,
}

/// The flags of the `clone` that starts a worker's thread: the same memory, files, and signal
/// handlers, in the same process.
const CLONE_FLAGS: i64 = 0x100 // CLONE_VM
    | 0x200 // CLONE_FS
    | 0x400 // CLONE_FILES
    | 0x800 // CLONE_SIGHAND
    | 0x10000 // CLONE_THREAD
    | 0x40000; // CLONE_SYSVSEM

/// The text written when the system cannot start another thread.
const NO_THREAD: &str = "error: could not start a thread\\n";

/// Emits the task runtime: `stone.share`, `stone.task_spawn`, `stone.task_join`,
/// `stone.task_done`, `.Lfree_task` for `stone.free_enum`, `.Lworker`, where a worker's thread
/// takes tasks, and `.Ltask_end`, where a task ends with the task in `rbx`.
///
/// - `stone.share` marks the object `rdi`, counted as the kind `rsi` says (1 a string, 2 a list,
///   3 an enum value), and everything it reaches, as shared
/// - `stone.task_spawn` queues a task calling the function value `rdi` through the helper `rsi`,
///   and returns it
/// - `stone.task_join` runs the task `rdi` or waits for it, writes what it printed and raises its
///   error the first time, and returns the object holding what its function returned, which the
///   task keeps
/// - `stone.task_done` returns whether the task `rdi` has finished
pub fn thread_runtime(r#gen: &mut dyn AssemblyGenerator, features: Features) {
    let windows = r#gen.target().os == Os::Windows;
    r#gen.emit("\t.bss");
    r#gen.emit("\t.p2align\t3");
    // the running thread's task, 0 on the main thread, and the calls a failure walks next
    r#gen.emit("stone.task:");
    r#gen.emit("\t.zero\t8");
    if features.walks {
        r#gen.emit("stone.walk_end:");
        r#gen.emit("\t.zero\t8");
        r#gen.emit("stone.walk_next:");
        r#gen.emit("\t.zero\t8");
    }
    // what every thread shares, under stone.pool_lock: the stacks of tasks their joiners ran,
    // linked through their blocks, the queue of tasks no thread has taken, the parked workers,
    // how many workers there are, how many of them wait for the system, and how many may be
    // busy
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
    start_worker(r#gen, windows);
    worker(r#gen, windows);
    run(r#gen, features, windows);
    stacks(r#gen);
    join(r#gen, features, windows);
    waits(r#gen);
}

/// Emits `stone.share`, which walks what the object `rdi` reaches with a worklist of (object,
/// kind) pairs in `r12`, `r13` of them and room for `r14`, negating the count of each object
/// that is not shared yet. An object shared already has everything it reaches shared, and an
/// immortal one reaches nothing, so the walk stops at both.
fn share(r#gen: &mut dyn AssemblyGenerator, features: Features) {
    let saved = ["rbx", "r12", "r13", "r14", "r15"];
    r#gen.emit("stone.share:");
    r#gen.emit("\ttest\trdi, rdi");
    r#gen.emit("\tjz\t.Lshare_none");
    for reg in saved {
        r#gen.emit(&format!("\tpush\t{reg}"));
    }
    r#gen.emit("\tmov\trbx, rdi");
    r#gen.emit("\tmov\tr15, rsi");
    r#gen.emit("\tmov\tedi, 512");
    r#gen.emit("\tcall\tstone.mem_alloc");
    r#gen.emit("\tmov\tr12, rax");
    r#gen.emit("\tmov\tr14, 32");
    r#gen.emit("\tmov\tQWORD PTR [r12], rbx");
    r#gen.emit("\tmov\tQWORD PTR [r12 + 8], r15");
    r#gen.emit("\tmov\tr13d, 1");
    r#gen.emit(".Lshare_next:");
    r#gen.emit("\ttest\tr13, r13");
    r#gen.emit("\tjz\t.Lshare_done");
    r#gen.emit("\tdec\tr13");
    r#gen.emit("\tmov\trax, r13");
    r#gen.emit("\tshl\trax, 4");
    r#gen.emit("\tmov\trbx, QWORD PTR [r12 + rax]");
    r#gen.emit("\tmov\tr15, QWORD PTR [r12 + rax + 8]");
    r#gen.emit("\tmov\trax, QWORD PTR [rbx - 8]");
    r#gen.emit("\ttest\trax, rax");
    r#gen.emit("\tjle\t.Lshare_next"); // shared already
    // an immortal object's count starts at 1 << 62, far above any other
    r#gen.emit("\tmovabs\trcx, 0x2000000000000000");
    r#gen.emit("\tcmp\trax, rcx");
    r#gen.emit("\tjge\t.Lshare_next");
    r#gen.emit("\tneg\trax");
    r#gen.emit("\tmov\tQWORD PTR [rbx - 8], rax");
    r#gen.emit("\tcmp\tr15, 2");
    r#gen.emit("\tje\t.Lshare_list");
    r#gen.emit("\tcmp\tr15, 3");
    r#gen.emit("\tjne\t.Lshare_next"); // a string reaches nothing
    // an enum value's slots, as its kinds count them; a handle's count nothing
    r#gen.emit("\tcmp\tQWORD PTR [rbx], 0");
    r#gen.emit("\tjl\t.Lshare_next");
    r#gen.emit("\tmov\tr8, QWORD PTR [rbx + 8]");
    r#gen.emit("\tlea\tr9, [rbx + 16]");
    r#gen.emit(".Lshare_slot:");
    r#gen.emit("\ttest\tr8, r8");
    r#gen.emit("\tjz\t.Lshare_next");
    r#gen.emit("\tmov\trsi, r8");
    r#gen.emit("\tand\trsi, 3");
    r#gen.emit("\tshr\tr8, 2");
    r#gen.emit("\tmov\trdi, QWORD PTR [r9]");
    r#gen.emit("\tadd\tr9, 8");
    r#gen.emit("\ttest\trsi, rsi");
    r#gen.emit("\tjz\t.Lshare_slot");
    r#gen.emit("\tcall\t.Lshare_push");
    r#gen.emit("\tjmp\t.Lshare_slot");
    // a list's elements, each as many slots as its width, counted as its kinds say: r9 is the
    // slot, r10 how many fields of the element are left, and r11 their kinds
    r#gen.emit(".Lshare_list:");
    if features.compacts {
        // a map with removed entries closes up now, since threads then read it as it is
        r#gen.emit("\tmov\trax, QWORD PTR [rbx + 40]");
        r#gen.emit("\ttest\trax, rax");
        r#gen.emit("\tjz\t.Lshare_closed");
        r#gen.emit("\tcmp\tQWORD PTR [rax + 8], 0");
        r#gen.emit("\tje\t.Lshare_closed");
        r#gen.emit("\tmov\trdi, rbx");
        r#gen.emit("\tcall\tstone.map_compact");
        r#gen.emit(".Lshare_closed:");
    }
    r#gen.emit("\tmov\tr8, QWORD PTR [rbx + 24]");
    r#gen.emit("\ttest\tr8, r8");
    r#gen.emit("\tjz\t.Lshare_next");
    r#gen.emit("\txor\tr9d, r9d");
    r#gen.emit("\txor\tr10d, r10d");
    r#gen.emit(".Lshare_element:");
    r#gen.emit("\tcmp\tr9, QWORD PTR [rbx]");
    r#gen.emit("\tjge\t.Lshare_next");
    r#gen.emit("\ttest\tr10, r10");
    r#gen.emit("\tjnz\t.Lshare_field");
    r#gen.emit("\tmov\tr10, QWORD PTR [rbx + 32]");
    r#gen.emit("\tmov\tr11, r8");
    r#gen.emit(".Lshare_field:");
    r#gen.emit("\tmov\trsi, r11");
    r#gen.emit("\tand\trsi, 3");
    r#gen.emit("\tshr\tr11, 2");
    r#gen.emit("\tdec\tr10");
    r#gen.emit("\tmov\trax, QWORD PTR [rbx + 16]");
    r#gen.emit("\tmov\trdi, QWORD PTR [rax + r9 * 8]");
    r#gen.emit("\tinc\tr9");
    r#gen.emit("\ttest\trsi, rsi");
    r#gen.emit("\tjz\t.Lshare_element");
    r#gen.emit("\tcall\t.Lshare_push");
    r#gen.emit("\tjmp\t.Lshare_element");
    r#gen.emit(".Lshare_done:");
    r#gen.emit("\tmov\trax, r12");
    r#gen.emit("\tcall\tstone.mem_free");
    for reg in saved.iter().rev() {
        r#gen.emit(&format!("\tpop\t{reg}"));
    }
    r#gen.emit(".Lshare_none:");
    r#gen.emit("\tret");

    // pushes the object rdi of kind rsi unless it is null, growing the worklist when it is
    // full, and keeps r8 to r11
    r#gen.emit(".Lshare_push:");
    r#gen.emit("\ttest\trdi, rdi");
    r#gen.emit("\tjz\t.Lshare_pushed");
    r#gen.emit("\tcmp\tr13, r14");
    r#gen.emit("\tjb\t.Lshare_room");
    r#gen.emit("\tpush\trdi");
    r#gen.emit("\tpush\trsi");
    r#gen.emit("\tmov\trdi, r12");
    r#gen.emit("\tmov\trsi, r14");
    r#gen.emit("\tshl\trsi, 5");
    r#gen.emit("\tcall\tstone.mem_realloc");
    r#gen.emit("\tmov\tr12, rax");
    r#gen.emit("\tadd\tr14, r14");
    r#gen.emit("\tpop\trsi");
    r#gen.emit("\tpop\trdi");
    r#gen.emit(".Lshare_room:");
    r#gen.emit("\tmov\trax, r13");
    r#gen.emit("\tshl\trax, 4");
    r#gen.emit("\tmov\tQWORD PTR [r12 + rax], rdi");
    r#gen.emit("\tmov\tQWORD PTR [r12 + rax + 8], rsi");
    r#gen.emit("\tinc\tr13");
    r#gen.emit(".Lshare_pushed:");
    r#gen.emit("\tret");
}

/// The `futex` operations the runtime waits and wakes with, private to the process.
const FUTEX_WAIT: i64 = 128;
const FUTEX_WAKE: i64 = 129;

/// Emits a `futex` call on the word `rdi` that is already loaded: `op` with `rdx` already set.
fn futex(r#gen: &mut dyn AssemblyGenerator, op: i64) {
    r#gen.emit(&format!("\tmov\tesi, {op}"));
    r#gen.emit("\txor\tr10d, r10d");
    system_call(r#gen, Sys::Futex);
}

/// Emits `stone.task_spawn`, which shares the function value `rdi`, makes the task holding a
/// reference to it, and puts it in the queue, then wakes a parked worker to take it, or starts a
/// new one if fewer than one per processor are busy.
fn spawn(r#gen: &mut dyn AssemblyGenerator, features: Features) {
    let saved = ["rbx", "r12", "r13", "r14"];
    r#gen.emit("stone.task_spawn:");
    r#gen.emit("\tpush\trbp");
    r#gen.emit("\tmov\trbp, rsp");
    for reg in saved {
        r#gen.emit(&format!("\tpush\t{reg}"));
    }
    r#gen.emit("\tmov\tr12, rdi");
    r#gen.emit("\tmov\tr13, rsi");
    r#gen.emit("\tmov\tesi, 3");
    r#gen.emit("\tcall\tstone.share");
    // the task's own reference, which it releases when its function returns
    r#gen.emit("\tinc\tQWORD PTR [r12 - 8]");
    r#gen.emit(&format!("\tmov\trdi, {TAG}"));
    r#gen.emit("\txor\tesi, esi");
    r#gen.emit(&format!("\tmov\tedx, {SLOTS}"));
    r#gen.emit("\tcall\tstone.enum_new");
    r#gen.emit("\tmov\trbx, rax");
    r#gen.emit("\txor\teax, eax");
    r#gen.emit(&format!("\tmov\tecx, {SLOTS}"));
    r#gen.emit(".Lspawn_zero:");
    r#gen.emit("\tmov\tQWORD PTR [rbx + rcx * 8 + 8], rax");
    r#gen.emit("\tdec\trcx");
    r#gen.emit("\tjnz\t.Lspawn_zero");
    r#gen.emit(&format!("\tmov\tQWORD PTR [rbx + {FUNCTION}], r12"));
    r#gen.emit(&format!("\tmov\tQWORD PTR [rbx + {ENTRY}], r13"));
    if features.random {
        // a task's generator starts from a number this thread's draws, once it has started
        r#gen.emit("\tlea\trcx, [rip + stone.random_state]");
        r#gen.emit("\tcmp\tQWORD PTR [rcx + 32], 0");
        r#gen.emit("\tje\t.Lspawn_unseeded");
        r#gen.emit("\tcall\tstone.random_next");
        r#gen.emit(&format!("\tmov\tQWORD PTR [rbx + {SEED}], rax"));
        r#gen.emit(&format!("\tmov\tQWORD PTR [rbx + {SEEDED}], 1"));
        r#gen.emit(".Lspawn_unseeded:");
    }
    // the pool holds a worker per processor, counted at the first spawn
    r#gen.emit("\tcmp\tQWORD PTR [rip + stone.worker_limit], 0");
    r#gen.emit("\tjne\t.Lspawn_limited");
    r#gen.emit("\tcall\tstone.os_cpu_count");
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.worker_limit], rax");
    r#gen.emit(".Lspawn_limited:");
    r#gen.emit("\tcall\t.Ltask_lock");
    r#gen.emit("\tmov\trax, QWORD PTR [rip + stone.queue_tail]");
    r#gen.emit(&format!("\tmov\tQWORD PTR [rbx + {QUEUE_PREV}], rax"));
    r#gen.emit("\tlea\trcx, [rip + stone.queue_head]");
    r#gen.emit("\ttest\trax, rax");
    r#gen.emit("\tjz\t.Lspawn_first");
    r#gen.emit(&format!("\tlea\trcx, [rax + {QUEUE_NEXT}]"));
    r#gen.emit(".Lspawn_first:");
    r#gen.emit("\tmov\tQWORD PTR [rcx], rbx");
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.queue_tail], rbx");
    r#gen.emit("\tmov\trdi, QWORD PTR [rip + stone.idle]");
    r#gen.emit("\ttest\trdi, rdi");
    r#gen.emit("\tjz\t.Lspawn_no_idle");
    r#gen.emit(&format!("\tmov\trax, QWORD PTR [rdi + {WORKER_IDLE}]"));
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.idle], rax");
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.pool_lock], 0");
    r#gen.emit(&format!("\tadd\trdi, {WORKER_WAKE}"));
    r#gen.emit("\tmov\tQWORD PTR [rdi], 1");
    r#gen.emit("\tmov\tedx, 1");
    futex(r#gen, FUTEX_WAKE);
    r#gen.emit("\tjmp\t.Lspawn_done");
    r#gen.emit(".Lspawn_no_idle:");
    busy_below_limit(r#gen, ".Lspawn_unlock");
    r#gen.emit("\tinc\tQWORD PTR [rip + stone.workers]");
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.pool_lock], 0");
    r#gen.emit("\tcall\t.Ltask_start_worker");
    r#gen.emit("\ttest\trax, rax");
    r#gen.emit("\tjs\t.Ltask_no_thread");
    r#gen.emit("\tjmp\t.Lspawn_done");
    r#gen.emit(".Lspawn_unlock:");
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.pool_lock], 0");
    r#gen.emit(".Lspawn_done:");
    r#gen.emit("\tmov\trax, rbx");
    for reg in saved.iter().rev() {
        r#gen.emit(&format!("\tpop\t{reg}"));
    }
    r#gen.emit("\tpop\trbp");
    r#gen.emit("\tret");
    r#gen.emit(".Ltask_no_thread:");
    r#gen.emit("\tmov\tedi, 2"); // stderr
    r#gen.emit("\tlea\trsi, [rip + .Ltask_no_thread_text]");
    r#gen.emit(&format!("\tmov\tedx, {}", NO_THREAD.len() - 1));
    system_call(r#gen, Sys::Write);
    r#gen.emit("\tmov\tedi, 1");
    system_call(r#gen, Sys::Exit);
    r#gen.emit("\t.section\t.rodata");
    r#gen.emit(".Ltask_no_thread_text:");
    r#gen.emit(&format!("\t.string \"{NO_THREAD}\""));
    r#gen.emit("\t.text");
}

/// Emits code that jumps to `full` unless fewer workers are busy than there may be, under the
/// pool's lock: those not waiting for the system, parked ones included. Changes `rax`.
fn busy_below_limit(r#gen: &mut dyn AssemblyGenerator, full: &str) {
    r#gen.emit("\tmov\trax, QWORD PTR [rip + stone.workers]");
    r#gen.emit("\tsub\trax, QWORD PTR [rip + stone.blocked]");
    r#gen.emit("\tcmp\trax, QWORD PTR [rip + stone.worker_limit]");
    r#gen.emit(&format!("\tjge\t{full}"));
}

/// Emits `.Ltask_start_worker`, which starts a worker's thread on a stack of its own, already
/// counted in `stone.workers`, returning a negative number in `rax` if the system cannot, with
/// the stack's top in `r9` to give back. It changes `rax`, `rcx`, `rdx`, `rsi`, `rdi`, and
/// `r8` to `r11`.
fn start_worker(r#gen: &mut dyn AssemblyGenerator, windows: bool) {
    r#gen.emit(".Ltask_start_worker:");
    r#gen.emit("\tcall\t.Ltask_stack");
    r#gen.emit("\tmov\tr9, rax");
    if windows {
        r#gen.emit("\tlea\trdi, [rip + .Lworker_thread]");
        r#gen.emit("\tmov\trsi, rax");
        system_call(r#gen, Sys::ThreadStart);
    } else {
        r#gen.emit("\tlea\trsi, [rax - 16]");
        r#gen.emit(&format!("\tmov\tedi, {CLONE_FLAGS}"));
        r#gen.emit("\txor\tedx, edx");
        r#gen.emit("\txor\tr10d, r10d");
        r#gen.emit("\txor\tr8d, r8d");
        system_call(r#gen, Sys::Clone);
        r#gen.emit("\ttest\trax, rax");
        // the new thread, on its own stack
        r#gen.emit("\tjz\t.Lworker");
    }
    r#gen.emit("\tret");
}

/// Emits `.Lpool_wait` and `.Lpool_woke`, which go around each call into the system that may
/// wait ([`system::wait_begin`](super::system::wait_begin)) and keep every register but the
/// flags. On a worker's stack, `.Lpool_wait` counts the worker in
/// `stone.blocked`, so it is not busy, and starts another worker if a task is queued, none is
/// parked, and fewer than one per processor are busy, so that tasks waiting for the system never
/// hold the processors from the rest; if the system cannot start one, the queued tasks wait for
/// a busy worker as before. `.Lpool_woke` counts the worker as busy again. On the main thread's
/// stack, which is no worker's, both do nothing.
fn waits(r#gen: &mut dyn AssemblyGenerator) {
    let saved = ["rax", "rcx", "rdx", "rsi", "rdi", "r8", "r9", "r10", "r11"];
    r#gen.emit(".Lpool_wait:");
    r#gen.emit("\tpush\trax");
    r#gen.emit("\tmov\trax, rsp");
    r#gen.emit(&format!("\tand\trax, -{STACK_SIZE}"));
    r#gen.emit(&format!("\tcmp\tQWORD PTR [rax + {POOLED}], 0"));
    r#gen.emit("\tpop\trax");
    r#gen.emit("\tje\t.Lpool_wait_skip");
    for reg in saved {
        r#gen.emit(&format!("\tpush\t{reg}"));
    }
    r#gen.emit("\tcall\t.Ltask_lock");
    r#gen.emit("\tinc\tQWORD PTR [rip + stone.blocked]");
    r#gen.emit("\tcmp\tQWORD PTR [rip + stone.queue_head], 0");
    r#gen.emit("\tje\t.Lpool_wait_unlock");
    r#gen.emit("\tcmp\tQWORD PTR [rip + stone.idle], 0");
    r#gen.emit("\tjne\t.Lpool_wait_unlock");
    busy_below_limit(r#gen, ".Lpool_wait_unlock");
    r#gen.emit("\tinc\tQWORD PTR [rip + stone.workers]");
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.pool_lock], 0");
    r#gen.emit("\tcall\t.Ltask_start_worker");
    r#gen.emit("\ttest\trax, rax");
    r#gen.emit("\tjns\t.Lpool_wait_done");
    // no thread, so the worker and its stack are given back
    r#gen.emit("\tcall\t.Ltask_lock");
    r#gen.emit("\tdec\tQWORD PTR [rip + stone.workers]");
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.pool_lock], 0");
    r#gen.emit("\tmov\trdi, r9");
    r#gen.emit("\tcall\t.Ltask_unstack");
    r#gen.emit("\tjmp\t.Lpool_wait_done");
    r#gen.emit(".Lpool_wait_unlock:");
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.pool_lock], 0");
    r#gen.emit(".Lpool_wait_done:");
    for reg in saved.iter().rev() {
        r#gen.emit(&format!("\tpop\t{reg}"));
    }
    r#gen.emit(".Lpool_wait_skip:");
    r#gen.emit("\tret");

    r#gen.emit(".Lpool_woke:");
    r#gen.emit("\tpush\trax");
    r#gen.emit("\tmov\trax, rsp");
    r#gen.emit(&format!("\tand\trax, -{STACK_SIZE}"));
    r#gen.emit(&format!("\tcmp\tQWORD PTR [rax + {POOLED}], 0"));
    r#gen.emit("\tje\t.Lpool_woke_skip");
    r#gen.emit("\tcall\t.Ltask_lock");
    r#gen.emit("\tdec\tQWORD PTR [rip + stone.blocked]");
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.pool_lock], 0");
    r#gen.emit(".Lpool_woke_skip:");
    r#gen.emit("\tpop\trax");
    r#gen.emit("\tret");
}

/// Emits `.Lworker`, the loop a worker's thread runs on its own stack: it takes the first task
/// of the queue and runs it, or parks until a spawn wakes it. On Windows, `.Lworker_thread` is
/// where the thread starts, with the top of its stack in `rcx`, on the system's stack.
fn worker(r#gen: &mut dyn AssemblyGenerator, windows: bool) {
    if windows {
        r#gen.emit(".Lworker_thread:");
        for reg in WINDOWS_SAVED {
            r#gen.emit(&format!("\tpush\t{reg}"));
        }
        r#gen.emit(&format!("\tsub\trsp, {WINDOWS_XMM_ROOM}"));
        for (i, xmm) in WINDOWS_XMM.iter().enumerate() {
            r#gen.emit(&format!("\tmovupd\tXMMWORD PTR [rsp + {}], {xmm}", 16 * i));
        }
        r#gen.emit(&format!("\tlea\trdx, [rcx - {STACK_SIZE}]"));
        r#gen.emit(&format!("\tmov\tQWORD PTR [rdx + {WORKER_STACK}], rsp"));
        // the thread's bounds, which Windows checks the stack against
        r#gen.emit("\tmov\trax, QWORD PTR gs:[48]");
        r#gen.emit("\tmov\tr8, QWORD PTR [rax + 8]");
        r#gen.emit(&format!("\tmov\tQWORD PTR [rdx + {WORKER_BASE}], r8"));
        r#gen.emit("\tmov\tr8, QWORD PTR [rax + 16]");
        r#gen.emit(&format!("\tmov\tQWORD PTR [rdx + {WORKER_LIMIT}], r8"));
        r#gen.emit("\tmov\tQWORD PTR [rax + 8], rcx");
        r#gen.emit("\tmov\tQWORD PTR [rax + 16], rdx");
        r#gen.emit("\tlea\trsp, [rcx - 16]");
    }
    r#gen.emit(".Lworker:");
    // back to the top of the thread's stack, wherever the last task left it, which is a
    // worker's
    r#gen.emit("\tmov\trax, rsp");
    r#gen.emit(&format!("\tand\trax, -{STACK_SIZE}"));
    r#gen.emit(&format!("\tmov\tQWORD PTR [rax + {POOLED}], 1"));
    r#gen.emit(&format!("\tlea\trsp, [rax + {}]", STACK_SIZE - 16));
    r#gen.emit("\tcall\t.Ltask_lock");
    r#gen.emit("\tmov\trdi, QWORD PTR [rip + stone.queue_head]");
    r#gen.emit("\ttest\trdi, rdi");
    r#gen.emit("\tjz\t.Lworker_idle");
    r#gen.emit("\tcall\t.Ltask_unqueue");
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.pool_lock], 0");
    r#gen.emit("\tjmp\t.Ltask_run");
    // with nothing queued, a worker leaves if more are busy or parked than there are
    // processors, once workers that waited go on, and parks otherwise
    r#gen.emit(".Lworker_idle:");
    r#gen.emit("\tmov\trax, QWORD PTR [rip + stone.workers]");
    r#gen.emit("\tsub\trax, QWORD PTR [rip + stone.blocked]");
    r#gen.emit("\tcmp\trax, QWORD PTR [rip + stone.worker_limit]");
    r#gen.emit("\tjg\t.Lworker_leave");
    r#gen.emit("\tmov\trdi, rsp");
    r#gen.emit(&format!("\tand\trdi, -{STACK_SIZE}"));
    r#gen.emit(&format!("\tmov\tQWORD PTR [rdi + {WORKER_WAKE}], 0"));
    r#gen.emit("\tmov\trax, QWORD PTR [rip + stone.idle]");
    r#gen.emit(&format!("\tmov\tQWORD PTR [rdi + {WORKER_IDLE}], rax"));
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.idle], rdi");
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.pool_lock], 0");
    r#gen.emit(&format!("\tadd\trdi, {WORKER_WAKE}"));
    r#gen.emit(".Lworker_sleep:");
    r#gen.emit("\tcmp\tQWORD PTR [rdi], 0");
    r#gen.emit("\tjne\t.Lworker");
    r#gen.emit("\txor\tedx, edx");
    futex(r#gen, FUTEX_WAIT);
    r#gen.emit("\tjmp\t.Lworker_sleep");

    // a worker the pool has too many of ends its thread, under the lock, giving its stack to the
    // next worker or task
    r#gen.emit(".Lworker_leave:");
    r#gen.emit("\tdec\tQWORD PTR [rip + stone.workers]");
    if windows {
        r#gen.emit("\tmov\tQWORD PTR [rip + stone.pool_lock], 0");
        back_to_system_stack(r#gen);
        r#gen.emit("\tcall\t.Ltask_lock");
        r#gen.emit("\tmov\trax, QWORD PTR [rip + stone.stacks]");
        r#gen.emit(&format!("\tmov\tQWORD PTR [rbx + {STACK_LINK}], rax"));
        r#gen.emit("\tmov\tQWORD PTR [rip + stone.stacks], rbx");
        r#gen.emit("\tmov\tQWORD PTR [rip + stone.pool_lock], 0");
        system_stack_return(r#gen);
    } else {
        // nothing touches the stack once it is listed, so another thread may take it at once
        r#gen.emit("\tmov\trax, rsp");
        r#gen.emit(&format!("\tand\trax, -{STACK_SIZE}"));
        r#gen.emit("\tmov\trcx, QWORD PTR [rip + stone.stacks]");
        r#gen.emit(&format!("\tmov\tQWORD PTR [rax + {STACK_LINK}], rcx"));
        r#gen.emit("\tmov\tQWORD PTR [rip + stone.stacks], rax");
        r#gen.emit("\tmov\tQWORD PTR [rip + stone.pool_lock], 0");
        r#gen.emit("\txor\tedi, edi");
        system_call(r#gen, Sys::ExitThread);
    }

    // takes the task rdi out of the queue, under the lock, marking it running; changes rax and
    // rcx
    r#gen.emit(".Ltask_unqueue:");
    r#gen.emit(&format!("\tmov\tQWORD PTR [rdi + {STATE}], {RUNNING}"));
    r#gen.emit(&format!("\tmov\trax, QWORD PTR [rdi + {QUEUE_PREV}]"));
    r#gen.emit(&format!("\tmov\trcx, QWORD PTR [rdi + {QUEUE_NEXT}]"));
    r#gen.emit("\ttest\trax, rax");
    r#gen.emit("\tjz\t.Ltask_unqueue_first");
    r#gen.emit(&format!("\tmov\tQWORD PTR [rax + {QUEUE_NEXT}], rcx"));
    r#gen.emit("\tjmp\t.Ltask_unqueue_next");
    r#gen.emit(".Ltask_unqueue_first:");
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.queue_head], rcx");
    r#gen.emit(".Ltask_unqueue_next:");
    r#gen.emit("\ttest\trcx, rcx");
    r#gen.emit("\tjz\t.Ltask_unqueue_last");
    r#gen.emit(&format!("\tmov\tQWORD PTR [rcx + {QUEUE_PREV}], rax"));
    r#gen.emit("\tret");
    r#gen.emit(".Ltask_unqueue_last:");
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.queue_tail], rax");
    r#gen.emit("\tret");
}

/// Emits `.Ltask_run`, where a task starts on a stack of its own with the task in `rdi`: it
/// readies its thread block, calls the task's helper, keeps what it returns, and releases the
/// function value. Then `.Ltask_end`, where every task ends, with the task in `rbx`, whether it
/// returned, failed, or called `os.exit`, leaving its stack as it is: a joiner that ran it goes
/// back to its own stack, a worker takes the next task, and a worker whose task stopped, whose
/// stack the joiner's error may walk, leaves the pool.
fn run(r#gen: &mut dyn AssemblyGenerator, features: Features, windows: bool) {
    r#gen.emit(".Ltask_run:");
    // the outermost frame, where a failure's walk up the task's calls stops
    r#gen.emit("\txor\tebp, ebp");
    r#gen.emit("\tpush\trbp");
    r#gen.emit("\tmov\trbp, rsp");
    r#gen.emit("\tmov\trbx, rdi");
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.task], rbx");
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.call_depth], 0");
    if features.walks {
        r#gen.emit("\tmov\tQWORD PTR [rip + stone.main_frame], rbp");
    }
    if features.counts {
        r#gen.emit("\tmov\tQWORD PTR [rip + stone.live], 0");
    }
    if features.random {
        r#gen.emit("\tlea\trcx, [rip + stone.random_state]");
        r#gen.emit("\tmov\tQWORD PTR [rcx + 32], 0");
        r#gen.emit(&format!("\tcmp\tQWORD PTR [rbx + {SEEDED}], 0"));
        r#gen.emit("\tje\t.Ltask_unseeded");
        r#gen.emit(&format!("\tmov\trdi, QWORD PTR [rbx + {SEED}]"));
        r#gen.emit("\tcall\tstone.random_seed");
        r#gen.emit(".Ltask_unseeded:");
    }
    r#gen.emit(&format!("\tmov\trdi, QWORD PTR [rbx + {FUNCTION}]"));
    r#gen.emit(&format!("\tmov\trax, QWORD PTR [rbx + {ENTRY}]"));
    r#gen.emit("\tcall\trax");
    r#gen.emit("\tmov\trbx, QWORD PTR [rip + stone.task]");
    r#gen.emit(&format!("\tmov\tQWORD PTR [rbx + {RESULT}], rax"));
    r#gen.emit(&format!("\tmov\trax, QWORD PTR [rbx + {FUNCTION}]"));
    r#gen.emit("\tdec\tQWORD PTR [rax - 8]");
    r#gen.emit("\tjnz\t.Ltask_released");
    r#gen.emit("\tcall\tstone.free_enum");
    r#gen.emit(".Ltask_released:");
    r#gen.emit(&format!("\tmov\tQWORD PTR [rbx + {STATE}], {VALUE}"));
    r#gen.emit(".Ltask_end:");
    if features.counts {
        r#gen.emit("\tmov\trax, QWORD PTR [rip + stone.live]");
        r#gen.emit(&format!("\tmov\tQWORD PTR [rbx + {LIVE}], rax"));
    }
    // read first, since a joiner that sees the task done may free it
    r#gen.emit(&format!("\tmov\tr12, QWORD PTR [rbx + {RETURN}]"));
    r#gen.emit(&format!("\tmov\tr13, QWORD PTR [rbx + {STATE}]"));
    r#gen.emit("\tmov\teax, 1");
    r#gen.emit(&format!("\txchg\tQWORD PTR [rbx + {DONE}], rax"));
    r#gen.emit("\tcmp\trax, 2");
    r#gen.emit("\tjne\t.Ltask_told");
    r#gen.emit(&format!("\tlea\trdi, [rbx + {DONE}]"));
    r#gen.emit("\tmov\tedx, 1");
    futex(r#gen, FUTEX_WAKE);
    r#gen.emit(".Ltask_told:");
    r#gen.emit("\ttest\tr12, r12");
    r#gen.emit("\tjnz\t.Ltask_return");
    r#gen.emit(&format!("\tcmp\tr13, {VALUE}"));
    r#gen.emit("\tje\t.Lworker");
    // a worker whose task stopped keeps its stack as it is and leaves the pool
    r#gen.emit("\tcall\t.Ltask_lock");
    r#gen.emit("\tdec\tQWORD PTR [rip + stone.workers]");
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.pool_lock], 0");
    if windows {
        // back to the system's stack and its bounds, and out of the thread
        back_to_system_stack(r#gen);
        system_stack_return(r#gen);
    } else {
        r#gen.emit("\txor\tedi, edi");
        system_call(r#gen, Sys::ExitThread);
    }
    // the joiner that ran the task, back on its own stack
    r#gen.emit(".Ltask_return:");
    r#gen.emit("\tmov\trsp, r12");
    if windows {
        r#gen.emit("\tmov\trax, QWORD PTR gs:[48]");
        r#gen.emit(&format!("\tmov\trcx, QWORD PTR [rbx + {SYSTEM_BASE}]"));
        r#gen.emit("\tmov\tQWORD PTR [rax + 8], rcx");
        r#gen.emit(&format!("\tmov\trcx, QWORD PTR [rbx + {SYSTEM_LIMIT}]"));
        r#gen.emit("\tmov\tQWORD PTR [rax + 16], rcx");
    }
    r#gen.emit("\tret");
}

/// Emits code that moves a worker's thread on Windows from the runtime's stack back to the
/// system's, which `.Lworker_thread` left, with the system's bounds of it, leaving the block of
/// the stack it left in `rbx`.
fn back_to_system_stack(r#gen: &mut dyn AssemblyGenerator) {
    r#gen.emit("\tmov\trbx, rsp");
    r#gen.emit(&format!("\tand\trbx, -{STACK_SIZE}"));
    r#gen.emit("\tmov\trax, QWORD PTR gs:[48]");
    r#gen.emit(&format!("\tmov\trcx, QWORD PTR [rbx + {WORKER_BASE}]"));
    r#gen.emit("\tmov\tQWORD PTR [rax + 8], rcx");
    r#gen.emit(&format!("\tmov\trcx, QWORD PTR [rbx + {WORKER_LIMIT}]"));
    r#gen.emit("\tmov\tQWORD PTR [rax + 16], rcx");
    r#gen.emit(&format!("\tmov\trsp, QWORD PTR [rbx + {WORKER_STACK}]"));
}

/// Emits code that returns from `.Lworker_thread` on the system's stack, which ends the thread,
/// with the registers it saved.
fn system_stack_return(r#gen: &mut dyn AssemblyGenerator) {
    for (i, xmm) in WINDOWS_XMM.iter().enumerate() {
        r#gen.emit(&format!("\tmovupd\t{xmm}, XMMWORD PTR [rsp + {}]", 16 * i));
    }
    r#gen.emit(&format!("\tadd\trsp, {WINDOWS_XMM_ROOM}"));
    for reg in WINDOWS_SAVED.iter().rev() {
        r#gen.emit(&format!("\tpop\t{reg}"));
    }
    r#gen.emit("\txor\teax, eax");
    r#gen.emit("\tret");
}

/// The registers Microsoft's convention has a thread's code keep, which a worker's thread saves
/// on the system's stack.
const WINDOWS_SAVED: [&str; 8] = ["rbx", "rbp", "rdi", "rsi", "r12", "r13", "r14", "r15"];

/// The vector registers Microsoft's convention has a thread's code keep, and the room they take
/// below [`WINDOWS_SAVED`], which keeps the stack 16-byte aligned.
const WINDOWS_XMM: [&str; 10] = [
    "xmm6", "xmm7", "xmm8", "xmm9", "xmm10", "xmm11", "xmm12", "xmm13", "xmm14", "xmm15",
];
const WINDOWS_XMM_ROOM: usize = 16 * WINDOWS_XMM.len() + 8;

/// The registers a joiner keeps around running a task itself.
const INLINE_SAVED: [&str; 6] = ["rbx", "rbp", "r12", "r13", "r14", "r15"];

/// The vector registers a free routine keeps, which a joiner saves before it runs a task itself,
/// since `.Lfree_task` may do so where code holds floats in them.
const KEPT_XMM: std::ops::RangeInclusive<usize> = 3..=15;

/// Emits `.Ltask_stack`, which returns in `rax` the top of a stack for a task a joiner runs, a
/// finished one's or a new one, and `.Ltask_unstack`, which keeps the stack whose top is `rdi`
/// for the next, once nothing runs on it. Both take the pool's lock, as `.Ltask_lock` does,
/// changing only `rax`.
fn stacks(r#gen: &mut dyn AssemblyGenerator) {
    r#gen.emit(".Ltask_stack:");
    r#gen.emit("\tpush\trcx");
    r#gen.emit("\tcall\t.Ltask_lock");
    r#gen.emit("\tmov\trax, QWORD PTR [rip + stone.stacks]");
    r#gen.emit("\ttest\trax, rax");
    r#gen.emit("\tjz\t.Ltask_stack_new");
    r#gen.emit(&format!("\tmov\trcx, QWORD PTR [rax + {STACK_LINK}]"));
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.stacks], rcx");
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.pool_lock], 0");
    r#gen.emit(&format!("\tadd\trax, {STACK_SIZE}"));
    r#gen.emit("\tpop\trcx");
    r#gen.emit("\tret");
    r#gen.emit(".Ltask_stack_new:");
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.pool_lock], 0");
    r#gen.emit("\tpop\trcx");
    r#gen.emit("\tjmp\tstone.thread_stack");

    r#gen.emit(".Ltask_unstack:");
    r#gen.emit("\tpush\trcx");
    r#gen.emit("\tcall\t.Ltask_lock");
    r#gen.emit(&format!("\tlea\trcx, [rdi - {STACK_SIZE}]"));
    r#gen.emit("\tmov\trax, QWORD PTR [rip + stone.stacks]");
    r#gen.emit(&format!("\tmov\tQWORD PTR [rcx + {STACK_LINK}], rax"));
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.stacks], rcx");
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.pool_lock], 0");
    r#gen.emit("\tpop\trcx");
    r#gen.emit("\tret");

    // takes the pool's lock, changing rax; a plain store of 0 gives it back
    r#gen.emit(".Ltask_lock:");
    r#gen.emit("\tmov\teax, 1");
    r#gen.emit("\txchg\tQWORD PTR [rip + stone.pool_lock], rax");
    r#gen.emit("\ttest\trax, rax");
    r#gen.emit("\tjz\t.Ltask_locked");
    r#gen.emit("\tpause");
    r#gen.emit("\tjmp\t.Ltask_lock");
    r#gen.emit(".Ltask_locked:");
    r#gen.emit("\tret");
}

/// Emits `stone.task_join`, `stone.task_done`, `.Lfree_task`, and `.Ltask_settle`, which joins
/// the task in `rbx` the first time, with `rbp` the frame of the code joining it: it runs the
/// task itself if no thread has taken it yet, else waits for it, then counts its live objects as
/// this thread's, writes what it printed, and keeps the stack it ran on for the next task, or
/// stops as the task did.
fn join(r#gen: &mut dyn AssemblyGenerator, features: Features, windows: bool) {
    r#gen.emit("stone.task_join:");
    r#gen.emit("\tpush\trbp");
    r#gen.emit("\tmov\trbp, rsp");
    r#gen.emit("\tpush\trbx");
    r#gen.emit("\tpush\tr12");
    r#gen.emit("\tmov\trbx, rdi");
    r#gen.emit("\tcall\t.Ltask_settle");
    r#gen.emit(&format!("\tmov\trax, QWORD PTR [rbx + {RESULT}]"));
    r#gen.emit("\tpop\tr12");
    r#gen.emit("\tpop\trbx");
    r#gen.emit("\tpop\trbp");
    r#gen.emit("\tret");

    r#gen.emit("stone.task_done:");
    r#gen.emit("\txor\teax, eax");
    r#gen.emit(&format!("\tcmp\tQWORD PTR [rdi + {DONE}], 1"));
    r#gen.emit("\tsete\tal");
    r#gen.emit("\tret");

    // a task nothing holds is joined, then what it kept is released; this keeps every register
    // a free routine keeps
    let saved = ["rax", "rbx", "rsi", "rdi", "r8", "r9", "r10", "r11"];
    r#gen.emit(".Lfree_task:");
    for reg in saved {
        r#gen.emit(&format!("\tpush\t{reg}"));
    }
    r#gen.emit("\tmov\trbx, rax");
    r#gen.emit("\tcall\t.Ltask_settle");
    r#gen.emit(&format!("\tmov\trax, QWORD PTR [rbx + {RESULT}]"));
    r#gen.emit("\ttest\trax, rax");
    r#gen.emit("\tjz\t.Lfree_task_done");
    r#gen.emit("\tdec\tQWORD PTR [rax - 8]");
    r#gen.emit("\tjnz\t.Lfree_task_done");
    r#gen.emit("\tcall\tstone.free_enum");
    r#gen.emit(".Lfree_task_done:");
    for reg in saved.iter().rev() {
        r#gen.emit(&format!("\tpop\t{reg}"));
    }
    r#gen.emit("\tret");

    r#gen.emit(".Ltask_settle:");
    r#gen.emit(&format!("\tcmp\tQWORD PTR [rbx + {JOINED}], 0"));
    r#gen.emit("\tjne\t.Ltask_settled");
    r#gen.emit(&format!("\tmov\tQWORD PTR [rbx + {JOINED}], 1"));
    // a task no thread has taken is this thread's to run
    r#gen.emit(&format!("\tcmp\tQWORD PTR [rbx + {STATE}], {QUEUED}"));
    r#gen.emit("\tjne\t.Ltask_wait");
    r#gen.emit("\tcall\t.Ltask_lock");
    r#gen.emit(&format!("\tcmp\tQWORD PTR [rbx + {STATE}], {QUEUED}"));
    r#gen.emit("\tjne\t.Ltask_taken");
    r#gen.emit("\tmov\trdi, rbx");
    r#gen.emit("\tcall\t.Ltask_unqueue");
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.pool_lock], 0");
    r#gen.emit("\tcall\t.Ltask_inline");
    r#gen.emit("\tjmp\t.Ltask_waited");
    r#gen.emit(".Ltask_taken:");
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.pool_lock], 0");
    // marks that a joiner sleeps before sleeping, so the task's end wakes it; a task that was
    // done already is marked done again
    r#gen.emit(".Ltask_wait:");
    r#gen.emit(&format!("\tcmp\tQWORD PTR [rbx + {DONE}], 1"));
    r#gen.emit("\tje\t.Ltask_waited");
    // a worker that sleeps here is not busy, so the pool may start another
    r#gen.emit("\tcall\t.Lpool_wait");
    r#gen.emit(".Ltask_sleep:");
    r#gen.emit(&format!("\tcmp\tQWORD PTR [rbx + {DONE}], 1"));
    r#gen.emit("\tje\t.Ltask_woke");
    r#gen.emit("\tmov\teax, 2");
    r#gen.emit(&format!("\txchg\tQWORD PTR [rbx + {DONE}], rax"));
    r#gen.emit("\tcmp\trax, 1");
    r#gen.emit("\tje\t.Ltask_ended");
    r#gen.emit(&format!("\tlea\trdi, [rbx + {DONE}]"));
    r#gen.emit("\tmov\tedx, 2");
    futex(r#gen, FUTEX_WAIT);
    r#gen.emit("\tjmp\t.Ltask_sleep");
    r#gen.emit(".Ltask_ended:");
    r#gen.emit(&format!("\tmov\tQWORD PTR [rbx + {DONE}], 1"));
    r#gen.emit(".Ltask_woke:");
    r#gen.emit("\tcall\t.Lpool_woke");
    r#gen.emit(".Ltask_waited:");
    if features.counts {
        r#gen.emit(&format!("\tmov\trax, QWORD PTR [rbx + {LIVE}]"));
        r#gen.emit("\tadd\tQWORD PTR [rip + stone.live], rax");
    }
    if features.prints {
        replay(r#gen);
    }
    r#gen.emit(&format!("\tmov\trax, QWORD PTR [rbx + {STATE}]"));
    r#gen.emit(&format!("\tcmp\trax, {FAILED}"));
    r#gen.emit("\tje\t.Ltask_failed");
    r#gen.emit(&format!("\tcmp\trax, {EXITED}"));
    r#gen.emit("\tje\t.Ltask_exited");
    r#gen.emit(&format!("\tmov\trdi, QWORD PTR [rbx + {STACK}]"));
    r#gen.emit("\ttest\trdi, rdi");
    r#gen.emit("\tjz\t.Ltask_settled");
    r#gen.emit("\tcall\t.Ltask_unstack");
    r#gen.emit(".Ltask_settled:");
    r#gen.emit("\tret");

    // runs the task rbx, which this thread took from the queue, on a stack of its own, keeping
    // rbx, rbp, r12 to r15, and the floats a free routine keeps, and returns when the task ends
    r#gen.emit(".Ltask_inline:");
    for reg in INLINE_SAVED {
        r#gen.emit(&format!("\tpush\t{reg}"));
    }
    r#gen.emit(&format!("\tsub\trsp, {}", 8 * KEPT_XMM.count()));
    for (i, xmm) in KEPT_XMM.enumerate() {
        r#gen.emit(&format!("\tmovq\tQWORD PTR [rsp + {}], xmm{xmm}", 8 * i));
    }
    r#gen.emit("\tcall\t.Ltask_stack");
    r#gen.emit(&format!("\tmov\tQWORD PTR [rbx + {STACK}], rax"));
    r#gen.emit("\tcall\t.Ltask_switch");
    for (i, xmm) in KEPT_XMM.enumerate() {
        r#gen.emit(&format!("\tmovq\txmm{xmm}, QWORD PTR [rsp + {}]", 8 * i));
    }
    r#gen.emit(&format!("\tadd\trsp, {}", 8 * KEPT_XMM.count()));
    for reg in INLINE_SAVED.iter().rev() {
        r#gen.emit(&format!("\tpop\t{reg}"));
    }
    r#gen.emit("\tret");
    // the task's end returns to where this was called, through the stack kept in RETURN
    r#gen.emit(".Ltask_switch:");
    r#gen.emit(&format!("\tmov\tQWORD PTR [rbx + {RETURN}], rsp"));
    // a worker running the task is still a worker, and the main thread is not one
    r#gen.emit("\tmov\trcx, rsp");
    r#gen.emit(&format!("\tand\trcx, -{STACK_SIZE}"));
    r#gen.emit(&format!("\tmov\trcx, QWORD PTR [rcx + {POOLED}]"));
    r#gen.emit(&format!(
        "\tmov\tQWORD PTR [rax - {}], rcx",
        STACK_SIZE - POOLED
    ));
    if windows {
        r#gen.emit("\tmov\trcx, QWORD PTR gs:[48]");
        r#gen.emit("\tmov\trdx, QWORD PTR [rcx + 8]");
        r#gen.emit(&format!("\tmov\tQWORD PTR [rbx + {SYSTEM_BASE}], rdx"));
        r#gen.emit("\tmov\trdx, QWORD PTR [rcx + 16]");
        r#gen.emit(&format!("\tmov\tQWORD PTR [rbx + {SYSTEM_LIMIT}], rdx"));
        r#gen.emit("\tmov\tQWORD PTR [rcx + 8], rax");
        r#gen.emit(&format!("\tlea\trdx, [rax - {STACK_SIZE}]"));
        r#gen.emit("\tmov\tQWORD PTR [rcx + 16], rdx");
    }
    r#gen.emit("\tlea\trsp, [rax - 16]");
    r#gen.emit("\tmov\trdi, rbx");
    r#gen.emit("\tjmp\t.Ltask_run");

    // a task that called os.exit ends the program with its status, or ends this task with it
    r#gen.emit(".Ltask_exited:");
    r#gen.emit(&format!("\tmov\trdi, QWORD PTR [rbx + {STATUS}]"));
    r#gen.emit("\tmov\trax, QWORD PTR [rip + stone.task]");
    r#gen.emit("\ttest\trax, rax");
    r#gen.emit("\tjz\t.Ltask_exit");
    r#gen.emit(&format!("\tmov\tQWORD PTR [rax + {STATUS}], rdi"));
    r#gen.emit(&format!("\tmov\tQWORD PTR [rax + {STATE}], {EXITED}"));
    r#gen.emit("\tmov\trbx, rax");
    r#gen.emit("\tjmp\t.Ltask_end");
    r#gen.emit(".Ltask_exit:");
    system_call(r#gen, Sys::Exit);

    // a task that failed stops this task too, whose calls from here are written after the
    // failed task's, or else stops the program with its error
    r#gen.emit(".Ltask_failed:");
    r#gen.emit(&format!("\tmov\trcx, QWORD PTR [rbx + {ROOT}]"));
    r#gen.emit("\tmov\trax, QWORD PTR [rip + stone.task]");
    r#gen.emit("\ttest\trax, rax");
    r#gen.emit("\tjz\t.Ltask_report");
    r#gen.emit(&format!("\tmov\tQWORD PTR [rbx + {SEGMENT_NEXT}], rax"));
    r#gen.emit(&format!("\tmov\tQWORD PTR [rax + {SEGMENT_FRAME}], rbp"));
    if features.walks {
        r#gen.emit("\tmov\trdx, QWORD PTR [rip + stone.main_frame]");
        r#gen.emit(&format!("\tmov\tQWORD PTR [rax + {SEGMENT_END}], rdx"));
    }
    r#gen.emit(&format!("\tmov\tQWORD PTR [rax + {SEGMENT_NEXT}], 0"));
    r#gen.emit(&format!("\tmov\tQWORD PTR [rax + {ROOT}], rcx"));
    r#gen.emit(&format!("\tmov\tQWORD PTR [rax + {STATE}], {FAILED}"));
    r#gen.emit("\tmov\trbx, rax");
    r#gen.emit("\tjmp\t.Ltask_end");
    r#gen.emit(".Ltask_report:");
    r#gen.emit("\tmov\tr12, rcx");
    if features.walks {
        // the calls of this thread come last, from the join up to main's frame
        r#gen.emit(&format!("\tmov\tedi, {}", ROOT + 8));
        r#gen.emit("\tcall\tstone.mem_alloc");
        r#gen.emit(&format!("\tmov\tQWORD PTR [rax + {SEGMENT_FRAME}], rbp"));
        r#gen.emit("\tmov\trdx, QWORD PTR [rip + stone.main_frame]");
        r#gen.emit(&format!("\tmov\tQWORD PTR [rax + {SEGMENT_END}], rdx"));
        r#gen.emit(&format!("\tmov\tQWORD PTR [rax + {SEGMENT_NEXT}], 0"));
        r#gen.emit(&format!("\tmov\tQWORD PTR [rbx + {SEGMENT_NEXT}], rax"));
        r#gen.emit(&format!("\tmov\trax, QWORD PTR [r12 + {SEGMENT_END}]"));
        r#gen.emit("\tmov\tQWORD PTR [rip + stone.walk_end], rax");
        r#gen.emit(&format!("\tmov\trax, QWORD PTR [r12 + {SEGMENT_NEXT}]"));
        r#gen.emit("\tmov\tQWORD PTR [rip + stone.walk_next], rax");
        r#gen.emit(&format!("\tmov\trbp, QWORD PTR [r12 + {SEGMENT_FRAME}]"));
    }
    // stone.fail goes on with what it had in the task that failed first
    r#gen.emit(&format!("\tmov\trax, QWORD PTR [r12 + {SITE}]"));
    r#gen.emit("\tmov\tQWORD PTR [rip + stone.site], rax");
    r#gen.emit(&format!("\tmov\trdi, QWORD PTR [r12 + {MESSAGE}]"));
    r#gen.emit(&format!("\tmov\tr9, QWORD PTR [r12 + {HOLES}]"));
    r#gen.emit(&format!("\tmov\tr14, QWORD PTR [r12 + {FIRST}]"));
    r#gen.emit(&format!("\tmov\tr15, QWORD PTR [r12 + {SECOND}]"));
    r#gen.emit(&format!("\tmov\trbx, QWORD PTR [r12 + {DETAILED}]"));
    r#gen.emit("\ttest\trbx, rbx");
    r#gen.emit("\tjz\t.Ltask_plain");
    r#gen.emit("\tsub\trsp, 32");
    r#gen.emit(".Ltask_plain:");
    r#gen.emit("\tjmp\tstone.fail_resume");
}

/// Emits the part of `.Ltask_settle` that writes what the task in `rbx` printed, record by
/// record, through `.Lwrite_fd`, then frees the records.
fn replay(r#gen: &mut dyn AssemblyGenerator) {
    r#gen.emit("\tpush\tr12");
    r#gen.emit("\tpush\tr13");
    r#gen.emit(&format!("\tmov\tr12, QWORD PTR [rbx + {OUTPUT}]"));
    r#gen.emit("\ttest\tr12, r12");
    r#gen.emit("\tjz\t.Ltask_replayed");
    r#gen.emit("\txor\tr13d, r13d");
    r#gen.emit(".Ltask_replay:");
    r#gen.emit(&format!("\tcmp\tr13, QWORD PTR [rbx + {OUTPUT_USED}]"));
    r#gen.emit("\tjae\t.Ltask_replay_done");
    r#gen.emit("\tmov\trdi, QWORD PTR [r12 + r13]");
    r#gen.emit("\tmov\trdx, QWORD PTR [r12 + r13 + 8]");
    r#gen.emit("\tlea\trsi, [r12 + r13 + 16]");
    r#gen.emit("\tcall\t.Lwrite_fd");
    r#gen.emit("\tmov\trdx, QWORD PTR [r12 + r13 + 8]");
    r#gen.emit("\tlea\tr13, [r13 + rdx + 23]");
    r#gen.emit("\tand\tr13, -8");
    r#gen.emit("\tjmp\t.Ltask_replay");
    r#gen.emit(".Ltask_replay_done:");
    r#gen.emit("\tmov\trax, r12");
    r#gen.emit("\tcall\tstone.mem_free");
    r#gen.emit(&format!("\tmov\tQWORD PTR [rbx + {OUTPUT}], 0"));
    r#gen.emit(".Ltask_replayed:");
    r#gen.emit("\tpop\tr13");
    r#gen.emit("\tpop\tr12");
}

/// Emits `.Ltask_keep`, where `.Lwrite_fd` goes on a task's thread: it keeps the `rdx` bytes at
/// `rsi` for the file `rdi` with the running task, to be written when the task is joined,
/// clobbering `rax`, `rcx`, `rdx`, `rsi`, and `rdi`, as a write does.
pub fn keep_output(r#gen: &mut dyn AssemblyGenerator) {
    let saved = ["rbx", "r12", "r13", "r14"];
    r#gen.emit(".Ltask_keep:");
    for reg in saved {
        r#gen.emit(&format!("\tpush\t{reg}"));
    }
    r#gen.emit("\tmov\trbx, QWORD PTR [rip + stone.task]");
    r#gen.emit("\tmov\tr12, rdi");
    r#gen.emit("\tmov\tr13, rsi");
    r#gen.emit("\tmov\tr14, rdx");
    // the record's bytes: the file, the length, and the bytes padded to 8
    r#gen.emit(&format!("\tmov\trax, QWORD PTR [rbx + {OUTPUT_USED}]"));
    r#gen.emit("\tlea\trcx, [rax + r14 + 23]");
    r#gen.emit("\tand\trcx, -8");
    r#gen.emit(&format!("\tcmp\trcx, QWORD PTR [rbx + {OUTPUT_ROOM}]"));
    r#gen.emit("\tjbe\t.Ltask_keep_room");
    r#gen.emit(&format!("\tmov\trsi, QWORD PTR [rbx + {OUTPUT_ROOM}]"));
    r#gen.emit("\tadd\trsi, rsi");
    r#gen.emit("\tcmp\trsi, rcx");
    r#gen.emit("\tcmovb\trsi, rcx");
    r#gen.emit("\tcmp\trsi, 256");
    r#gen.emit("\tjae\t.Ltask_keep_size");
    r#gen.emit("\tmov\tesi, 256");
    r#gen.emit(".Ltask_keep_size:");
    r#gen.emit(&format!("\tmov\tQWORD PTR [rbx + {OUTPUT_ROOM}], rsi"));
    r#gen.emit(&format!("\tmov\trdi, QWORD PTR [rbx + {OUTPUT}]"));
    r#gen.emit("\ttest\trdi, rdi");
    r#gen.emit("\tjnz\t.Ltask_keep_grow");
    r#gen.emit("\tmov\trdi, rsi");
    r#gen.emit("\tcall\tstone.mem_alloc");
    r#gen.emit("\tjmp\t.Ltask_keep_made");
    r#gen.emit(".Ltask_keep_grow:");
    r#gen.emit("\tcall\tstone.mem_realloc");
    r#gen.emit(".Ltask_keep_made:");
    r#gen.emit(&format!("\tmov\tQWORD PTR [rbx + {OUTPUT}], rax"));
    r#gen.emit(".Ltask_keep_room:");
    r#gen.emit(&format!("\tmov\trdi, QWORD PTR [rbx + {OUTPUT}]"));
    r#gen.emit(&format!("\tadd\trdi, QWORD PTR [rbx + {OUTPUT_USED}]"));
    r#gen.emit("\tmov\tQWORD PTR [rdi], r12");
    r#gen.emit("\tmov\tQWORD PTR [rdi + 8], r14");
    r#gen.emit("\tadd\trdi, 16");
    r#gen.emit("\tmov\trsi, r13");
    r#gen.emit("\tmov\trcx, r14");
    r#gen.emit("\trep\tmovsb");
    r#gen.emit(&format!("\tmov\trax, QWORD PTR [rbx + {OUTPUT_USED}]"));
    r#gen.emit("\tlea\trax, [rax + r14 + 23]");
    r#gen.emit("\tand\trax, -8");
    r#gen.emit(&format!("\tmov\tQWORD PTR [rbx + {OUTPUT_USED}], rax"));
    for reg in saved.iter().rev() {
        r#gen.emit(&format!("\tpop\t{reg}"));
    }
    r#gen.emit("\tret");
}

/// Emits the part of `stone.fail` that runs on a task's thread, `.Lfail_in_task`: it records
/// what `stone.fail` had in the running task (the message in `rdi`, whether it is detailed in
/// `rbx`, its holes in `r9` and values in `r14` and `r15`, the site, and the frame the walk up
/// its calls starts at), then ends the task's thread, for its joiner to write the error.
pub fn fail_in_task(r#gen: &mut dyn AssemblyGenerator, walks: bool) {
    r#gen.emit(".Lfail_in_task:");
    r#gen.emit("\tmov\trax, QWORD PTR [rip + stone.task]");
    r#gen.emit(&format!("\tmov\tQWORD PTR [rax + {MESSAGE}], rdi"));
    r#gen.emit(&format!("\tmov\tQWORD PTR [rax + {DETAILED}], rbx"));
    r#gen.emit(&format!("\tmov\tQWORD PTR [rax + {HOLES}], r9"));
    r#gen.emit(&format!("\tmov\tQWORD PTR [rax + {FIRST}], r14"));
    r#gen.emit(&format!("\tmov\tQWORD PTR [rax + {SECOND}], r15"));
    r#gen.emit("\tmov\trcx, QWORD PTR [rip + stone.site]");
    r#gen.emit(&format!("\tmov\tQWORD PTR [rax + {SITE}], rcx"));
    r#gen.emit(&format!("\tmov\tQWORD PTR [rax + {SEGMENT_FRAME}], rbp"));
    if walks {
        r#gen.emit("\tmov\trcx, QWORD PTR [rip + stone.main_frame]");
        r#gen.emit(&format!("\tmov\tQWORD PTR [rax + {SEGMENT_END}], rcx"));
    }
    r#gen.emit(&format!("\tmov\tQWORD PTR [rax + {SEGMENT_NEXT}], 0"));
    r#gen.emit(&format!("\tmov\tQWORD PTR [rax + {ROOT}], rax"));
    r#gen.emit(&format!("\tmov\tQWORD PTR [rax + {STATE}], {FAILED}"));
    r#gen.emit("\tmov\trbx, rax");
    r#gen.emit("\tjmp\t.Ltask_end");
}
