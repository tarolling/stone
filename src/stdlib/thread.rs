//! The builtin `thread` module: running functions on other threads and waiting for what they
//! give.
//!
//! Like `net`, it is written in stone, in `thread.stn`, which a program that says `use thread`
//! is linked with like a module file of its own. That file defines `task[T]` and the helpers
//! built on it, such as `thread.map`, and reaches the threads themselves through the internal
//! module `thread_sys`, which only stone's own modules may use.
//!
//! A task runs a function that takes no arguments, usually a closure such as
//! `|| total(left)`, on a pool of threads, one per processor, plus one for each task that waits
//! for the system (to sleep, to run a program, or for the network). Since stone has value semantics,
//! a task never shares a value it could change with the code that started it: a closure holds
//! copies of what it captures. What a task prints is kept until it is joined, and written then, so a program
//! prints the same whatever order its threads run in.

use super::BuiltinDoc;

/// The name a program imports the module by, as in `use thread`.
pub const MODULE: &str = "thread";

/// The module's stone source, which `use thread` links with the program.
pub const SOURCE: &str = include_str!("thread.stn");

/// The name of the internal module through which `thread.stn` starts and joins threads.
pub const SYS_MODULE: &str = "thread_sys";

/// What the internal module is for.
pub const SYS_MODULE_DOC: &str = "The threads behind the builtin `thread` module.";

/// The linked name of the function that starts a task, whose calls are where values cross to
/// another thread.
pub const SPAWN: &str = "thread_sys.spawn";

/// The linked name of the function that waits for a task and gives what it returned.
pub const JOIN: &str = "thread_sys.join";

/// The linked name of the function that tells whether a task has finished.
pub const DONE: &str = "thread_sys.done";

/// The builtin functions that may wait for the system: to sleep, to run a program, or for the
/// network. A worker of the pool waiting in one hands its place to another, so the pool can
/// start another worker for the tasks still queued, as compiled code does around the system
/// calls that wait.
pub const WAITING_CALLS: [&str; 7] = [
    "time.sleep",
    "os.run",
    "net_sys.connect",
    "net_sys.connect_unix",
    "net_sys.exchange",
    "net_sys.ready",
    "net_sys.lookup",
];

/// The methods of a socket or listener that may wait for the network, which a worker of the
/// pool waits in as it waits in one of [`WAITING_CALLS`].
pub const WAITING_METHODS: [&str; 9] = [
    "accept",
    "send",
    "send_bytes",
    "read_line",
    "read",
    "read_all",
    "read_bytes",
    "read_exact",
    "read_all_bytes",
];

pub static SYS_DOCS: [BuiltinDoc; 3] = [
    BuiltinDoc {
        name: SPAWN,
        signature: "thread_sys.spawn[T](f: fn() -> T) -> native_task",
        description: "Starts calling `f` on another thread, keeping what it prints until \
                      it is joined.",
    },
    BuiltinDoc {
        name: JOIN,
        signature: "thread_sys.join[T](t: native_task) -> T",
        description: "Waits for `t` to finish, writes what it printed if this is the first \
                      join, and returns what its function returned, or stops the program with \
                      its error.",
    },
    BuiltinDoc {
        name: DONE,
        signature: "thread_sys.done(t: native_task) -> bool",
        description: "Returns whether `t` has finished, without waiting.",
    },
];
