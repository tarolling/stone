//! How the x86-64 runtime calls the operating system.
//!
//! On Linux the runtime makes system calls itself, with the number in `eax` and the arguments in
//! `rdi`, `rsi`, `rdx`, `r10`, `r8`, and `r9`. Windows has no stable system call interface, so
//! there the same code calls a shim per call, `stone.sys_<name>` (see `windows::windows_shims`),
//! which keeps a Linux system call's contract over `kernel32.dll`: the same arguments, the
//! result or the negative Linux error number in `rax`, and no other register changed but `rcx`
//! and `r11`, which `syscall` changes too. So the rest of the runtime is the same on both.

use crate::codegen::{AssemblyGenerator, Os};

/// A call into the operating system that the x86-64 runtime makes, named for the Linux system
/// call it is on Linux.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Sys {
    Read,
    Write,
    Close,
    Mmap,
    Munmap,
    Mremap,
    Nanosleep,
    Getpid,
    Uname,
    Getcwd,
    Getdents64,
    ClockGettime,
    Exit,
    Openat,
    Mkdirat,
    Unlinkat,
    Faccessat,
    Getrandom,
    /// The number of processors, which only Windows asks for, since Linux reads it from
    /// [`CPU_ONLINE`](crate::codegen::context::CPU_ONLINE).
    CpuCount,
    /// Linux's `clone`, which starts a task's thread on a stack of its own.
    Clone,
    /// Linux's `futex`, private to the process: waits while the 32-bit word `rdi` holds `rdx`
    /// (`rsi` 128), or wakes `rdx` threads waiting on it (`rsi` 129). Windows waits with
    /// `WaitOnAddress`.
    Futex,
    /// Linux's `exit`, which ends only the calling thread.
    ExitThread,
    /// Starts a thread at the code `rdi`, with `rsi` in `rcx`, returning its handle, which only
    /// Windows asks for, since Linux starts threads with [`Sys::Clone`].
    ThreadStart,
    /// `mprotect` of the `rsi` bytes at `rdi`, which the runtime makes only with `rdx` 0, so that
    /// touching them faults: the guard page under each thread block. Windows protects them with
    /// `VirtualProtect`, always as `PAGE_NOACCESS`.
    Mprotect,
    Socket,
    Connect,
    Bind,
    Listen,
    Accept4,
    Getsockname,
    Setsockopt,
    Getsockopt,
    Sendto,
    Recvfrom,
    /// `poll` of one descriptor, the only kind the runtime makes.
    Poll,
    /// `fcntl` of a socket, to get its flags or to make it block or not.
    Fcntl,
    /// `close` of a socket or listener, which Windows closes with `closesocket` rather than
    /// `CloseHandle`.
    CloseSocket,
    /// The addresses Windows' resolver gives the host name string `rdi`, written to the `rdx`
    /// bytes at `rsi` as `stdlib::net::lookup` gives them, returning how many bytes it wrote, 0
    /// for a host it does not know. Only Windows asks, since `net.stn` finds addresses itself
    /// on Linux.
    Lookup,
}

impl Sys {
    /// Every call, in the order the Windows shims are emitted.
    pub const ALL: [Sys; 38] = [
        Sys::Read,
        Sys::Write,
        Sys::Close,
        Sys::Mmap,
        Sys::Munmap,
        Sys::Mremap,
        Sys::Nanosleep,
        Sys::Getpid,
        Sys::Uname,
        Sys::Getcwd,
        Sys::Getdents64,
        Sys::ClockGettime,
        Sys::Exit,
        Sys::Openat,
        Sys::Mkdirat,
        Sys::Unlinkat,
        Sys::Faccessat,
        Sys::Getrandom,
        Sys::CpuCount,
        Sys::Clone,
        Sys::Futex,
        Sys::ExitThread,
        Sys::ThreadStart,
        Sys::Mprotect,
        Sys::Socket,
        Sys::Connect,
        Sys::Bind,
        Sys::Listen,
        Sys::Accept4,
        Sys::Getsockname,
        Sys::Setsockopt,
        Sys::Getsockopt,
        Sys::Sendto,
        Sys::Recvfrom,
        Sys::Poll,
        Sys::Fcntl,
        Sys::CloseSocket,
        Sys::Lookup,
    ];

    /// Returns whether the call is one of a socket's, whose Windows shim calls `ws2_32.dll`.
    pub fn is_socket(self) -> bool {
        Sys::ALL[Sys::ALL
            .iter()
            .position(|&call| call == Sys::Socket)
            .unwrap()..]
            .contains(&self)
    }

    /// Returns whether the call may wait for something other than the processor (the time, a
    /// connection, or another process) for long, so that a worker of the pool waiting in it lets
    /// another take its place. A futex wait is not one, since a parked worker waits in one too;
    /// a join waits around its own.
    ///
    /// For example, `Sys::Nanosleep.waits()` is true and `Sys::Write.waits()` false.
    pub fn waits(self) -> bool {
        matches!(
            self,
            Sys::Nanosleep
                | Sys::Connect
                | Sys::Accept4
                | Sys::Sendto
                | Sys::Recvfrom
                | Sys::Poll
                | Sys::Lookup
        )
    }

    /// Returns the call's Linux system call number, or `None` for one Linux has not.
    ///
    /// For example, `Sys::Write.linux()` is `Some(1)`.
    pub fn linux(self) -> Option<u32> {
        Some(match self {
            Sys::Read => 0,
            Sys::Write => 1,
            Sys::Close => 3,
            Sys::Mmap => 9,
            Sys::Munmap => 11,
            Sys::Mremap => 25,
            Sys::Nanosleep => 35,
            Sys::Getpid => 39,
            Sys::Uname => 63,
            Sys::Getcwd => 79,
            Sys::Getdents64 => 217,
            Sys::ClockGettime => 228,
            Sys::Exit => 231,
            Sys::Openat => 257,
            Sys::Mkdirat => 258,
            Sys::Unlinkat => 263,
            Sys::Faccessat => 269,
            Sys::Getrandom => 318,
            Sys::CpuCount => return None,
            Sys::Clone => 56,
            Sys::Futex => 202,
            Sys::ExitThread => 60,
            Sys::ThreadStart => return None,
            Sys::Mprotect => 10,
            Sys::Socket => 41,
            Sys::Connect => 42,
            Sys::Bind => 49,
            Sys::Listen => 50,
            Sys::Accept4 => 288,
            Sys::Getsockname => 51,
            Sys::Setsockopt => 54,
            Sys::Getsockopt => 55,
            Sys::Sendto => 44,
            Sys::Recvfrom => 45,
            Sys::Poll => 7,
            Sys::Fcntl => 72,
            Sys::CloseSocket => 3,
            Sys::Lookup => return None,
        })
    }

    /// Returns the call's name, as Linux names its system call.
    pub fn name(self) -> &'static str {
        match self {
            Sys::Read => "read",
            Sys::Write => "write",
            Sys::Close => "close",
            Sys::Mmap => "mmap",
            Sys::Munmap => "munmap",
            Sys::Mremap => "mremap",
            Sys::Nanosleep => "nanosleep",
            Sys::Getpid => "getpid",
            Sys::Uname => "uname",
            Sys::Getcwd => "getcwd",
            Sys::Getdents64 => "getdents64",
            Sys::ClockGettime => "clock_gettime",
            Sys::Exit => "exit_group",
            Sys::Openat => "openat",
            Sys::Mkdirat => "mkdirat",
            Sys::Unlinkat => "unlinkat",
            Sys::Faccessat => "faccessat",
            Sys::Getrandom => "getrandom",
            Sys::CpuCount => "cpu_count",
            Sys::Clone => "clone",
            Sys::Futex => "futex",
            Sys::ExitThread => "exit",
            Sys::ThreadStart => "thread_start",
            Sys::Mprotect => "mprotect",
            Sys::Socket => "socket",
            Sys::Connect => "connect",
            Sys::Bind => "bind",
            Sys::Listen => "listen",
            Sys::Accept4 => "accept4",
            Sys::Getsockname => "getsockname",
            Sys::Setsockopt => "setsockopt",
            Sys::Getsockopt => "getsockopt",
            Sys::Sendto => "sendto",
            Sys::Recvfrom => "recvfrom",
            Sys::Poll => "poll",
            Sys::Fcntl => "fcntl",
            Sys::CloseSocket => "close_socket",
            Sys::Lookup => "lookup",
        }
    }

    /// Returns the label of the call's Windows shim, such as `stone.sys_write`.
    pub fn shim(self) -> String {
        format!("stone.sys_{}", self.name())
    }
}

/// Emits a call into the operating system with its arguments where a Linux system call takes
/// them, which returns its result in `rax` and changes no other register but `rcx` and `r11`.
///
/// On Linux that is `mov eax, n` and `syscall`. On Windows it calls the call's shim.
pub fn system_call(r#gen: &mut dyn AssemblyGenerator, call: Sys) {
    let waits = call.waits();
    if waits {
        wait_begin(r#gen);
    }
    match r#gen.target().os {
        Os::Windows => r#gen.emit(&format!("\tcall\t{}", call.shim())),
        _ => {
            let number = call
                .linux()
                .expect("a system call the runtime makes on Linux");
            r#gen.emit(&format!("\tmov\teax, {number}"));
            r#gen.emit("\tsyscall");
        }
    }
    if waits {
        wait_end(r#gen);
    }
}

/// Emits what comes before a call into the system that may wait, in a program that starts
/// tasks: a worker of the pool stops counting as busy until [`wait_end`], so the pool may start
/// another worker for the tasks still queued (see `thread::thread_runtime`). It changes no
/// register, so it goes before any system call.
pub fn wait_begin(r#gen: &mut dyn AssemblyGenerator) {
    if r#gen.pooled() {
        r#gen.emit("\tcall\t.Lpool_wait");
    }
}

/// Emits what comes after a call into the system that [`wait_begin`] went before: the worker
/// counts as busy again. It changes no register but the flags, so it goes right after the call.
pub fn wait_end(r#gen: &mut dyn AssemblyGenerator) {
    if r#gen.pooled() {
        r#gen.emit("\tcall\t.Lpool_woke");
    }
}
