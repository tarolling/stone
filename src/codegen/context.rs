//! Bookkeeping that every backend shares: the checked and lowered program, labels, interned
//! string literals, runtime failures, and which runtime routines the program needs.
//!
//! For example, both backends ask [`Context::fail_label`] for `division by zero`, get the same
//! label back every time, and later emit one stub behind it that prints the message.

use crate::ast::{Expr, ExprKind, Mod, Stmt, StmtKind};
use crate::checker::{Analysis, Structs, Type, TypeChecker, variants};
use crate::codegen::ir::inline::inline;
use crate::codegen::ir::lower::{TABLE_ENTRY, lower_with};
use crate::codegen::ir::opt::{Options, optimize_cached};
use crate::codegen::ir::reach::remove_unreachable;
use crate::codegen::ir::stats;
use crate::codegen::ir::trig;
use crate::codegen::ir::{Callee, Inst, Program};
use crate::codegen::{Architecture, AssemblyGenerator, Os, Target};
use crate::diagnostic::Severity;
use crate::project::SourceMap;
use crate::span::{FileId, Span};
use std::collections::{BTreeSet, HashMap, HashSet};
use std::rc::Rc;

/// Runtime routines for list methods and slices, which `builtins::list_methods` emits in each
/// backend for the ones a program calls.
pub const LIST_ROUTINES: &[&str] = &[
    "stone.list_slice",
    "stone.list_pop",
    "stone.list_insert",
    "stone.list_extend",
    "stone.list_reserve",
    "stone.slots_eq",
    "stone.floats_eq",
    "stone.list_reuse",
    "stone.list_sort_int",
    "stone.list_sort_float",
    "stone.list_sort_str",
    "stone.byte_list_new",
    "stone.byte_list_append",
    "stone.byte_list_reserve",
];

/// The runtime routines behind maps, which each backend's `builtins::map_runtime` emits when the
/// program calls them.
pub const MAP_ROUTINES: &[&str] = &[
    "stone.map_find",
    "stone.map_slot",
    "stone.map_take",
    "stone.map_settle",
    "stone.map_compact",
    "stone.map_holes",
];

/// The runtime routines behind string methods, indexes, slices, and ordering, which each
/// backend's `builtins::string_methods` emits when the program calls them.
pub const STRING_METHOD_ROUTINES: &[&str] = &[
    "stone.str_strip",
    "stone.str_split_ws",
    "stone.str_split",
    "stone.str_at",
    "stone.str_slice_of",
    "stone.str_cmp",
    "stone.str_join",
    "stone.str_position",
    "stone.str_starts",
    "stone.str_ends",
    "stone.str_char",
    "stone.str_splitlines",
    "stone.str_lower",
    "stone.str_upper",
    "stone.str_rposition",
    "stone.str_count",
    "stone.str_replace",
    "stone.byte_value",
];

/// The routines of `bytes` that differ from strings', emitted only when called (see
/// `x64::bytes::bytes_runtime`).
pub const BYTES_ROUTINES: &[&str] = &[
    "stone.bytes_eq",
    "stone.bytes_cmp",
    "stone.bytes_find",
    "stone.bytes_slice_of",
    "stone.bytes_append_slice",
    "stone.bytes_push",
    "stone.bytes_check",
    "stone.bytes_from_list",
    "stone.gui_pack",
    "stone.gui_pack_scaled",
];

/// Runtime routines that need the string runtime, even in a program where no expression is a
/// `str`, such as one that only prints `args()`.
const STRING_ROUTINES: &[&str] = &[
    "stone.parse_int",
    "stone.parse_float",
    "stone.str_strip",
    "stone.str_split_ws",
    "stone.str_split",
    "stone.str_at",
    "stone.str_slice_of",
    "stone.str_cmp",
    "stone.str_join",
    "stone.str_position",
    "stone.str_starts",
    "stone.str_ends",
    "stone.str_char",
    "stone.byte_value",
    "stone.input",
    "stone.args",
    "stone.os_env",
    "stone.os_platform",
    "stone.os_arch",
    "stone.os_hostname",
    "stone.os_cwd",
    "stone.fs_read",
    "stone.fs_read_lines",
    "stone.fs_write",
    "stone.fs_append",
    "stone.fs_list_dir",
    "stone.fs_exists",
    "stone.fs_remove",
    "stone.fs_make_dir",
    "stone.fs_read_bytes",
    "stone.bytes_text",
    "stone.os_run",
    "stone.text_end",
];

/// The runtime routine behind each function of a builtin module that calls the runtime, by its
/// linked name. Each module's routines share a prefix, such as `stone.os_` or `stone.time_`.
///
/// For example, `os.env("HOME")` lowers to a call of `stone.os_env`. The `math` module lowers
/// to plain IR instead, so it has none.
pub const MODULE_ROUTINES: [(&str, &str); 78] = [
    ("os.env", "stone.os_env"),
    ("os.has_env", "stone.os_has_env"),
    ("os.platform", "stone.os_platform"),
    ("os.arch", "stone.os_arch"),
    ("os.hostname", "stone.os_hostname"),
    ("os.cpu_count", "stone.os_cpu_count"),
    ("os.pid", "stone.os_pid"),
    ("os.cwd", "stone.os_cwd"),
    ("os.random_bytes", "stone.os_random_bytes"),
    ("os.exit", "stone.os_exit"),
    ("os.run", "stone.os_run"),
    ("random.seed", "stone.random_seed"),
    ("random.random", "stone.random_float"),
    ("time.now", "stone.time_now"),
    ("time.clock", "stone.time_clock"),
    ("time.sleep", "stone.time_sleep"),
    ("fs.read", "stone.fs_read"),
    ("fs.read_lines", "stone.fs_read_lines"),
    ("fs.write", "stone.fs_write"),
    ("fs.append", "stone.fs_append"),
    ("fs.list_dir", "stone.fs_list_dir"),
    ("fs.exists", "stone.fs_exists"),
    ("fs.remove", "stone.fs_remove"),
    ("fs.make_dir", "stone.fs_make_dir"),
    ("fs.read_bytes", "stone.fs_read_bytes"),
    // bytes are laid out as strings are, so writing them is the same
    ("fs.write_bytes", "stone.fs_write"),
    ("fs.append_bytes", "stone.fs_append"),
    ("net_sys.connect", "stone.net_connect"),
    ("net_sys.listen", "stone.net_listen"),
    ("net_sys.exchange", "stone.net_exchange"),
    ("net_sys.connect_unix", "stone.net_connect_unix"),
    ("net_sys.ready", "stone.net_ready"),
    // only Windows asks its resolver, since net.stn finds addresses itself elsewhere
    ("net_sys.lookup", "stone.net_lookup"),
    ("net_sys.windows_roots", "stone.net_windows_roots"),
    ("gui_sys.pack", "stone.gui_pack"),
    ("gui_sys.pack_scaled", "stone.gui_pack_scaled"),
    // they work on a socket, so the net runtime has them
    ("gui_sys.shm_create", "stone.net_shm_create"),
    ("gui_sys.shm_write", "stone.net_shm_write"),
    ("gui_sys.shm_send", "stone.net_shm_send"),
    ("gui_sys.take_fd", "stone.net_take_fd"),
    // Win32 windows, which only Windows has (see `x64::gui_windows`)
    ("gui_sys.window_open", "stone.win_open"),
    ("gui_sys.window_events", "stone.win_events"),
    ("gui_sys.window_frame", "stone.win_frame"),
    ("gui_sys.window_show", "stone.win_show"),
    ("gui_sys.window_set_title", "stone.win_set_title"),
    ("gui_sys.window_close", "stone.win_close"),
    ("gui_sys.window_handle", "stone.win_handle"),
    ("gui_sys.window_presenting", "stone.win_presenting"),
    ("gui_sys.shaders", "stone.gpu_gui_shaders_address"),
    // the system calls and raw memory behind GPU kernels, which only Linux builds use
    ("gpu_sys.close", "stone.gpu_close"),
    ("gpu_sys.mmap", "stone.gpu_mmap"),
    ("gpu_sys.munmap", "stone.gpu_munmap"),
    ("gpu_sys.peek32", "stone.gpu_peek32"),
    ("gpu_sys.peek64", "stone.gpu_peek64"),
    ("gpu_sys.poke32", "stone.gpu_poke32"),
    ("gpu_sys.poke64", "stone.gpu_poke64"),
    ("gpu_sys.copy", "stone.gpu_copy"),
    ("gpu_sys.state", "stone.gpu_get_slot"),
    ("gpu_sys.set_state", "stone.gpu_set_slot"),
    ("gpu_sys.image", "stone.gpu_image_address"),
    ("gpu_sys.plan", "stone.gpu_plan_address"),
    ("gpu_sys.peek_float", "stone.gpu_peek_float"),
    ("gpu_sys.poke_float", "stone.gpu_poke_float"),
    ("gpu_sys.min_lengths", "stone.gpu_min_lengths_address"),
    ("gpu_sys.library", "stone.gpu_library"),
    ("gpu_sys.gui_state", "stone.gpu_get_gui_slot"),
    ("gpu_sys.set_gui_state", "stone.gpu_set_gui_slot"),
    ("gpu_sys.store_ints", "stone.gpu_store_ints"),
    ("gpu_sys.bytes_at", "stone.gpu_bytes_at"),
    ("gpu_sys.symbol", "stone.gpu_symbol"),
    ("gpu_sys.call", "stone.gpu_call"),
    ("gpu_sys.open_read", "stone.gpu_open_read"),
    ("gpu_sys.protect", "stone.gpu_protect"),
    ("gpu_sys.environment", "stone.gpu_environment"),
    ("gpu_sys.helper", "stone.gpu_helper_address"),
    ("gpu_sys.loaded", "stone.gpu_loaded_address"),
    ("gpu_sys.enter", "stone.gpu_enter"),
    ("gpu_sys.dlopen", "stone.gpu_dlopen"),
];

/// The routines of the `fs` module that can return an error, which needs the routines that
/// write one.
const FS_FAILING: &[&str] = &[
    "stone.fs_read",
    "stone.fs_read_lines",
    "stone.fs_write",
    "stone.fs_append",
    "stone.fs_list_dir",
    "stone.fs_remove",
    "stone.fs_make_dir",
    "stone.fs_read_bytes",
    "stone.bytes_text",
    "stone.os_run",
    "stone.net_connect",
    "stone.net_listen",
    "stone.net_exchange",
    "stone.net_connect_unix",
    "stone.net_shm_create",
    "stone.net_shm_write",
    "stone.net_shm_send",
    "stone.net_take_fd",
    "stone.net_accept",
    "stone.net_send",
    "stone.net_read_line",
    "stone.net_read",
    "stone.net_read_all",
    "stone.net_read_bytes",
    "stone.net_read_exact",
    "stone.net_read_all_bytes",
    "stone.win_open",
];

/// The runtime routines of `net_sys` and of the methods of sockets and listeners, which the
/// `fs` routines' pieces come with (see `x64::net::net_runtime`).
pub const NET_ROUTINES: [&str; 22] = [
    "stone.net_connect",
    "stone.net_lookup",
    "stone.net_windows_roots",
    "stone.net_connect_unix",
    "stone.net_ready",
    "stone.net_shm_create",
    "stone.net_shm_write",
    "stone.net_shm_send",
    "stone.net_take_fd",
    "stone.net_listen",
    "stone.net_exchange",
    "stone.net_accept",
    "stone.net_port",
    "stone.net_close",
    "stone.net_send",
    "stone.net_read_line",
    "stone.net_read",
    "stone.net_read_all",
    "stone.net_set_timeout",
    "stone.net_read_bytes",
    "stone.net_read_exact",
    "stone.net_read_all_bytes",
];

/// Returns the runtime routine behind the function of a builtin module with the linked name
/// `name`, such as `stone.os_pid` for `os.pid`.
pub fn module_routine(name: &str) -> Option<&'static str> {
    MODULE_ROUTINES
        .iter()
        .find(|(function, _)| *function == name)
        .map(|(_, label)| *label)
}

/// Runtime routines that can stop the program with a runtime error of their own, so a call to one
/// first records where it is, for the error to point at.
///
/// For example, `s[9]` of `s = "ab"` calls `stone.str_at`, which fails with
/// `string index out of range (index 9, length 2)` at the call. `stone.fail` itself is called with a message built
/// at runtime, as a failed `unwrap` of an `err` does.
pub const FALLIBLE_ROUTINES: &[&str] = &[
    "stone.fail",
    "stone.str_split",
    "stone.str_at",
    "stone.str_slice_of",
    "stone.os_cwd",
    "stone.os_random_bytes",
    "stone.time_sleep",
    "stone.map_missing_str",
];

/// A runtime error the code can jump to, from [`Context::fail_label`] or [`Context::fail_at`].
///
/// A message with holes, such as `stdlib::INDEX_RANGE`, is printed with the ints the code put in
/// the backend's two fail value registers before jumping, or that `setup` puts there, written
/// where the holes are.
#[derive(Clone, Debug, PartialEq)]
pub struct Failure {
    pub label: String,
    pub message: String,
    /// The label of the site the error points at, from [`Context::site_label`], if it has one.
    pub site: Option<String>,
    /// Assembly lines that run first, from [`Context::fail_at_after`], such as lines that work
    /// out the values a message's holes need from the registers at the jump.
    pub setup: Vec<String>,
}

impl Failure {
    /// Returns the text around the message's one or two holes, or `None` for a message without
    /// any.
    ///
    /// For example, `list index out of range (index {}, length {})` gives
    /// `["list index out of range (index ", ", length ", ")"]`.
    pub fn pieces(&self) -> Option<Vec<&str>> {
        let pieces: Vec<&str> = self.message.split("{}").collect();
        (pieces.len() > 1).then_some(pieces)
    }
}

/// The text of a place in the source, rendered when the program is compiled: the location, such
/// as `main.stn:3:7: `, and the excerpt that follows a runtime error's message or a call's
/// `called from here`, both escaped for a `.string` directive and emitted one after the other
/// behind `label`, so the excerpt starts right after the location's terminating zero.
#[derive(Clone, Debug, PartialEq)]
pub struct SiteText {
    pub label: String,
    pub location: String,
    pub excerpt: String,
}

/// How a runtime error's walk up the calls treats a call it finds the return address of, or an
/// inlined call a site record lists, written as a `.long` of its number.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CallKind {
    /// A call of a stone function the program writes, shown as a frame.
    Frame = 0,
    /// A call of a helper the program writes, such as `print` calling a printer, shown only if a
    /// stone function was called below it, since the interpreter shows the call that entered a
    /// function and has no helpers.
    Helper = 1,
    /// A call of a stone function the program does not write, in the prelude or a helper, which
    /// is not shown but counts as entering a stone function.
    Entered = 2,
    /// A call of a helper the program does not write, which is not shown.
    Silent = 3,
}

/// What tells sites apart: the span a site shows (none for a call that shows none), then the
/// inlined calls its code was copied in by, innermost first.
type SiteKey = (Option<Span>, Vec<Span>);

/// Where a runtime error points or a call is, as a compiled program reads it when it fails:
/// emitted behind `label` as a `.long` distance to its [`SiteText`] (0 for none), the number of
/// inlined calls it was copied in by, and for each, innermost first, its [`CallKind`] (only
/// `Frame` or `Entered`) and the distance to its text (0 for none).
#[derive(Clone, Debug, PartialEq)]
pub struct Site {
    pub label: String,
    pub text: Option<String>,
    pub inlined: Vec<(CallKind, Option<String>)>,
}

/// A call whose return address a runtime error's walk looks up: the label right after the call,
/// how to treat it, and its site, if it has one.
#[derive(Clone, Debug, PartialEq)]
struct CallEntry {
    ret: String,
    kind: CallKind,
    site: Option<String>,
}

/// The reference count of a string literal or other static object, which is never freed: no
/// program can release it `1 << 62` times.
pub const IMMORTAL: i64 = 1 << 62;

/// The smallest block the allocator hands out is `1 << SMALLEST_CLASS` bytes, counting its
/// 8-byte header, so a block on a free list has room for the link to the next one.
pub const SMALLEST_CLASS: i64 = 5;

/// Blocks of up to `1 << LARGEST_CLASS` bytes come from free lists, one per power of two, and
/// larger ones get a mapping of their own, which is returned to the system when freed.
///
/// For example, a 100-byte string is a 128-byte block of class 7, while a list of 10,000
/// elements stores them in a mapping of 80,008 bytes rounded up to whole pages.
pub const LARGEST_CLASS: i64 = 16;

/// A map of at most `1 << SMALL_MAP` entries that has never had one removed keeps no hash
/// index: finding a key scans its keys, comparing a string's pointer before its bytes, which
/// for a few entries is faster than hashing and takes no memory, and building an index waits
/// until one more entry would pass that many.
///
/// For example, a JSON object's map of 7 keys never allocates an index.
pub const SMALL_MAP: i64 = 3;

/// The size of each region the allocator maps to cut small blocks from.
pub const HEAP_REGION: i64 = 1 << 20;

/// The bytes of the first chunk a thread's regions take values from (see the optimizer's
/// `regions` pass), which fit the allocator's largest class with its header and stay for the
/// thread's next region. Each chunk after it is twice the size of the one before, up to
/// [`REGION_CHUNK_MOST`].
pub const REGION_CHUNK: i64 = (1 << LARGEST_CLASS) - 8;

/// The most bytes a chunk of a region takes.
pub const REGION_CHUNK_MOST: i64 = 4 << 20;

/// `sort` puts lists of up to this many elements in order by insertion, which beats
/// partitioning them further.
pub const SORT_INSERTION_MAX: i64 = 24;

/// `sort` puts a list of ints or floats in order by radix, a pass per byte its keys differ in,
/// instead of by quicksort, once it has at least `SORT_RADIX_FACTOR * bytes * bytes` elements,
/// and so borrows a buffer as long as the list. Each byte costs a pass over the list as well as
/// a fixed amount, so a short list pays only for few bytes: 200 ints between -1000 and 1000 (2
/// bytes) go to radix, but 200 random ints (8 bytes) to quicksort.
pub const SORT_RADIX_FACTOR: i64 = 12;

/// `sort` splits a list of at least this many ints or floats by its highest byte before sorting
/// each part by its other bytes, so each part fits in a cache while it is sorted.
pub const SORT_SPLIT_MIN: i64 = 1 << 16;

/// When `sort` has split a list, it sorts the parts shorter than this by insertion and quicksort
/// rather than by radix.
pub const SORT_PART_MIN: i64 = 128;

/// The size of the block from `stone.mem_alloc` that each text `print` or `str` builds starts
/// in, header included, which holds a line of about 100 bytes before it grows.
pub const TEXT_BLOCK: i64 = 120;

/// The size of the buffer compiled programs read stdin into, one `read` syscall at a time.
pub const STDIN_BUFFER: i64 = 1 << 16;

/// The file that lists the processors that are online, as ranges such as `0-3,6`, which
/// `os.cpu_count` reads the way glibc's `sysconf(_SC_NPROCESSORS_ONLN)` does.
pub const CPU_ONLINE: &str = "/sys/devices/system/cpu/online";

/// The size of the buffer `os.cwd` asks the kernel to write the path into, which is the most
/// the `getcwd` syscall can return.
pub const PATH_BUFFER: i64 = 4096;

/// How many bytes `fs.read` first reads a file into, a buffer that doubles until the file fits.
pub const FILE_BUFFER: i64 = 1 << 14;

/// How many bytes of directory entries `fs.list_dir` asks the `getdents64` syscall for at once.
pub const DIR_BUFFER: i64 = 1 << 15;

/// The code the `fs` routines pass for an error that is not the system's, a file or name that is
/// not UTF-8 text (`stdlib::fs::INVALID_TEXT`), where the system's error numbers are positive.
pub const INVALID_TEXT_CODE: i64 = -1;

/// The code for a path holding a null character (`stdlib::fs::NULL_IN_PATH`).
pub const NULL_IN_PATH_CODE: i64 = -2;

/// The code for a command or argument of `os.run` holding a null character
/// (`stdlib::os::NULL_IN_COMMAND`).
pub const NULL_IN_COMMAND_CODE: i64 = -3;

/// The code for an address or port `net_sys` cannot use (`stdlib::net::INVALID_ADDRESS`).
pub const INVALID_ADDRESS_CODE: i64 = -4;

/// The code for a wait that ran out of time (`stdlib::net::TIMED_OUT`), as a DNS question with no
/// reply or a read past a socket's timeout. It is positive and above every error number the
/// systems use, so a routine can return its negative as it returns a system call's error.
pub const TIMED_OUT_CODE: i64 = 4000;

/// The code for `read_exact` on a connection that closed first (`stdlib::net::CLOSED_EARLY`).
pub const CLOSED_EARLY_CODE: i64 = -8;

/// The code for a method of a closed socket (`stdlib::net::SOCKET_CLOSED`), which is written
/// alone.
pub const SOCKET_CLOSED_CODE: i64 = -6;

/// The code for `accept` on a closed listener (`stdlib::net::LISTENER_CLOSED`).
pub const LISTENER_CLOSED_CODE: i64 = -7;

/// The code for writing or sending a socket's shared memory before `gui_sys.shm_create` made it
/// (`stdlib::net::SHM_MISSING`).
pub const SHM_MISSING_CODE: i64 = -9;

/// The code for `gui_sys.take_fd` with no descriptor received (`stdlib::net::FD_MISSING`).
pub const FD_MISSING_CODE: i64 = -10;

/// The kinds of the slots of the `ok` that `os.run` returns, an `output`'s status, stdout, and
/// stderr, as `RcKind::codes` writes them.
pub const OUTPUT_KINDS: i64 = 0b01_01_00;

/// The bits of a `wait4` status that hold the signal that stopped a child, which are 0 when it
/// exited, its exit status then in bits 8 through 15, on Linux and macOS alike.
pub const WAIT_SIGNAL_MASK: i64 = 0x7f;

/// The `open` flags the `fs` routines use, which differ by system.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct OpenFlags {
    /// Reading a file: `O_RDONLY | O_CLOEXEC`.
    pub read: i64,
    /// Writing a file over what it held: `O_WRONLY | O_CREAT | O_TRUNC | O_CLOEXEC`.
    pub write: i64,
    /// Writing at a file's end: `O_WRONLY | O_CREAT | O_APPEND | O_CLOEXEC`.
    pub append: i64,
    /// Reading a directory's entries: `O_RDONLY | O_DIRECTORY | O_CLOEXEC`, which only Linux
    /// uses, since macOS reads directories with `opendir`.
    pub directory: i64,
}

impl OpenFlags {
    /// Returns the flags of `target`'s system, whose values differ between Linux and macOS,
    /// and for `O_DIRECTORY` even between Linux's architectures.
    pub fn of(target: Target) -> OpenFlags {
        let (wronly, creat, trunc, append, cloexec) = match target.os {
            // Windows' shims read Linux's flags
            Os::Linux | Os::Windows => (1, 0o100, 0o1000, 0o2000, 0o2000000),
            Os::MacOs => (1, 0x200, 0x400, 0x8, 0x1000000),
        };
        let directory = match target.arch {
            Architecture::X64 => 0o200000,
            Architecture::Arm64 => 0o40000,
        };
        OpenFlags {
            read: cloexec,
            write: wronly | creat | trunc | cloexec,
            append: wronly | creat | append | cloexec,
            directory: directory | cloexec,
        }
    }
}

/// The size of the `utsname` structure the `uname` syscall fills: six fields of 65 bytes, rounded
/// up to keep the stack aligned.
pub const UTSNAME_SIZE: i64 = 400;

/// Where the host name starts in the `utsname` structure, after the system's name.
pub const UTSNAME_FIELD: i64 = 65;

/// How many 64-bit limbs each bignum of the float runtime has room for. The largest is a
/// parsed number's divisor, at most `10^1125`, about 3,740 bits, lined up with its dividend.
pub const BIG_LIMBS: i64 = 64;

/// How many significant digits `float` keeps when it reads a number. A float halfway between
/// two others never needs more than 767, so any digits past these only matter in whether
/// they are all 0, which the runtime remembers as one more digit of 1.
pub const MAX_DIGITS: i64 = 800;

/// The largest exponent `float` reads, such as the `400` of `1e400`. Any larger one gives the
/// same result, infinity or 0, and stopping there keeps the arithmetic from overflowing.
pub const EXPONENT_LIMIT: i64 = 100_000;

/// What the leak check writes before the number of objects never freed.
pub const LEAK_PREFIX: &str = "error: ";

/// What the leak check writes after the number of objects never freed, before a newline.
pub const LEAK_SUFFIX: &str = " objects were never freed";

/// The message the program stops with when the system has no memory left to map.
pub const OUT_OF_MEMORY: &str = "error: out of memory\\n";

/// The length in bytes of [`OUT_OF_MEMORY`] once assembled, where `\\n` is one newline.
pub const OUT_OF_MEMORY_LENGTH: usize = OUT_OF_MEMORY.len() - 1;

/// Emits the string `text` so that it lives as long as the program, preceded by the header
/// every string has: its length in bytes at `[label - 16]` and its reference count at
/// `[label - 8]`, so measuring, retaining, and releasing it works like any other string's.
///
/// For example, `immortal_string(gen, ".Lstone_quote", "'")` emits the closing quote that
/// `stone.fail_quoted` ends its message with. The caller picks the section, which must be
/// writable.
pub fn immortal_string(r#gen: &mut dyn AssemblyGenerator, label: &str, text: &str) {
    r#gen.emit("\t.balign\t8");
    r#gen.emit(&format!("\t.quad\t{}", text.len()));
    r#gen.emit(&format!("\t.quad\t{IMMORTAL}"));
    r#gen.emit(&format!("{label}:"));
    r#gen.emit(&format!("\t.string \"{}\"", escape(text)));
}

/// Emits the bytes `bytes` as an immortal object laid out as [`immortal_string`] lays out a
/// string, so the string routines that go by its length work on it, whatever bytes it holds.
///
/// For example, `immortal_bytes(gen, ".Lbytes_0", b"a\x00")` emits a length of 2 and
/// `.string "a\000"`.
pub fn immortal_bytes(r#gen: &mut dyn AssemblyGenerator, label: &str, bytes: &[u8]) {
    r#gen.emit("\t.balign\t8");
    r#gen.emit(&format!("\t.quad\t{}", bytes.len()));
    r#gen.emit(&format!("\t.quad\t{IMMORTAL}"));
    r#gen.emit(&format!("{label}:"));
    r#gen.emit(&format!("\t.string \"{}\"", escape_bytes(bytes)));
}

/// The environment variable that makes every build lay out its runtime state as a program that
/// starts threads does, which tests set to run every program that way.
pub const FORCE_THREADED: &str = "STONE_FORCE_THREADED";

/// What a backend knows about the program it is compiling, apart from the assembly it writes.
#[derive(Default)]
pub struct Context {
    label_count: usize,
    /// The bits of every float constant that code reads from memory, by [`Context::float_constant`].
    float_constants: BTreeSet<i64>,
    /// The bits of every 16-byte constant, by [`Context::vector_constant`].
    vector_constants: BTreeSet<i64>,
    /// The lowered module, produced by [`Context::lower`].
    pub program: Program,
    string_literals: HashMap<String, String>,
    /// The label of each bytes literal, by its bytes.
    bytes_literals: HashMap<Vec<u8>, String>,
    /// What the checker learned about the program: the type of every expression, every symbol,
    /// enum, and struct, and how every method call was resolved.
    analysis: Rc<Analysis>,
    /// Whether the driver gave [`Context::analysis`], so [`Context::check`] need not check again.
    checked: bool,
    /// The tag of every variant without values that the code uses, each of which gets a static
    /// value.
    pub variant_statics: BTreeSet<usize>,
    /// The code of every function value [`Inst::FunctionStatic`] makes, by its label, whose
    /// static values the backend emits.
    pub function_statics: BTreeSet<String>,
    /// List types that `print` needs a printer for, emitted after the code that uses them.
    list_printers: Vec<Type>,
    /// Whether `print` needs `stone.print_float`, emitted after the code that uses it.
    pub prints_floats: bool,
    /// Runtime errors the code can jump to, emitted after `main`.
    failures: Vec<Failure>,
    /// The program's files, which runtime errors are rendered from, if the driver gave them.
    sources: Option<SourceMap>,
    /// The text of every place a site shows, by span.
    texts: Vec<(Span, SiteText)>,
    /// Every place a runtime error can point at or a call can be, by its span (none for a call
    /// that shows none) and the inlined calls it was copied in by.
    sites: Vec<(SiteKey, Site)>,
    /// Every call a runtime error's walk can find the return address of.
    calls: Vec<CallEntry>,
    /// The inlined calls the instruction being emitted was copied in by, innermost first, from
    /// [`ir::Function::inlined_calls`](crate::codegen::ir::Function::inlined_calls), which its
    /// sites list.
    pub inlined: Vec<Span>,
    /// Whether runtime routines build messages for `stone.fail` themselves, so it is needed even
    /// without a [`Context::fail_label`].
    pub needs_fail: bool,
    /// Every runtime routine the lowered program calls, such as `stone.input`.
    runtime: HashSet<&'static str>,
    /// Whether the program has strings or lists, which need the memory runtime, and `main` checks
    /// for leaks before it returns.
    pub counts_references: bool,
    /// Whether arithmetic on lists that a GPU could compute first tries one, which a build with
    /// GPU code for a system that can reach the GPU asks for.
    pub gpu_launch: crate::codegen::gpu::Launch,
    /// The linked names of the test functions a build for `stone test` runs, one per run, or
    /// `None` for an ordinary build.
    pub tests: Option<Vec<String>>,
    /// What optimizing does beyond optimizing, such as keeping removed checks to verify them.
    pub optimizer: Options,
    /// The optimizer's cache, from which a build takes the functions an earlier build already
    /// optimized, written once optimizing is done.
    pub cache: Option<crate::codegen::cache::Cache>,
    /// Whether the program may run on several threads, so each thread keeps its own runtime
    /// state in a block at the bottom of its stack ([`crate::codegen::thread_block`]).
    pub threaded: bool,
}

impl Context {
    /// Runs the checker over `module` and keeps the types and symbols that lowering needs,
    /// returning the first error if the program is invalid.
    ///
    /// For example, checking `x = 1 + "a"` fails with `1:9: error: expected int, found str`.
    pub fn check(&mut self, module: &Mod) -> Result<(), String> {
        if self.checked {
            return Ok(());
        }
        // code generation depends on the checker's types, so it only accepts valid programs
        let analysis = TypeChecker::new().analyze(module);
        if let Some(error) = analysis
            .diagnostics
            .iter()
            .find(|d| d.severity == Severity::Error)
        {
            return Err(error.to_string());
        }
        self.analysis = Rc::new(analysis);
        Ok(())
    }

    /// Lowers the checked `module` to IR for a program that runs on `os`, then notes every
    /// runtime routine it calls and whether it counts references.
    pub fn lower(&mut self, module: &Mod, os: Os) -> Result<(), String> {
        // tests build every program as one that starts threads would be
        self.threaded |= std::env::var_os(FORCE_THREADED).is_some();
        let tests = self.tests.as_deref();
        self.program = crate::timing::time("lower", || {
            lower_with(module, &self.analysis, os, self.gpu_launch, tests)
        })?;
        // every function of the entry file is lowered, but only what main reaches is built
        remove_unreachable(&mut self.program);
        crate::timing::time("inline", || {
            for function in &mut self.program.functions {
                trig::share(function);
                trig::expand(function);
            }
            crate::codegen::ir::lean::lean(&mut self.program);
            inline(&mut self.program);
        });
        let mut cache = self.cache.take();
        crate::timing::time("optimize", || {
            optimize_cached(&mut self.program, self.optimizer, cache.as_mut())
        })?;
        if let Some(cache) = cache {
            crate::timing::time("cache write", || cache.finish());
        }
        if stats::enabled() {
            for line in stats::report(&self.program) {
                eprintln!("{line}");
            }
        }
        let insts = self
            .program
            .functions
            .iter()
            .flat_map(|function| &function.blocks)
            .flat_map(|block| &block.insts);
        for inst in insts {
            match inst {
                Inst::Call {
                    callee: Callee::Runtime(label),
                    ..
                } => {
                    self.runtime.insert(label);
                }
                Inst::VariantStatic { tag, .. } => {
                    self.variant_statics.insert(*tag);
                }
                Inst::FunctionStatic { label, .. } => {
                    self.function_statics.insert(label.clone());
                }
                Inst::ReducePio2 { .. } => {
                    self.runtime.insert(REDUCE_PIO2);
                }
                _ => {}
            }
        }
        // routines the fs routines call: an error number with no reason in the tables is
        // written with stone.str_int, and a directory's names are sorted
        if self.runtime.iter().any(|label| FS_FAILING.contains(label)) {
            self.runtime.insert("stone.str_int");
        }
        if self.runtime.contains("stone.fs_list_dir") {
            self.runtime.insert("stone.list_sort_str");
        }
        // a program that starts tasks runs on several threads
        if self.runtime.contains("stone.task_spawn") {
            self.threaded = true;
            // the pool starts a worker per processor
            self.runtime.insert("stone.os_cpu_count");
            // whoever joins a failed task writes its error
            self.needs_fail = true;
        }
        self.counts_references = self.needs_strings() || self.needs_lists() || self.needs_enums();
        Ok(())
    }

    /// Returns a new local label starting with `prefix`.
    ///
    /// For example, the first `new_label("block")` is `.Lblock_0`.
    pub fn new_label(&mut self, prefix: &str) -> String {
        let label = format!(".L{}_{}", prefix, self.label_count);
        self.label_count += 1;
        label
    }

    /// Returns the label of the string literal `content`, the same one for every use.
    pub fn intern_string(&mut self, content: &str) -> String {
        // reuse an existing label
        if let Some(label) = self.string_literals.get(content) {
            return label.clone();
        }

        // new label for this string
        let label = self.new_label("str");
        self.string_literals
            .insert(content.to_string(), label.clone());
        label
    }

    /// Returns the label of the float constant whose bits are `bits` in `.rodata`, which an
    /// instruction can read as a memory operand rather than building the float in a register.
    ///
    /// For example, `float_constant(0x3ff0000000000000)`, 1.0, is `.Lf64_3ff0000000000000`.
    pub fn float_constant(&mut self, bits: i64) -> String {
        self.float_constants.insert(bits);
        float_label(bits)
    }

    /// Returns the label of 16 bytes holding `bits` twice in `.rodata`, aligned to 16 bytes, for
    /// the packed instructions that take a mask from memory, such as `andpd` of a float's
    /// magnitude.
    ///
    /// For example, `vector_constant(i64::MAX)` is `.Lv128_7fffffffffffffff`.
    pub fn vector_constant(&mut self, bits: i64) -> String {
        self.vector_constants.insert(bits);
        vector_label(bits)
    }

    /// Emits every constant [`Context::float_constant`] and [`Context::vector_constant`] gave a
    /// label, in `.rodata`, once all code has asked for its constants.
    pub fn emit_constants(&self, r#gen: &mut dyn AssemblyGenerator) {
        if self.float_constants.is_empty() && self.vector_constants.is_empty() {
            return;
        }
        r#gen.emit("\t.section\t.rodata");
        if !self.vector_constants.is_empty() {
            r#gen.emit("\t.p2align\t4");
            for &bits in &self.vector_constants {
                r#gen.emit(&format!("{}:", vector_label(bits)));
                r#gen.emit(&format!("\t.quad\t{bits}"));
                r#gen.emit(&format!("\t.quad\t{bits}"));
            }
        }
        r#gen.emit("\t.p2align\t3");
        for &bits in &self.float_constants {
            r#gen.emit(&format!("{}:", float_label(bits)));
            r#gen.emit(&format!("\t.quad\t{bits}"));
        }
        r#gen.emit("\t.text");
    }

    /// Returns the label of the bytes literal `bytes`, the same one for every use.
    pub fn intern_bytes(&mut self, bytes: &[u8]) -> String {
        if let Some(label) = self.bytes_literals.get(bytes) {
            return label.clone();
        }
        let label = self.new_label("bytes");
        self.bytes_literals.insert(bytes.to_vec(), label.clone());
        label
    }

    /// Returns a label that stops the program with `message`, the way the interpreter reports the
    /// same runtime error.
    ///
    /// For example, jumping to `self.fail_label("division by zero")` prints
    /// `error: division by zero` to stderr and exits with status 1.
    ///
    /// The error points at the site a fallible routine's caller recorded, if any, so runtime
    /// routines use this label; generated code uses [`Context::fail_at`].
    pub fn fail_label(&mut self, message: &str) -> String {
        self.failure(message, None, Vec::new())
    }

    /// Returns a label that stops the program with `message`, pointing at `span` the way the
    /// interpreter reports the same runtime error there.
    ///
    /// For example, jumping to the label for `division by zero` at the span of `1 / n` on line 3
    /// of `main.stn` prints `main.stn:3:7: error: division by zero`, then the line with carets
    /// under `1 / n`. Without sources (see [`Context::set_sources`]) it prints only the message.
    pub fn fail_at(&mut self, message: &str, span: Span) -> String {
        self.fail_at_after(message, span, Vec::new())
    }

    /// Returns a label that runs the assembly lines `setup`, then stops the program with
    /// `message` pointing at `span`, as [`Context::fail_at`] does.
    ///
    /// For example, an inline list index check that jumps here with the length still in memory
    /// passes lines that load it into a fail value register, for `(index {}, length {})`.
    pub fn fail_at_after(&mut self, message: &str, span: Span, setup: Vec<String>) -> String {
        let site = self.site_label(span);
        self.failure(message, site, setup)
    }

    fn failure(&mut self, message: &str, site: Option<String>, setup: Vec<String>) -> String {
        if let Some(failure) = self
            .failures
            .iter()
            .find(|f| f.message == message && f.site == site && f.setup == setup)
        {
            return failure.label.clone();
        }
        let label = self.new_label("fail");
        self.failures.push(Failure {
            label: label.clone(),
            message: message.to_string(),
            site,
            setup,
        });
        label
    }

    /// Returns every failure asked for, or `None` if no code can fail, so `stone.fail` need not
    /// be emitted.
    pub fn failures(&self) -> Option<Vec<Failure>> {
        (!self.failures.is_empty() || self.needs_fail).then(|| self.failures.clone())
    }

    /// Gives the program's files, so runtime errors point at their place in them.
    pub fn set_sources(&mut self, sources: SourceMap) {
        self.sources = Some(sources);
    }

    /// Gives what the checker found in the module about to be compiled, a module with no
    /// errors, so [`Context::check`] uses it rather than checking the module again.
    pub fn set_analysis(&mut self, analysis: Rc<Analysis>) {
        self.analysis = analysis;
        self.checked = true;
    }

    /// Returns the label of the site record a runtime error at `span` points at, inside the
    /// inlined calls of [`Context::inlined`], or `None` without sources or for a span stone made
    /// up, which has no place in the source.
    pub fn site_label(&mut self, span: Span) -> Option<String> {
        if self.sources.is_none() || span.start.line == 0 {
            return None;
        }
        Some(self.site(Some(span)))
    }

    /// Returns the label of the site record of `span` (none for a call that shows none) inside
    /// the inlined calls of [`Context::inlined`], making it the first time it is asked for. Each
    /// inlined call is a frame if it shows, else it only enters a stone function.
    fn site(&mut self, span: Option<Span>) -> String {
        let key = (span, self.inlined.clone());
        if let Some((_, site)) = self.sites.iter().find(|(k, _)| *k == key) {
            return site.label.clone();
        }
        let text = span.map(|span| self.text_label(span));
        let mut inlined = Vec::new();
        for call in key.1.clone() {
            inlined.push(match self.shows_call(call) {
                true => (CallKind::Frame, Some(self.text_label(call))),
                false => (CallKind::Entered, None),
            });
        }
        let label = self.new_label("site");
        self.sites.push((
            key,
            Site {
                label: label.clone(),
                text,
                inlined,
            },
        ));
        label
    }

    /// Returns the label of the text of `span`, making it the first time it is asked for.
    fn text_label(&mut self, span: Span) -> String {
        if let Some((_, text)) = self.texts.iter().find(|(s, _)| *s == span) {
            return text.label.clone();
        }
        let sources = self
            .sources
            .as_ref()
            .expect("only a site with sources has text");
        let (location, excerpt) = sources.site(span);
        let label = self.new_label("site_text");
        self.texts.push((
            span,
            SiteText {
                label: label.clone(),
                location: escape(&location),
                excerpt: escape(&excerpt),
            },
        ));
        label
    }

    /// Returns whether a runtime error shows a call at `span` (see [`SourceMap::shows_call`]).
    fn shows_call(&self, span: Span) -> bool {
        self.sources
            .as_ref()
            .is_some_and(|sources| sources.shows_call(span))
    }

    /// Returns whether a runtime error walks up the calls that led to it, which needs sources,
    /// so `main` keeps its frame where the walk stops.
    pub fn walks_calls(&self) -> bool {
        self.sources.is_some()
    }

    /// Returns the label a backend puts right after a call at `span`, of a helper if `helper`
    /// and otherwise of a stone function (directly or through a value), which a runtime error's
    /// walk finds as a return address, or `None` for a call the walk can pass over.
    ///
    /// For example, `print(f(0))` gives the call of `f` a label whose entry shows
    /// `main.stn:1:7: called from here` if `f` fails.
    pub fn return_label(&mut self, helper: bool, span: Span) -> Option<String> {
        self.sources.as_ref()?;
        let shown = self.shows_call(span);
        let kind = match (helper, shown) {
            (false, true) => CallKind::Frame,
            (true, true) => CallKind::Helper,
            (false, false) => CallKind::Entered,
            (true, false) => CallKind::Silent,
        };
        let site = match (shown, self.inlined.is_empty()) {
            (true, _) => Some(self.site(Some(span))),
            (false, false) => Some(self.site(None)),
            (false, true) if kind == CallKind::Silent => return None,
            (false, true) => None,
        };
        let ret = self.new_label("ret");
        self.calls.push(CallEntry {
            ret: ret.clone(),
            kind,
            site,
        });
        Some(ret)
    }

    /// Returns the `.rodata` lines of every site's text, every site record, and the table of
    /// calls a runtime error's walk reads, `stone.calls`: the number of calls as a `.quad`, then
    /// for each the `.long`s of the distance to its return label, its [`CallKind`], and the
    /// distance to its site (0 for none). Both backends emit the same lines.
    pub fn site_lines(&self) -> Vec<String> {
        let mut lines = vec!["\t.section\t.rodata".to_string()];
        for (_, text) in &self.texts {
            lines.push(format!("{}:", text.label));
            lines.push(format!("\t.string \"{}\"", text.location));
            lines.push(format!("\t.string \"{}\"", text.excerpt));
        }
        let distance = |label: &Option<String>| match label {
            Some(label) => format!("\t.long\t{label} - ."),
            None => "\t.long\t0".to_string(),
        };
        lines.push("\t.balign\t4".to_string());
        for (_, site) in &self.sites {
            lines.push(format!("{}:", site.label));
            lines.push(distance(&site.text));
            lines.push(format!("\t.long\t{}", site.inlined.len()));
            for (kind, text) in &site.inlined {
                lines.push(format!("\t.long\t{}", *kind as u8));
                lines.push(distance(text));
            }
        }
        lines.push("\t.balign\t8".to_string());
        lines.push("stone.calls:".to_string());
        lines.push(format!("\t.quad\t{}", self.calls.len()));
        for call in &self.calls {
            lines.push(distance(&Some(call.ret.clone())));
            lines.push(format!("\t.long\t{}", call.kind as u8));
            lines.push(distance(&call.site));
        }
        lines.push("\t.text".to_string());
        lines
    }

    /// Returns the routine that prints a value of type `ty`, quoting strings inside lists.
    ///
    /// For example, `list[int]` is printed by `stone.print_list_int`, which is emitted later.
    pub fn print_routine(&mut self, ty: &Type, nested: bool) -> Result<String, String> {
        Ok(match ty {
            Type::Int => "stone.print_int".to_string(),
            Type::Float => {
                self.prints_floats = true;
                "stone.print_float".to_string()
            }
            Type::Bool => "stone.print_bool".to_string(),
            Type::Str if nested => "stone.print_str_quoted".to_string(),
            Type::Str => "stone.print_str".to_string(),
            // bytes are always written as their repr, nested or not
            Type::Bytes => "stone.print_bytes".to_string(),
            Type::List(_) => {
                if !self.list_printers.contains(ty) {
                    self.list_printers.push(ty.clone());
                }
                format!("stone.print_{}", mangle(ty))
            }
            // lowering prints a tuple or struct, and a list holding one, a value at a time
            Type::Tuple(_) | Type::Struct { .. } => {
                return Err("a tuple or struct is printed a value at a time".to_string());
            }
            // lowering prints an enum, and a list holding one, through a function of its own
            Type::Enum { .. } => return Err("an enum is printed by its own function".to_string()),
            // lowering prints a map, and a list holding one, an entry at a time
            Type::Map(..) => return Err("a map is printed an entry at a time".to_string()),
            Type::Unit => return Err("no value cannot be printed".to_string()),
            Type::Function { .. } => return Err("functions cannot be printed".to_string()),
            // lowering fills in a generic function's type parameters before printing
            Type::Param(name) => return Err(format!("type parameter '{name}' was not filled in")),
            Type::Handle(handle) => format!("stone.print_{}", handle.name()),
            // lowering prints a trait value through its type's table
            Type::Trait(_) => return Err("a trait value is printed through its table".to_string()),
        })
    }

    /// Returns every list printer `print` asked for, as `(label, element routine)`, including
    /// the printers their elements need.
    ///
    /// For example, printing a `list[list[int]]` needs `stone.print_list_list_int`, which calls
    /// `stone.print_list_int` for each element, which calls `stone.print_int`.
    pub fn list_printers(&mut self) -> Result<Vec<(String, String)>, String> {
        // printing a nested list registers the printer for its elements, so work until none are new
        let mut printers = Vec::new();
        let mut emitted = 0;
        while emitted < self.list_printers.len() {
            let ty = self.list_printers[emitted].clone();
            emitted += 1;
            let Type::List(elem) = &ty else {
                continue;
            };
            let element = self.print_routine(elem, true)?;
            printers.push((format!("stone.print_{}", mangle(&ty)), element));
        }
        Ok(printers)
    }

    /// Returns every type the program's values have: each expression's, and each type a generic
    /// function is called with, which its copy's values have.
    fn types(&self) -> impl Iterator<Item = &Type> {
        let instances = self.analysis.instances.values().flat_map(|i| &i.args);
        // a trait value holds a value of its own type, which its span no longer has
        let coerced = self.analysis.coercions.values().map(|c| &c.source);
        // the prelude's code runs only for values the program's own code has
        self.analysis
            .types
            .iter()
            .filter(|(span, _)| span.file != FileId::PRELUDE)
            .map(|(_, ty)| ty)
            .chain(instances)
            .chain(coerced)
    }

    /// Returns whether the program needs the string runtime.
    pub fn needs_strings(&self) -> bool {
        self.types()
            .any(|ty| contains_str(ty, &self.analysis, &mut HashSet::new()))
            || self.uses(STRING_ROUTINES)
    }

    /// Returns whether the program needs the list runtime.
    pub fn needs_lists(&self) -> bool {
        self.types()
            .any(|ty| contains_list(ty, &self.analysis, &mut HashSet::new()))
            || self.uses(&[
                "stone.args",
                "stone.str_split_ws",
                "stone.str_split",
                "stone.fs_read_lines",
                "stone.fs_list_dir",
                "stone.net_exchange",
                // the prelude's rem_pio2_large, whose types are the prelude's
                REDUCE_PIO2,
                // a prelude function lowered for a call that folding later removed, as
                // rem_pio2_large is for `math.sin` of a constant, still makes its lists
                "stone.list_new",
                "stone.list_new_wide",
                "stone.byte_list_new",
            ])
    }

    /// Returns whether the program has bytes anywhere, which `print` writes with
    /// `stone.print_bytes`.
    pub fn needs_bytes(&self) -> bool {
        self.types()
            .any(|ty| mentions_bytes(ty, &self.analysis, &mut HashSet::new()))
    }

    /// Returns whether the program can make sockets, listeners, or windows, which
    /// `stone.free_enum` closes.
    pub fn needs_handles(&self) -> bool {
        self.uses(&[
            "stone.net_connect",
            "stone.net_listen",
            "stone.net_accept",
            "stone.win_open",
            "stone.task_spawn",
        ])
    }

    /// Returns whether the program has enum values, which need `stone.free_enum`.
    pub fn needs_enums(&self) -> bool {
        self.types()
            .any(|ty| contains_enum(ty, &self.analysis.structs, &mut HashSet::new()))
    }

    /// Returns whether the program reads its environment: through `os.env` or `os.has_env`, or
    /// through the leak check every program with strings or lists ends with, which looks for
    /// `STONE_LEAK_CHECK`.
    pub fn needs_env(&self) -> bool {
        self.counts_references
            || self.uses(&[
                "stone.os_env",
                "stone.os_has_env",
                "stone.os_run",
                "stone.gpu_environment",
            ])
    }

    /// Returns the runtime routines of a builtin module that the program calls, by the prefix
    /// their labels share, such as `stone.os_pid` for `stone.os_`.
    pub fn module_routines(&self, prefix: &str) -> Vec<&'static str> {
        MODULE_ROUTINES
            .iter()
            .map(|(_, label)| *label)
            .filter(|label| label.starts_with(prefix) && self.uses(&[label]))
            .collect()
    }

    /// Returns the failure label for `message` that the runtime routine `routine` jumps to, if
    /// the program calls it, or an empty string, so programs that cannot fail need no
    /// `stone.fail`.
    ///
    /// For example, `failure_of("stone.os_cwd", CWD_FAILURE)` is a label only in a program that
    /// calls `os.cwd`.
    pub fn failure_of(&mut self, routine: &str, message: &str) -> String {
        if self.uses(&[routine]) {
            self.fail_label(message)
        } else {
            String::new()
        }
    }

    /// Returns whether the program calls any of the runtime routines in `labels`.
    pub fn uses(&self, labels: &[&str]) -> bool {
        labels.iter().any(|label| self.runtime.contains(label))
    }

    /// Returns whether the program needs the `print` routines: it calls `print` or `eprint`, or
    /// `input`, which prints its prompt, or `str` of a float, which shares `stone.print_float`'s
    /// code.
    pub fn needs_print(&self, module: &Mod) -> bool {
        let mut calls = HashSet::new();
        match module {
            Mod::Module { body } => {
                for stmt in body {
                    collect_calls_from_stmt(stmt, &mut calls);
                }
            }
        }
        // `str` of a value other than a number or string, and a string with values in it,
        // print into a text
        calls.contains("print")
            || calls.contains("eprint")
            || self.uses(&["stone.input", "stone.str_float", "stone.text_begin"])
    }

    /// Returns every interned string literal as `(label, text)`, sorted by label so the output
    /// is stable, for [`immortal_string`] to emit.
    pub fn string_literals(&self) -> Vec<(String, String)> {
        let mut literals: Vec<(String, String)> = self
            .string_literals
            .iter()
            .map(|(content, label)| (label.clone(), content.clone()))
            .collect();
        literals.sort();
        literals
    }

    /// Returns every interned bytes literal as `(label, bytes)`, sorted by label, for
    /// [`immortal_bytes`] to emit.
    pub fn bytes_literals(&self) -> Vec<(String, Vec<u8>)> {
        let mut literals: Vec<(String, Vec<u8>)> = self
            .bytes_literals
            .iter()
            .map(|(bytes, label)| (label.clone(), bytes.clone()))
            .collect();
        literals.sort();
        literals
    }
}

/// Escapes `content` for a `.string` directive. Other control characters are written as three
/// octal digits, which GNU as reads, since its `\x` would also take any hex digits that follow.
///
/// For example, `a"b` followed by a newline becomes `a\"b\n`, and the escape character
/// (`\x1b`) becomes `\033`.
pub fn escape(content: &str) -> String {
    let mut escaped = String::with_capacity(content.len());
    for ch in content.chars() {
        match ch {
            '\\' => escaped.push_str("\\\\"),
            '"' => escaped.push_str("\\\""),
            '\n' => escaped.push_str("\\n"),
            '\t' => escaped.push_str("\\t"),
            '\r' => escaped.push_str("\\r"),
            '\0'..='\x1f' | '\x7f' => escaped.push_str(&format!("\\{:03o}", ch as u32)),
            _ => escaped.push(ch),
        }
    }
    escaped
}

/// Escapes `bytes` for a `.string` directive as [`escape`] does, writing every byte outside
/// printable ASCII in three octal digits.
///
/// For example, `b"a\"\x00\xff"` becomes `a\"\000\377`.
pub fn escape_bytes(bytes: &[u8]) -> String {
    let mut escaped = String::with_capacity(bytes.len());
    for &b in bytes {
        match b {
            b'\\' => escaped.push_str("\\\\"),
            b'"' => escaped.push_str("\\\""),
            0x20..=0x7e => escaped.push(b as char),
            _ => escaped.push_str(&format!("\\{b:03o}")),
        }
    }
    escaped
}

/// Returns the assembly symbol for a global variable.
///
/// The prefix keeps variables from colliding with functions or registers, so `global_label("rax")`
/// is `g.rax`.
pub fn global_label(name: &str) -> String {
    format!("g.{name}")
}

/// Returns the assembly symbol of the static value of every variant without values whose tag is
/// `tag`, which enums share, since such a value holds nothing but its tag.
///
/// For example, `none` and the first variant of any enum without values are both `stone.variant_0`.
pub fn variant_label(tag: usize) -> String {
    format!("stone.variant_{tag}")
}

/// Emits the static value of each variant without values in `tags`, a tag and the kinds of no
/// slots behind an immortal count, like a string literal's (see [`immortal_string`]). The caller
/// picks the section, which must be writable.
pub fn variant_statics(r#gen: &mut dyn AssemblyGenerator, tags: &BTreeSet<usize>) {
    for &tag in tags {
        r#gen.emit("\t.balign\t8");
        r#gen.emit(&format!("\t.quad\t{IMMORTAL}"));
        r#gen.emit(&format!("{}:", variant_label(tag)));
        r#gen.emit(&format!("\t.quad\t{tag}"));
        r#gen.emit("\t.quad\t0");
    }
}

/// Returns the label of the immortal function value of the code at `label`, which
/// [`Inst::FunctionStatic`] gives.
///
/// For example, `function_static("stone.fn_value.double")` is
/// `stone.fn_value.double.static`.
pub fn function_static(label: &str) -> String {
    format!("{label}.static")
}

/// Emits the table of methods of each type a trait value holds, in the code: at each table's
/// label, a jump to each of its entries, [`TABLE_ENTRY`] bytes apart, so code finds entry `i` at
/// the table's address plus `TABLE_ENTRY * i` with no address stored anywhere for a linker to
/// fix. `jump` is the target's jump, `jmp` or `b`, which fits in that many bytes.
///
/// For example, `stone.table.Shape.Circle` jumps to `stone.dyn_print.Circle` first.
pub fn tables(r#gen: &mut dyn AssemblyGenerator, tables: &[(String, Vec<String>)], jump: &str) {
    let align = format!("\t.p2align\t{}", TABLE_ENTRY.trailing_zeros());
    for (label, entries) in tables {
        r#gen.emit(&align);
        r#gen.emit(&format!("{label}:"));
        for (i, entry) in entries.iter().enumerate() {
            if i > 0 {
                r#gen.emit(&align);
            }
            r#gen.emit(&format!("\t{jump}\t{entry}"));
        }
    }
}

/// Returns the label of the float constant whose bits are `bits`, from which it can be told.
fn float_label(bits: i64) -> String {
    format!(".Lf64_{:016x}", bits as u64)
}

/// Returns the label of the 16-byte constant holding `bits` twice.
fn vector_label(bits: i64) -> String {
    format!(".Lv128_{:016x}", bits as u64)
}

/// Emits the immortal function value of each code label in `labels`, laid out as an enum value
/// that holds nothing behind an immortal count, like [`variant_statics`], with its tag, the
/// code's address, left 0 for [`Inst::FunctionStatic`] to write. The caller picks the section,
/// which must be writable.
pub fn function_statics(r#gen: &mut dyn AssemblyGenerator, labels: &BTreeSet<String>) {
    for label in labels {
        r#gen.emit("\t.balign\t8");
        r#gen.emit(&format!("\t.quad\t{IMMORTAL}"));
        r#gen.emit(&format!("{}:", function_static(label)));
        r#gen.emit("\t.quad\t0");
        r#gen.emit("\t.quad\t0");
    }
}

/// Returns the assembly symbol for a user-defined function.
///
/// The prefix keeps stone functions from colliding with `main` or with C library functions, so
/// `function_label("exit")` is `fn.exit`.
pub fn function_label(name: &str) -> String {
    format!("{FUNCTION_PREFIX}{name}")
}

/// The prefix [`function_label`] puts before a stone function's name.
pub const FUNCTION_PREFIX: &str = "fn.";

/// The runtime routine behind [`Inst::ReducePio2`], which calls the prelude's `rem_pio2_large`
/// while preserving every register a vreg can be in.
pub const REDUCE_PIO2: &str = "stone.reduce_pio2";

/// Returns whether the fields of the struct `name`, from `structs`, include one for which `has`
/// returns true, unless `seen` shows the struct was already looked through.
fn struct_has(
    ty: &Type,
    structs: &Structs,
    seen: &mut HashSet<String>,
    has: fn(&Type, &Structs, &mut HashSet<String>) -> bool,
) -> bool {
    if !seen.insert(ty.to_string()) {
        return false;
    }
    ty.struct_fields(structs)
        .iter()
        .any(|(_, ty)| has(ty, structs, seen))
}

/// Returns whether a value of type `ty` involves a list, which means the list runtime is needed,
/// looking through tuples, struct fields, and what an enum's variants or an option may hold.
/// `seen` holds the structs and enums already looked through.
///
/// For example, an enum with a variant `Path(list[int])` involves a list even in a program that
/// never makes one, since printing the enum's values needs `stone.print_list_int`.
fn contains_list(ty: &Type, analysis: &Analysis, seen: &mut HashSet<String>) -> bool {
    match ty {
        Type::List(_) | Type::Map(..) => true,
        Type::Tuple(fields) => fields.iter().any(|f| contains_list(f, analysis, seen)),
        Type::Struct { .. } => {
            seen.insert(ty.to_string())
                && ty
                    .struct_fields(&analysis.structs)
                    .iter()
                    .any(|(_, ty)| contains_list(ty, analysis, seen))
        }
        Type::Enum { args, .. } => {
            args.iter().any(|arg| contains_list(arg, analysis, seen))
                || (seen.insert(ty.to_string())
                    && variants(&analysis.enums, ty)
                        .iter()
                        .flat_map(|(_, values)| values)
                        .any(|ty| contains_list(ty, analysis, seen)))
        }
        Type::Function { params, ret } => {
            params.iter().any(|p| contains_list(p, analysis, seen))
                || contains_list(ret, analysis, seen)
        }
        _ => false,
    }
}

/// Returns whether a value of type `ty` involves an enum value, which means `stone.free_enum` is
/// needed. `seen` holds the structs already looked through.
fn contains_enum(ty: &Type, structs: &Structs, seen: &mut HashSet<String>) -> bool {
    match ty {
        // a handle, a function value, and a trait value are laid out as enum values
        Type::Enum { .. } | Type::Handle(_) | Type::Function { .. } | Type::Trait(_) => true,
        Type::List(elem) => contains_enum(elem, structs, seen),
        Type::Map(_, value) => contains_enum(value, structs, seen),
        Type::Tuple(fields) => fields.iter().any(|f| contains_enum(f, structs, seen)),
        Type::Struct { .. } => struct_has(ty, structs, seen, contains_enum),
        _ => false,
    }
}

/// Returns whether a value of type `ty` is or holds bytes anywhere, in lists and maps too.
fn mentions_bytes(ty: &Type, analysis: &Analysis, seen: &mut HashSet<String>) -> bool {
    match ty {
        Type::Bytes => true,
        Type::List(elem) => mentions_bytes(elem, analysis, seen),
        Type::Map(key, value) => {
            mentions_bytes(key, analysis, seen) || mentions_bytes(value, analysis, seen)
        }
        Type::Tuple(fields) => fields.iter().any(|f| mentions_bytes(f, analysis, seen)),
        Type::Function { params, ret } => {
            params.iter().any(|p| mentions_bytes(p, analysis, seen))
                || mentions_bytes(ret, analysis, seen)
        }
        Type::Struct { .. } => {
            seen.insert(ty.to_string())
                && ty
                    .struct_fields(&analysis.structs)
                    .iter()
                    .any(|(_, ty)| mentions_bytes(ty, analysis, seen))
        }
        Type::Enum { args, .. } => {
            args.iter().any(|arg| mentions_bytes(arg, analysis, seen))
                || (seen.insert(ty.to_string())
                    && variants(&analysis.enums, ty)
                        .iter()
                        .flat_map(|(_, values)| values)
                        .any(|ty| mentions_bytes(ty, analysis, seen)))
        }
        _ => false,
    }
}

/// Returns whether a value of type `ty` is or holds a string, outside of lists, looking through
/// tuples, struct fields, and what an enum's variants or an option may hold. `seen` holds the
/// structs and enums already looked through.
///
/// For example, `str`, `tuple[int, str]`, and `option[str]` do, and `list[str]` does not. An
/// `option[str]` alone needs the string runtime, since `==` on two of them calls `stone.str_eq`.
fn contains_str(ty: &Type, analysis: &Analysis, seen: &mut HashSet<String>) -> bool {
    match ty {
        // bytes are strings to the runtime
        Type::Str | Type::Bytes => true,
        Type::Tuple(fields) => fields.iter().any(|f| contains_str(f, analysis, seen)),
        Type::Struct { .. } => {
            seen.insert(ty.to_string())
                && ty
                    .struct_fields(&analysis.structs)
                    .iter()
                    .any(|(_, ty)| contains_str(ty, analysis, seen))
        }
        Type::Enum { args, .. } => {
            args.iter().any(|arg| contains_str(arg, analysis, seen))
                || (seen.insert(ty.to_string())
                    && variants(&analysis.enums, ty)
                        .iter()
                        .flat_map(|(_, values)| values)
                        .any(|ty| contains_str(ty, analysis, seen)))
        }
        _ => false,
    }
}

/// Spells a type as part of an assembly symbol.
///
/// For example, `list[list[str]]` becomes `list_list_str`.
fn mangle(ty: &Type) -> String {
    match ty {
        Type::List(elem) => format!("list_{}", mangle(elem)),
        other => other.to_string(),
    }
}

/// Adds the name of every builtin that `stmt` calls to `calls`.
fn collect_calls_from_stmt(stmt: &Stmt, calls: &mut HashSet<String>) {
    match &stmt.kind {
        StmtKind::Expr { value } => collect_calls_from_expr(value, calls),
        StmtKind::Assign { targets, value } => {
            for target in targets {
                collect_calls_from_expr(target, calls);
            }
            collect_calls_from_expr(value, calls);
        }
        StmtKind::AugAssign { target, value, .. } => {
            collect_calls_from_expr(target, calls);
            collect_calls_from_expr(value, calls);
        }
        StmtKind::Assert { test, msg } => {
            collect_calls_from_expr(test, calls);
            if let Some(msg) = msg {
                collect_calls_from_expr(msg, calls);
            }
        }
        StmtKind::Return { value } => {
            if let Some(v) = value {
                collect_calls_from_expr(v, calls);
            }
        }
        StmtKind::If { test, body, orelse } => {
            collect_calls_from_expr(test, calls);
            for s in body.iter().chain(orelse) {
                collect_calls_from_stmt(s, calls);
            }
        }
        StmtKind::While { test, body } => {
            collect_calls_from_expr(test, calls);
            for s in body {
                collect_calls_from_stmt(s, calls);
            }
        }
        StmtKind::For { target, iter, body } => {
            collect_calls_from_expr(target, calls);
            collect_calls_from_expr(iter, calls);
            for s in body {
                collect_calls_from_stmt(s, calls);
            }
        }
        StmtKind::FunctionDef { body, .. } => {
            for s in body {
                collect_calls_from_stmt(s, calls);
            }
        }
        StmtKind::ImplDef { methods, .. } | StmtKind::TraitDef { methods, .. } => {
            for s in methods {
                collect_calls_from_stmt(s, calls);
            }
        }
        StmtKind::Match { subject, cases } => {
            collect_calls_from_expr(subject, calls);
            for s in cases.iter().flat_map(|case| &case.body) {
                collect_calls_from_stmt(s, calls);
            }
        }
        StmtKind::EnumDef { .. }
        | StmtKind::StructDef { .. }
        | StmtKind::Test { .. }
        | StmtKind::ConstDef { .. }
        | StmtKind::Break
        | StmtKind::Continue
        | StmtKind::Use { .. } => {}
    }
}

/// Adds the name of every builtin that `expr` calls to `calls`.
fn collect_calls_from_expr(expr: &Expr, calls: &mut HashSet<String>) {
    match &expr.kind {
        ExprKind::Lambda { .. } | ExprKind::Closure { .. } => {}
        ExprKind::Call {
            func,
            args,
            keywords,
        } => {
            if let ExprKind::Name { id, .. } = &func.kind
                && crate::stdlib::is_builtin(id)
            {
                calls.insert(id.clone());
            }

            // arguments too
            collect_calls_from_expr(func, calls);
            for arg in args {
                collect_calls_from_expr(arg, calls);
            }
            for keyword in keywords {
                collect_calls_from_expr(&keyword.value, calls);
            }
        }
        ExprKind::BinOp { left, right, .. } => {
            collect_calls_from_expr(left, calls);
            collect_calls_from_expr(right, calls);
        }
        ExprKind::UnaryOp { operand, .. }
        | ExprKind::Try { value: operand }
        | ExprKind::FormattedValue { value: operand, .. } => {
            collect_calls_from_expr(operand, calls)
        }
        ExprKind::BoolOp { values, .. } | ExprKind::JoinedStr { values } => {
            for val in values {
                collect_calls_from_expr(val, calls);
            }
        }
        ExprKind::Compare {
            left, comparators, ..
        } => {
            collect_calls_from_expr(left, calls);
            for comp in comparators {
                collect_calls_from_expr(comp, calls);
            }
        }
        ExprKind::Subscript { value, slice, .. } => {
            collect_calls_from_expr(value, calls);
            collect_calls_from_expr(slice, calls);
        }
        ExprKind::List { elts, .. } | ExprKind::Tuple { elts, .. } | ExprKind::Set { elts } => {
            for elt in elts {
                collect_calls_from_expr(elt, calls);
            }
        }
        ExprKind::Dict { keys, values } => {
            for elt in keys.iter().chain(values) {
                collect_calls_from_expr(elt, calls);
            }
        }
        ExprKind::Attribute { value, .. } => collect_calls_from_expr(value, calls),
        ExprKind::Slice { lower, upper, step } => {
            for bound in [lower, upper, step].into_iter().flatten() {
                collect_calls_from_expr(bound, calls);
            }
        }
        ExprKind::Constant { .. } | ExprKind::Name { .. } => {}
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::codegen::ir::RcKind;

    #[test]
    fn output_kinds_are_an_int_then_two_strings() {
        assert_eq!(
            OUTPUT_KINDS,
            RcKind::codes(&[None, Some(RcKind::Str), Some(RcKind::Str)])
        );
    }

    #[test]
    fn escape_writes_control_bytes_in_octal() {
        assert_eq!(escape("a\"b\\\n\t\r"), "a\\\"b\\\\\\n\\t\\r");
        // three digits always, so a digit after the escape stays a digit
        assert_eq!(escape("\x01\x1b7\x7f"), "\\001\\0337\\177");
        assert_eq!(escape("é"), "é");
    }
}
