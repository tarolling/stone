//! Each thread's own runtime state, for programs that start tasks of the `thread` module.
//!
//! The runtime keeps its state at fixed labels in `.bss`: the call depth, the allocator's free
//! lists, the text being built, and so on. A program that runs on several threads needs a copy
//! of each per thread, and has no thread-local storage to put them in: the programs link no C
//! library, the linkers write no TLS sections, and no register is free to point at them.
//!
//! So every thread runs on a stack of [`STACK_SIZE`] bytes that starts at a multiple of
//! [`STACK_SIZE`], and keeps its state at the bottom of that stack, in its thread block: any code
//! finds the block by clearing the stack pointer's low bits. [`rewrite`] turns the assembly of
//! such a program from one that reaches each piece of state at its label into one that reaches
//! it in the running thread's block, so the backends write their runtime once, and a program that
//! starts no task is assembled exactly as before.
//!
//! On x64, `QWORD PTR [rip + stone.call_depth]` becomes `[r11 + 64]` after `push r11`, `mov r11,
//! rsp`, and `and r11, -8388608`, with `pop r11` after the instruction, using a register the
//! instruction does not name; `lea rdi, [rip + stone.big_mant]` becomes `mov rdi, rsp`, `and rdi,
//! ...`, and `add rdi, 1024`. On arm64, `adrp x16, stone.call_depth` becomes `mov x16, sp` and
//! `and x16, x16, #-8388608`, and `:lo12:stone.call_depth` the label's offset in the block.

use super::Architecture;
use std::collections::HashMap;

/// The size of each thread's stack, and the multiple of it each stack starts at, so that
/// clearing the low bits of any address in it gives its start.
pub const STACK_SIZE: u64 = 8 << 20;

/// The bytes at the start of a thread block that the runtime keeps for itself, before the state
/// that [`rewrite`] moves there.
pub const HEADER: u64 = 64;

/// Where in a thread block its call depth is, the state every call reaches, which code can name
/// directly, as `[rax + CALL_DEPTH]` once `rax` holds the block.
pub const CALL_DEPTH: u64 = 0;

/// The most bytes a thread block may take, from the bottom of its stack.
pub const BLOCK_SIZE: u64 = 256 << 10;

/// The bytes right after a thread block that nothing may touch, so that a stack growing down
/// past its end faults there instead of writing over the block. It is a whole number of pages
/// on every system (4 KiB on x86-64, 16 KiB on macOS, and up to 64 KiB on arm64 Linux), and a
/// frame that lowers the stack by more than half of it touches each page on the way
/// ([`PROBE_FRAME`]), so no frame steps over it.
pub const GUARD: u64 = 64 << 10;

/// The most bytes a function's frame may lower the stack by in a threaded program before its
/// prologue touches each page of it in turn, from the top down, so it cannot step over the
/// [`GUARD`].
pub const PROBE_FRAME: u64 = GUARD / 2;

/// How far apart the pages are that a prologue touches in a frame larger than [`PROBE_FRAME`]:
/// the smallest page any system has.
pub const PROBE_STEP: u64 = 4096;

/// Where in a thread block whose stack is kept for another task the next such block is, in the
/// header, since the stack of a finished task is used again rather than unmapped.
pub const STACK_LINK: u64 = 8;

/// Where in a worker's thread block the word is that wakes it while it is parked: 0 while it
/// sleeps, set to 1 by the thread that hands it work.
pub const WORKER_WAKE: u64 = 16;

/// Where in a parked worker's thread block the next parked worker's block is, or 0.
pub const WORKER_IDLE: u64 = 24;

/// Where in a worker's thread block the system's own stack of its thread was, on systems that
/// start a thread on one (Windows and macOS), and on Windows that stack's bounds, which the
/// thread's record holds while it runs on the runtime's stack.
pub const WORKER_STACK: u64 = 32;
pub const WORKER_BASE: u64 = 40;
pub const WORKER_LIMIT: u64 = 48;

/// Where in a thread block the word is that says whether the thread running on its stack is a
/// worker of the pool: 1 on a worker's own stack, and on the stack of a task a worker runs
/// because it joined it, 0 on the main thread's. A worker that waits for the system counts as
/// not busy (`stone.blocked`), which the main thread is never counted as.
pub const POOLED: u64 = 56;

/// How compiled code lays out a task, the handle `thread_sys.spawn` makes: an object laid out as
/// an enum value whose tag is [`TAG`](task::TAG) and whose slots count nothing, so freeing it
/// joins the task first. Each constant is a slot's offset from the object.
pub mod task {
    /// The tag of a task, below the tags of the other handles.
    pub const TAG: i64 = -4;
    /// Where the stack of the thread that runs the task itself, as it joins it, was, which the
    /// task's end goes back to, or 0 for a task a worker runs.
    pub const RETURN: i64 = 16;
    /// Where the task is: [`QUEUED`] until a thread takes it, then [`RUNNING`], then how it
    /// ended, [`VALUE`], [`FAILED`], or [`EXITED`].
    pub const STATE: i64 = 24;
    /// The object holding what the task's function returned, or 0.
    pub const RESULT: i64 = 32;
    /// The function value the task calls, which the task holds a reference to.
    pub const FUNCTION: i64 = 40;
    /// The helper that calls it, `stone.task_entry.<type>`.
    pub const ENTRY: i64 = 48;
    /// The top of the stack of a task its joiner ran, whose thread block is just under it, or 0
    /// for a task a worker ran on its own stack.
    pub const STACK: i64 = 56;
    /// What the task wrote, kept until it is joined: a block of records, each the file, the
    /// length, then the bytes padded to 8.
    pub const OUTPUT: i64 = 64;
    /// How many bytes of [`OUTPUT`] are used.
    pub const OUTPUT_USED: i64 = 72;
    /// How many bytes [`OUTPUT`] holds.
    pub const OUTPUT_ROOM: i64 = 80;
    /// The objects the task's thread made and did not free, added into its joiner's.
    pub const LIVE: i64 = 88;
    /// The status a task that called `os.exit` gave.
    pub const STATUS: i64 = 96;
    /// What a failed task's `stone.fail` had: the message, whether it is detailed, its holes,
    /// and the values for them.
    pub const MESSAGE: i64 = 104;
    pub const DETAILED: i64 = 112;
    pub const HOLES: i64 = 120;
    pub const FIRST: i64 = 128;
    pub const SECOND: i64 = 136;
    /// The site of a failed task's error.
    pub const SITE: i64 = 144;
    /// The calls to write after a failure: from this frame of the task's stack...
    pub const SEGMENT_FRAME: i64 = 152;
    /// ...up to this one...
    pub const SEGMENT_END: i64 = 160;
    /// ...then those of this task (the one that joined it), or 0.
    pub const SEGMENT_NEXT: i64 = 168;
    /// Whether the task was joined, which writes what it printed once.
    pub const JOINED: i64 = 176;
    /// The number its random generator starts from, if [`SEEDED`].
    pub const SEED: i64 = 184;
    pub const SEEDED: i64 = 192;
    /// Whether the task has finished: 0 while it has not, 1 once its function has returned or
    /// it stopped, for `is_done`, and 2 while its joiner sleeps waiting for it.
    pub const DONE: i64 = 200;
    /// The tasks before and after this one in the queue of tasks no thread has started, or 0.
    pub const QUEUE_PREV: i64 = 208;
    /// The system's record of its joiner's stack's bounds, kept while its joiner runs it on its
    /// own stack (Windows).
    pub const SYSTEM_BASE: i64 = 216;
    pub const SYSTEM_LIMIT: i64 = 224;
    /// The task that failed first, whose error a failed task stopped with.
    pub const ROOT: i64 = 232;
    pub const QUEUE_NEXT: i64 = 240;
    /// How many slots a task has after its tag and kinds.
    pub const SLOTS: i64 = (QUEUE_NEXT + 8 - 16) / 8;

    pub const QUEUED: i64 = 0;
    pub const VALUE: i64 = 1;
    pub const FAILED: i64 = 2;
    pub const EXITED: i64 = 3;
    pub const RUNNING: i64 = 4;
}

/// The labels of the runtime's state that each thread keeps its own copy of.
pub const LABELS: &[&str] = &[
    "stone.call_depth",
    "stone.task",
    "stone.walk_end",
    "stone.walk_next",
    "stone.site",
    "stone.main_frame",
    "stone.live",
    "stone.lists_pending",
    "stone.freeing_lists",
    "stone.free_pending",
    "stone.region_next",
    "stone.region_limit",
    "stone.region_chunk",
    "stone.freeing",
    "stone.heap_next",
    "stone.heap_end",
    "stone.free_blocks",
    "stone.large_free",
    "stone.text",
    "stone.random_state",
    "stone.big_mant",
    "stone.big_minus",
    "stone.big_plus",
    "stone.big_scale",
    "stone.big_scale2",
    "stone.big_scale4",
    "stone.big_scale8",
    "stone.big_sum",
    "stone.sort_counts",
    "stone.sort_parts",
    "stone.wide_path",
    "stone.wide_text",
    "stone.find_data",
    "stone.find_handle",
    "stone.find_pending",
];

/// The registers x64 code may borrow to reach the block, in the order they are tried.
const SCRATCH: [&str; 5] = ["r11", "r10", "rax", "rcx", "rdx"];

/// Returns every name an instruction can call the x64 register `reg` by, such as `eax` and `al`
/// for `rax`.
fn names_of(reg: &str) -> Vec<String> {
    match reg {
        "rax" | "rcx" | "rdx" => {
            let letter = &reg[1..2];
            vec![
                reg.to_string(),
                format!("e{letter}x"),
                format!("{letter}x"),
                format!("{letter}l"),
                format!("{letter}h"),
            ]
        }
        _ => ["", "d", "w", "b"]
            .iter()
            .map(|suffix| format!("{reg}{suffix}"))
            .collect(),
    }
}

/// Returns whether `line` names the register called `name`, as a whole word.
fn mentions(line: &str, name: &str) -> bool {
    line.split(|c: char| !c.is_ascii_alphanumeric())
        .any(|word| word == name)
}

/// Where each label the block holds is, from the start of the block.
struct Layout {
    offsets: HashMap<String, u64>,
}

/// Finds the labels of [`LABELS`] that `text` defines in `.bss`, each followed by `.zero n`, and
/// lays them out in a block, small ones first so that every load and store of one reaches it
/// with an immediate offset. Returns the layout and the lines that define them, which the block
/// replaces.
fn layout(lines: &[&str]) -> Result<(Layout, Vec<bool>), String> {
    let mut found: Vec<(String, u64)> = Vec::new();
    let mut removed = vec![false; lines.len()];
    let mut in_bss = false;
    for (i, line) in lines.iter().enumerate() {
        let trimmed = line.trim();
        if trimmed.starts_with('.') && !trimmed.ends_with(':') {
            let directive = trimmed.split_whitespace().next().unwrap_or("");
            match directive {
                ".bss" => in_bss = true,
                ".text" | ".data" | ".section" => in_bss = false,
                _ => {}
            }
            continue;
        }
        let Some(label) = trimmed.strip_suffix(':') else {
            continue;
        };
        if !in_bss || !LABELS.contains(&label) {
            continue;
        }
        let size = lines
            .get(i + 1)
            .and_then(|next| next.trim().strip_prefix(".zero"))
            .and_then(|size| size.trim().parse::<u64>().ok())
            .ok_or_else(|| format!("'{label}' is not followed by its size"))?;
        found.push((label.to_string(), size));
        removed[i] = true;
        removed[i + 1] = true;
    }
    // a stable sort keeps the hot state, defined first, at the smallest offsets
    found.sort_by_key(|(_, size)| *size);
    let mut offsets = HashMap::new();
    let mut next = HEADER;
    for (label, size) in found {
        if label == "stone.call_depth" {
            offsets.insert(label, CALL_DEPTH);
            continue;
        }
        let align = if size > 64 { 64 } else { 8 };
        next = next.div_ceil(align) * align;
        offsets.insert(label, next);
        next += size;
    }
    if next > BLOCK_SIZE {
        return Err(format!(
            "the runtime's state takes {next} bytes, more than a thread block's {BLOCK_SIZE}"
        ));
    }
    Ok((Layout { offsets }, removed))
}

/// Returns the label of the block's state that `text` names right after `prefix` with its
/// offset added, and the text after them, such as `stone.random_state`, `8`, and `]` for
/// `stone.random_state + 8]`.
fn split_label<'a>(text: &'a str, layout: &Layout) -> Option<(&'a str, i64, &'a str)> {
    let end = text
        .find(|c: char| !(c.is_ascii_alphanumeric() || c == '.' || c == '_'))
        .unwrap_or(text.len());
    let label = &text[..end];
    layout.offsets.get(label)?;
    let mut rest = &text[end..];
    let mut extra = 0;
    // an offset written after the label, as `+ 8` or `+8`
    let trimmed = rest.trim_start();
    if let Some(after) = trimmed.strip_prefix('+') {
        let after = after.trim_start();
        let digits = after
            .find(|c: char| !c.is_ascii_digit())
            .unwrap_or(after.len());
        if digits > 0 {
            extra = after[..digits].parse().ok()?;
            rest = &after[digits..];
        }
    }
    Some((label, extra, rest))
}

/// Returns the mnemonic of an x64 instruction line, or `None` for a label, a directive, or a
/// comment.
fn mnemonic(line: &str) -> Option<&str> {
    let code = line.split('#').next().unwrap_or("").trim();
    if code.is_empty() || code.ends_with(':') || code.starts_with('.') {
        return None;
    }
    code.split_whitespace().next()
}

/// Returns whether an x64 instruction reads the flags, as `jl` and `setne` do.
fn reads_flags(mnemonic: &str) -> bool {
    (mnemonic.starts_with('j') && mnemonic != "jmp")
        || ["set", "cmov", "adc", "sbb", "rcl", "rcr", "pushf"]
            .iter()
            .any(|prefix| mnemonic.starts_with(prefix))
}

/// Returns whether an x64 instruction sets every flag a later instruction may read, as `cmp`
/// and `add` do, so the flags before it never matter after it.
fn writes_flags(mnemonic: &str) -> bool {
    [
        "add", "sub", "cmp", "test", "and", "or", "xor", "neg", "imul", "ucomisd", "comisd",
    ]
    .contains(&mnemonic)
}

/// Returns whether the flags may be read after `lines[i]` before anything sets them again, as
/// in a `mov` between a `cmp` and its `jl`, which reaching the block must then keep.
fn flags_live_after(lines: &[&str], i: usize) -> bool {
    const KEEPS: [&str; 12] = [
        "mov", "movq", "movzx", "movsx", "movsxd", "lea", "push", "pop", "nop", "movsd", "movd",
        "xchg",
    ];
    for line in &lines[i + 1..] {
        let Some(mnemonic) = mnemonic(line) else {
            continue;
        };
        if reads_flags(mnemonic) {
            return true;
        }
        if !KEEPS.contains(&mnemonic) {
            // it sets the flags, or leaves for code that does not read them
            return false;
        }
    }
    false
}

/// Rewrites one line of x64 assembly that reaches the block's state, or returns it unchanged.
/// `keep_flags` says the flags it leaves must be those before it.
fn rewrite_x64(
    line: &str,
    keep_flags: bool,
    layout: &Layout,
    out: &mut Vec<String>,
) -> Result<(), String> {
    const MASK: i64 = -(STACK_SIZE as i64);
    let Some(at) = line.find("[rip + ") else {
        return keep(line, layout, out);
    };
    let Some((label, extra, rest)) = split_label(&line[at + 7..], layout) else {
        return keep(line, layout, out);
    };
    let offset = layout.offsets[label] as i64 + extra;
    let mut words = line.split_whitespace();
    let mnemonic = words.next().unwrap_or("");
    if mnemonic == "lea" {
        // the address of the state, in the register the line loads
        let reg = line
            .trim_start()
            .strip_prefix("lea")
            .and_then(|operands| operands.split(',').next())
            .map(str::trim)
            .ok_or_else(|| format!("cannot read '{line}'"))?;
        if keep_flags {
            out.push("\tpushfq".to_string());
        }
        out.push(format!("\tmov\t{reg}, rsp"));
        out.push(format!("\tand\t{reg}, {MASK}"));
        out.push(format!("\tlea\t{reg}, [{reg} + {offset}]"));
        if keep_flags {
            out.push("\tpopfq".to_string());
        }
        return Ok(());
    }
    if reads_flags(mnemonic) || ["push", "pop", "call", "jmp"].contains(&mnemonic) {
        return Err(format!("cannot reach thread state from '{}'", line.trim()));
    }
    let scratch = SCRATCH
        .iter()
        .find(|reg| names_of(reg).iter().all(|name| !mentions(line, name)))
        .ok_or_else(|| format!("no register is free in '{}'", line.trim()))?;
    // an instruction that sets the flags sets them after the `and`, which then cannot matter
    let keep_flags = keep_flags && !writes_flags(mnemonic);
    if keep_flags {
        out.push("\tpushfq".to_string());
    }
    out.push(format!("\tpush\t{scratch}"));
    out.push(format!("\tmov\t{scratch}, rsp"));
    out.push(format!("\tand\t{scratch}, {MASK}"));
    out.push(format!("{}[{scratch} + {offset}{rest}", &line[..at]));
    out.push(format!("\tpop\t{scratch}"));
    if keep_flags {
        out.push("\tpopfq".to_string());
    }
    Ok(())
}

/// Rewrites one line of arm64 assembly that reaches the block's state, or returns it unchanged.
fn rewrite_arm64(line: &str, layout: &Layout, out: &mut Vec<String>) -> Result<(), String> {
    const MASK: i64 = -(STACK_SIZE as i64);
    let trimmed = line.trim_start();
    if let Some(operands) = trimmed.strip_prefix("adrp") {
        let mut operands = operands.split(',').map(str::trim);
        let reg = operands.next().unwrap_or("");
        let target = operands.next().unwrap_or("");
        if let Some((_, 0, "")) = split_label(target, layout) {
            out.push(format!("\tmov\t{reg}, sp"));
            out.push(format!("\tand\t{reg}, {reg}, #{MASK}"));
            return Ok(());
        }
        return keep(line, layout, out);
    }
    let Some(at) = line.find(":lo12:") else {
        return keep(line, layout, out);
    };
    let Some((label, extra, rest)) = split_label(&line[at + 6..], layout) else {
        return keep(line, layout, out);
    };
    let offset = layout.offsets[label] as i64 + extra;
    let mnemonic = trimmed.split_whitespace().next().unwrap_or("");
    if mnemonic == "add" {
        let operands: Vec<&str> = trimmed["add".len()..].split(',').map(str::trim).collect();
        let (rd, rn) = (operands[0], operands[1]);
        let (low, high) = (offset & 0xfff, offset & !0xfff);
        if high == 0 {
            out.push(format!("\tadd\t{rd}, {rn}, #{low}"));
        } else {
            out.push(format!("\tadd\t{rd}, {rn}, #{high}"));
            if low != 0 {
                out.push(format!("\tadd\t{rd}, {rd}, #{low}"));
            }
        }
        return Ok(());
    }
    // a load or store, whose unsigned offset reaches 4095 of its size
    if offset > 4095 * 8 {
        return Err(format!(
            "thread state at {offset} is out of reach of '{}'",
            line.trim()
        ));
    }
    out.push(format!("{}#{offset}{rest}", &line[..at]));
    Ok(())
}

/// Returns the instruction (`inc` or `dec`) and the register of a line of x64 assembly that
/// changes an object's reference count at `[p - 8]` by one, as `dec QWORD PTR [rbx - 8]` does.
fn x64_count(line: &str) -> Option<(&str, &str)> {
    let code = line.trim();
    let (op, operand) = code.split_once(char::is_whitespace)?;
    if op != "inc" && op != "dec" {
        return None;
    }
    let base = operand
        .trim()
        .strip_prefix("QWORD PTR [")?
        .strip_suffix(" - 8]")?;
    const OBJECTS: [&str; 14] = [
        "rax", "rbx", "rcx", "rdx", "rsi", "rdi", "r8", "r9", "r10", "r11", "r12", "r13", "r14",
        "r15",
    ];
    OBJECTS.contains(&base).then_some((op, base))
}

/// Writes the x64 code that changes the count at `[base - 8]` as `op` does, for an object whose
/// count is negative once threads share it: a shared object's count is minus its references,
/// changed atomically, so a retain decrements it and a release increments it, leaving the flags
/// zero once the last reference is gone, as `dec` leaves them.
fn shared_count_x64(op: &str, base: &str, n: usize, out: &mut Vec<String>) {
    let count = format!("QWORD PTR [{base} - 8]");
    let atomic = if op == "inc" { "dec" } else { "inc" };
    out.push(format!("\tcmp\t{count}, 0"));
    out.push(format!("\tjl\t.Lshared{n}"));
    out.push(format!("\t{op}\t{count}"));
    out.push(format!("\tjmp\t.Lcounted{n}"));
    out.push(format!(".Lshared{n}:"));
    out.push(format!("\tlock {atomic}\t{count}"));
    out.push(format!(".Lcounted{n}:"));
}

/// A change of an object's reference count by one in arm64 code: `ldur x16, [x10, #-8]`, then
/// `add`, `sub`, or `subs` of 1, then `stur x16, [x10, #-8]`.
struct Arm64Count {
    /// The register holding the count, which holds the new count after.
    value: String,
    /// The register holding the object.
    base: String,
    /// `add`, `sub`, or `subs`.
    op: String,
}

/// Returns the change of a count that starts `lines`, if one does.
fn arm64_count(lines: &[&str]) -> Option<Arm64Count> {
    let [load, change, store, ..] = lines else {
        return None;
    };
    let operands = |line: &str, mnemonic: &str| -> Option<Vec<String>> {
        let rest = line.trim().strip_prefix(mnemonic)?;
        rest.starts_with(char::is_whitespace).then(|| {
            super::asm::split_operands(rest.trim())
                .into_iter()
                .map(|s| s.trim().to_string())
                .collect()
        })
    };
    let loaded = operands(load, "ldur")?;
    let [value, address] = &loaded[..] else {
        return None;
    };
    let (base, offset) = address
        .strip_prefix('[')?
        .strip_suffix(']')?
        .split_once(',')?;
    if offset.trim() != "#-8" {
        return None;
    }
    let base = base.trim().to_string();
    let stored = operands(store, "stur")?;
    if stored != [value.clone(), address.clone()] {
        return None;
    }
    let one = [value.clone(), value.clone(), "#1".to_string()];
    let op = ["add", "subs", "sub"]
        .into_iter()
        .find(|op| operands(change, op).is_some_and(|o| o == one))?;
    Some(Arm64Count {
        value: value.clone(),
        base,
        op: op.to_string(),
    })
}

/// Writes the arm64 code for `count`, whose original lines are `lines`, for an object whose
/// count is negative once threads share it, as [`shared_count_x64`] does: the shared way changes
/// it with an exclusive load and store, through two registers it saves on the stack.
fn shared_count_arm64(count: &Arm64Count, lines: &[&str], n: usize, out: &mut Vec<String>) {
    let (value, base) = (&count.value, &count.base);
    let mut free = ["x12", "x13", "x14", "x15", "x11", "x10"]
        .into_iter()
        .filter(|reg| reg != value && reg != base);
    let (address, status) = (free.next().unwrap_or("x12"), free.next().unwrap_or("x13"));
    let status_w = status.replacen('x', "w", 1);
    out.push(lines[0].to_string());
    out.push(format!("\ttbnz\t{value}, #63, .Lshared{n}"));
    out.push(lines[1].to_string());
    out.push(lines[2].to_string());
    out.push(format!("\tb\t.Lcounted{n}"));
    out.push(format!(".Lshared{n}:"));
    out.push(format!("\tstp\t{address}, {status}, [sp, #-16]!"));
    out.push(format!("\tsub\t{address}, {base}, #8"));
    out.push(format!(".Lshared{n}_retry:"));
    out.push(format!("\tldaxr\t{value}, [{address}]"));
    let atomic = if count.op == "add" { "sub" } else { "add" };
    out.push(format!("\t{atomic}\t{value}, {value}, #1"));
    out.push(format!("\tstlxr\t{status_w}, {value}, [{address}]"));
    out.push(format!("\tcbnz\t{status_w}, .Lshared{n}_retry"));
    out.push(format!("\tldp\t{address}, {status}, [sp], #16"));
    if count.op == "subs" {
        out.push(format!("\tcmp\t{value}, #0"));
    }
    out.push(format!(".Lcounted{n}:"));
}

/// Keeps `line`, failing if it names the block's state some other way, which nothing rewrites.
fn keep(line: &str, layout: &Layout, out: &mut Vec<String>) -> Result<(), String> {
    let code = line.split('#').next().unwrap_or(line);
    let named = code
        .split(|c: char| !(c.is_ascii_alphanumeric() || c == '.' || c == '_'))
        .find(|word| layout.offsets.contains_key(*word));
    if let Some(label) = named {
        return Err(format!(
            "cannot reach the thread state '{label}' from '{}'",
            line.trim()
        ));
    }
    out.push(line.to_string());
    Ok(())
}

/// Rewrites the assembly `text` for `arch` so that it reaches each piece of the runtime's state
/// in [`LABELS`] in the running thread's block rather than at its label.
///
/// For example, on x64 `inc QWORD PTR [rip + stone.call_depth]` becomes an `inc` of a slot near
/// the bottom of the running thread's stack, and the `.bss` slot `stone.call_depth` is gone.
pub fn rewrite(text: &str, arch: Architecture) -> Result<String, String> {
    let lines: Vec<&str> = text.lines().collect();
    let (layout, removed) = layout(&lines)?;
    let mut out = Vec::with_capacity(lines.len() + 64);
    let mut counts = 0;
    let mut i = 0;
    while i < lines.len() {
        let line = lines[i];
        if removed[i] {
            i += 1;
            continue;
        }
        match arch {
            Architecture::X64 => {
                if let Some((op, base)) = x64_count(line) {
                    shared_count_x64(op, base, counts, &mut out);
                    counts += 1;
                    i += 1;
                    continue;
                }
                let keep_flags = line.contains("[rip + ") && flags_live_after(&lines, i);
                rewrite_x64(line, keep_flags, &layout, &mut out)?
            }
            Architecture::Arm64 => {
                if let Some(count) = arm64_count(&lines[i..]) {
                    shared_count_arm64(&count, &lines[i..i + 3], counts, &mut out);
                    counts += 1;
                    i += 3;
                    continue;
                }
                rewrite_arm64(line, &layout, &mut out)?
            }
        }
        i += 1;
    }
    let mut text = out.join("\n");
    text.push('\n');
    Ok(text)
}

#[cfg(test)]
mod tests {
    use super::*;

    const BSS: &str = "\t.bss\n\t.p2align\t3\nstone.call_depth:\n\t.zero\t8\n\
                       stone.big_mant:\n\t.zero\t520\nstone.random_state:\n\t.zero\t40\n\t.text\n";

    #[test]
    fn x64_reaches_state_through_a_register_the_line_leaves_alone() {
        let text = format!("{BSS}\tinc\tQWORD PTR [rip + stone.call_depth]\n");
        let out = rewrite(&text, Architecture::X64).unwrap();
        assert!(!out.contains("stone.call_depth"), "{out}");
        assert!(out.contains(
            "\tpush\tr11\n\tmov\tr11, rsp\n\tand\tr11, -8388608\n\tinc\tQWORD PTR [r11 + 0]\n\tpop\tr11"
        ));
        let busy = format!("{BSS}\tmov\tQWORD PTR [rip + stone.random_state + 8], r11\n");
        let out = rewrite(&busy, Architecture::X64).unwrap();
        assert!(out.contains("\tmov\tQWORD PTR [r10 + 72], r11\n"), "{out}");
    }

    #[test]
    fn x64_addresses_of_state_are_computed_in_their_register() {
        let text = format!("{BSS}\tlea\trdi, [rip + stone.big_mant]\n");
        let out = rewrite(&text, Architecture::X64).unwrap();
        assert!(
            out.contains("\tmov\trdi, rsp\n\tand\trdi, -8388608\n\tlea\trdi, [rdi + 128]\n"),
            "{out}"
        );
    }

    #[test]
    fn x64_keeps_the_flags_a_later_instruction_reads() {
        let text = format!(
            "{BSS}\tcmp\trax, 1\n\tmov\trcx, QWORD PTR [rip + stone.call_depth]\n\tjl\t.L1\n"
        );
        let out = rewrite(&text, Architecture::X64).unwrap();
        assert!(out.contains("\tpushfq\n\tpush\tr11\n"), "{out}");
        assert!(out.contains("\tpop\tr11\n\tpopfq\n\tjl"), "{out}");
        // a compare after it sets the flags anew
        let text = format!("{BSS}\tmov\trcx, QWORD PTR [rip + stone.call_depth]\n\tcmp\trcx, 1\n");
        let out = rewrite(&text, Architecture::X64).unwrap();
        assert!(!out.contains("pushfq"), "{out}");
    }

    #[test]
    fn arm64_reaches_state_from_the_stack_pointer() {
        let text = format!(
            "{BSS}\tadrp\tx16, stone.call_depth\n\tldr\tx17, [x16, :lo12:stone.call_depth]\n\
             \tadrp\tx16, stone.big_mant\n\tadd\tx16, x16, :lo12:stone.big_mant\n"
        );
        let out = rewrite(&text, Architecture::Arm64).unwrap();
        assert!(
            out.contains("\tmov\tx16, sp\n\tand\tx16, x16, #-8388608\n"),
            "{out}"
        );
        assert!(out.contains("\tldr\tx17, [x16, #0]\n"), "{out}");
        assert!(out.contains("\tadd\tx16, x16, #128\n"), "{out}");
    }

    #[test]
    fn x64_counts_of_shared_objects_change_atomically() {
        let text =
            format!("{BSS}\tinc\tQWORD PTR [rax - 8]\n\tdec\tQWORD PTR [rbx - 8]\n\tjnz\t.L1\n");
        let out = rewrite(&text, Architecture::X64).unwrap();
        assert!(
            out.contains(
                "\tcmp\tQWORD PTR [rax - 8], 0\n\tjl\t.Lshared0\n\tinc\tQWORD PTR [rax - 8]\n\
                 \tjmp\t.Lcounted0\n.Lshared0:\n\tlock dec\tQWORD PTR [rax - 8]\n.Lcounted0:\n"
            ),
            "{out}"
        );
        assert!(
            out.contains(
                "\tcmp\tQWORD PTR [rbx - 8], 0\n\tjl\t.Lshared1\n\tdec\tQWORD PTR [rbx - 8]\n\
                 \tjmp\t.Lcounted1\n.Lshared1:\n\tlock inc\tQWORD PTR [rbx - 8]\n.Lcounted1:\n\tjnz"
            ),
            "{out}"
        );
        // a frame's slot is no count
        let text = format!("{BSS}\tinc\tQWORD PTR [rbp - 8]\n");
        let out = rewrite(&text, Architecture::X64).unwrap();
        assert!(!out.contains("lock"), "{out}");
    }

    #[test]
    fn arm64_counts_of_shared_objects_change_atomically() {
        let text = format!(
            "{BSS}\tldur\tx16, [x10, #-8]\n\tsubs\tx16, x16, #1\n\tstur\tx16, [x10, #-8]\n\tb.ne\t.L1\n"
        );
        let out = rewrite(&text, Architecture::Arm64).unwrap();
        assert!(
            out.contains(
                "\tldur\tx16, [x10, #-8]\n\ttbnz\tx16, #63, .Lshared0\n\tsubs\tx16, x16, #1\n\
                 \tstur\tx16, [x10, #-8]\n\tb\t.Lcounted0\n.Lshared0:\n\
                 \tstp\tx12, x13, [sp, #-16]!\n\tsub\tx12, x10, #8\n.Lshared0_retry:\n\
                 \tldaxr\tx16, [x12]\n\tadd\tx16, x16, #1\n\tstlxr\tw13, x16, [x12]\n\
                 \tcbnz\tw13, .Lshared0_retry\n\tldp\tx12, x13, [sp], #16\n\tcmp\tx16, #0\n\
                 .Lcounted0:\n\tb.ne"
            ),
            "{out}"
        );
        // a retain moves a shared count away from zero, and needs no flags
        let text =
            format!("{BSS}\tldur\tx12, [x13, #-8]\n\tadd\tx12, x12, #1\n\tstur\tx12, [x13, #-8]\n");
        let out = rewrite(&text, Architecture::Arm64).unwrap();
        assert!(out.contains("\tstp\tx14, x15, [sp, #-16]!\n"), "{out}");
        assert!(
            out.contains("\tsub\tx12, x12, #1\n\tstlxr\tw15, x12, [x14]"),
            "{out}"
        );
        assert!(!out.contains("cmp"), "{out}");
        // a copy of a header is no count
        let text = format!("{BSS}\tldur\tx16, [x1, #-8]\n\tstur\tx16, [x2, #-8]\n");
        let out = rewrite(&text, Architecture::Arm64).unwrap();
        assert!(!out.contains("tbnz"), "{out}");
    }

    #[test]
    fn other_uses_of_state_are_errors_rather_than_left_global() {
        let text = format!("{BSS}\t.quad\tstone.call_depth\n");
        assert!(rewrite(&text, Architecture::X64).is_err());
    }
}
