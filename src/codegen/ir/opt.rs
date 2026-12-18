//! Optimizations over lowered IR that remove work the lowering of each statement on its own
//! repeats or never needs: computing with constants, computing the same value again or on every
//! turn of a loop, checking an index into a list again, reading an element again, making a list
//! unique again, and loops whose work nothing reads.
//!
//! Lowering checks every index and makes every list it changes unique, statement by statement, so
//! `bodies[i].vx -= dx * m` followed by `bodies[i].vy -= dy * m` checks `i` and the uniqueness of
//! `bodies` twice, and does it again on every turn of a loop. [`optimize`] runs these passes over
//! each function:
//!
//! 1. A copy whose source cannot change while it is read is replaced by its source (see
//!    [`forward_copies`]), so a `for` loop over `range(n)` compares with `n` itself.
//! 2. Operations of constants become their results and branches on constants become jumps (see
//!    [`fold::fold_constants`]), and the graph of blocks is cleaned up (see
//!    [`cfg::simplify_cfg`]): empty blocks that only jump are skipped, a block that is the only
//!    way into the next absorbs it, and blocks nothing reaches go.
//! 3. A remainder by a power of two only compared with 0 becomes a test of the low bits (see
//!    [`test_remainders`]).
//! 4. Arithmetic a loop computes from values it never changes runs once before it (see
//!    [`licm::hoist_invariants`]).
//! 5. A `list_unique` of a variable inside a loop that cannot make the list shared again moves
//!    before the loop, as a `list_unique_or_null`, since the variable may be null when the loop
//!    never runs. Copying a shared list early is invisible, since lists are values.
//! 6. An `element_slot`, or a `list_load` in a loop that changes no list, whose list and index the
//!    loop never changes, and which every turn runs before anything that could fail or call out,
//!    runs once before the loop, behind a copy of the loop's test, so it fails exactly when the
//!    first turn would, and not at all for a loop that never runs. The ones inside the loop
//!    become copies of its result.
//! 7. Within a function, an `element_slot`, `list_load`, or arithmetic already done on every path
//!    to it becomes a copy of the earlier result, and a `list_unique` of a list already unique is
//!    dropped, as long as nothing between them could change the list, share it, or write the
//!    operands.
//! 8. A slot that is a constant past another, such as a field of an element at `add v4, 3`, is
//!    read and written as an offset from it (`list_get v0, v4 + 3`).
//! 9. Work whose result nothing needs is dropped, and so is a loop that changes nothing anything
//!    after it reads and is sure to end (see [`dead::remove_dead`] and
//!    [`dead::remove_dead_loops`]).
//! 10. An index a loop's own test proves in range, such as `i` in `for i in range(xs.len())`, is
//!     not checked, and a loop whose bound is not the list's length runs a copy with no checks
//!     when one comparison before it finds the bound within every length (see
//!     [`ranges::remove_range_checks`]). A `for` loop's variable and its count become one vreg
//!     (see [`counters::coalesce_counters`]).
//! 11. Each loop tests at the bottom as well as on entry (see [`rotate_loops`]), and then a list
//!     the loop reads and writes without moving its elements has its elements' address loaded
//!     once on the way in (see [`hoist_data`]).
//!
//! Functions are optimized callees first, so each call learns what its callee promises when it
//! returns (see [`facts::Summary`]), and a call that proves its callee's preconditions then calls
//! the copy that checks none of them ([`super::proven_copy`]). A copy nothing calls, and a function
//! all of whose calls went to its copy, go once every function is done.
//!
//! Blocks a pass adds go right before their loop (see [`place_before`]), so values the loop
//! shares with them do not live across the rest of the function.
//!
//! Nothing that can fail, call out, or touch memory or a count is removed or moved past anything
//! that could, so a program that fails still fails where the interpreter does.
//!
//! [`never_negative`] also tells the backends which indexes, such as a `range` counter, need no
//! adjustment for counting from the end.
//!
//! The IR is not SSA, so every fact is about vregs and dies when any vreg it names is written.
//!
//! A pass that removes a check because it proved the check never fails, rather than because the
//! same check already ran, leaves an [`Inst::Never`] in its place when [`Options::verify`] asks
//! (`STONE_VERIFY_FACTS`), and [`expand_never`] turns each into a comparison and a branch to a
//! `compiler bug` failure once every pass has run. The optimized code keeps its shape, so the
//! golden programs and the fuzzer, built that way, test each proof against the interpreter.

mod bytes;
mod cfg;
mod counters;
mod counts;
mod dead;
mod escape;
mod facts;
mod fold;
mod licm;
mod pair;
mod promote;
mod ranges;
mod regions;
mod reserve;
mod rows;
mod split;
mod sum;

use super::codec::{self, Reader, Spans, Writer};
use super::inline::{rename_inst, retarget};
use super::{
    BinOp, Block, BlockId, Callee, Cond, Function, Inst, Operand, PROVEN_BY_CALLERS, Program,
    Rounding, Terminator, VReg, proven_label,
};
use crate::codegen::cache::Cache;
use crate::codegen::cache::segment::Key;
use crate::codegen::sha256::sha256;
use crate::span::Span;
pub use split::split_around_calls;
use std::collections::{BTreeSet, HashMap, HashSet};
use std::rc::Rc;

/// What [`optimize_with`] does beyond optimizing.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Options {
    /// Whether every check a pass removes on a proof stays as an [`Inst::Never`], which
    /// [`expand_never`] then turns into a check that fails with `compiler bug`, as a build with
    /// `STONE_VERIFY_FACTS` set asks.
    pub verify: bool,
}

impl Options {
    /// Returns the options the environment asks for: `verify` when `STONE_VERIFY_FACTS` is set to
    /// anything but `0`.
    pub fn from_env() -> Options {
        Options {
            verify: std::env::var_os("STONE_VERIFY_FACTS").is_some_and(|v| v != "0"),
        }
    }
}

/// Runs every optimization over each function of `program`.
pub fn optimize(program: &mut Program) {
    optimize_with(program, Options::default());
}

/// Runs every optimization over each function of `program`, as `options` asks.
pub fn optimize_with(program: &mut Program, options: Options) {
    // without a cache nothing can differ from what it served
    let _ = optimize_cached(program, options, None);
}

/// Runs every optimization over each function of `program`, as `options` asks, taking each
/// function `cache` has already optimized from it and keeping each one it has not.
///
/// A function is kept under a key made from its encoding with spans as indices
/// ([`codec::encode`]), the options, and, for each function it calls, that function's summary
/// and preconditions, which are all a function's optimizing reads. So editing a function above
/// another, or inside a callee without changing what the callee promises its callers, finds the
/// other function in the cache. Spans in what the cache keeps are indices into the spans of the
/// function it came from, which the function as lowered this time fills in.
///
/// Returns an error if `cache` asks to verify what it serves and optimizing a function again
/// gives other code, which would be a bug in what the key leaves out.
pub fn optimize_cached(
    program: &mut Program,
    options: Options,
    mut cache: Option<&mut Cache>,
) -> Result<(), String> {
    // what a call may prove instead of its callee, for each function that has a copy without
    // its checks
    let labels: HashSet<String> = program
        .functions
        .iter()
        .filter_map(|function| function.name.clone())
        .collect();
    let preconditions: HashMap<String, (Vec<VReg>, Vec<super::Precondition>)> = program
        .functions
        .iter()
        .filter(|function| !function.preconditions.is_empty())
        .filter_map(|function| {
            let name = function.name.clone()?;
            labels.contains(&proven_label(&name)).then(|| {
                (
                    name,
                    (function.params.clone(), function.preconditions.clone()),
                )
            })
        })
        .collect();
    let preconditions: facts::Preconditions = preconditions
        .iter()
        .map(|(name, (params, tests))| (name.as_str(), (params.as_slice(), tests.as_slice())))
        .collect();
    let mut summaries = Rc::new(facts::Summaries::new());
    let mut retargeted = HashSet::new();
    for index in callees_first(program) {
        let function = &mut program.functions[index];
        // the key, and the spans of the function as lowered, which a kept one refers to
        let lookup = cache.as_deref_mut().and_then(|cache| {
            let mut spans = Spans::growing();
            let input = codec::encode(function, &mut spans)?;
            let key = cache_key(&input, function, options, &summaries, &preconditions);
            let found = cache
                .get(&key)
                .and_then(|bytes| Some((decode_entry(&bytes, spans.spans())?, bytes)));
            Some((key, spans.fixed(), found))
        });
        let verify = cache.as_deref().is_some_and(|cache| cache.verify);
        if let Some((_, _, Some(((kept, outcome), _)))) = &lookup
            && !verify
        {
            crate::timing::count("cache hits", 1);
            *function = kept.clone();
            retargeted.extend(outcome.retargeted.iter().cloned());
            if let (Some(name), Some(summary)) = (&function.name, &outcome.summary) {
                Rc::make_mut(&mut summaries).insert(name.clone(), summary.clone());
            }
            continue;
        }
        let outcome = optimize_one(function, options, &summaries, &preconditions);
        retargeted.extend(outcome.retargeted.iter().cloned());
        if let (Some(name), Some(summary)) = (&function.name, &outcome.summary) {
            Rc::make_mut(&mut summaries).insert(name.clone(), summary.clone());
        }
        let (Some(cache), Some((key, mut spans, found))) = (cache.as_deref_mut(), lookup) else {
            continue;
        };
        let Some(bytes) = encode_entry(function, &outcome, &mut spans) else {
            crate::timing::count("cache uncacheable", 1);
            continue;
        };
        match found {
            Some((_, kept)) if kept != bytes => {
                return Err(format!(
                    "compiler bug: the optimizer's cache kept other code for {}",
                    function.name.as_deref().unwrap_or("main")
                ));
            }
            Some(((kept, _), _)) => {
                // the program runs what the cache gave, so its decoding is tested too
                *function = kept;
                crate::timing::count("cache hits", 1);
            }
            None => {
                crate::timing::count("cache misses", 1);
                cache.put(key, bytes);
            }
        }
    }
    retargeted.extend(regions::place(program));
    remove_uncalled(program, &retargeted);
    // each value a variable holds gets its own vreg, and so its own interval
    for function in &mut program.functions {
        super::webs::split(function);
    }
    Ok(())
}

/// Optimizes `function`, the summaries of the functions it calls in `summaries`, returning what
/// optimizing it gave besides the function itself: its summary and the functions some call of it
/// was retargeted from.
fn optimize_one(
    function: &mut Function,
    options: Options,
    summaries: &Rc<facts::Summaries>,
    preconditions: &facts::Preconditions,
) -> Outcome {
    optimize_function(function, options, &facts::Callees(Rc::clone(summaries)));
    let (proven, summary) = crate::timing::time("facts", || {
        facts::contract(
            function,
            &facts::Callees(Rc::clone(summaries)),
            preconditions,
        )
    });
    let mut retargeted = BTreeSet::new();
    for (b, i) in proven {
        if let Inst::Call {
            callee: Callee::User(label),
            ..
        } = &mut function.blocks[b].insts[i]
        {
            retargeted.insert(label.clone());
            *label = proven_label(label);
        }
    }
    if options.verify {
        never_counted_from_end(function);
        expand_never(function);
    } else {
        drop_never(function);
    }
    Outcome {
        summary: function.name.as_ref().and(summary),
        retargeted,
    }
}

/// What optimizing a function gave besides the function: its summary, if it has a name, and the
/// functions some call of it was retargeted from, to their copies without checks.
#[derive(Debug, Default)]
struct Outcome {
    summary: Option<facts::Summary>,
    retargeted: BTreeSet<String>,
}

/// Returns the bytes the cache keeps for the optimized `function` and its `outcome`: the length
/// of the function's encoding, the encoding, then the outcome's. Its spans are written as
/// indices into `spans`, or it is `None` if `spans` lacks one of them.
fn encode_entry(function: &Function, outcome: &Outcome, spans: &mut Spans) -> Option<Vec<u8>> {
    let code = codec::encode(function, spans)?;
    let mut none = Spans::growing();
    let mut writer = Writer::new(&mut none);
    match &outcome.summary {
        Some(summary) => {
            writer.unsigned(1);
            summary.encode(&mut writer);
        }
        None => writer.unsigned(0),
    }
    writer.unsigned(outcome.retargeted.len() as u64);
    for label in &outcome.retargeted {
        writer.text(label);
    }
    let mut bytes = Vec::with_capacity(code.len() + 16);
    codec::put_unsigned(&mut bytes, code.len() as u64);
    bytes.extend(code);
    bytes.extend(writer.finish());
    Some(bytes)
}

/// Returns the function and outcome [`encode_entry`] wrote into `bytes`, its spans taken from
/// `spans`, or `None` if they are damaged.
fn decode_entry(bytes: &[u8], spans: &[Span]) -> Option<(Function, Outcome)> {
    let (length, start) = codec::get_unsigned(bytes)?;
    let end = start.checked_add(usize::try_from(length).ok()?)?;
    let function = codec::decode(bytes.get(start..end)?, spans)?;
    let mut reader = Reader::new(bytes.get(end..)?, &[])?;
    let summary = match reader.unsigned()? {
        0 => None,
        1 => Some(facts::Summary::decode(&mut reader)?),
        _ => return None,
    };
    let count = reader.unsigned()?;
    let retargeted = (0..count)
        .map(|_| reader.text().map(str::to_string))
        .collect::<Option<BTreeSet<_>>>()?;
    reader.done().then_some((
        function,
        Outcome {
            summary,
            retargeted,
        },
    ))
}

/// Returns the key the cache keeps `function` under once optimized: a hash of its encoding
/// `code`, the options, and the summary and preconditions of each function it calls, which are
/// everything optimizing it reads.
fn cache_key(
    code: &[u8],
    function: &Function,
    options: Options,
    summaries: &facts::Summaries,
    preconditions: &facts::Preconditions,
) -> Key {
    let called: BTreeSet<&str> = function
        .blocks
        .iter()
        .flat_map(|block| &block.insts)
        .filter_map(|inst| match inst {
            Inst::Call {
                callee: Callee::User(label),
                ..
            } => Some(label.as_str()),
            _ => None,
        })
        .collect();
    let mut none = Spans::growing();
    let mut writer = Writer::new(&mut none);
    writer.unsigned(u64::from(options.verify));
    writer.unsigned(called.len() as u64);
    for label in called {
        writer.text(label);
        match summaries.get(label) {
            Some(summary) => {
                writer.unsigned(1);
                summary.encode(&mut writer);
            }
            None => writer.unsigned(0),
        }
        match preconditions.get(label) {
            Some((params, tests)) => {
                writer.unsigned(1);
                writer.unsigned(params.len() as u64);
                for param in *params {
                    writer.unsigned(u64::from(param.0));
                }
                writer.unsigned(tests.len() as u64);
                for test in *tests {
                    writer.precondition(test);
                }
            }
            None => writer.unsigned(0),
        }
    }
    let context = writer.finish();
    let mut text = Vec::with_capacity(code.len() + context.len() + 16);
    text.extend_from_slice(b"stone optimizer cache key\n");
    codec::put_unsigned(&mut text, code.len() as u64);
    text.extend_from_slice(code);
    text.extend(context);
    let hash = sha256(&text);
    let mut key = [0; 16];
    key.copy_from_slice(&hash[..16]);
    key
}

/// Returns the positions of `program`'s functions in an order where each comes after the
/// functions it calls, but for calls that go around a cycle, which come first at random.
///
/// For example, if `main` calls `f` and `f` calls `g`, the order is `g`, `f`, `main`.
pub(crate) fn callees_first(program: &Program) -> Vec<usize> {
    let position: HashMap<&str, usize> = program
        .functions
        .iter()
        .enumerate()
        .filter_map(|(i, function)| Some((function.name.as_deref()?, i)))
        .collect();
    let calls = |function: &Function| -> Vec<usize> {
        function
            .blocks
            .iter()
            .flat_map(|block| &block.insts)
            .filter_map(|inst| match inst {
                Inst::Call {
                    callee: Callee::User(label),
                    ..
                } => position.get(label.as_str()).copied(),
                _ => None,
            })
            .collect()
    };
    let mut order = Vec::with_capacity(program.functions.len());
    let mut seen = vec![false; program.functions.len()];
    for root in 0..program.functions.len() {
        if seen[root] {
            continue;
        }
        seen[root] = true;
        // each function on the way down, with the calls of it still to follow
        let mut stack = vec![(root, calls(&program.functions[root]), 0)];
        while let Some((at, callees, next)) = stack.last_mut() {
            if let Some(&callee) = callees.get(*next) {
                *next += 1;
                if !seen[callee] {
                    seen[callee] = true;
                    let more = calls(&program.functions[callee]);
                    stack.push((callee, more, 0));
                }
                continue;
            }
            order.push(*at);
            stack.pop();
        }
    }
    order
}

/// Removes every copy that checks no precondition, and every function of `retargeted`, since its
/// calls went to a copy, that no function that stays calls or names, directly or through others
/// that do. A function that only calls itself goes too.
fn remove_uncalled(program: &mut Program, retargeted: &HashSet<String>) {
    let names = |function: &Function| -> Vec<String> {
        let mut named = Vec::new();
        for inst in function.blocks.iter().flat_map(|block| &block.insts) {
            match inst {
                Inst::Call {
                    callee: Callee::User(label),
                    ..
                } => named.push(label.clone()),
                Inst::Call {
                    callee: Callee::Helper(label),
                    ..
                }
                | Inst::FunctionAddress { label, .. }
                | Inst::FunctionStatic { label, .. } => {
                    let label = label
                        .strip_prefix(crate::codegen::context::FUNCTION_PREFIX)
                        .unwrap_or(label);
                    named.push(label.to_string());
                }
                _ => {}
            }
        }
        named
    };
    let suffix = proven_label("");
    let position: HashMap<String, usize> = program
        .functions
        .iter()
        .enumerate()
        .filter_map(|(i, function)| Some((function.name.clone()?, i)))
        .collect();
    // what stays whatever calls it, and what a table of methods names
    let mut pending: Vec<usize> = program
        .functions
        .iter()
        .enumerate()
        .filter(|(_, function)| {
            function
                .name
                .as_ref()
                .is_none_or(|name| !name.ends_with(&suffix) && !retargeted.contains(name))
        })
        .map(|(i, _)| i)
        .collect();
    pending.extend(
        program
            .tables
            .iter()
            .flat_map(|(_, entries)| entries)
            .filter_map(|label| position.get(label).copied()),
    );
    let mut kept = vec![false; program.functions.len()];
    while let Some(i) = pending.pop() {
        if std::mem::replace(&mut kept[i], true) {
            continue;
        }
        for label in names(&program.functions[i]) {
            if let Some(&j) = position.get(&label) {
                pending.push(j);
            }
        }
    }
    let mut kept = kept.into_iter();
    program.functions.retain(|_| kept.next().unwrap_or(true));
}

/// Removes every [`Inst::Never`] that stands for a precondition the callers proved, which a
/// build that does not verify facts keeps no trace of.
fn drop_never(function: &mut Function) {
    for block in &mut function.blocks {
        let mut at = 0;
        while at < block.insts.len() {
            if matches!(block.insts[at], Inst::Never { what, .. } if what == PROVEN_BY_CALLERS) {
                block.insts.remove(at);
                block.spans.remove(at);
            } else {
                at += 1;
            }
        }
    }
}

/// Runs every pass over `function`, whose calls learn from `callees` what their callees promise.
fn optimize_function(function: &mut Function, options: Options, callees: &facts::Callees) {
    {
        while forward_copies(function) {}
        while fold::fold_constants(function) | cfg::simplify_cfg(function) {}
        test_remainders(function);
        if licm::hoist_invariants(function) {
            while forward_copies(function) {}
        }
        while hoist_unique(function) {}
        if reserve::reserve_appends(function) {
            while hoist_unique(function) {}
        }
        while hoist_checks(function) {}
        eliminate(function);
        while forward_copies(function) {}
        counts::borrow_values(function);
        fold_offsets(function);
        while dead::remove_dead(function)
            | dead::remove_dead_loops(function)
            | cfg::simplify_cfg(function)
        {}
        while rows::guard_rows(function) {}
        if crate::timing::time("facts", || {
            facts::remove_proven_checks(function, options, callees)
        }) {
            while cfg::simplify_cfg(function) | dead::remove_dead(function) {}
        }
        while ranges::remove_range_checks(function, options) {}
        while promote::promote_slots(function, options) {}
        while counters::coalesce_counters(function) {}
        rotate_loops(function);
        hoist_data(function);
        sum::vector_sums(function);
        expand_rows(function);
        pair::pair_turns(function);
        escape::stack_values(function);
        bytes::byte_lists(function, options);
    }
}

/// Puts `insts` before instruction `at` of `block`, from where that instruction came from.
pub(super) fn insert_before(block: &mut Block, at: usize, insts: Vec<Inst>) {
    let span = block.spans[at];
    let count = insts.len();
    block.insts.splice(at..at, insts);
    block.spans.splice(at..at, std::iter::repeat_n(span, count));
}

/// Returns what stands, in a build that verifies facts, for the check that `index` is an element
/// of `list`, whose elements are `width` slots each, from 0 to below their number, which the pass
/// `what` proved and removed: the number of elements read into new vregs, then a
/// [`Inst::Never`] for each way out of range.
///
/// For example, for `list_load v0, v3` (`width` 1) it is `v9 = list_len v0`,
/// `never_lt v3, 0 "ranges"`, and `never_ge v3, v9 "ranges"`.
pub(super) fn never_outside(
    function: &mut Function,
    list: Operand,
    index: Operand,
    width: usize,
    what: &'static str,
) -> Vec<Inst> {
    let slots = VReg(function.vreg_count);
    function.vreg_count += 1;
    let mut insts = vec![Inst::ListLen { dst: slots, list }];
    let mut length = slots;
    if width > 1 {
        length = VReg(function.vreg_count);
        function.vreg_count += 1;
        insts.push(Inst::Binary {
            op: BinOp::Div,
            dst: length,
            lhs: Operand::Reg(slots),
            rhs: Operand::Imm(width as i64),
        });
    }
    let never = |cond, rhs| Inst::Never {
        cond,
        float: false,
        lhs: index,
        rhs,
        what,
    };
    insts.push(never(Cond::Lt, Operand::Imm(0)));
    insts.push(never(Cond::Ge, Operand::Reg(length)));
    insts
}

/// Puts an [`Inst::Never`] that the index is negative before every checked access by an index
/// [`never_negative`] finds, since the backends then skip counting it from the end.
fn never_counted_from_end(function: &mut Function) {
    let natural = never_negative(function);
    for block in &mut function.blocks {
        let mut at = 0;
        while at < block.insts.len() {
            let index = match block.insts[at] {
                Inst::ListLoad { index, .. }
                | Inst::ListStore { index, .. }
                | Inst::ElementSlot { index, .. } => index,
                _ => {
                    at += 1;
                    continue;
                }
            };
            if matches!(index, Operand::Reg(reg) if natural.contains(&reg)) {
                let never = Inst::Never {
                    cond: Cond::Lt,
                    float: false,
                    lhs: index,
                    rhs: Operand::Imm(0),
                    what: "never_negative",
                };
                insert_before(block, at, vec![never]);
                at += 1;
            }
            at += 1;
        }
    }
}

/// Turns each [`Inst::MinRowLen`] into a loop over the rows it measures: the block ends at it
/// with a test that skips the loop for a count of at most 0, the first row's length starts the
/// least, and each later one shorter takes its place, as in
///
/// ```text
///   v5 = copy 0
///   br_le v2, 0 -> b4, b1
/// b1:
///   v6 = list_get v1, 0
///   v5 = len v6
///   v7 = copy 1
///   jmp b2
/// b2:
///   br_lt v7, v2 -> b3, b5
/// b3:
///   v6 = list_get v1, v7
///   v8 = len v6
///   v7 = add v7, 1
///   br_lt v8, v5 -> b4, b2
/// b4:
///   v5 = copy v8
///   jmp b2
/// ```
///
/// with the rest of the block after it. The rows are read unchecked, since the guard tested that
/// the list has as many first.
pub fn expand_rows(function: &mut Function) {
    let measures = |block: &Block| {
        block
            .insts
            .iter()
            .filter(|inst| matches!(inst, Inst::MinRowLen { .. }))
            .count()
    };
    if function.blocks.iter().all(|block| measures(block) == 0) {
        return;
    }
    // blocks each measure adds before the rest of its block
    const ADDED: usize = 5;
    let old = std::mem::take(&mut function.blocks);
    let mut first = Vec::with_capacity(old.len());
    let mut count = 0;
    for block in &old {
        first.push(count);
        count += 1 + ADDED * measures(block);
    }
    for block in old {
        let mut insts = Vec::new();
        let mut spans = Vec::new();
        for (inst, span) in block.insts.into_iter().zip(block.spans) {
            let Inst::MinRowLen { dst, list, count } = inst else {
                insts.push(inst);
                spans.push(span);
                continue;
            };
            let at = function.blocks.len();
            let [start, head, body, shorter, rest] = [1, 2, 3, 4, 5].map(|i| BlockId(at + i));
            let row = VReg(function.vreg_count);
            let index = VReg(function.vreg_count + 1);
            let length = VReg(function.vreg_count + 2);
            function.vreg_count += 3;
            let depth = block.loop_depth;
            let mut before = std::mem::take(&mut insts);
            let mut before_spans = std::mem::take(&mut spans);
            before.push(Inst::Copy {
                dst,
                src: Operand::Imm(0),
            });
            before_spans.push(span);
            function.blocks.push(Block {
                insts: before,
                spans: before_spans,
                term: Terminator::CmpBranch {
                    cond: Cond::Le,
                    float: false,
                    lhs: count,
                    rhs: Operand::Imm(0),
                    then: rest,
                    otherwise: start,
                },
                term_span: span,
                loop_depth: depth,
            });
            let mut make = |insts: Vec<Inst>, term: Terminator, depth: u32| {
                let spans = vec![span; insts.len()];
                function.blocks.push(Block {
                    insts,
                    spans,
                    term,
                    term_span: span,
                    loop_depth: depth,
                });
            };
            let get = |index: Operand| Inst::ListGet {
                dst: row,
                list,
                index,
                offset: 0,
            };
            make(
                vec![
                    get(Operand::Imm(0)),
                    Inst::ListLen {
                        dst,
                        list: Operand::Reg(row),
                    },
                    Inst::Copy {
                        dst: index,
                        src: Operand::Imm(1),
                    },
                ],
                Terminator::Jump(head),
                depth,
            );
            make(
                vec![],
                Terminator::CmpBranch {
                    cond: Cond::Lt,
                    float: false,
                    lhs: Operand::Reg(index),
                    rhs: count,
                    then: body,
                    otherwise: rest,
                },
                depth + 1,
            );
            make(
                vec![
                    get(Operand::Reg(index)),
                    Inst::ListLen {
                        dst: length,
                        list: Operand::Reg(row),
                    },
                    Inst::Binary {
                        op: BinOp::Add,
                        dst: index,
                        lhs: Operand::Reg(index),
                        rhs: Operand::Imm(1),
                    },
                ],
                Terminator::CmpBranch {
                    cond: Cond::Lt,
                    float: false,
                    lhs: Operand::Reg(length),
                    rhs: Operand::Reg(dst),
                    then: shorter,
                    otherwise: head,
                },
                depth + 1,
            );
            make(
                vec![Inst::Copy {
                    dst,
                    src: Operand::Reg(length),
                }],
                Terminator::Jump(head),
                depth + 1,
            );
        }
        function.blocks.push(Block {
            insts,
            spans,
            term: retarget(&block.term, |BlockId(b)| BlockId(first[b]), |o| o),
            term_span: block.term_span,
            loop_depth: block.loop_depth,
        });
    }
}

/// Turns each [`Inst::Never`] into what it stands for: the block ends at it with a comparison
/// that goes on to a new block holding the rest, or, when the comparison holds, to a block that
/// stops the program with `compiler bug: <pass> removed a check that fails`. The failures go at
/// the end, since they read no vregs.
pub fn expand_never(function: &mut Function) {
    let nevers = |block: &Block| {
        block
            .insts
            .iter()
            .filter(|inst| matches!(inst, Inst::Never { .. }))
            .count()
    };
    if function.blocks.iter().all(|block| nevers(block) == 0) {
        return;
    }
    let old = std::mem::take(&mut function.blocks);
    // where each block starts once the blocks before it are split
    let mut first = Vec::with_capacity(old.len());
    let mut count = 0;
    for block in &old {
        first.push(count);
        count += 1 + nevers(block);
    }
    let mut failures = Vec::new();
    for block in old {
        let mut insts = Vec::new();
        let mut spans = Vec::new();
        for (inst, span) in block.insts.into_iter().zip(block.spans) {
            let Inst::Never {
                cond,
                float,
                lhs,
                rhs,
                what,
            } = inst
            else {
                insts.push(inst);
                spans.push(span);
                continue;
            };
            let rest = BlockId(function.blocks.len() + 1);
            let failure = BlockId(count + failures.len());
            failures.push(Block {
                insts: vec![],
                spans: vec![],
                term: Terminator::Fail(
                    format!("compiler bug: {what} removed a check that fails"),
                    vec![],
                ),
                term_span: span,
                loop_depth: block.loop_depth,
            });
            function.blocks.push(Block {
                insts: std::mem::take(&mut insts),
                spans: std::mem::take(&mut spans),
                term: Terminator::CmpBranch {
                    cond,
                    float,
                    lhs,
                    rhs,
                    then: failure,
                    otherwise: rest,
                },
                term_span: span,
                loop_depth: block.loop_depth,
            });
        }
        function.blocks.push(Block {
            insts,
            spans,
            term: retarget(&block.term, |BlockId(b)| BlockId(first[b]), |o| o),
            term_span: block.term_span,
            loop_depth: block.loop_depth,
        });
    }
    function.blocks.extend(failures);
}

/// Something known to hold at a point of a function.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
enum Fact {
    /// `slot` holds where element `index` of `list` starts, already checked.
    Slot {
        list: VReg,
        index: Operand,
        width: usize,
        slot: VReg,
    },
    /// Nothing but this vreg refers to its list.
    Unique(VReg),
    /// `value` holds element `index` of `list`, already checked and read.
    Loaded {
        list: VReg,
        index: Operand,
        value: VReg,
    },
    /// `dst` holds `what` of `lhs` and `rhs` (0 for one that takes one operand), computed from
    /// them alone.
    Computed {
        what: Computation,
        lhs: Operand,
        rhs: Operand,
        dst: VReg,
    },
}

/// What an instruction that [`is_arithmetic`] computes, apart from its operands.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum Computation {
    Binary(BinOp),
    FloatBinary(BinOp),
    Neg,
    FloatNeg,
    FloatAbs,
    FloatSqrt,
    Not,
    BitCount(bool),
    Compare(Cond, bool),
    IntToFloat,
    FloatToInt(Rounding),
}

/// Returns what `inst` computes, of which operands, and where it writes it, when it
/// [`is_arithmetic`], with the operands of int `+`, `*`, and comparisons in one order, so that
/// `a * b` and `b * a` are the same computation.
///
/// For example, `v2 = mul v1, v0` gives `(Binary(Mul), v0, v1, v2)`, and `v3 = cmp_gt v1, v0`
/// gives `(Compare(Lt, false), v0, v1, v3)`.
fn computation(inst: &Inst) -> Option<(Computation, Operand, Operand, VReg)> {
    if !is_arithmetic(inst) {
        return None;
    }
    let ordered = |a: Operand, b: Operand| {
        let rank = |o: Operand| match o {
            Operand::Reg(VReg(r)) => (0, r as i64),
            Operand::Imm(i) => (1, i),
        };
        if rank(b) < rank(a) {
            (b, a, true)
        } else {
            (a, b, false)
        }
    };
    let none = Operand::Imm(0);
    Some(match *inst {
        Inst::Binary { op, dst, lhs, rhs } => {
            let (lhs, rhs) = if matches!(
                op,
                BinOp::Add | BinOp::Mul | BinOp::And | BinOp::Or | BinOp::Xor
            ) {
                let (lhs, rhs, _) = ordered(lhs, rhs);
                (lhs, rhs)
            } else {
                (lhs, rhs)
            };
            (Computation::Binary(op), lhs, rhs, dst)
        }
        Inst::FloatBinary { op, dst, lhs, rhs } => (Computation::FloatBinary(op), lhs, rhs, dst),
        Inst::Neg { dst, src } => (Computation::Neg, src, none, dst),
        Inst::FloatNeg { dst, src } => (Computation::FloatNeg, src, none, dst),
        Inst::FloatAbs { dst, src } => (Computation::FloatAbs, src, none, dst),
        Inst::FloatSqrt { dst, src } => (Computation::FloatSqrt, src, none, dst),
        Inst::Not { dst, src } => (Computation::Not, src, none, dst),
        Inst::BitCount { dst, src, leading } => (Computation::BitCount(leading), src, none, dst),
        Inst::IntToFloat { dst, src } => (Computation::IntToFloat, src, none, dst),
        Inst::FloatToInt {
            dst, src, rounding, ..
        } => (Computation::FloatToInt(rounding), src, none, dst),
        Inst::Compare {
            cond,
            float,
            dst,
            lhs,
            rhs,
        } => {
            let (lhs, rhs, swapped) = if float {
                (lhs, rhs, false)
            } else {
                ordered(lhs, rhs)
            };
            let cond = if swapped { cond.swap() } else { cond };
            (Computation::Compare(cond, float), lhs, rhs, dst)
        }
        _ => return None,
    })
}

impl Fact {
    fn mentions(&self, reg: VReg) -> bool {
        match self {
            Fact::Slot {
                list, index, slot, ..
            } => *list == reg || *slot == reg || *index == Operand::Reg(reg),
            Fact::Unique(list) => *list == reg,
            Fact::Loaded { list, index, value } => {
                *list == reg || *value == reg || *index == Operand::Reg(reg)
            }
            Fact::Computed { lhs, rhs, dst, .. } => {
                *dst == reg || *lhs == Operand::Reg(reg) || *rhs == Operand::Reg(reg)
            }
        }
    }
}

/// Returns whether `inst` makes the list in `list` unique, where it already is.
fn is_unique_of_itself(inst: &Inst) -> Option<VReg> {
    match inst {
        Inst::ListUnique { dst, src, .. } if *src == Operand::Reg(*dst) => Some(*dst),
        _ => None,
    }
}

/// Updates `facts` for running `inst`.
///
/// A call may change any list's length, since the runtime's list routines are calls. A retain
/// may share any list, since its vreg may hold the same list as another. Making a list unique
/// keeps what is known of its elements, since a copy has the same length.
fn transfer(facts: &mut HashSet<Fact>, inst: &Inst) {
    // what was read from a list may have changed, or been freed
    let changes_elements = matches!(
        inst,
        Inst::ListStore { .. }
            | Inst::ListSet { .. }
            | Inst::DataSet { .. }
            | Inst::ListInit { .. }
            | Inst::Packed { .. }
            | Inst::FieldInit { .. }
            | Inst::StackEnum { .. }
            | Inst::ListUnique { .. }
            | Inst::Release { .. }
    );
    if changes_elements {
        facts.retain(|fact| !matches!(fact, Fact::Loaded { .. }));
    }
    match inst {
        // a call changes no vreg but those it writes
        Inst::Call { .. } => facts.retain(|fact| matches!(fact, Fact::Computed { .. })),
        Inst::Retain { .. } => facts.retain(|fact| !matches!(fact, Fact::Unique(_))),
        Inst::Release {
            src: Operand::Reg(reg),
            ..
        } => facts.retain(|fact| !fact.mentions(*reg)),
        _ => {}
    }
    if let Some(list) = is_unique_of_itself(inst) {
        facts.insert(Fact::Unique(list));
        return;
    }
    for def in inst.defs() {
        facts.retain(|fact| !fact.mentions(def));
    }
    if let Inst::ElementSlot {
        dst,
        list: Operand::Reg(list),
        index,
        width,
    } = inst
        && dst != list
        && *index != Operand::Reg(*dst)
    {
        facts.insert(Fact::Slot {
            list: *list,
            index: *index,
            width: *width,
            slot: *dst,
        });
    }
    if let Inst::ListLoad {
        dst,
        list: Operand::Reg(list),
        index,
    } = inst
        && dst != list
        && *index != Operand::Reg(*dst)
    {
        facts.insert(Fact::Loaded {
            list: *list,
            index: *index,
            value: *dst,
        });
    }
    if let Some((what, lhs, rhs, dst)) = computation(inst)
        && lhs != Operand::Reg(dst)
        && rhs != Operand::Reg(dst)
    {
        facts.insert(Fact::Computed {
            what,
            lhs,
            rhs,
            dst,
        });
    }
}

/// Returns the vreg an earlier instruction left the same computation in, according to `facts`,
/// if any.
fn computed_value(facts: &HashSet<Fact>, inst: &Inst) -> Option<VReg> {
    let (what, lhs, rhs, _) = computation(inst)?;
    facts.iter().find_map(|fact| match *fact {
        Fact::Computed {
            what: w,
            lhs: l,
            rhs: r,
            dst,
        } if w == what && l == lhs && r == rhs => Some(dst),
        _ => None,
    })
}

/// Returns the value an earlier read of the same element left in `facts`, if any.
fn loaded_value(facts: &HashSet<Fact>, list: VReg, index: Operand) -> Option<VReg> {
    facts.iter().find_map(|fact| match fact {
        Fact::Loaded {
            list: l,
            index: i,
            value,
        } if *l == list && *i == index => Some(*value),
        _ => None,
    })
}

/// Returns the slot an earlier check of the same element left in `facts`, if any.
fn checked_slot(facts: &HashSet<Fact>, list: VReg, index: Operand, width: usize) -> Option<VReg> {
    facts.iter().find_map(|fact| match fact {
        Fact::Slot {
            list: l,
            index: i,
            width: w,
            slot,
        } if *l == list && *i == index && *w == width => Some(*slot),
        _ => None,
    })
}

/// Returns the blocks that can come right before each block.
pub(super) fn predecessors(function: &Function) -> Vec<Vec<usize>> {
    let mut preds = vec![Vec::new(); function.blocks.len()];
    for (i, block) in function.blocks.iter().enumerate() {
        for BlockId(succ) in block.term.successors() {
            if !preds[succ].contains(&i) {
                preds[succ].push(i);
            }
        }
    }
    preds
}

/// Moves each new block of `placements`, a block and the block it goes before, to sit right
/// before that block, keeping every other block in its order and renumbering every way to one,
/// so the work a pass adds before a loop stays beside the loop. A block a pass appends at the end
/// of a function would otherwise stretch the live range of every vreg it shares with the loop
/// over everything between, since a live range has no holes, and calls there would leave such a
/// vreg only the registers that survive calls.
///
/// For example, with blocks `b0` to `b3` and `[(3, 1)]`, `b3` becomes `b1`, and `b1` and `b2`
/// become `b2` and `b3`.
pub(super) fn place_before(function: &mut Function, placements: &[(usize, usize)]) {
    let count = function.blocks.len();
    let moved: HashSet<usize> = placements.iter().map(|&(block, _)| block).collect();
    let mut order = Vec::with_capacity(count);
    for b in 0..count {
        if moved.contains(&b) {
            continue;
        }
        debug_assert!(b != 0 || placements.iter().all(|&(_, before)| before != 0));
        order.extend(
            placements
                .iter()
                .filter(|&&(_, before)| before == b)
                .map(|&(block, _)| block),
        );
        order.push(b);
    }
    debug_assert_eq!(
        order.len(),
        count,
        "every moved block goes before one that stays"
    );
    let mut renumber = vec![0; count];
    for (at, &b) in order.iter().enumerate() {
        renumber[b] = at;
    }
    let mut blocks: Vec<Option<Block>> = std::mem::take(&mut function.blocks)
        .into_iter()
        .map(Some)
        .collect();
    for b in order {
        let mut block = blocks[b].take().expect("each block is placed once");
        block.term = retarget(&block.term, |BlockId(t)| BlockId(renumber[t]), |o| o);
        function.blocks.push(block);
    }
}

/// Removes repeated index checks and uniqueness checks, through the facts available on entry to
/// each block: those that hold at the end of every block before it, found by iterating to a fixed
/// point from the optimistic guess that every fact holds everywhere but the entry.
fn eliminate(function: &mut Function) {
    let preds = predecessors(function);
    let count = function.blocks.len();
    // None stands for every fact, before a block has been reached
    let mut outs: Vec<Option<HashSet<Fact>>> = vec![None; count];
    // the facts on entry to a block, or None while no block before it has been reached, which
    // stands for every fact
    let entry_facts = |b: usize, outs: &[Option<HashSet<Fact>>]| -> Option<HashSet<Fact>> {
        if b == 0 {
            return Some(HashSet::new());
        }
        let mut known: Option<HashSet<Fact>> = None;
        for &p in &preds[b] {
            if let Some(out) = &outs[p] {
                known = Some(match known {
                    None => out.clone(),
                    Some(known) => known.intersection(out).cloned().collect(),
                });
            }
        }
        known
    };
    let mut changed = true;
    while changed {
        changed = false;
        for b in 0..count {
            let Some(mut facts) = entry_facts(b, &outs) else {
                continue;
            };
            for inst in &function.blocks[b].insts {
                transfer(&mut facts, inst);
            }
            if outs[b].as_ref() != Some(&facts) {
                outs[b] = Some(facts);
                changed = true;
            }
        }
    }
    for (b, block) in function.blocks.iter_mut().enumerate() {
        // a block never reached keeps every check
        let mut facts = entry_facts(b, &outs).unwrap_or_default();
        let (insts, spans) = (
            std::mem::take(&mut block.insts),
            std::mem::take(&mut block.spans),
        );
        for (inst, span) in insts.into_iter().zip(spans) {
            let inst = match inst {
                Inst::ElementSlot {
                    dst,
                    list: Operand::Reg(list),
                    index,
                    width,
                } => match checked_slot(&facts, list, index, width) {
                    Some(slot) => Inst::Copy {
                        dst,
                        src: Operand::Reg(slot),
                    },
                    None => Inst::ElementSlot {
                        dst,
                        list: Operand::Reg(list),
                        index,
                        width,
                    },
                },
                Inst::ListLoad {
                    dst,
                    list: Operand::Reg(list),
                    index,
                } => match loaded_value(&facts, list, index) {
                    Some(value) => Inst::Copy {
                        dst,
                        src: Operand::Reg(value),
                    },
                    None => Inst::ListLoad {
                        dst,
                        list: Operand::Reg(list),
                        index,
                    },
                },
                inst if computation(&inst).is_some() => match computed_value(&facts, &inst) {
                    Some(value) => Inst::Copy {
                        dst: inst.defs()[0],
                        src: Operand::Reg(value),
                    },
                    None => inst,
                },
                // a copy of itself does nothing
                Inst::Copy {
                    dst,
                    src: Operand::Reg(src),
                } if dst == src => continue,
                // the list is already unique, so this would do nothing
                inst if is_unique_of_itself(&inst)
                    .is_some_and(|list| facts.contains(&Fact::Unique(list))) =>
                {
                    continue;
                }
                inst => inst,
            };
            transfer(&mut facts, &inst);
            block.insts.push(inst);
            block.spans.push(span);
        }
    }
}

/// Reads and writes each slot that a block computes as a constant past another vreg, or as a copy
/// of one, as an offset from that vreg, as long as neither is written in between.
///
/// For example, `v5 = add v4, 3` then `v6 = list_get v0, v5` becomes `v6 = list_get v0, v4 + 3`,
/// which the backends address directly, and `v5` is left for [`dead::remove_dead`] if nothing else
/// reads it.
fn fold_offsets(function: &mut Function) {
    for block in &mut function.blocks {
        // each vreg known to be another plus a constant
        let mut past: HashMap<VReg, (VReg, usize)> = HashMap::new();
        for inst in &mut block.insts {
            if let Inst::ListGet { index, offset, .. } | Inst::ListSet { index, offset, .. } = inst
                && let Operand::Reg(reg) = index
                && let Some(&(base, extra)) = past.get(reg)
            {
                *index = Operand::Reg(base);
                *offset += extra;
            }
            for def in inst.defs() {
                past.remove(&def);
                past.retain(|_, (base, _)| *base != def);
            }
            let found = match inst {
                Inst::Binary {
                    op: BinOp::Add,
                    dst,
                    lhs: Operand::Reg(base),
                    rhs: Operand::Imm(k),
                } if (0..=64).contains(k) => Some((*dst, *base, *k as usize)),
                Inst::Copy {
                    dst,
                    src: Operand::Reg(base),
                } => Some((*dst, *base, 0)),
                _ => None,
            };
            if let Some((dst, base, k)) = found
                && dst != base
            {
                let (base, k) = past.get(&base).map_or((base, k), |&(b, j)| (b, j + k));
                past.insert(dst, (base, k));
            }
        }
    }
}

/// Returns whether `inst` computes its result from its operands alone and never fails, so that
/// running it earlier, again, or not at all changes nothing but the vregs it writes.
///
/// For example, `v2 = mul v0, v1` and `v2 = div v0, 8` qualify, but `v2 = div v0, v1` may divide
/// by zero and `v2 = len v0` reads memory, so neither does.
pub(in crate::codegen::ir) fn is_arithmetic(inst: &Inst) -> bool {
    match inst {
        Inst::Binary { op, rhs, .. } => match op {
            // a shift's count was checked before it, and any count gives some result
            BinOp::Add
            | BinOp::Sub
            | BinOp::Mul
            | BinOp::And
            | BinOp::Or
            | BinOp::Xor
            | BinOp::Shl
            | BinOp::Shr => true,
            BinOp::Div | BinOp::Rem => matches!(rhs, Operand::Imm(d) if *d != 0 && *d != -1),
            BinOp::Pow => matches!(rhs, Operand::Imm(e) if *e >= 0),
            BinOp::DivUnchecked => false,
        },
        Inst::FloatBinary { op, .. } => matches!(
            op,
            BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::DivUnchecked
        ),
        Inst::Neg { .. }
        | Inst::FloatNeg { .. }
        | Inst::FloatAbs { .. }
        | Inst::FloatSqrt { .. }
        | Inst::Not { .. }
        | Inst::BitCount { .. }
        | Inst::Compare { .. }
        | Inst::IntToFloat { .. }
        | Inst::FloatToInt { checked: false, .. } => true,
        _ => false,
    }
}

/// Returns whether removing `inst` changes nothing but the vregs it writes: it never fails, calls
/// out, or changes memory or a count.
fn is_removable(inst: &Inst) -> bool {
    if is_arithmetic(inst) {
        return true;
    }
    match inst {
        Inst::Binary { op, .. } => matches!(op, BinOp::Add | BinOp::Sub | BinOp::Mul),
        Inst::FloatBinary { op, .. } => {
            matches!(
                op,
                BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::DivUnchecked
            )
        }
        Inst::Copy { .. }
        | Inst::Neg { .. }
        | Inst::FloatNeg { .. }
        | Inst::FloatAbs { .. }
        | Inst::FloatToInt { checked: false, .. }
        | Inst::Not { .. }
        | Inst::BitCount { .. }
        | Inst::Compare { .. }
        | Inst::IntToFloat { .. }
        | Inst::ListLen { .. }
        | Inst::MinRowLen { .. }
        | Inst::StrLen { .. }
        | Inst::StrByte { .. }
        | Inst::ListGet { .. }
        | Inst::DataGet { .. }
        | Inst::ListData { .. }
        | Inst::StrAddr { .. }
        | Inst::BytesAddr { .. }
        | Inst::VariantStatic { .. }
        | Inst::FunctionAddress { .. }
        | Inst::FunctionStatic { .. }
        | Inst::EnumTag { .. }
        | Inst::FieldGet { .. }
        | Inst::LoadGlobal { checked: false, .. }
        | Inst::GpuMinLen { .. } => true,
        _ => false,
    }
}

/// A natural loop: its header, which every way into it goes through, and every block in it.
struct Loop {
    header: usize,
    body: Vec<bool>,
}

impl Loop {
    fn blocks(&self) -> impl Iterator<Item = usize> + '_ {
        self.body
            .iter()
            .enumerate()
            .filter(|(_, inside)| **inside)
            .map(|(b, _)| b)
    }

    fn insts<'a>(&'a self, function: &'a Function) -> impl Iterator<Item = &'a Inst> + 'a {
        self.blocks()
            .flat_map(move |b| function.blocks[b].insts.iter())
    }

    /// Returns the one block outside the loop that goes to its header, if it goes nowhere else.
    fn preheader(&self, function: &Function, preds: &[Vec<usize>]) -> Option<usize> {
        let outside: Vec<usize> = preds[self.header]
            .iter()
            .copied()
            .filter(|p| !self.body[*p])
            .collect();
        match outside.as_slice() {
            [p] if function.blocks[*p].term == Terminator::Jump(BlockId(self.header)) => Some(*p),
            _ => None,
        }
    }

    /// Returns whether the loop writes `reg` other than by making the list in it unique.
    fn writes(&self, function: &Function, reg: VReg) -> bool {
        self.insts(function)
            .any(|inst| is_unique_of_itself(inst).is_none() && inst.defs().contains(&reg))
    }
}

/// Returns the immediate dominator of each block reachable from the entry, by the algorithm of
/// Cooper, Harvey, and Kennedy, over the blocks in reverse postorder.
fn dominators(function: &Function, preds: &[Vec<usize>]) -> Vec<Option<usize>> {
    let count = function.blocks.len();
    let mut order = Vec::new();
    let mut seen = vec![false; count];
    // an explicit stack of (block, next successor), for a postorder without recursion
    let mut stack = vec![(0, 0)];
    seen[0] = true;
    while let Some((b, next)) = stack.pop() {
        let succs = function.blocks[b].term.successors();
        if let Some(&BlockId(succ)) = succs.get(next) {
            stack.push((b, next + 1));
            if !seen[succ] {
                seen[succ] = true;
                stack.push((succ, 0));
            }
        } else {
            order.push(b);
        }
    }
    order.reverse();
    let mut rank = vec![usize::MAX; count];
    for (i, &b) in order.iter().enumerate() {
        rank[b] = i;
    }
    let mut idom: Vec<Option<usize>> = vec![None; count];
    idom[0] = Some(0);
    let intersect = |idom: &[Option<usize>], mut a: usize, mut b: usize| {
        while a != b {
            while rank[a] > rank[b] {
                a = idom[a].expect("a processed block has a dominator");
            }
            while rank[b] > rank[a] {
                b = idom[b].expect("a processed block has a dominator");
            }
        }
        a
    };
    let mut changed = true;
    while changed {
        changed = false;
        for &b in order.iter().skip(1) {
            let mut new = None;
            for &p in &preds[b] {
                if idom[p].is_none() {
                    continue;
                }
                new = Some(match new {
                    None => p,
                    Some(other) => intersect(&idom, p, other),
                });
            }
            if new.is_some() && idom[b] != new {
                idom[b] = new;
                changed = true;
            }
        }
    }
    idom
}

/// Returns every natural loop of `function`, innermost first, with the loops that share a header
/// merged.
fn loops(function: &Function, preds: &[Vec<usize>]) -> Vec<Loop> {
    let idom = dominators(function, preds);
    let dominates = |a: usize, mut b: usize| loop {
        if a == b {
            return true;
        }
        match idom[b] {
            Some(up) if up != b => b = up,
            _ => return false,
        }
    };
    let count = function.blocks.len();
    let mut found: Vec<Loop> = Vec::new();
    for (tail, block) in function.blocks.iter().enumerate() {
        if idom[tail].is_none() {
            continue;
        }
        for BlockId(header) in block.term.successors() {
            if !dominates(header, tail) {
                continue;
            }
            let index = match found.iter().position(|l| l.header == header) {
                Some(index) => index,
                None => {
                    let mut body = vec![false; count];
                    body[header] = true;
                    found.push(Loop { header, body });
                    found.len() - 1
                }
            };
            // every block that reaches the tail without going through the header
            let mut stack = vec![tail];
            while let Some(b) = stack.pop() {
                if found[index].body[b] {
                    continue;
                }
                found[index].body[b] = true;
                stack.extend(preds[b].iter().copied());
            }
        }
    }
    found.sort_by_key(|l| l.body.iter().filter(|inside| **inside).count());
    found
}

/// Moves the `list_unique` of a variable out of one loop that never makes it shared again, before
/// the loop, and returns whether it did.
///
/// Inside such a loop, nothing but making the list unique writes the variable, and nothing calls
/// out, retains a value (which may be the same list), or releases the variable, so once the list
/// is unique it stays unique for the whole loop. Appending to the list itself, or reserving room
/// in it, keeps it unique, as long as the list is not also what is appended.
fn hoist_unique(function: &mut Function) -> bool {
    let preds = predecessors(function);
    for l in loops(function, &preds) {
        let Some(preheader) = l.preheader(function, &preds) else {
            continue;
        };
        let shares = |inst: &Inst, list: VReg| match inst {
            // appending to the list itself keeps it unique, if it is not also the value
            Inst::Call {
                callee: Callee::Runtime("stone.list_append" | "stone.list_reserve"),
                args,
                ..
            } if args.first() == Some(&Operand::Reg(list)) => {
                args[1..].contains(&Operand::Reg(list))
            }
            Inst::Call { .. } | Inst::Retain { .. } => true,
            Inst::Release { src, .. } => *src == Operand::Reg(list),
            _ => false,
        };
        let candidates: Vec<VReg> = l.insts(function).filter_map(is_unique_of_itself).collect();
        let Some(list) = candidates.into_iter().find(|&list| {
            !l.writes(function, list) && !l.insts(function).any(|inst| shares(inst, list))
        }) else {
            continue;
        };
        let mut span = None;
        for b in l.blocks().collect::<Vec<_>>() {
            let block = &mut function.blocks[b];
            let mut i = 0;
            while i < block.insts.len() {
                if is_unique_of_itself(&block.insts[i]) == Some(list) {
                    block.insts.remove(i);
                    span = Some(block.spans.remove(i));
                } else {
                    i += 1;
                }
            }
        }
        let block = &mut function.blocks[preheader];
        block.insts.push(Inst::ListUnique {
            dst: list,
            src: Operand::Reg(list),
            maybe_null: true,
        });
        block.spans.push(span.unwrap_or(block.term_span));
        return true;
    }
    false
}

/// Copies the test of each loop whose header does nothing but test to the end of each block that
/// jumps back to it, so a turn of the loop takes one branch, back to its first block, rather than
/// a jump to the test and a branch past it, as gcc lays loops out. The header then runs only on
/// entry.
///
/// For example, `b1: br_lt v2, v4 -> b2, b3` with `b2` ending in `jmp b1` becomes `b2` ending in
/// `br_lt v2, v4 -> b2, b3`.
fn rotate_loops(function: &mut Function) {
    let preds = predecessors(function);
    for l in loops(function, &preds) {
        let header = &function.blocks[l.header];
        let tests_only = header.insts.len() <= 4 && header.insts.iter().all(is_pure);
        let leaves = match &header.term {
            Terminator::Branch {
                then, otherwise, ..
            }
            | Terminator::CmpBranch {
                then, otherwise, ..
            }
            | Terminator::TestBranch {
                then, otherwise, ..
            } => l.body[then.0] != l.body[otherwise.0],
            _ => false,
        };
        if !tests_only || !leaves {
            continue;
        }
        let (insts, spans, term, term_span) = (
            header.insts.clone(),
            header.spans.clone(),
            header.term.clone(),
            header.term_span,
        );
        for &latch in &preds[l.header] {
            let block = &mut function.blocks[latch];
            if !l.body[latch] || block.term != Terminator::Jump(BlockId(l.header)) {
                continue;
            }
            block.insts.extend(insts.iter().cloned());
            block.spans.extend(spans.iter().copied());
            block.term = term.clone();
            block.term_span = term_span;
        }
    }
}

/// Loads, once on the way into each loop that [`rotate_loops`] rotated, the address of the
/// elements of each list the loop reads or writes at slots known to be in range, and reads and
/// writes them through it (`data_get`, `data_set`), rather than reloading it from the list for
/// every element.
///
/// The address stays right as long as the loop never writes the variable holding the list,
/// calls nothing (appending, the only way a list's elements move, is a call), makes no list
/// unique (which may copy it), and releases nothing (which could free it). A new block on the
/// loop's one way in loads the addresses, which after rotation runs once each time the loop
/// starts, and only if it runs at all.
fn hoist_data(function: &mut Function) {
    let preds = predecessors(function);
    // each new block, and the loop's first block, which it goes before
    let mut placements = Vec::new();
    for l in loops(function, &preds) {
        // the one way in, which a rotated loop takes once each time it starts
        let outside: Vec<usize> = preds[l.header]
            .iter()
            .copied()
            .filter(|p| !l.body[*p])
            .collect();
        let [before] = outside[..] else {
            continue;
        };
        let entry = BlockId(l.header);
        let moves = l.insts(function).any(|inst| {
            matches!(
                inst,
                Inst::Call { .. } | Inst::ListUnique { .. } | Inst::Release { .. }
            )
        });
        if moves {
            continue;
        }
        let mut lists: Vec<VReg> = Vec::new();
        for inst in l.insts(function) {
            if let Inst::ListGet {
                list: Operand::Reg(list),
                ..
            }
            | Inst::ListSet {
                list: Operand::Reg(list),
                ..
            } = inst
                && !lists.contains(list)
                && !l.writes(function, *list)
                && !l.insts(function).any(|inst| inst.defs().contains(list))
            {
                lists.push(*list);
            }
        }
        if lists.is_empty() {
            continue;
        }
        let mut addresses = HashMap::new();
        let mut insts = Vec::new();
        for &list in &lists {
            let data = VReg(function.vreg_count);
            function.vreg_count += 1;
            addresses.insert(list, data);
            insts.push(Inst::ListData {
                dst: data,
                list: Operand::Reg(list),
            });
        }
        for b in l.blocks().collect::<Vec<_>>() {
            for inst in &mut function.blocks[b].insts {
                *inst = match inst.clone() {
                    Inst::ListGet {
                        dst,
                        list: Operand::Reg(list),
                        index,
                        offset,
                    } if addresses.contains_key(&list) => Inst::DataGet {
                        dst,
                        data: Operand::Reg(addresses[&list]),
                        index,
                        offset,
                        bytes: false,
                    },
                    Inst::ListSet {
                        list: Operand::Reg(list),
                        index,
                        value,
                        offset,
                    } if addresses.contains_key(&list) => Inst::DataSet {
                        data: Operand::Reg(addresses[&list]),
                        index,
                        value,
                        offset,
                        bytes: false,
                    },
                    inst => inst,
                };
            }
        }
        // it runs once each time the loop starts, one level outside it
        let span = function.blocks[before].term_span;
        let depth = function.blocks[l.header].loop_depth.saturating_sub(1);
        let way_in = BlockId(function.blocks.len());
        function.blocks.push(Block {
            spans: vec![span; insts.len()],
            insts,
            term: Terminator::Jump(entry),
            term_span: span,
            loop_depth: depth,
        });
        let term = &function.blocks[before].term;
        let moved = |b: BlockId| if b == entry { way_in } else { b };
        function.blocks[before].term = retarget(term, moved, |operand| operand);
        placements.push((way_in.0, entry.0));
    }
    place_before(function, &placements);
}

/// A place in a function: a block and the index of an instruction in it, where the block's
/// terminator comes after every instruction.
type Point = (usize, usize);

/// Reads `src` in place of each copy of it that holds the same value wherever it is read, and
/// returns whether it did, removing the copies.
///
/// A copy `c = copy v` qualifies when nothing else writes `c`, `v` is a parameter nothing writes
/// or is written only once, before the copy on every way to it, and every read of `c` comes after
/// the copy on every way to it. Then `v` cannot change between the copy and any read of `c`, since
/// a way from a later write of `v` to that read would make a way from the entry to the read that
/// misses the copy. This is what a `for` loop's bound is, in `for i in range(n):` when nothing
/// assigns `n`, so the loop compares with `n` itself, and nested loops over `range(n)` keep one
/// register for it rather than one each.
fn forward_copies(function: &mut Function) -> bool {
    let preds = predecessors(function);
    let idom = dominators(function, &preds);
    // whether block a dominates block b, which an unreachable b never is
    let dominates = |a: usize, mut b: usize| loop {
        if a == b {
            return true;
        }
        match idom[b] {
            Some(up) if up != b => b = up,
            _ => return false,
        }
    };
    let before = |(ab, ai): Point, (bb, bi): Point| {
        if ab == bb { ai < bi } else { dominates(ab, bb) }
    };
    let mut writes: HashMap<VReg, Vec<Point>> = HashMap::new();
    let mut reads: HashMap<VReg, Vec<Point>> = HashMap::new();
    for (b, block) in function.blocks.iter().enumerate() {
        for (i, inst) in block.insts.iter().enumerate() {
            for def in inst.defs() {
                writes.entry(def).or_default().push((b, i));
            }
            for reg in inst.uses() {
                reads.entry(reg).or_default().push((b, i));
            }
        }
        for reg in block.term.uses() {
            reads.entry(reg).or_default().push((b, block.insts.len()));
        }
    }
    let mut forwarded: HashMap<VReg, VReg> = HashMap::new();
    let mut touched: HashSet<VReg> = HashSet::new();
    for (b, block) in function.blocks.iter().enumerate() {
        if idom[b].is_none() {
            continue;
        }
        for (i, inst) in block.insts.iter().enumerate() {
            let Inst::Copy {
                dst,
                src: Operand::Reg(src),
            } = *inst
            else {
                continue;
            };
            let copy = (b, i);
            let written_once = |reg: VReg| writes.get(&reg).map_or(&[][..], Vec::as_slice);
            let source_fixed = match written_once(src) {
                [] => function.params.contains(&src),
                [write] => !function.params.contains(&src) && before(*write, copy),
                _ => false,
            };
            let qualifies = dst != src
                && source_fixed
                && !function.params.contains(&dst)
                && written_once(dst) == [copy]
                && reads
                    .get(&dst)
                    .is_none_or(|points| points.iter().all(|&read| before(copy, read)));
            // copies that share no vreg, since forwarding one changes what reads the other's
            // source and destination, but not those of a copy of other vregs
            if qualifies && !touched.contains(&dst) && !touched.contains(&src) {
                forwarded.insert(dst, src);
                touched.extend([dst, src]);
            }
        }
    }
    if forwarded.is_empty() {
        return false;
    }
    let rename = |operand: Operand| match operand {
        Operand::Reg(reg) => Operand::Reg(forwarded.get(&reg).copied().unwrap_or(reg)),
        imm => imm,
    };
    for block in &mut function.blocks {
        let (insts, spans) = (
            std::mem::take(&mut block.insts),
            std::mem::take(&mut block.spans),
        );
        for (inst, span) in insts.into_iter().zip(spans) {
            if matches!(inst, Inst::Copy { dst, .. } if forwarded.contains_key(&dst)) {
                continue;
            }
            block.insts.push(rename_inst(&inst, &|reg| reg, &rename));
            block.spans.push(span);
        }
        block.term = retarget(&block.term, |b| b, rename);
    }
    true
}

/// Turns a remainder by a power of two that is only compared with 0 into a test of the
/// dividend's low bits.
///
/// `%` gives the dividend's sign, so `x % 8` is 0 exactly when the low three bits of `x` are, for
/// a negative `x` too, and `v1 = rem v0, 8` followed by `br_eq v1, 0 -> b1, b2` becomes
/// `br_test v0, 7 -> b2, b1` when nothing else reads `v1`. A remainder by a constant other than 0
/// never fails, so dropping it changes nothing else. `x % 2 == 1` stays, since `-3 % 2` is -1.
fn test_remainders(function: &mut Function) {
    let mut reads: HashMap<VReg, usize> = HashMap::new();
    for block in &function.blocks {
        let insts = block.insts.iter().flat_map(Inst::uses);
        for reg in insts.chain(block.term.uses()) {
            *reads.entry(reg).or_default() += 1;
        }
    }
    for block in &mut function.blocks {
        let Terminator::CmpBranch {
            cond: cond @ (Cond::Eq | Cond::Ne),
            float: false,
            lhs,
            rhs,
            then,
            otherwise,
        } = block.term
        else {
            continue;
        };
        let tested = match (lhs, rhs) {
            (Operand::Reg(reg), Operand::Imm(0)) | (Operand::Imm(0), Operand::Reg(reg)) => reg,
            _ => continue,
        };
        if reads.get(&tested) != Some(&1) {
            continue;
        }
        let Some(at) = block
            .insts
            .iter()
            .rposition(|inst| inst.defs().contains(&tested))
        else {
            continue;
        };
        let Inst::Binary {
            op: BinOp::Rem,
            lhs: Operand::Reg(dividend),
            rhs: Operand::Imm(divisor),
            ..
        } = block.insts[at]
        else {
            continue;
        };
        let magnitude = divisor.unsigned_abs();
        // the dividend is read at the end of the block now, so it must not change before then
        let changed = block.insts[at + 1..]
            .iter()
            .any(|inst| inst.defs().contains(&dividend));
        if !magnitude.is_power_of_two() || magnitude == 1 || changed {
            continue;
        }
        block.insts.remove(at);
        block.spans.remove(at);
        // a set bit means the remainder is not 0
        let (then, otherwise) = match cond {
            Cond::Eq => (otherwise, then),
            _ => (then, otherwise),
        };
        block.term = Terminator::TestBranch {
            value: Operand::Reg(dividend),
            mask: (magnitude - 1) as i64,
            then,
            otherwise,
        };
    }
}

/// The largest constant an index may grow by and still count as never negative, so that wrapping
/// past `i64::MAX` would take at least 2^59 additions.
const NATURAL_STEP: i64 = 16;

/// Returns the vregs that never hold an index a list would count from its end, so that both
/// backends can check them against the length alone.
///
/// A vreg qualifies when it is not a parameter and every write of it is a constant from 0, a list's
/// length or a string's, a copy of a qualifying vreg, or a qualifying vreg plus a constant from 0 to
/// [`NATURAL_STEP`], which takes in every counter of a `for` loop over `range` with a start from 0
/// and a small step. Such a value is never negative unless an addition wrapped past `i64::MAX`,
/// which lands it near `i64::MIN`, where it stays out of range even counted from the end, so
/// skipping that step changes nothing. For example, `i` in `for i in range(n): t += xs[i]`
/// qualifies, while `i - 1` and a parameter do not.
pub fn never_negative(function: &Function) -> HashSet<VReg> {
    let mut writes: HashMap<VReg, Vec<&Inst>> = HashMap::new();
    for inst in function.blocks.iter().flat_map(|block| &block.insts) {
        for def in inst.defs() {
            writes.entry(def).or_default().push(inst);
        }
    }
    let mut natural: HashSet<VReg> = writes
        .keys()
        .copied()
        .filter(|reg| !function.params.contains(reg))
        .collect();
    // the largest set every write keeps, found by dropping vregs until none needs dropping
    loop {
        let dropped: Vec<VReg> = natural
            .iter()
            .copied()
            .filter(|reg| {
                let from = |operand: &Operand| match operand {
                    Operand::Imm(n) => *n >= 0,
                    Operand::Reg(src) => natural.contains(src),
                };
                !writes[reg].iter().all(|inst| match inst {
                    Inst::Copy { src, .. } => from(src),
                    Inst::ListLen { .. } | Inst::StrLen { .. } | Inst::BitCount { .. } => true,
                    // eight bytes may set the sign bit
                    Inst::StrByte { width, .. } => *width < 8,
                    // a sum moves its counter on from `from`, never back
                    Inst::IntSum {
                        done, from: start, ..
                    } => done == reg && from(start),
                    Inst::Binary {
                        op: BinOp::Add,
                        lhs,
                        rhs,
                        ..
                    } => match (lhs, rhs) {
                        (Operand::Reg(reg), Operand::Imm(n))
                        | (Operand::Imm(n), Operand::Reg(reg)) => {
                            (0..=NATURAL_STEP).contains(n) && natural.contains(reg)
                        }
                        _ => false,
                    },
                    _ => false,
                })
            })
            .collect();
        if dropped.is_empty() {
            return natural;
        }
        for reg in dropped {
            natural.remove(&reg);
        }
    }
}

/// Returns whether `inst` may stop the program or call out, which a check must not move before.
fn may_fail(inst: &Inst) -> bool {
    match inst {
        Inst::Binary {
            op: BinOp::Div | BinOp::Rem,
            rhs: Operand::Imm(divisor),
            ..
        } => *divisor == 0 || *divisor == -1,
        Inst::Binary {
            op: BinOp::Div | BinOp::Rem | BinOp::Pow,
            ..
        }
        | Inst::FloatBinary {
            op: BinOp::Div | BinOp::Rem | BinOp::Pow,
            ..
        }
        | Inst::FloatToInt { checked: true, .. }
        | Inst::ListLoad { .. }
        | Inst::ListStore { .. }
        | Inst::ElementSlot { .. }
        | Inst::LoadGlobal { checked: true, .. }
        | Inst::DepthCheck
        | Inst::ReducePio2 { .. }
        | Inst::Call { .. } => true,
        _ => false,
    }
}

/// Returns whether running `inst` twice is the same as running it once: it reads but changes
/// nothing but the vregs it writes, and never fails.
fn is_pure(inst: &Inst) -> bool {
    !may_fail(inst)
        && !matches!(
            inst,
            Inst::StoreGlobal { .. }
                | Inst::ListSet { .. }
                | Inst::DataSet { .. }
                | Inst::ListInit { .. }
                | Inst::FieldInit { .. }
                | Inst::StackEnum { .. }
                | Inst::Retain { .. }
                | Inst::Release { .. }
                | Inst::ListUnique { .. }
                | Inst::Packed { .. }
        )
}

/// Checks before one loop the indexes that every turn of it checks first, and returns whether it
/// did.
///
/// A check qualifies when the loop calls nothing (so no list changes length), never writes its
/// list (other than to make it unique, which keeps its length) or its index, and every turn
/// reaches it from the loop's test without passing anything that could fail first. A checked read
/// of an element (`list_load`) qualifies the same way in a loop that changes no list, since it
/// then reads the same value every turn, as `a[i]` does in `for k in range(n): s += a[i][k]`. A
/// new block runs the checks between a copy of the test, for the loop's first turn, and the loop,
/// and the checks in the loop become copies of their results there.
fn hoist_checks(function: &mut Function) -> bool {
    let preds = predecessors(function);
    for l in loops(function, &preds) {
        let Some(preheader) = l.preheader(function, &preds) else {
            continue;
        };
        if l.insts(function).any(Inst::is_call) {
            continue;
        }
        let header = &function.blocks[l.header];
        if !header.insts.iter().all(is_pure) {
            continue;
        }
        let (entry, test) = match &header.term {
            Terminator::Branch {
                then, otherwise, ..
            }
            | Terminator::CmpBranch {
                then, otherwise, ..
            }
            | Terminator::TestBranch {
                then, otherwise, ..
            } => match (l.body[then.0], l.body[otherwise.0]) {
                (true, false) => (then.0, header.term.clone()),
                (false, true) => (otherwise.0, header.term.clone()),
                _ => continue,
            },
            _ => continue,
        };
        if entry == l.header {
            continue;
        }
        let invariant = |operand: &Operand| match operand {
            Operand::Reg(reg) => !l.writes(function, *reg),
            Operand::Imm(_) => true,
        };
        // an element read in a loop that changes no list reads the same value every turn
        let stores = l.insts(function).any(|inst| {
            matches!(
                inst,
                Inst::ListStore { .. }
                    | Inst::ListSet { .. }
                    | Inst::DataSet { .. }
                    | Inst::ListInit { .. }
                    | Inst::Packed { .. }
                    | Inst::FieldInit { .. }
            )
        });
        // the checks every turn makes before anything that could fail, by block and position
        let mut hoisted: Vec<(usize, usize)> = Vec::new();
        let mut block = entry;
        'walk: loop {
            for (i, inst) in function.blocks[block].insts.iter().enumerate() {
                match inst {
                    Inst::ElementSlot { list, index, .. }
                        if matches!(list, Operand::Reg(_))
                            && invariant(list)
                            && invariant(index) =>
                    {
                        hoisted.push((block, i));
                    }
                    Inst::ListLoad { list, index, .. }
                        if !stores
                            && matches!(list, Operand::Reg(_))
                            && invariant(list)
                            && invariant(index) =>
                    {
                        hoisted.push((block, i));
                    }
                    inst if may_fail(inst) => break 'walk,
                    _ => {}
                }
            }
            match function.blocks[block].term {
                Terminator::Jump(BlockId(next))
                    if l.body[next] && next != l.header && preds[next] == [block] =>
                {
                    block = next;
                }
                _ => break,
            }
        }
        if hoisted.is_empty() {
            continue;
        }

        let guard = function.blocks.len();
        let mut checks = Vec::new();
        let mut spans = Vec::new();
        for &(b, i) in &hoisted {
            let slot = VReg(function.vreg_count);
            function.vreg_count += 1;
            let mut check = function.blocks[b].insts[i].clone();
            let dst = match &mut check {
                Inst::ElementSlot { dst, .. } | Inst::ListLoad { dst, .. } => {
                    std::mem::replace(dst, slot)
                }
                _ => unreachable!("only checks and checked reads are hoisted"),
            };
            checks.push(check);
            spans.push(function.blocks[b].spans[i]);
            function.blocks[b].insts[i] = Inst::Copy {
                dst,
                src: Operand::Reg(slot),
            };
        }
        let before = &function.blocks[preheader];
        function.blocks.push(Block {
            insts: checks,
            spans,
            term: Terminator::Jump(BlockId(l.header)),
            term_span: before.term_span,
            loop_depth: before.loop_depth,
        });
        // the first turn's test, which goes to the checks rather than into the loop
        let guarded = |b: BlockId| if b.0 == entry { BlockId(guard) } else { b };
        let test = retarget(&test, guarded, |operand| operand);
        let (header_insts, header_spans, header_span) = {
            let header = &function.blocks[l.header];
            (header.insts.clone(), header.spans.clone(), header.term_span)
        };
        let before = &mut function.blocks[preheader];
        before.insts.extend(header_insts);
        before.spans.extend(header_spans);
        before.term = test;
        before.term_span = header_span;
        place_before(function, &[(guard, l.header)]);
        return true;
    }
    false
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::checker::TypeChecker;
    use crate::codegen::ir::lower::lower;
    use crate::driver::parse_program;

    const POINT: &str = "struct P:\n    x: float\n    y: float\n";

    /// Parses, checks, lowers, and optimizes `source`, returning the function named `name`.
    fn optimized(source: &str, name: &str) -> Function {
        optimized_with(source, name, Options::default())
    }

    /// Does what [`optimized`] does, optimizing as `options` asks.
    fn optimized_with(source: &str, name: &str, options: Options) -> Function {
        let module = parse_program(source).unwrap();
        let analysis = TypeChecker::new().analyze(&module);
        assert!(
            analysis.diagnostics.is_empty(),
            "{:?}",
            analysis.diagnostics
        );
        let mut program = lower(&module, &analysis).unwrap();
        optimize_with(&mut program, options);
        program
            .functions
            .into_iter()
            .find(|f| f.name.as_deref() == Some(name))
            .unwrap()
    }

    /// Returns how many instructions of `function`'s blocks inside a loop satisfy `pick`, and how
    /// many outside one do.
    fn count(function: &Function, pick: impl Fn(&Inst) -> bool) -> (usize, usize) {
        let (mut inside, mut outside) = (0, 0);
        for block in &function.blocks {
            let n = block.insts.iter().filter(|inst| pick(inst)).count();
            if block.loop_depth > 0 {
                inside += n;
            } else {
                outside += n;
            }
        }
        (inside, outside)
    }

    fn is_check(inst: &Inst) -> bool {
        matches!(inst, Inst::ElementSlot { .. })
    }

    fn is_unique(inst: &Inst) -> bool {
        matches!(inst, Inst::ListUnique { .. })
    }

    #[test]
    fn an_element_checked_again_reuses_the_first_check() {
        let f = optimized(
            &format!("{POINT}fn f(ps: list[P], i: int) -> float:\n    ret ps[i].x + ps[i].y\n"),
            "f",
        );
        assert_eq!(count(&f, is_check), (0, 1), "{f}");
    }

    #[test]
    fn a_call_between_two_checks_keeps_both() {
        let f = optimized(
            &format!(
                "{POINT}fn g() -> float:\n    ret 1.0\n\
                 fn f(ps: list[P], i: int) -> float:\n    ret ps[i].x + g() + ps[i].y\n"
            ),
            "f",
        );
        assert_eq!(count(&f, is_check), (0, 2), "{f}");
    }

    #[test]
    fn changes_in_a_loop_make_the_list_unique_once_before_it() {
        let f = optimized(
            &format!(
                "{POINT}fn f(ps: list[P], n: int) -> list[P]:\n    for i in range(n):\n        \
                 ps[0].x += 1.0\n        ps[0].y -= 1.0\n    ret ps\n"
            ),
            "f",
        );
        assert_eq!(count(&f, is_unique), (0, 1), "{f}");
        assert!(f.to_string().contains("list_unique_or_null"), "{f}");
    }

    #[test]
    fn a_loop_that_shares_its_list_keeps_its_uniqueness_checks() {
        for body in [
            "qs = ps\n        print(qs.len())",
            "rows = [ps]\n        print(rows.len())",
        ] {
            let f = optimized(
                &format!(
                    "{POINT}fn f(ps: list[P], n: int) -> list[P]:\n    for i in range(n):\n        \
                     ps[0].x += 1.0\n        {body}\n    ret ps\n"
                ),
                "f",
            );
            assert!(count(&f, is_unique).0 >= 1, "{f}");
        }
    }

    #[test]
    fn appending_to_the_list_itself_keeps_it_unique() {
        let f = optimized(
            &format!(
                "{POINT}fn f(ps: list[P], n: int) -> list[P]:\n    for i in range(n):\n        \
                 ps[0].x += 1.0\n        ps.append(ps[0])\n    ret ps\n"
            ),
            "f",
        );
        assert_eq!(count(&f, is_unique).0, 0, "{f}");
    }

    fn is_reserve(inst: &Inst) -> bool {
        matches!(
            inst,
            Inst::Call {
                callee: Callee::Runtime("stone.list_reserve"),
                ..
            }
        )
    }

    #[test]
    fn a_loop_that_appends_on_every_turn_reserves_room_before_it() {
        for source in [
            "fn f(n: int) -> list[int]:\n    xs = []\n    for i in range(n):\n        \
             xs.append(i * 2)\n    ret xs\n",
            "fn f(xs: list[int], n: int) -> list[int]:\n    for i in range(3, n):\n        \
             xs.append(i)\n    ret xs\n",
            "fn f(n: int) -> list[str]:\n    xs = []\n    i = 0\n    while i < n:\n        \
             xs.append(\"a\")\n        i += 1\n    ret xs\n",
        ] {
            let f = optimized(source, "f");
            assert_eq!(count(&f, is_reserve), (0, 1), "{source}\n{f}");
            // a string appended is retained first, which may share any list
            if !source.contains("str") {
                assert_eq!(count(&f, is_unique).0, 0, "{f}");
            }
        }
    }

    #[test]
    fn an_element_of_several_values_reserves_room_for_each() {
        let f = optimized(
            "fn f(n: int) -> list[tuple[int, str]]:\n    xs = []\n    for i in range(n):\n        \
             xs.append((i, \"a\"))\n    ret xs\n",
            "f",
        );
        let text = f.to_string();
        assert!(
            text.contains("stone.list_reserve(") && text.contains(", 2)"),
            "{f}"
        );
    }

    #[test]
    fn a_loop_that_may_append_less_reserves_nothing() {
        for body in [
            "if i % 2 == 0:\n            xs.append(i)",
            "xs.append(i)\n        if i == 5:\n            break",
            "xs.append(i)\n        if i == 5:\n            ret xs",
            "for j in range(i):\n            xs.append(j)",
        ] {
            let f = optimized(
                &format!(
                    "fn f(n: int) -> list[int]:\n    xs = []\n    for i in range(n):\n        \
                     {body}\n    ret xs\n"
                ),
                "f",
            );
            let (inside, outside) = count(&f, is_reserve);
            assert_eq!(outside, 0, "{body}\n{f}");
            // the inner loop may reserve for itself
            assert!(inside <= 1, "{body}\n{f}");
        }
    }

    /// Returns how many [`Inst::FloatPair`]s of square roots and of divisions `function` has.
    fn pairs(function: &Function) -> (usize, usize) {
        let of = |sqrt: bool| {
            count(
                function,
                |inst| matches!(inst, Inst::FloatPair { op, .. } if op.is_none() == sqrt),
            )
            .0
        };
        (of(true), of(false))
    }

    #[test]
    fn a_loop_of_independent_square_roots_and_divisions_runs_two_turns_at_once() {
        for body in [
            "t += 1.0 / math.sqrt(xs[j] * xs[j] + 1.0)",
            "d = xs[j] - xs[0]\n        t += d / (d * d * math.sqrt(d * d) + 1.0)",
        ] {
            let source = format!(
                "use math\nfn f(xs: list[float]) -> float:\n    t = 0.0\n    \
                 for j in range(xs.len()):\n        {body}\n    ret t\n"
            );
            let f = optimized(&source, "f");
            assert_eq!(pairs(&f), (1, 1), "{source}\n{f}");
            // the original loop still runs the turn left over
            let singles = count(&f, |inst| matches!(inst, Inst::FloatSqrt { .. })).0;
            assert_eq!(singles, 1, "{f}");
        }
    }

    #[test]
    fn a_load_moves_above_a_store_only_to_other_fields() {
        let body = |field: &str| {
            format!(
                "use math\n{POINT}fn f(ps: list[P]) -> list[P]:\n    \
                 for j in range(ps.len()):\n        x = ps[j].x\n        ps[j].{field} = 1.0 / math.sqrt(x * x)\n    \
                 ret ps\n"
            )
        };
        // y is never read, so turn j + 1's x is the same before turn j's store as after it
        let f = optimized(&body("y"), "f");
        assert_eq!(pairs(&f), (1, 1), "{f}");
        // with x the turns touch different elements, but the pass cannot see that
        let f = optimized(&body("x"), "f");
        assert_eq!(pairs(&f), (0, 0), "{f}");
    }

    #[test]
    fn turns_that_depend_on_each_other_or_call_out_run_one_at_a_time() {
        for body in [
            // each square root needs the one before
            "t = math.sqrt(t + xs[j])",
            "print(1.0 / xs[j])\n        t += 1.0 / xs[j]",
            // nothing slow to pair
            "t += xs[j] * 2.0",
        ] {
            let source = format!(
                "use math\nfn f(xs: list[float]) -> float:\n    t = 0.0\n    \
                 for j in range(xs.len()):\n        {body}\n    ret t\n"
            );
            let f = optimized(&source, "f");
            assert_eq!(pairs(&f), (0, 0), "{source}\n{f}");
        }
    }

    fn is_int_sum(inst: &Inst) -> bool {
        matches!(inst, Inst::IntSum { .. })
    }

    #[test]
    fn a_loop_that_sums_a_list_of_ints_adds_vectors_before_it() {
        for body in [
            "for x in xs:\n        t += x",
            "for i in range(xs.len()):\n        t += xs[i]",
            "for i in range(xs.len()):\n        t = xs[i] + t",
            "for i in range(2, xs.len()):\n        t += xs[i]",
            // only the copy of the loop for a long enough ys, which checks nothing
            "for i in range(xs.len()):\n        t += ys[i]",
        ] {
            let source = format!(
                "fn f(xs: list[int], ys: list[int]) -> int:\n    t = 5\n    {body}\n    ret t\n"
            );
            let f = optimized(&source, "f");
            // outside the loop, which still adds the last few
            assert_eq!(count(&f, is_int_sum), (0, 1), "{source}\n{f}");
            assert!(f.to_string().contains("data_get"), "{f}");
        }
    }

    #[test]
    fn a_loop_that_does_more_than_add_up_ints_sums_one_at_a_time() {
        for (params, body) in [
            // floats would round differently in another order
            ("xs: list[float]", "for x in xs:\n        t += x"),
            ("xs: list[int]", "for x in xs:\n        t += x * 2"),
            (
                "xs: list[int]",
                "for x in xs:\n        t += x\n        if t > 9:\n            ret t",
            ),
            (
                "xs: list[int]",
                "for i in range(xs.len()):\n        t += xs[i]\n        xs[i] = 0",
            ),
        ] {
            let ty = if params.contains("float") {
                "float"
            } else {
                "int"
            };
            let zero = if ty == "float" { "0.0" } else { "0" };
            let source =
                format!("fn f({params}) -> {ty}:\n    t = {zero}\n    {body}\n    ret t\n");
            let f = optimized(&source, "f");
            assert_eq!(count(&f, is_int_sum), (0, 0), "{source}\n{f}");
        }
    }

    #[test]
    fn turns_with_more_floats_than_registers_run_one_at_a_time() {
        // nbody's inner loop: two turns at once would hold 16 floats, and spilling costs more
        let f = optimized(
            "use math\nstruct B:\n    x: float\n    y: float\n    z: float\n    vx: float\n    \
             vy: float\n    vz: float\n    m: float\n\
             fn f(bs: list[B], dt: float) -> list[B]:\n    \
             for i in range(bs.len()):\n        for j in range(i + 1, bs.len()):\n            \
             dx = bs[i].x - bs[j].x\n            dy = bs[i].y - bs[j].y\n            \
             dz = bs[i].z - bs[j].z\n            d2 = dx * dx + dy * dy + dz * dz\n            \
             mag = dt / (d2 * math.sqrt(d2))\n            mj = bs[j].m * mag\n            \
             bs[i].vx -= dx * mj\n            bs[i].vy -= dy * mj\n            bs[i].vz -= dz * mj\n            \
             mi = bs[i].m * mag\n            bs[j].vx += dx * mi\n            bs[j].vy += dy * mi\n            \
             bs[j].vz += dz * mi\n    ret bs\n",
            "f",
        );
        assert_eq!(pairs(&f), (0, 0), "{f}");
        // the same loop with one coordinate fits
        let f = optimized(
            "use math\nstruct B:\n    x: float\n    vx: float\n    m: float\n\
             fn f(bs: list[B], dt: float) -> list[B]:\n    \
             for i in range(bs.len()):\n        for j in range(i + 1, bs.len()):\n            \
             dx = bs[i].x - bs[j].x\n            d2 = dx * dx\n            \
             mag = dt / (d2 * math.sqrt(d2))\n            bs[i].vx -= dx * bs[j].m * mag\n            \
             bs[j].vx += dx * bs[i].m * mag\n    ret bs\n",
            "f",
        );
        assert_eq!(pairs(&f), (1, 1), "{f}");
    }

    #[test]
    fn an_invariant_index_is_checked_before_the_loop() {
        let f = optimized(
            &format!(
                "{POINT}fn f(ps: list[P], i: int, n: int) -> float:\n    t = 0.0\n    \
                 for j in range(n):\n        t += ps[i].x * ps[j].y\n    ret t\n"
            ),
            "f",
        );
        // ps[j] stays in the loop, and ps[i] is checked once before it
        assert_eq!(count(&f, is_check), (1, 1), "{f}");
    }

    #[test]
    fn a_hoisted_check_also_replaces_later_checks_in_the_loop() {
        let f = optimized(
            &format!(
                "{POINT}fn f(ps: list[P], i: int, n: int) -> float:\n    t = 0.0\n    \
                 for j in range(n):\n        t += ps[i].x * ps[j].y + ps[i].y\n    ret t\n"
            ),
            "f",
        );
        assert_eq!(count(&f, is_check), (1, 1), "{f}");
    }

    #[test]
    fn fields_of_an_element_are_offsets_from_its_first_slot() {
        let f = optimized(
            &format!("{POINT}fn f(ps: list[P], i: int) -> float:\n    ret ps[i].x + ps[i].y\n"),
            "f",
        );
        let text = f.to_string();
        assert!(text.contains("list_get v0, v2 + 1"), "{text}");
        assert!(!text.contains(" = add "), "{text}");
    }

    #[test]
    fn a_loop_tests_again_at_the_end_of_each_turn() {
        let f = optimized(
            "fn f(n: int) -> int:\n    t = 0\n    for i in range(n):\n        t += i\n    ret t\n",
            "f",
        );
        // the body branches back to itself instead of jumping to the header
        let body = f
            .blocks
            .iter()
            .enumerate()
            .find(|(_, block)| block.loop_depth > 0 && !block.insts.is_empty())
            .unwrap();
        assert!(
            matches!(&body.1.term, Terminator::CmpBranch { then, .. } if then.0 == body.0),
            "{f}"
        );
    }

    #[test]
    fn an_invariant_row_is_read_once_before_the_loop() {
        let f = optimized(
            "fn f(a: list[list[int]], b: list[list[int]], i: int, j: int, n: int) -> int:\n    \
             s = 0\n    for k in range(n):\n        s += a[i][k] * b[k][j]\n    ret s\n",
            "f",
        );
        let loads = |inst: &Inst| matches!(inst, Inst::ListLoad { .. });
        // a[i] once before the loop; a[i][k], b[k], and b[k][j] each turn, except that the copy
        // run when n is at most the lengths of a[i] and b reads a[i][k] and b[k] unchecked
        assert_eq!(count(&f, loads), (4, 1), "{f}");
        assert_eq!(count(&f, is_unchecked_read), (2, 0), "{f}");
    }

    #[test]
    fn a_row_read_twice_is_read_once_unless_a_store_comes_between() {
        let twice = optimized(
            "fn f(a: list[list[int]], i: int) -> int:\n    ret a[i][0] + a[i][1]\n",
            "f",
        );
        let loads = |inst: &Inst| matches!(inst, Inst::ListLoad { .. });
        assert_eq!(count(&twice, loads), (0, 3), "{twice}");
        let stored = optimized(
            "fn f(a: list[list[int]], i: int) -> list[list[int]]:\n    \
             a[i][0] = a[i][1]\n    a[i][1] = a[i][0]\n    ret a\n",
            "f",
        );
        assert!(count(&stored, loads).1 >= 2, "{stored}");
    }

    #[test]
    fn a_loop_reads_elements_through_their_address_loaded_on_the_way_in() {
        let f = optimized(
            &format!(
                "{POINT}fn f(ps: list[P], n: int) -> list[P]:\n    for i in range(n):\n        \
                 ps[i].x += ps[i].y\n    ret ps\n"
            ),
            "f",
        );
        let data = |inst: &Inst| matches!(inst, Inst::ListData { .. });
        let get = |inst: &Inst| matches!(inst, Inst::ListGet { .. } | Inst::ListSet { .. });
        assert_eq!(count(&f, data), (0, 1), "{f}");
        assert_eq!(count(&f, get).0, 0, "{f}");
    }

    #[test]
    fn a_loop_bound_that_never_changes_is_not_copied() {
        let f = optimized(
            "fn f(n: int) -> int:\n    t = 0\n    for i in range(n):\n        \
             for j in range(n):\n            t += i * j\n    ret t\n",
            "f",
        );
        let n = f.params[0];
        let copies =
            |inst: &Inst| matches!(inst, Inst::Copy { src, .. } if *src == Operand::Reg(n));
        assert_eq!(count(&f, copies), (0, 0), "{f}");
    }

    #[test]
    fn a_copy_of_a_variable_assigned_again_stays() {
        let f = optimized(
            "fn f(n: int) -> int:\n    t = 0\n    for i in range(n):\n        n -= 1\n        \
             t += i\n    ret t\n",
            "f",
        );
        let n = f.params[0];
        let copies =
            |inst: &Inst| matches!(inst, Inst::Copy { src, .. } if *src == Operand::Reg(n));
        assert_eq!(count(&f, copies), (0, 1), "{f}");
    }

    /// Returns the index of every `list_load` in `function`, in layout order.
    fn load_indexes(function: &Function) -> Vec<Operand> {
        let blocks = function.blocks.iter();
        let insts = blocks.flat_map(|block| &block.insts);
        insts
            .filter_map(|inst| match inst {
                Inst::ListLoad { index, .. } => Some(*index),
                _ => None,
            })
            .collect()
    }

    /// Returns the messages of every `fail` that ends a block of `function`.
    fn failures(function: &Function) -> Vec<String> {
        function
            .blocks
            .iter()
            .filter_map(|block| match &block.term {
                Terminator::Fail(message, _) => Some(message.clone()),
                _ => None,
            })
            .collect()
    }

    #[test]
    fn an_element_apart_from_every_other_the_loop_touches_stays_in_vregs_across_it() {
        let source = "struct P:\n    x: float\n    v: float\n\n\
                      fn f(ps: list[P]) -> list[P]:\n    n = ps.len()\n    \
                      for i in range(n):\n        for j in range(i + 1, n):\n            \
                      d = ps[i].x - ps[j].x\n            ps[i].v -= d\n            \
                      ps[j].v += d\n    ret ps\n";
        let f = optimized(source, "f");
        let inner = |f: &Function, pick: fn(&Inst) -> bool| -> usize {
            f.blocks
                .iter()
                .filter(|block| block.loop_depth == 2)
                .flat_map(|block| &block.insts)
                .filter(|inst| pick(inst))
                .count()
        };
        let reads = |inst: &Inst| matches!(inst, Inst::ListGet { .. } | Inst::DataGet { .. });
        let writes = |inst: &Inst| matches!(inst, Inst::ListSet { .. } | Inst::DataSet { .. });
        // each turn writes only ps[j]'s slots, ps[i].v staying in a vreg, and reads ps[i].x, which
        // it never writes, from the list
        assert_eq!(inner(&f, reads), 3, "{f}");
        assert_eq!(inner(&f, writes), 1, "{f}");
        // verifying compares each of ps[j]'s slots with ps[i]'s
        let verified = optimized_with(source, "f", Options { verify: true });
        assert!(
            failures(&verified)
                .contains(&"compiler bug: promote removed a check that fails".into()),
            "{verified}"
        );
    }

    #[test]
    fn a_sum_into_one_element_stays_in_a_vreg_while_the_loop_reads_another_list() {
        let source = "fn row_sums(m: list[list[float]]) -> list[float]:\n    n = m.len()\n    \
                      out = []\n    for i in range(n):\n        out.append(0.0)\n    \
                      for i in range(n):\n        row = m[i]\n        \
                      for j in range(row.len()):\n            out[i] += row[j]\n    ret out\n";
        let f = optimized(source, "row_sums");
        let inner = |pick: fn(&Inst) -> bool| -> usize {
            f.blocks
                .iter()
                .filter(|block| block.loop_depth == 2)
                .flat_map(|block| &block.insts)
                .filter(|inst| pick(inst))
                .count()
        };
        // each turn reads row[j] alone, the sum staying in a vreg until the loop ends
        assert_eq!(
            inner(|inst| matches!(inst, Inst::ListGet { .. } | Inst::DataGet { .. })),
            1,
            "{f}"
        );
        assert_eq!(
            inner(|inst| matches!(inst, Inst::ListSet { .. } | Inst::DataSet { .. })),
            0,
            "{f}"
        );
    }

    #[test]
    fn a_loop_writing_a_slot_another_may_be_keeps_both_in_memory() {
        // ps[k] may be ps[i], so ps[i].v is read from the list on every turn
        let source = "struct P:\n    x: float\n    v: float\n\n\
                      fn f(ps: list[P], k: int) -> list[P]:\n    n = ps.len()\n    \
                      for i in range(n):\n        for j in range(n):\n            \
                      ps[i].v += ps[k].x\n            ps[k].x += 1.0\n    ret ps\n";
        let f = optimized(source, "f");
        let writes = f
            .blocks
            .iter()
            .filter(|block| block.loop_depth == 2)
            .flat_map(|block| &block.insts)
            .filter(|inst| matches!(inst, Inst::ListSet { .. } | Inst::DataSet { .. }))
            .count();
        assert_eq!(writes, 2, "{f}");
    }

    #[test]
    fn a_nest_reading_rows_of_a_list_it_never_changes_runs_unchecked_behind_one_guard() {
        let source = "fn f(a: list[list[int]], b: list[list[int]], n: int) -> list[int]:\n    \
                      out = []\n    for i in range(n):\n        for j in range(n):\n            \
                      t = 0\n            for k in range(n):\n                \
                      t += a[i][k] * b[k][j]\n            out.append(t)\n    ret out\n";
        let f = optimized(source, "f");
        // the guard measured the rows, and nothing is left for the backends to expand
        assert_eq!(
            count(&f, |inst| matches!(inst, Inst::MinRowLen { .. })),
            (0, 0),
            "{f}"
        );
        // the innermost loop of the copy reads both rows' elements unchecked, while the nest as
        // it was, for rows the guard finds too short, still checks them
        let innermost = |f: &Function, checked: bool| {
            f.blocks
                .iter()
                .filter(|block| block.loop_depth == 3)
                .any(|block| {
                    let loads = block
                        .insts
                        .iter()
                        .filter(|inst| matches!(inst, Inst::ListLoad { .. }))
                        .count();
                    let reads = block
                        .insts
                        .iter()
                        .filter(|inst| matches!(inst, Inst::ListGet { .. } | Inst::DataGet { .. }))
                        .count();
                    if checked {
                        loads > 0
                    } else {
                        loads == 0 && reads >= 3
                    }
                })
        };
        assert!(innermost(&f, false), "{f}");
        assert!(innermost(&f, true), "{f}");
        // verifying keeps every check the copy left out
        let verified = optimized_with(source, "f", Options { verify: true });
        assert!(
            failures(&verified).contains(&"compiler bug: facts removed a check that fails".into()),
            "{verified}"
        );
    }

    #[test]
    fn verifying_keeps_each_check_a_proof_removed_as_a_compiler_bug() {
        let source = "fn f(xs: list[int], n: int) -> int:\n    t = 0\n    \
                      for i in range(xs.len()):\n        t += xs[i]\n    \
                      for j in range(n):\n        t += xs[j]\n    ret t\n";
        let plain = optimized(source, "f");
        let verified = optimized_with(source, "f", Options { verify: true });
        let bug = |f: &Function| {
            failures(f)
                .iter()
                .filter(|m| m.starts_with("compiler bug: "))
                .count()
        };
        assert_eq!(bug(&plain), 0, "{plain}");
        // the first loop's read, and the read in the second loop's unchecked copy, each below 0
        // and past the length, plus the copy's index never counted from the end
        assert!(bug(&verified) >= 4, "{verified}");
        assert!(
            failures(&verified).contains(&"compiler bug: ranges removed a check that fails".into()),
            "{verified}"
        );
        let unchecked = |f: &Function| count(f, |inst| matches!(inst, Inst::ListGet { .. }));
        assert_eq!(unchecked(&plain), unchecked(&verified), "{verified}");
        let never = count(&verified, |inst| matches!(inst, Inst::Never { .. }));
        assert_eq!(never, (0, 0), "{verified}");
    }

    #[test]
    fn expanding_a_never_splits_its_block_and_keeps_the_ways_out() {
        let mut f = optimized(
            "fn f(xs: list[int], i: int) -> int:\n    if i > 0:\n        ret xs[i]\n    ret 0\n",
            "f",
        );
        let before = f.blocks.len();
        let at = f
            .blocks
            .iter()
            .position(|b| {
                b.insts
                    .iter()
                    .any(|inst| matches!(inst, Inst::ListLoad { .. }))
            })
            .unwrap();
        let never = Inst::Never {
            cond: Cond::Eq,
            float: false,
            lhs: Operand::Reg(f.params[1]),
            rhs: Operand::Imm(7),
            what: "test",
        };
        insert_before(&mut f.blocks[at], 0, vec![never]);
        expand_never(&mut f);
        assert_eq!(f.blocks.len(), before + 2, "{f}");
        let Terminator::CmpBranch {
            cond: Cond::Eq,
            then,
            otherwise,
            ..
        } = f.blocks[at].term
        else {
            panic!("{f}");
        };
        assert_eq!(otherwise, BlockId(at + 1), "{f}");
        assert_eq!(
            f.blocks[then.0].term,
            Terminator::Fail(
                "compiler bug: test removed a check that fails".into(),
                vec![]
            ),
            "{f}"
        );
        assert!(
            f.blocks[at + 1]
                .insts
                .iter()
                .any(|inst| matches!(inst, Inst::ListLoad { .. })),
            "{f}"
        );
    }

    #[test]
    fn a_range_counter_is_never_negative() {
        let f = optimized(
            "fn f(xs: list[int], n: int) -> int:\n    t = 0\n    for i in range(n):\n        \
             t += xs[i]\n    for j in range(2, n):\n        t += xs[j]\n    ret t\n",
            "f",
        );
        let natural = never_negative(&f);
        let indexes = load_indexes(&f);
        assert_eq!(indexes.len(), 2, "{f}");
        for index in indexes {
            assert!(
                matches!(index, Operand::Reg(v) if natural.contains(&v)),
                "{f}"
            );
        }
    }

    #[test]
    fn an_index_that_may_be_negative_is_not() {
        let f = optimized(
            "fn f(xs: list[int], n: int, k: int) -> int:\n    t = xs[k]\n    \
             for i in range(n):\n        j = i - 1\n        t += xs[j]\n    m = 0\n    \
             while m < n:\n        t += xs[m]\n        m += 1000\n    ret t\n",
            "f",
        );
        let natural = never_negative(&f);
        let indexes = load_indexes(&f);
        assert_eq!(indexes.len(), 3, "{f}");
        for index in indexes {
            assert!(
                !matches!(index, Operand::Reg(v) if natural.contains(&v)),
                "{f}"
            );
        }
    }

    fn is_remainder(inst: &Inst) -> bool {
        matches!(inst, Inst::Binary { op: BinOp::Rem, .. })
    }

    /// Returns the terminators of `function` that test bits, as `(mask, then, otherwise)`.
    fn bit_tests(function: &Function) -> Vec<(i64, BlockId, BlockId)> {
        let terms = function.blocks.iter().map(|block| &block.term);
        terms
            .filter_map(|term| match term {
                Terminator::TestBranch {
                    mask,
                    then,
                    otherwise,
                    ..
                } => Some((*mask, *then, *otherwise)),
                _ => None,
            })
            .collect()
    }

    #[test]
    fn a_remainder_by_a_power_of_two_compared_with_zero_tests_bits() {
        let f = optimized(
            "fn f(n: int) -> int:\n    if n % 8 == 0:\n        ret 1\n    \
             if n % -2 != 0:\n        ret 2\n    ret 3\n",
            "f",
        );
        assert_eq!(count(&f, is_remainder), (0, 0), "{f}");
        let tests = bit_tests(&f);
        assert_eq!(tests.len(), 2, "{f}");
        // == 0 goes on when no bit is set, != 0 when one is
        let (mask, then, otherwise) = tests[0];
        assert_eq!(mask, 7, "{f}");
        assert!(
            matches!(f.blocks[otherwise.0].term, Terminator::Return(_)),
            "{f}"
        );
        assert!(
            !matches!(f.blocks[then.0].term, Terminator::Return(_)),
            "{f}"
        );
        let (mask, then, _) = tests[1];
        assert_eq!(mask, 1, "{f}");
        assert!(
            matches!(f.blocks[then.0].term, Terminator::Return(_)),
            "{f}"
        );
    }

    #[test]
    fn other_remainders_stay() {
        let f = optimized(
            "fn f(n: int) -> int:\n    if n % 2 == 1:\n        ret 1\n    \
             if n % 6 == 0:\n        ret 2\n    r = n % 4\n    if r == 0:\n        ret r\n    \
             ret 3\n",
            "f",
        );
        assert_eq!(count(&f, is_remainder), (0, 3), "{f}");
        assert!(bit_tests(&f).is_empty(), "{f}");
    }

    #[test]
    fn a_check_after_something_that_may_fail_stays_in_the_loop() {
        let f = optimized(
            &format!(
                "{POINT}fn f(ps: list[P], i: int, n: int) -> float:\n    t = 0.0\n    \
                 for j in range(n):\n        t += 1.0 / float(j)\n        t += ps[i].x\n    ret t\n"
            ),
            "f",
        );
        assert_eq!(count(&f, is_check), (1, 0), "{f}");
    }

    fn is_binary(inst: &Inst) -> bool {
        matches!(inst, Inst::Binary { .. } | Inst::FloatBinary { .. })
    }

    fn is_mul(inst: &Inst) -> bool {
        matches!(inst, Inst::Binary { op: BinOp::Mul, .. })
    }

    fn has_loop(f: &Function) -> bool {
        !loops(f, &predecessors(f)).is_empty()
    }

    #[test]
    fn constant_arithmetic_folds() {
        let f = optimized(
            "fn f() -> int:\n    a = 3 * 4 + 1\n    b = a * 2 - 9 / 2 + 7 % 4 + 2 ** 3\n    ret b\n",
            "f",
        );
        assert_eq!(count(&f, is_binary), (0, 0), "{f}");
        assert_eq!(f.blocks.len(), 1, "{f}");
        assert_eq!(
            f.blocks[0].term,
            Terminator::Return(vec![Operand::Imm(33)]),
            "{f}"
        );
    }

    #[test]
    fn a_constant_condition_drops_the_way_not_taken() {
        let f = optimized(
            "fn f(x: int) -> int:\n    if 1 > 2:\n        print(\"never\")\n    \
             n = 0\n    while n < 0:\n        print(\"never\")\n    ret x\n",
            "f",
        );
        assert_eq!(f.blocks.len(), 1, "{f}");
        assert!(
            !f.blocks[0]
                .insts
                .iter()
                .any(|inst| matches!(inst, Inst::Call { .. })),
            "{f}"
        );
    }

    #[test]
    fn operations_that_fail_or_give_nan_are_not_folded() {
        for (ret, body) in [
            ("int", "a = 0\n    ret 1 / a"),
            ("int", "a = 0\n    ret 1 % a"),
            (
                "int",
                "a = 0 - 9223372036854775807 - 1\n    ret a / (0 - 1)",
            ),
            ("int", "a = 0 - 1\n    ret 2 ** a"),
            ("float", "a = 0.0\n    ret 1.0 / a"),
            ("float", "a = 1e308 * 10.0\n    ret a - a"),
        ] {
            let f = optimized(&format!("fn f() -> {ret}:\n    {body}\n"), "f");
            assert_eq!(count(&f, is_binary).1, 1, "{body}: {f}");
        }
    }

    #[test]
    fn a_loop_with_no_effect_is_removed() {
        for body in [
            "for i in range(n):\n        y = i * 3 + 7",
            "z = 0\n    for i in range(n):\n        z += i",
            "for i in range(n):\n        for j in range(i, n):\n            y = i * j",
            "i = 10\n    while i > n:\n        i -= 1",
            "i = 0\n    while i <= 100:\n        i += 1",
            "i = 0\n    while n != i:\n        i += 1",
            "for i in range(n):\n        if i % 3 == 0:\n            y = 1",
            // the loop reads the length again every turn, but nothing in it can change it
            "for x in xs:\n        y = x * 2",
        ] {
            let f = optimized(
                &format!("fn f(n: int, xs: list[int]) -> int:\n    {body}\n    ret 5\n"),
                "f",
            );
            assert!(!has_loop(&f), "{body}: {f}");
            assert_eq!(f.blocks.len(), 1, "{body}: {f}");
        }
    }

    #[test]
    fn a_loop_that_may_fail_never_end_or_be_read_stays() {
        for body in [
            // a checked read and a division by a variable can fail
            "for i in range(n):\n        y = xs[i]",
            "for i in range(n):\n        y = 10 / i",
            // these may never end
            "i = 0\n    while i <= n:\n        i += 1",
            "i = 0\n    while n > 0:\n        i += 1",
            "i = 0\n    while i < n:\n        i += 2",
            // what the loop computes is read after it
            "i = 0\n    while i < n:\n        i += 1\n    print(i)",
            "z = 0\n    for i in range(n):\n        z += i\n    print(z)",
            "for i in range(n):\n        print(i)",
        ] {
            let f = optimized(
                &format!("fn f(n: int, xs: list[int]) -> int:\n    {body}\n    ret 5\n"),
                "f",
            );
            assert!(has_loop(&f), "{body}: {f}");
        }
    }

    #[test]
    fn an_invariant_product_leaves_the_loop() {
        let f = optimized(
            "fn f(n: int, a: int, b: int) -> int:\n    s = 0\n    for i in range(n):\n        \
             for j in range(n):\n            s += a * b + i * n + j\n    ret s\n",
            "f",
        );
        // `a * b` leaves both loops and `i * n` the inner one
        assert_eq!(count(&f, is_mul), (1, 1), "{f}");
        let inner = f.blocks.iter().filter(|b| b.loop_depth > 1);
        assert!(
            inner.flat_map(|b| &b.insts).all(|inst| !is_mul(inst)),
            "{f}"
        );
    }

    #[test]
    fn a_repeated_computation_is_done_once() {
        let f = optimized("fn f(a: int, b: int) -> int:\n    ret a * b + b * a\n", "f");
        assert_eq!(count(&f, is_mul), (0, 1), "{f}");
        let f = optimized(
            "fn f(p: int, n: int) -> int:\n    if p * p <= n:\n        ret p * p\n    ret 0\n",
            "f",
        );
        assert_eq!(count(&f, is_mul), (0, 1), "{f}");
        // a write between the two makes them differ
        let f = optimized(
            "fn f(a: int, b: int) -> int:\n    x = a * b\n    a += 1\n    ret x + a * b\n",
            "f",
        );
        assert_eq!(count(&f, is_mul), (0, 2), "{f}");
    }

    #[test]
    fn an_empty_block_that_only_jumps_is_skipped() {
        let f = optimized(
            "fn f(n: int, xs: list[int]) -> int:\n    s = 0\n    if n > 0:\n        \
             if n > 1:\n            s = xs[0]\n    ret s\n",
            "f",
        );
        for block in &f.blocks {
            assert!(
                !(block.insts.is_empty() && matches!(block.term, Terminator::Jump(_))),
                "{f}"
            );
        }
    }

    fn is_checked_read(inst: &Inst) -> bool {
        matches!(inst, Inst::ListLoad { .. })
    }

    fn is_unchecked_read(inst: &Inst) -> bool {
        matches!(inst, Inst::ListGet { .. } | Inst::DataGet { .. })
    }

    #[test]
    fn an_index_a_loop_over_the_length_proves_is_not_checked() {
        for body in [
            "for i in range(xs.len()):\n        s += xs[i]",
            "n = xs.len()\n    for i in range(n):\n        s += xs[i] * 2",
            "n = xs.len()\n    i = 0\n    while i < n:\n        s += xs[i]\n        i += 1",
        ] {
            let f = optimized(
                &format!("fn f(xs: list[int]) -> int:\n    s = 0\n    {body}\n    ret s\n"),
                "f",
            );
            let all = |pick: fn(&Inst) -> bool| {
                let (inside, outside) = count(&f, pick);
                inside + outside
            };
            assert_eq!(all(is_checked_read), 0, "{body}: {f}");
            assert_eq!(all(is_unchecked_read), 1, "{body}: {f}");
        }
    }

    #[test]
    fn a_loop_whose_bound_may_pass_the_length_runs_unchecked_only_when_it_does_not() {
        let f = optimized(
            "fn f(xs: list[int], ys: list[int], n: int) -> int:\n    s = 0\n    \
             for i in range(n):\n        s += xs[i] * ys[i]\n    ret s\n",
            "f",
        );
        // the checked loop stays for a bound past either length, beside an unchecked copy
        assert_eq!(count(&f, is_checked_read).0, 2, "{f}");
        assert_eq!(count(&f, is_unchecked_read).0, 2, "{f}");
        // a length read before the list shrinks is only a bound, so it is compared too
        let f = optimized(
            "fn f(xs: list[int]) -> int:\n    s = 0\n    n = xs.len()\n    xs.pop()\n    \
             for i in range(n):\n        s += xs[i]\n    ret s\n",
            "f",
        );
        assert_eq!(count(&f, is_checked_read).0, 1, "{f}");
        assert_eq!(count(&f, is_unchecked_read).0, 1, "{f}");
    }

    #[test]
    fn an_index_the_loop_cannot_prove_stays_checked() {
        for body in [
            // the index is not the counter
            "for i in range(xs.len()):\n        s += xs[i - 1]",
            "for i in range(xs.len()):\n        i = 5\n        s += xs[i]",
            // the list may shrink or change
            "for i in range(xs.len()):\n        s += xs[i]\n        xs.pop()",
            // the read is not on every turn, and there is no length to prove it by
            "for i in range(n):\n        if i > 2:\n            s += xs[i]",
        ] {
            let f = optimized(
                &format!("fn f(xs: list[int], n: int) -> int:\n    s = 0\n    {body}\n    ret s\n"),
                "f",
            );
            assert!(count(&f, is_checked_read).0 >= 1, "{body}: {f}");
            assert_eq!(count(&f, is_unchecked_read).0, 0, "{body}: {f}");
        }
    }

    fn is_register_copy(inst: &Inst) -> bool {
        matches!(
            inst,
            Inst::Copy {
                src: Operand::Reg(_),
                ..
            }
        )
    }

    #[test]
    fn a_for_loop_counts_in_its_variable_alone() {
        for body in [
            "for i in range(n):\n        s += i * i",
            "for i in range(n):\n        if i % 3 == 0:\n            cont\n        s += i",
            "for i in range(xs.len()):\n        s += xs[i]",
        ] {
            let f = optimized(
                &format!("fn f(xs: list[int], n: int) -> int:\n    s = 0\n    {body}\n    ret s\n"),
                "f",
            );
            assert_eq!(count(&f, is_register_copy).0, 0, "{body}: {f}");
        }
    }

    #[test]
    fn a_loop_variable_assigned_in_the_loop_keeps_its_copy() {
        let f = optimized(
            "fn f(n: int) -> int:\n    s = 0\n    for i in range(n):\n        i += 2\n        \
             s += i\n    ret s\n",
            "f",
        );
        assert_eq!(count(&f, is_register_copy).0, 1, "{f}");
    }

    #[test]
    fn a_leading_assert_proves_the_reads_that_follow() {
        for (assertion, body) in [
            (
                "assert a.len() == b.len()",
                "for i in range(a.len()):\n        s += a[i] * b[i]",
            ),
            (
                "assert a.len() == b.len(), \"lengths differ\"",
                "for i in range(a.len()):\n        s += a[i] * b[i]",
            ),
            (
                "assert n <= a.len()",
                "for i in range(n):\n        s += a[i]",
            ),
            (
                "assert b.len() >= a.len()",
                "for i in range(a.len()):\n        s += b[i]",
            ),
        ] {
            let f = optimized(
                &format!(
                    "fn f(a: list[int], b: list[int], n: int) -> int:\n    {assertion}\n    \
                     s = 0\n    {body}\n    ret s\n"
                ),
                "f",
            );
            assert_eq!(count(&f, is_checked_read).0, 0, "{assertion}: {f}");
        }
    }

    #[test]
    fn an_assert_the_facts_prove_is_removed() {
        for (params, body) in [
            (
                "n: int",
                "for i in range(n):\n        assert i < n\n        s += i",
            ),
            ("n: int", "if n > 3:\n        assert n >= 0\n        s = n"),
            (
                "x: float",
                "assert x >= 0.0\n    if math.sqrt(x) > 1.0:\n        s = 1",
            ),
        ] {
            let f = optimized(
                &format!("use math\nfn f({params}) -> int:\n    s = 0\n    {body}\n    ret s\n"),
                "f",
            );
            let text = f.to_string();
            // only the float's assert is not proven, since nothing is known about `x`
            let kept = text.contains(crate::stdlib::ASSERTION_FAILED);
            assert_eq!(kept, params.starts_with('x'), "{body}: {text}");
            assert!(!text.contains("math domain error"), "{body}: {text}");
        }
    }

    #[test]
    fn a_byte_read_below_the_length_is_not_checked_even_across_calls() {
        for body in [
            "j = 0\n    while j < n:\n        s += b[j]\n        j += 1",
            // a call in the loop forgets lists' lengths, never a string's or bytes'
            "j = 0\n    while j < n:\n        s += b[j]\n        print(s)\n        j += 1",
            "for j in range(n):\n        s += t.bytes()[0] + b[j]\n        g(s)",
        ] {
            let f = optimized(
                &format!(
                    "fn g(x: int):\n    print(x)\nfn f(b: bytes, t: str) -> int:\n    \
                     n = b.len()\n    s = 0\n    {body}\n    ret s\n"
                ),
                "f",
            );
            let text = f.to_string();
            let range = crate::stdlib::BYTES_INDEX_RANGE;
            let checks = text.matches(&range[..16]).count();
            // `t.bytes()[0]` is the one read nothing proves
            let expected = body.contains("t.bytes") as usize;
            assert_eq!(checks, expected, "{body}: {text}");
        }
    }

    #[test]
    fn a_function_returning_a_position_within_its_bytes_says_so_to_its_callers() {
        let f = optimized(
            "fn skip(b: bytes, i: int) -> int:\n    j = i\n    while j < b.len() and b[j] == 32:\n        \
             j += 1\n    ret j\n\
             fn f(b: bytes) -> int:\n    i = skip(b, 0)\n    s = 0\n    while i < b.len():\n        \
             s += b[i]\n        i = skip(b, i + 1)\n        i = skip(b, i)\n    ret s\n",
            "f",
        );
        let text = f.to_string();
        let range = crate::stdlib::BYTES_INDEX_RANGE;
        assert!(!text.contains(&range[..16]), "{text}");
    }

    /// Parses, checks, lowers, and optimizes `source` as [`optimized_with`] does, returning
    /// every function by label, `main` as `main`.
    fn optimized_program(source: &str, options: Options) -> HashMap<String, Function> {
        let module = parse_program(source).unwrap();
        let analysis = TypeChecker::new().analyze(&module);
        assert!(
            analysis.diagnostics.is_empty(),
            "{:?}",
            analysis.diagnostics
        );
        let mut program = lower(&module, &analysis).unwrap();
        optimize_with(&mut program, options);
        program
            .functions
            .into_iter()
            .map(|f| (f.name.clone().unwrap_or_else(|| "main".to_string()), f))
            .collect()
    }

    /// Returns the labels of the stone functions `function` calls.
    fn called(function: &Function) -> Vec<String> {
        function
            .blocks
            .iter()
            .flat_map(|block| &block.insts)
            .filter_map(|inst| match inst {
                Inst::Call {
                    callee: Callee::User(label),
                    ..
                } => Some(label.clone()),
                _ => None,
            })
            .collect()
    }

    /// A function that checks its index, and prints, so that it is not inlined.
    const GET: &str = "fn get(xs: list[int], i: int) -> int:\n    assert i >= 0\n    \
                       assert i < xs.len()\n    x = xs[i]\n    print(x)\n    ret x\n";

    #[test]
    fn a_call_that_proves_the_preconditions_calls_the_copy_without_checks() {
        let source = format!(
            "{GET}fn total(xs: list[int]) -> int:\n    s = 0\n    \
             for i in range(xs.len()):\n        s += get(xs, i)\n    ret s\n\
             print(total([1, 2, 3]))\n"
        );
        let functions = optimized_program(&source, Options::default());
        assert_eq!(called(&functions["total"]), ["get..0proven"]);
        let copy = functions["get..0proven"].to_string();
        assert!(!copy.contains(crate::stdlib::ASSERTION_FAILED), "{copy}");
        assert!(!copy.contains("never_"), "{copy}");
        // its index is proven by what the callers proved, and nothing else calls the original
        assert_eq!(
            count(&functions["get..0proven"], is_checked_read).1,
            0,
            "{copy}"
        );
        assert!(!functions.contains_key("get"));
    }

    #[test]
    fn a_call_that_cannot_prove_the_preconditions_keeps_the_checks() {
        let source = format!(
            "{GET}fn pick(xs: list[int], i: int) -> int:\n    ret get(xs, i)\n\
             print(pick([1, 2, 3], 1))\n"
        );
        let functions = optimized_program(&source, Options::default());
        assert_eq!(called(&functions["pick"]), ["get"]);
        assert!(!functions.contains_key("get..0proven"));
        assert!(
            functions["get"]
                .to_string()
                .contains(crate::stdlib::ASSERTION_FAILED)
        );
    }

    #[test]
    fn a_recursive_call_its_own_test_proves_calls_the_copy() {
        let source = "fn sum_from(xs: list[int], i: int) -> int:\n    assert i >= 0\n    \
                      assert i <= xs.len()\n    if i >= xs.len():\n        ret 0\n    \
                      ret xs[i] + sum_from(xs, i + 1)\n\
                      fn start(xs: list[int], i: int) -> int:\n    ret sum_from(xs, i)\n\
                      print(start([1, 2, 3], 0))\n";
        let functions = optimized_program(source, Options::default());
        assert_eq!(called(&functions["start"]), ["sum_from"]);
        assert_eq!(called(&functions["sum_from"]), ["sum_from..0proven"]);
        assert_eq!(
            called(&functions["sum_from..0proven"]),
            ["sum_from..0proven"]
        );
    }

    #[test]
    fn verifying_keeps_each_precondition_the_callers_proved_as_a_compiler_bug() {
        let source = format!(
            "{GET}fn total(xs: list[int]) -> int:\n    s = 0\n    \
             for i in range(xs.len()):\n        s += get(xs, i)\n    ret s\n\
             print(total([1, 2, 3]))\n"
        );
        let functions = optimized_program(&source, Options { verify: true });
        let copy = functions["get..0proven"].to_string();
        assert!(
            copy.contains("compiler bug: callers removed a check that fails"),
            "{copy}"
        );
    }

    #[test]
    fn what_a_function_returns_is_known_to_its_callers() {
        let source = "fn find(xs: list[int], x: int) -> int:\n    i = 0\n    \
                      while i < xs.len():\n        if xs[i] == x:\n            ret i\n        \
                      i += 1\n    print(i)\n    ret i\n\
                      fn show(xs: list[int]) -> int:\n    j = find(xs, 3)\n    \
                      if j < xs.len():\n        ret xs[j]\n    ret -1\n\
                      print(show([1, 3]))\n";
        let functions = optimized_program(source, Options::default());
        let show = &functions["show"];
        assert_eq!(count(show, is_checked_read), (0, 0), "{show}");
    }

    #[test]
    fn an_assert_before_ret_is_known_to_callers() {
        let source = "fn half(n: int) -> int:\n    m = n / 2\n    print(m)\n    \
                      assert m >= 0\n    ret m\n\
                      fn show(xs: list[int], n: int) -> int:\n    k = half(n)\n    \
                      if k < xs.len():\n        ret xs[k]\n    ret -1\n\
                      print(show([1, 3], 2))\n";
        let functions = optimized_program(source, Options::default());
        let show = &functions["show"];
        assert_eq!(count(show, is_checked_read), (0, 0), "{show}");
    }

    fn is_count(inst: &Inst) -> bool {
        matches!(inst, Inst::Retain { .. } | Inst::Release { .. })
    }

    #[test]
    fn a_loop_over_strings_it_only_reads_counts_nothing() {
        let source = "fn longest(words: list[str]) -> int:\n    best = 0\n    for w in words:\n        \
                      if w.len() > best:\n            best = w.len()\n    ret best\n\
                      fn total(xs: list[list[int]]) -> int:\n    t = 0\n    \
                      for i in range(xs.len()):\n        row = xs[i]\n        t += row.len() + row[0]\n    \
                      ret t\n";
        for name in ["longest", "total"] {
            let f = optimized(source, name);
            assert_eq!(count(&f, is_count), (0, 0), "{f}");
        }
    }

    #[test]
    fn an_element_held_while_anything_could_free_it_keeps_its_count() {
        // a call, a change of the list, and the end of the list it came from
        let source = "fn show(words: list[str]) -> int:\n    t = 0\n    for w in words:\n        \
                      print(w)\n        t += w.len()\n    ret t\n\
                      fn swap(words: list[str]) -> int:\n    w = words[0]\n    words[0] = \"b\"\n    \
                      ret w.len() + words.len()\n\
                      fn fresh(n: int) -> int:\n    w = [str(n)][0]\n    ret w.len()\n";
        for name in ["show", "swap", "fresh"] {
            let f = optimized(source, name);
            let (inside, outside) = count(&f, |inst| matches!(inst, Inst::Retain { .. }));
            assert!(inside + outside > 0, "{f}");
        }
    }

    #[test]
    fn a_parameter_the_function_lets_go_of_keeps_its_counts() {
        // `xs` is changed, so the caller gives it a reference that the function releases
        let source = "fn f(xs: list[int]) -> int:\n    xs.append(1)\n    t = 0\n    for x in xs:\n        \
                      t += x\n    ret t\n";
        let f = optimized(source, "f");
        let releases = count(&f, |inst| matches!(inst, Inst::Release { .. }));
        assert!(releases.0 + releases.1 > 0, "{f}");
    }

    const TREE: &str = "enum tree:\n    leaf(int)\n    node(tree, tree)\n\
                        fn depth(t: tree) -> int:\n    match t:\n        case tree.leaf(n):\n            \
                        ret 1\n        case tree.node(l, r):\n            ret 1 + depth(l)\n";

    fn is_stack_enum(inst: &Inst) -> bool {
        matches!(inst, Inst::StackEnum { .. })
    }

    fn is_enum_new(inst: &Inst) -> bool {
        matches!(
            inst,
            Inst::Call {
                callee: Callee::Runtime("stone.enum_new"),
                ..
            }
        )
    }

    #[test]
    fn a_value_made_and_matched_in_a_loop_lives_on_the_stack() {
        let source = format!(
            "{TREE}fn pairs(n: int) -> int:\n    t = 0\n    for i in range(n):\n        \
             x = tree.node(tree.leaf(i), tree.leaf(i + 1))\n        match x:\n            \
             case tree.node(l, r):\n                t += 1\n            case tree.leaf(v):\n                \
             t += v\n    ret t\n"
        );
        let f = optimized(&source, "pairs");
        // the leaves are stored in the node, so only the node moves
        assert_eq!(count(&f, is_stack_enum), (1, 0), "{f}");
        assert_eq!(count(&f, is_enum_new), (2, 0), "{f}");
    }

    #[test]
    fn a_value_that_leaves_the_function_stays_on_the_heap() {
        let source = format!(
            "{TREE}fn make(i: int) -> tree:\n    ret tree.leaf(i)\n\
             fn store(n: int) -> int:\n    xs = [tree.leaf(0)]\n    for i in range(n):\n        \
             xs.append(tree.leaf(i))\n    ret xs.len()\n\
             fn give(n: int) -> int:\n    t = 0\n    for i in range(n):\n        \
             t += depth(tree.leaf(i))\n    ret t\n"
        );
        for name in ["make", "store", "give"] {
            let f = optimized(&source, name);
            assert_eq!(count(&f, is_stack_enum), (0, 0), "{f}");
        }
    }

    #[test]
    fn a_value_still_needed_when_it_is_made_again_stays_on_the_heap() {
        // each turn's value is read in the next turn, while the next is made
        let source = format!(
            "{TREE}fn chain(n: int) -> int:\n    prev = tree.leaf(0)\n    t = 0\n    \
             for i in range(n):\n        x = tree.leaf(i)\n        match prev:\n            \
             case tree.leaf(v):\n                t += v\n            case tree.node(l, r):\n                \
             t += 1\n        prev = x\n    ret t\n"
        );
        let f = optimized(&source, "chain");
        assert_eq!(count(&f, is_enum_new).0, 1, "{f}");
        // the first, made before the loop, is gone before the loop makes another
        assert_eq!(count(&f, is_stack_enum), (0, 1), "{f}");
    }

    const BUILD: &str = "enum tree:\n    leaf\n    node(tree, tree)\n\
                         fn make(d: int) -> tree:\n    if d == 0:\n        \
                         ret tree.node(tree.leaf, tree.leaf)\n    \
                         ret tree.node(make(d - 1), make(d - 1))\n\
                         fn check(t: tree) -> int:\n    match t:\n        case tree.leaf:\n            \
                         ret 0\n        case tree.node(l, r):\n            \
                         ret 1 + check(l) + check(r)\n";

    fn calls_runtime(label: &'static str) -> impl Fn(&Inst) -> bool {
        move |inst| matches!(inst, Inst::Call { callee: Callee::Runtime(found), .. } if *found == label)
    }

    fn total(counts: (usize, usize)) -> usize {
        counts.0 + counts.1
    }

    #[test]
    fn a_tree_made_for_one_statement_is_made_in_a_region() {
        let source = format!(
            "{BUILD}fn total(n: int) -> int:\n    t = 0\n    for i in range(n):\n        \
             t += check(make(4))\n    ret t\n"
        );
        let program = optimized_program(&source, Options::default());
        let f = &program["total"];
        assert_eq!(called(f), ["make..0region", "check"], "{f}");
        assert_eq!(count(f, calls_runtime("stone.region_begin")), (1, 0), "{f}");
        assert_eq!(count(f, calls_runtime("stone.region_end")), (1, 0), "{f}");
        assert_eq!(
            total(count(f, |inst| matches!(inst, Inst::Release { .. }))),
            0
        );
        // the copy makes its values in the region and counts none of them
        let copy = &program["make..0region"];
        assert!(called(copy).iter().all(|label| label == "make..0region"));
        assert_eq!(total(count(copy, calls_runtime("stone.region_enum"))), 2);
        assert_eq!(total(count(copy, is_enum_new)), 0);
        let counting = |inst: &Inst| matches!(inst, Inst::Retain { .. } | Inst::Release { .. });
        assert_eq!(total(count(copy, counting)), 0, "{copy}");
        // nothing calls the original any more
        assert!(!program.contains_key("make"));
    }

    #[test]
    fn a_tree_that_outlives_its_statement_stays_on_the_heap() {
        let cases = [
            // the list keeps it
            "fn keep(n: int) -> int:\n    xs = [make(1)]\n    xs.append(make(n))\n    \
             ret xs.len()\n",
            // what it returns is part of its argument
            "fn first(t: tree) -> tree:\n    match t:\n        case tree.leaf:\n            \
             ret t\n        case tree.node(l, _r):\n            ret l\n\
             fn keep(n: int) -> int:\n    ret check(first(make(n)))\n",
            // the tree it builds holds its argument
            "fn grow(t: tree, d: int) -> tree:\n    if d == 0:\n        ret t\n    \
             ret tree.node(grow(t, d - 1), tree.leaf)\n\
             fn keep(n: int) -> int:\n    ret check(grow(make(1), n))\n",
            // it lets go of a tree it made, which would stay in the region
            "fn waste(d: int) -> tree:\n    _a = make(d)\n    ret make(d)\n\
             fn keep(n: int) -> int:\n    ret check(waste(n))\n",
        ];
        for case in cases {
            let program = optimized_program(&format!("{BUILD}{case}"), Options::default());
            let f = &program["keep"];
            assert_eq!(
                total(count(f, calls_runtime("stone.region_begin"))),
                0,
                "{f}"
            );
        }
    }

    /// A sieve's list, which holds only 0 and 1 and never leaves `count`.
    const SIEVE: &str = "fn count(n: int) -> int:\n    flags = []\n    for i in range(n):\n        \
                         flags.append(1)\n    flags[0] = 0\n    p = 2\n    while p * p < n:\n        \
                         if flags[p] == 1:\n            m = p * p\n            while m < n:\n                \
                         flags[m] = 0\n                m += p\n        p += 1\n    total = 0\n    \
                         for i in range(n):\n        total += flags[i]\n    ret total\n";

    /// Returns whether `inst` reads or writes the slots of a list, rather than its bytes.
    fn reads_slots(inst: &Inst) -> bool {
        matches!(
            inst,
            Inst::ListLoad { .. }
                | Inst::ListStore { .. }
                | Inst::ListGet { .. }
                | Inst::ListSet { .. }
                | Inst::ListUnique { .. }
                | Inst::DataGet { bytes: false, .. }
                | Inst::DataSet { bytes: false, .. }
                | Inst::IntSum { bytes: false, .. }
        )
    }

    #[test]
    fn a_list_of_zeros_and_ones_keeps_a_byte_for_each() {
        let f = optimized(SIEVE, "count");
        assert_eq!(
            total(count(&f, calls_runtime("stone.byte_list_new"))),
            1,
            "{f}"
        );
        assert_eq!(total(count(&f, calls_runtime("stone.list_new"))), 0, "{f}");
        assert_eq!(
            total(count(&f, calls_runtime("stone.byte_list_append"))),
            1,
            "{f}"
        );
        assert_eq!(
            total(count(&f, calls_runtime("stone.byte_list_reserve"))),
            1,
            "{f}"
        );
        assert_eq!(total(count(&f, reads_slots)), 0, "{f}");
        let bytes = |inst: &Inst| matches!(inst, Inst::DataGet { bytes: true, .. });
        assert!(total(count(&f, bytes)) >= 2, "{f}");
        let stores = |inst: &Inst| matches!(inst, Inst::DataSet { bytes: true, .. });
        assert!(total(count(&f, stores)) >= 2, "{f}");
        let sums = |inst: &Inst| matches!(inst, Inst::IntSum { bytes: true, .. });
        assert_eq!(total(count(&f, sums)), 1, "{f}");
    }

    #[test]
    fn bools_and_values_the_facts_bound_fit_in_a_byte() {
        let cases = [
            "fn keep(n: int) -> int:\n    xs = []\n    for i in range(n):\n        \
             xs.append(i < 5)\n    xs[0] = false\n    t = 0\n    for i in range(n):\n        \
             if xs[i]:\n            t += 1\n    ret t\n",
            // a `for` loop holds it too, but nothing makes it unique
            "fn keep(n: int) -> int:\n    xs = [1, 0, 1]\n    t = 0\n    for x in xs:\n        \
             t += x\n    ret t + n\n",
            "fn keep(n: int) -> int:\n    xs = [0, 1, 255]\n    for i in range(200):\n        \
             xs.append(i % 7)\n    xs[1] = n & 255\n    ret xs[n] + xs.len()\n",
        ];
        for case in cases {
            let f = optimized(case, "keep");
            assert_eq!(
                total(count(&f, calls_runtime("stone.byte_list_new"))),
                1,
                "{f}"
            );
            assert_eq!(total(count(&f, reads_slots)), 0, "{f}");
        }
    }

    #[test]
    fn a_list_that_may_hold_more_than_a_byte_keeps_its_slots() {
        let cases = [
            // a value past a byte
            "fn keep(n: int) -> int:\n    xs = []\n    for i in range(n):\n        \
             xs.append(1)\n    xs[0] = 256\n    ret xs[n]\n",
            // a negative one
            "fn keep(n: int) -> int:\n    xs = [0, 1]\n    xs.append(-1)\n    ret xs[n]\n",
            // one the facts bound, but past a byte
            "fn keep(n: int) -> int:\n    xs = [0, 1]\n    for i in range(n):\n        \
             xs.append(i % 300)\n    ret xs[1]\n",
            // one the facts know nothing of
            "fn keep(n: int) -> int:\n    xs = [0, 1]\n    xs.append(n)\n    ret xs[1]\n",
            // it leaves the function
            "fn keep(n: int) -> list[int]:\n    xs = [0, 1]\n    xs.append(1)\n    ret xs\n",
            // it is printed
            "fn keep(n: int) -> int:\n    xs = [0, 1]\n    print(xs)\n    ret n\n",
            // a function reads it
            "fn sum(xs: list[int]) -> int:\n    ret xs[0]\n\
             fn keep(n: int) -> int:\n    xs = [0, 1]\n    ret sum(xs) + n\n",
            // a method that only knows slots changes it
            "fn keep(n: int) -> int:\n    xs = [0, 1]\n    xs.insert(0, 1)\n    ret xs[n]\n",
            // another variable shares it
            "fn keep(n: int) -> int:\n    xs = [0, 1]\n    ys = xs\n    ys.append(1)\n    \
             ret xs[n] + ys[n]\n",
            // its elements are floats
            "fn keep(n: int) -> float:\n    xs = [0.0, 1.0]\n    ret xs[n]\n",
        ];
        for case in cases {
            let program = optimized_program(case, Options::default());
            let f = &program["keep"];
            assert_eq!(
                total(count(f, calls_runtime("stone.byte_list_new"))),
                0,
                "{f}"
            );
        }
    }

    #[test]
    fn a_build_that_verifies_facts_checks_each_byte_it_was_told_fits() {
        let source = "fn keep(n: int) -> int:\n    xs = [0, 1]\n    for i in range(200):\n        \
                      xs.append(i % 7)\n    ret xs[n]\n";
        let f = optimized_with(source, "keep", Options { verify: true });
        assert_eq!(
            total(count(&f, calls_runtime("stone.byte_list_new"))),
            1,
            "{f}"
        );
        // the check before the append, which the build then turns into compares
        assert!(f.to_string().contains("bytes"), "{f}");
    }
}
