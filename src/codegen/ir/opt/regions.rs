//! Regions: the values a call makes for a statement, freed all at once when it ends. In
//!
//! ```text
//! enum Tree:
//!     Leaf
//!     Node(Tree, Tree)
//!
//! for i in range(n):
//!     total += check(make(depth))
//! ```
//!
//! `make` builds a whole tree that `check` only reads, and the tree is gone at the end of the
//! statement. Freeing it node by node takes as long as making it. Instead, the statement can run
//! in a region: `make..0region`, a copy of `make` (see [`region_label`]), takes each node from the
//! running region by moving a pointer along (`stone.region_enum`), and the statement's end gives
//! back everything the region took (`stone.region_end`), however many nodes that was.
//!
//! Two summaries of the program's functions say where that is safe.
//!
//! - A builder makes every counted value its result reaches itself, so none of them is held by
//!   anything outside the call: it only does arithmetic, makes enum values (`stone.enum_new`)
//!   whose slots hold enum values or nothing counted, reads and fills them, takes the values of
//!   variants that hold nothing ([`Inst::VariantStatic`], which live as long as the program), and
//!   calls builders. It uses its parameters only as numbers, never as values it holds or returns,
//!   so whatever the caller passes stays out of what it makes. And it lets go of nothing but
//!   null, so the region holds exactly what the result reaches, never a value that would have
//!   been freed along the way.
//! - A parameter is borrowed when the function lets nothing it reaches outlive the call: the
//!   parameter, its copies, and the values read from their slots are only read, copied, counted,
//!   compared, and passed where another function borrows them, and never stored or passed
//!   anywhere else. It may return one of them only if nothing ever retains it, so it is a number
//!   read from a slot, since returning a counted value it borrowed would need a reference of its
//!   own.
//!
//! A call of a builder moves to the builder's copy, between `stone.region_begin`, which marks
//! where the region starts, and `stone.region_end`, which gives back what the region took since
//! the mark, in place of the release of the result, when every way on from the call only passes
//! the result where it is borrowed and reads it, and then releases it or stops the program,
//! without returning or coming back to the call's block, as `match make(4):` does once `top` is
//! inlined. No value read from the result is live after a release, and no block the region
//! covers is entered from outside it, so nothing that points into the region outlives it, and
//! each way through it ends it once. Regions where one starts inside the other are left out,
//! since each end gives back everything made after its own mark; calls in a region may run
//! regions of their own, which nest.
//!
//! A value in a region has the count [`IMMORTAL`](crate::codegen::context::IMMORTAL), as a
//! string literal does, so releasing it never frees it, and the copies count nothing: every value
//! a builder holds is in the region or lives as long as the program.

use super::super::{
    Block, Callee, Function, Inst, Operand, Program, RcKind, Terminator, VReg, region_label,
};
use crate::codegen::ir::liveness::{Set, block_liveness};
use std::collections::{HashMap, HashSet};

/// Moves every call whose result lives only through the statements around it into a region, as
/// the module says, adding the copies of the builders it calls. Returns the labels of the
/// functions whose calls moved, which may be called no more.
///
/// For example, `v16 = call make(v2)`, `v17 = call check(v16)`, and `release_enum v16` become
/// `v22 = call stone.region_begin()`, `v16 = call make..0region(v2)`, `v17 = call check(v16)`,
/// and `call stone.region_end(v22)`.
pub(super) fn place(program: &mut Program) -> HashSet<String> {
    let builders = builders(program);
    if builders.is_empty() {
        return HashSet::new();
    }
    let borrowed = borrowed(program);
    let mut moved = HashSet::new();
    for function in &mut program.functions {
        moved.extend(enter_regions(function, &builders, &borrowed));
    }
    // each builder a moved call reaches gets its copy
    let index: HashMap<String, usize> = program
        .functions
        .iter()
        .enumerate()
        .filter_map(|(i, function)| Some((function.name.clone()?, i)))
        .collect();
    // sorted, so the copies come in the same order every build and the assembly is the same
    let mut pending: Vec<String> = moved.iter().cloned().collect();
    pending.sort_unstable_by(|a, b| b.cmp(a));
    let mut copied = HashSet::new();
    while let Some(label) = pending.pop() {
        if !copied.insert(label.clone()) {
            continue;
        }
        let copy = region_copy(&program.functions[index[&label]]);
        pending.extend(user_calls(&copy).into_iter().map(|callee| {
            callee
                .strip_suffix(&region_label(""))
                .unwrap_or(&callee)
                .to_string()
        }));
        program.functions.push(copy);
    }
    moved
}

/// Returns the labels of `function`'s calls of stone functions.
fn user_calls(function: &Function) -> Vec<String> {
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

/// Returns the labels of the program's builders (see the module) whose result can hold a value
/// they made: those that make one or call a builder that does.
fn builders(program: &Program) -> HashSet<String> {
    let candidates: HashMap<&str, &Function> = program
        .functions
        .iter()
        .filter(|function| !function.helper)
        .filter_map(|function| Some((function.name.as_deref()?, function)))
        .collect();
    // every candidate builds until it is shown not to, so calls around a cycle can build
    let mut builds: HashSet<&str> = candidates.keys().copied().collect();
    loop {
        let kept: HashSet<&str> = builds
            .iter()
            .copied()
            .filter(|name| builds_values(candidates[name], &builds))
            .collect();
        if kept.len() == builds.len() {
            break;
        }
        builds = kept;
    }
    // of those, the ones whose results can hold something made, again around cycles
    let mut makes: HashSet<&str> = builds
        .iter()
        .copied()
        .filter(|name| makes_directly(candidates[name]))
        .collect();
    loop {
        let before = makes.len();
        for name in &builds {
            if user_calls(candidates[name])
                .iter()
                .any(|callee| makes.contains(callee.as_str()))
            {
                makes.insert(name);
            }
        }
        if makes.len() == before {
            break;
        }
    }
    makes.into_iter().map(str::to_string).collect()
}

/// Returns whether `function` makes an enum value itself.
fn makes_directly(function: &Function) -> bool {
    function
        .blocks
        .iter()
        .flat_map(|block| &block.insts)
        .any(|inst| new_enum(inst).is_some())
}

/// Returns the vreg and the slot kinds of `inst` if it is a call of `stone.enum_new`.
fn new_enum(inst: &Inst) -> Option<(VReg, i64)> {
    match inst {
        Inst::Call {
            dsts,
            callee: Callee::Runtime("stone.enum_new"),
            args,
        } => match (dsts.as_slice(), args.as_slice()) {
            ([dst], [_, Operand::Imm(kinds), Operand::Imm(_)]) => Some((*dst, *kinds)),
            _ => None,
        },
        _ => None,
    }
}

/// Returns whether `function` does only what a builder may (see the module), if each of
/// `builds` is a builder.
fn builds_values(function: &Function, builds: &HashSet<&str>) -> bool {
    // the parameters and their copies, which are only numbers here
    let mut numbers: HashSet<VReg> = function.params.iter().copied().collect();
    let copies = |numbers: &mut HashSet<VReg>| {
        let mut changed = false;
        for inst in function.blocks.iter().flat_map(|block| &block.insts) {
            if let Inst::Copy {
                dst,
                src: Operand::Reg(src),
            } = inst
                && numbers.contains(src)
            {
                changed |= numbers.insert(*dst);
            }
        }
        changed
    };
    while copies(&mut numbers) {}
    let number = |operand: &Operand| matches!(operand, Operand::Reg(reg) if numbers.contains(reg));
    // the slot kinds of each value the function makes, which only that call writes
    let mut made: HashMap<VReg, i64> = HashMap::new();
    let mut written: HashMap<VReg, usize> = HashMap::new();
    for inst in function.blocks.iter().flat_map(|block| &block.insts) {
        for def in inst.defs() {
            *written.entry(def).or_default() += 1;
        }
        if let Some((dst, kinds)) = new_enum(inst) {
            made.insert(dst, kinds);
        }
    }
    for block in &function.blocks {
        for inst in &block.insts {
            let allowed = match inst {
                Inst::Copy { .. }
                | Inst::Binary { .. }
                | Inst::FloatBinary { .. }
                | Inst::Neg { .. }
                | Inst::FloatNeg { .. }
                | Inst::FloatAbs { .. }
                | Inst::FloatSqrt { .. }
                | Inst::Not { .. }
                | Inst::BitCount { .. }
                | Inst::Compare { .. }
                | Inst::IntToFloat { .. }
                | Inst::FloatToInt { .. }
                | Inst::DepthCheck
                | Inst::Never { .. } => true,
                Inst::VariantStatic { .. } => true,
                Inst::EnumTag { value, .. } | Inst::FieldGet { value, .. } => !number(value),
                Inst::Retain { src } => !number(src),
                // letting go of a value would leave it in the region
                Inst::Release { src, .. } => matches!(src, Operand::Imm(_)),
                Inst::FieldInit { value, slot, src } => match value {
                    Operand::Reg(target) if written.get(target) == Some(&1) => {
                        match made.get(target) {
                            // a slot holds a number or an enum value
                            Some(kinds) => {
                                let kind = (kinds >> (2 * slot)) & 3;
                                if number(src) { kind == 0 } else { true }
                            }
                            None => false,
                        }
                    }
                    _ => false,
                },
                Inst::Call {
                    callee: Callee::Runtime("stone.enum_new"),
                    args,
                    ..
                } => match args.as_slice() {
                    [_, Operand::Imm(kinds), Operand::Imm(_)] => {
                        // each slot holds an enum value or nothing counted
                        (0..32).all(|slot| matches!((kinds >> (2 * slot)) & 3, 0 | 3))
                            && new_enum(inst).is_some()
                    }
                    _ => false,
                },
                Inst::Call {
                    callee: Callee::User(label),
                    ..
                } => builds.contains(label.as_str()),
                _ => false,
            };
            if !allowed {
                return false;
            }
        }
        if let Terminator::Return(values) = &block.term
            && values.iter().any(number)
        {
            return false;
        }
    }
    true
}

/// Returns, for each stone function, which of its parameters it borrows (see the module).
fn borrowed(program: &Program) -> HashMap<String, Vec<bool>> {
    let mut borrows: HashMap<String, Vec<bool>> = program
        .functions
        .iter()
        .filter_map(|function| Some((function.name.clone()?, vec![true; function.params.len()])))
        .collect();
    // every parameter is borrowed until it is shown not to be, so calls around a cycle can
    // borrow
    loop {
        let mut changed = false;
        for function in &program.functions {
            let Some(name) = &function.name else {
                continue;
            };
            for (i, param) in function.params.iter().enumerate() {
                if borrows[name][i] && !kept_within(function, *param, &borrows) {
                    borrows.get_mut(name).unwrap()[i] = false;
                    changed = true;
                }
            }
        }
        if !changed {
            break;
        }
    }
    borrows
}

/// Returns the vregs that can hold `root` or a value it reaches: `root`, and the vregs that copy
/// one of those or read one of their slots, anywhere in `insts`.
fn reach<'a>(root: VReg, insts: impl Iterator<Item = &'a Inst> + Clone) -> HashSet<VReg> {
    let mut reached = HashSet::from([root]);
    loop {
        let mut changed = false;
        for inst in insts.clone() {
            if let Inst::Copy {
                dst,
                src: Operand::Reg(src),
            }
            | Inst::FieldGet {
                dst,
                value: Operand::Reg(src),
                ..
            } = inst
                && reached.contains(src)
            {
                changed |= reached.insert(*dst);
            }
        }
        if !changed {
            return reached;
        }
    }
}

/// Returns whether `inst` keeps every vreg of `reached` within the call (see the module): it reads
/// them, or passes them only where `borrows` says they are borrowed.
fn keeps(inst: &Inst, reached: &HashSet<VReg>, borrows: &HashMap<String, Vec<bool>>) -> bool {
    let held = |operand: &Operand| matches!(operand, Operand::Reg(reg) if reached.contains(reg));
    if !inst.operands().iter().any(held) {
        return true;
    }
    match inst {
        Inst::Copy { .. }
        | Inst::FieldGet { .. }
        | Inst::EnumTag { .. }
        | Inst::Retain { .. }
        | Inst::Release { .. }
        | Inst::Binary { .. }
        | Inst::Compare { .. }
        | Inst::Never { .. } => true,
        Inst::Call {
            callee: Callee::User(label),
            args,
            ..
        } => match borrows.get(label) {
            Some(borrowed) => args
                .iter()
                .zip(borrowed)
                .all(|(arg, borrowed)| *borrowed || !held(arg)),
            None => false,
        },
        _ => false,
    }
}

/// Returns whether `function` keeps the value of its parameter `param`, and every value it
/// reaches, within the call. It may return a value it reaches that is a number: one that no
/// vreg joined to it by copies is ever retained, since returning a counted value it borrowed
/// would need a reference of its own.
fn kept_within(function: &Function, param: VReg, borrows: &HashMap<String, Vec<bool>>) -> bool {
    let insts = function.blocks.iter().flat_map(|block| &block.insts);
    let reached = reach(param, insts.clone());
    // the vregs joined by copies, and those of them ever retained
    let mut joined: HashMap<VReg, VReg> = HashMap::new();
    fn root(joined: &HashMap<VReg, VReg>, mut reg: VReg) -> VReg {
        while let Some(&up) = joined.get(&reg) {
            reg = up;
        }
        reg
    }
    for inst in insts.clone() {
        if let Inst::Copy {
            dst,
            src: Operand::Reg(src),
        } = inst
        {
            let (a, b) = (root(&joined, *dst), root(&joined, *src));
            if a != b {
                joined.insert(a, b);
            }
        }
    }
    let retained: HashSet<VReg> = insts
        .filter_map(|inst| match inst {
            Inst::Retain {
                src: Operand::Reg(reg),
            } => Some(root(&joined, *reg)),
            _ => None,
        })
        .collect();
    let counted = |reg: &VReg| retained.contains(&root(&joined, *reg));
    function.blocks.iter().all(|block| {
        let returned = match &block.term {
            Terminator::Return(values) => values.iter().any(
                |value| matches!(value, Operand::Reg(reg) if reached.contains(reg) && counted(reg)),
            ),
            _ => false,
        };
        !returned
            && block
                .insts
                .iter()
                .all(|inst| keeps(inst, &reached, borrows))
    })
}

/// A region [`enter_regions`] found: the call that starts it and the releases that end it, one
/// on each way out of it, each by block and instruction.
struct Region {
    start: (usize, usize),
    ends: Vec<(usize, usize)>,
    /// The instructions of each block it covers, from the first to the last, where one past a
    /// block's last instruction is its terminator.
    covers: Vec<(usize, usize, usize)>,
}

impl Region {
    /// Returns whether the region covers the instruction at `at`, by block and instruction.
    fn covers(&self, (b, i): (usize, usize)) -> bool {
        self.covers
            .iter()
            .any(|&(block, from, to)| block == b && from <= i && i <= to)
    }
}

/// A change [`enter_regions`] makes: the call that starts a region, which gets the region's mark
/// first, or the release that ends one.
enum Edit {
    Begin(VReg),
    End(VReg),
}

/// Moves each call of a builder in `function` whose result lives only until a release on every
/// way on into a region (see [`place`]), returning the labels of the builders whose calls moved.
fn enter_regions(
    function: &mut Function,
    builders: &HashSet<String>,
    borrows: &HashMap<String, Vec<bool>>,
) -> HashSet<String> {
    let (_, live_out) = block_liveness(function);
    let mut preds = vec![Vec::new(); function.blocks.len()];
    for (b, block) in function.blocks.iter().enumerate() {
        for succ in block.term.successors() {
            preds[succ.0].push(b);
        }
    }
    let mut regions = Vec::new();
    for b in 0..function.blocks.len() {
        for start in 0..function.blocks[b].insts.len() {
            let found = find_region(function, (b, start), &preds, &live_out, builders, borrows);
            regions.extend(found);
        }
    }
    // regions where one starts inside the other are left out, nested or not
    let tangled: HashSet<usize> = (0..regions.len())
        .filter(|&i| {
            regions.iter().enumerate().any(|(j, other)| {
                j != i && (other.covers(regions[i].start) || regions[i].covers(other.start))
            })
        })
        .collect();
    let mut edits = Vec::new();
    for (i, region) in regions.into_iter().enumerate() {
        if tangled.contains(&i) {
            continue;
        }
        let mark = VReg(function.vreg_count);
        function.vreg_count += 1;
        edits.push((region.start, Edit::Begin(mark)));
        edits.extend(region.ends.into_iter().map(|end| (end, Edit::End(mark))));
    }
    // from the last, so each change's place stays where it was
    edits.sort_by_key(|(at, _)| std::cmp::Reverse(*at));
    let mut moved = HashSet::new();
    for ((b, at), edit) in edits {
        let block = &mut function.blocks[b];
        match edit {
            Edit::End(mark) => {
                block.insts[at] = Inst::Call {
                    dsts: vec![],
                    callee: Callee::Runtime("stone.region_end"),
                    args: vec![Operand::Reg(mark)],
                };
            }
            Edit::Begin(mark) => {
                let Inst::Call {
                    callee: Callee::User(label),
                    ..
                } = &mut block.insts[at]
                else {
                    unreachable!("a region starts at a call");
                };
                moved.insert(label.clone());
                *label = region_label(label);
                let span = block.spans[at];
                block.insts.insert(
                    at,
                    Inst::Call {
                        dsts: vec![mark],
                        callee: Callee::Runtime("stone.region_begin"),
                        args: vec![],
                    },
                );
                block.spans.insert(at, span);
            }
        }
    }
    moved
}

/// Returns the region that the instruction at `start`, by block and instruction, would start: a
/// call of a builder, whose result every way on releases, or stops the program first. Everything
/// on the way must keep what the result reaches within it, none of that may be live after a
/// release, and no block the region covers may be entered from outside it, given each block's
/// predecessors, `preds`, and the vregs live on its exit, `live_out`.
fn find_region(
    function: &Function,
    (b, start): (usize, usize),
    preds: &[Vec<usize>],
    live_out: &[Set],
    builders: &HashSet<String>,
    borrows: &HashMap<String, Vec<bool>>,
) -> Option<Region> {
    let Inst::Call {
        dsts,
        callee: Callee::User(label),
        ..
    } = &function.blocks[b].insts[start]
    else {
        return None;
    };
    let ([result], true) = (dsts.as_slice(), builders.contains(label)) else {
        return None;
    };
    let mut reached = HashSet::from([*result]);
    // walked again until what the result reaches stops growing
    loop {
        let size = reached.len();
        let region = walk(
            function,
            (b, start),
            *result,
            &mut reached,
            live_out,
            borrows,
        )?;
        if reached.len() > size {
            continue;
        }
        // each block entered from a block the region covers to its end
        let whole: HashSet<usize> = region
            .covers
            .iter()
            .filter(|&&(block, _, to)| to == function.blocks[block].insts.len())
            .map(|&(block, ..)| block)
            .collect();
        let closed = region
            .covers
            .iter()
            .filter(|&&(block, ..)| block != b)
            .all(|&(block, ..)| preds[block].iter().all(|pred| whole.contains(pred)));
        return (closed && !region.ends.is_empty()).then_some(region);
    }
}

/// Follows every way on from the call at `start` that makes `result` to the release of
/// `result`, adding to `reached` each vreg that copies a value `reached` holds or reads one of
/// its slots, and returns the region it covers, or `None` if something on the way keeps such a
/// value beyond it, a way returns or comes back to the call's block first, or a value `reached`
/// holds is live after a release, given the vregs live on each block's exit, `live_out`.
fn walk(
    function: &Function,
    (b, start): (usize, usize),
    result: VReg,
    reached: &mut HashSet<VReg>,
    live_out: &[Set],
    borrows: &HashMap<String, Vec<bool>>,
) -> Option<Region> {
    let mut region = Region {
        start: (b, start),
        ends: Vec::new(),
        covers: Vec::new(),
    };
    let mut pending = vec![(b, start + 1)];
    let mut seen = HashSet::new();
    while let Some((at_block, from)) = pending.pop() {
        if !seen.insert(at_block) {
            continue;
        }
        let block = &function.blocks[at_block];
        let mut ended = None;
        for (at, inst) in block.insts.iter().enumerate().skip(from) {
            if let Inst::Release {
                src: Operand::Reg(released),
                kind: RcKind::Enum,
            } = inst
                && *released == result
            {
                let after = &block.insts[at + 1..];
                if reached
                    .iter()
                    .any(|reg| live_after(*reg, after, block, &live_out[at_block]))
                {
                    return None;
                }
                ended = Some(at);
                break;
            }
            if !keeps(inst, reached, borrows) {
                return None;
            }
            let reads = reads_from(inst, reached);
            // a vreg written with anything else no longer holds what it reached, which nothing
            // tells apart
            if reads.is_none() && inst.defs().iter().any(|def| reached.contains(def)) {
                return None;
            }
            reached.extend(reads);
        }
        if let Some(at) = ended {
            region.ends.push((at_block, at));
            region.covers.push((at_block, from, at));
            continue;
        }
        region.covers.push((at_block, from, block.insts.len()));
        match &block.term {
            Terminator::Fail(..) => {}
            Terminator::Return(_) => return None,
            term => {
                for succ in term.successors() {
                    if succ.0 == b {
                        return None;
                    }
                    pending.push((succ.0, 0));
                }
            }
        }
    }
    Some(region)
}

/// Returns the vreg `inst` writes if it copies a value `reached` holds or reads one of its
/// slots.
fn reads_from(inst: &Inst, reached: &HashSet<VReg>) -> Option<VReg> {
    match inst {
        Inst::Copy {
            dst,
            src: Operand::Reg(src),
        }
        | Inst::FieldGet {
            dst,
            value: Operand::Reg(src),
            ..
        } if reached.contains(src) => Some(*dst),
        _ => None,
    }
}

/// Returns whether `reg` is read after the instructions before `after` in `block`, before it is
/// written again, given the vregs live on the block's exit, `out`.
fn live_after(reg: VReg, after: &[Inst], block: &Block, out: &Set) -> bool {
    for inst in after {
        if inst.uses().contains(&reg) {
            return true;
        }
        if inst.defs().contains(&reg) {
            return false;
        }
    }
    block.term.uses().contains(&reg) || out.contains(reg)
}

/// Returns the copy of the builder `function` that makes its values in the running region: its
/// calls of `stone.enum_new` take them from the region, its calls of builders go to their copies,
/// and it counts nothing, since what it holds is in the region or lives as long as the program.
fn region_copy(function: &Function) -> Function {
    let mut copy = function.clone();
    copy.name = function.name.as_deref().map(region_label);
    copy.preconditions.clear();
    for block in &mut copy.blocks {
        let mut at = 0;
        while at < block.insts.len() {
            match &mut block.insts[at] {
                Inst::Retain { .. } | Inst::Release { .. } => {
                    block.insts.remove(at);
                    block.spans.remove(at);
                    continue;
                }
                Inst::Call { callee, .. } => match callee {
                    Callee::Runtime(label) if *label == "stone.enum_new" => {
                        *label = "stone.region_enum";
                    }
                    Callee::User(label) => *label = region_label(label),
                    _ => {}
                },
                _ => {}
            }
            at += 1;
        }
    }
    copy
}
