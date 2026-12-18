//! Values held without counting them: a variable that holds an element of a list it only reads,
//! as `w` does in
//!
//! ```text
//! for w in words:
//!     if w.len() > best:
//!         best = w.len()
//! ```
//!
//! needs no reference of its own while the list keeps the element alive, so the retain after each
//! read and the release before the next can both go. Nor does a `for` loop's reference to a list
//! the function borrowed, while the caller keeps the list alive.
//!
//! The pass works on webs: vregs joined by copies, which together are one variable's values. A
//! web qualifies when every value it ever holds is kept alive by something else and it only reads
//! them:
//!
//! - Each of its vregs is a parameter, or is written only by copies within the web and by reads
//!   out of a list, an enum value, or a global (`list_get`, `field_get`, `load_global`, ...),
//!   values that live as long as the program, and null.
//! - On every path, it releases only references it took: each release is of a vreg that the web
//!   retained since its value came in, or that holds null. A parameter the caller gave a
//!   reference to, which the function lets go of, fails this, as does the end of `main`, which
//!   releases each global's own reference. A copy moves references to its destination when its
//!   source is not read again, and is otherwise one more name for the value. Nor does the web
//!   still hold a reference at a `ret`, which would hand it to the caller, as a lean copy's
//!   retain of a parameter it no longer returns does.
//! - It is only read for lengths, bytes, elements, fields, and tags, or copied, retained, and
//!   released: never stored, passed to a call, returned, or made unique to be changed.
//! - While any of its vregs holds a value it reads later, nothing runs that could free an object
//!   or change what a list or global holds: no call, no store of a counted value, and no release
//!   of a list or enum value, which could free what holds the element, unless that release is of
//!   another web the pass also lets go of. A string holds nothing, so releasing one is harmless.
//!
//! Then every retain and release of the web goes. Each value the web read stays alive in what it
//! came from, which nothing changes while the web needs the value, and since the web never makes
//! a value unique, the reference it no longer counts never matters. Reading an element whose only
//! use was its retain is then dead, so the loads go as well.

use super::{Function, Inst, Operand, Terminator, VReg};
use crate::codegen::ir::RcKind;
use crate::codegen::ir::liveness::{Set, block_liveness};
use std::collections::HashSet;

/// Drops the retains and releases of every web that qualifies, as the module says, and returns
/// whether it dropped any.
pub(super) fn borrow_values(function: &mut Function) -> bool {
    let mut changed = false;
    while borrow_once(function) {
        changed = true;
    }
    changed
}

/// What the writes and reads of one web's vregs show, gathered at its root.
#[derive(Clone, Copy, Default)]
struct Web {
    /// Something else writes a vreg of the web, or reads one in a way that could keep, change,
    /// or give away its value.
    disqualified: bool,
    /// The web is retained or released somewhere.
    counted: bool,
    /// Something that could free a value runs while the web holds one it needs.
    endangered: bool,
}

/// Runs one round of [`borrow_values`]: letting go of one web can let go of another, whose values
/// that web's releases endangered.
fn borrow_once(function: &mut Function) -> bool {
    let size = function.vreg_count as usize;
    let mut parent: Vec<u32> = (0..size as u32).collect();
    for block in &function.blocks {
        for inst in &block.insts {
            if let Inst::Copy {
                dst,
                src: Operand::Reg(src),
            } = inst
            {
                let (a, b) = (find(&mut parent, dst.0), find(&mut parent, src.0));
                parent[a as usize] = b;
            }
        }
    }
    let root: Vec<u32> = (0..size as u32).map(|v| find(&mut parent, v)).collect();
    let mut webs = vec![Web::default(); size];
    for block in &function.blocks {
        for inst in &block.insts {
            let brings = match inst {
                Inst::Copy {
                    src: Operand::Reg(_),
                    ..
                } => None,
                Inst::Copy {
                    src: Operand::Imm(0),
                    ..
                }
                | Inst::ListLoad { .. }
                | Inst::ListGet { .. }
                | Inst::DataGet { .. }
                | Inst::FieldGet { .. }
                | Inst::LoadGlobal { .. }
                | Inst::StrAddr { .. }
                | Inst::BytesAddr { .. }
                | Inst::VariantStatic { .. }
                | Inst::FunctionStatic { .. } => Some(true),
                _ => Some(false),
            };
            if let Some(loaded) = brings {
                for def in inst.defs() {
                    webs[root[def.0 as usize] as usize].disqualified |= !loaded;
                }
            }
            match inst {
                Inst::Retain {
                    src: Operand::Reg(reg),
                }
                | Inst::Release {
                    src: Operand::Reg(reg),
                    ..
                } => webs[root[reg.0 as usize] as usize].counted = true,
                _ => {
                    for reg in inst.uses() {
                        if !reads_only(inst, reg) {
                            webs[root[reg.0 as usize] as usize].disqualified = true;
                        }
                    }
                }
            }
        }
        for reg in block.term.uses() {
            webs[root[reg.0 as usize] as usize].disqualified = true;
        }
    }
    let candidate = |web: &Web| web.counted && !web.disqualified;
    let mut members = Set::new(size as u32);
    for v in 0..size {
        if candidate(&webs[root[v] as usize]) {
            members.insert(VReg(v as u32));
        }
    }
    // which webs' releases would endanger each web, unless they go too
    let mut blockers: Vec<Vec<u32>> = vec![Vec::new(); size];
    let live_out = liveness(function);
    for (block, live_out) in function.blocks.iter().zip(live_out) {
        let mut live = live_out;
        for reg in block.term.uses() {
            live.insert(reg);
        }
        for inst in block.insts.iter().rev() {
            let danger = match inst {
                Inst::Call { .. }
                | Inst::ListStore { .. }
                | Inst::StoreGlobal { .. }
                | Inst::FieldInit { .. }
                | Inst::ListInit { .. } => Some(None),
                Inst::Release {
                    src: Operand::Reg(reg),
                    kind: RcKind::List | RcKind::Enum,
                } => Some(Some(root[reg.0 as usize])),
                _ => None,
            };
            if let Some(released) = danger {
                for reg in live.iter().filter(|reg| members.contains(*reg)) {
                    let web = root[reg.0 as usize];
                    match released {
                        None => webs[web as usize].endangered = true,
                        Some(other) if other != web => blockers[web as usize].push(other),
                        Some(_) => {}
                    }
                }
            }
            for def in inst.defs() {
                live.remove(def);
            }
            if !is_count(inst) {
                for reg in inst.uses() {
                    live.insert(reg);
                }
            }
        }
    }
    let moves = moves(function);
    let mut kept: Vec<bool> = (0..size)
        .map(|v| {
            let web = &webs[v];
            root[v] == v as u32
                && candidate(web)
                && !web.endangered
                && owns_consistently(function, &root, v as u32, &moves)
        })
        .collect();
    // a web endangered only by others' releases goes if they all go
    loop {
        let mut dropped = false;
        for web in 0..size {
            if kept[web] && blockers[web].iter().any(|&other| !kept[other as usize]) {
                kept[web] = false;
                dropped = true;
            }
        }
        if !dropped {
            break;
        }
    }
    let mut removed = false;
    for block in &mut function.blocks {
        let mut keep = Vec::with_capacity(block.insts.len());
        for inst in &block.insts {
            let goes = match inst {
                Inst::Retain {
                    src: Operand::Reg(reg),
                }
                | Inst::Release {
                    src: Operand::Reg(reg),
                    ..
                } => kept[root[reg.0 as usize] as usize],
                _ => false,
            };
            keep.push(!goes);
            removed |= goes;
        }
        let mut flags = keep.iter();
        block.insts.retain(|_| *flags.next().unwrap());
        let mut flags = keep.iter();
        block.spans.retain(|_| *flags.next().unwrap());
    }
    removed
}

/// Returns the root of `v`'s web, shortening the path to it.
fn find(parent: &mut [u32], mut v: u32) -> u32 {
    while parent[v as usize] != v {
        let up = parent[parent[v as usize] as usize];
        parent[v as usize] = up;
        v = up;
    }
    v
}

/// Whether `inst` only reads `reg`, as a length, a byte, an element, a field, or a tag, or copies
/// it into its own web, so a value it holds without counting serves as well.
///
/// For example, `v2 = len v1` only reads `v1`, while `call stone.print_str(v1)` does not.
fn reads_only(inst: &Inst, reg: VReg) -> bool {
    let at = |operand: &Operand| *operand == Operand::Reg(reg);
    match inst {
        Inst::Copy { .. } => true,
        Inst::ListLen { list, .. } => at(list),
        Inst::ListLoad { list, index, .. }
        | Inst::ListGet { list, index, .. }
        | Inst::ElementSlot { list, index, .. } => at(list) && !at(index),
        Inst::StrLen { text, .. } => at(text),
        Inst::StrByte { text, index, .. } => at(text) && !at(index),
        Inst::FieldGet { value, .. } | Inst::EnumTag { value, .. } => at(value),
        _ => false,
    }
}

/// Whether `inst` is a retain or a release, which the liveness [`borrow_once`] uses leaves out as
/// a read, since the pass removes them.
fn is_count(inst: &Inst) -> bool {
    matches!(inst, Inst::Retain { .. } | Inst::Release { .. })
}

/// Returns the vregs live on exit from each block of `function`, where retains and releases do
/// not read what they count.
fn liveness(function: &Function) -> Vec<Set> {
    let size = function.vreg_count;
    let blocks = &function.blocks;
    let mut gen_kill: Vec<(Set, Set)> = Vec::with_capacity(blocks.len());
    for block in blocks {
        let (mut used, mut written) = (Set::new(size), Set::new(size));
        for inst in &block.insts {
            if !is_count(inst) {
                for reg in inst.uses() {
                    if !written.contains(reg) {
                        used.insert(reg);
                    }
                }
            }
            for def in inst.defs() {
                written.insert(def);
            }
        }
        for reg in block.term.uses() {
            if !written.contains(reg) {
                used.insert(reg);
            }
        }
        gen_kill.push((used, written));
    }
    let mut live_in: Vec<Set> = vec![Set::new(size); blocks.len()];
    let mut live_out: Vec<Set> = vec![Set::new(size); blocks.len()];
    let mut changed = true;
    while changed {
        changed = false;
        for b in (0..blocks.len()).rev() {
            let mut out = Set::new(size);
            for succ in blocks[b].term.successors() {
                out.union(&live_in[succ.0]);
            }
            let mut inn = out.clone();
            let (used, written) = &gen_kill[b];
            inn.subtract(written);
            inn.union(used);
            if inn != live_in[b] {
                live_in[b] = inn;
                changed = true;
            }
            live_out[b] = out;
        }
    }
    live_out
}

/// What one vreg of a web holds, as far as its retains and releases are concerned.
#[derive(Clone, Copy, Debug, PartialEq)]
enum Held {
    /// Null, which a release lets go of nothing of.
    Null,
    /// A value of which the vreg holds this many references.
    Refs(u32),
    /// Null, or a value of which the vreg holds this many references, as a variable set to null
    /// before a loop and to an element on each turn does at the loop's start.
    MaybeNull(u32),
}

impl Held {
    /// What the vreg holds where paths that left it holding `self` and `other` meet, or `None`
    /// if they disagree on how many references it holds.
    fn meet(self, other: Held) -> Option<Held> {
        use Held::*;
        match (self, other) {
            (a, b) if a == b => Some(a),
            (Null, Refs(n) | MaybeNull(n)) | (Refs(n) | MaybeNull(n), Null) => Some(MaybeNull(n)),
            (Refs(n) | MaybeNull(n), Refs(m) | MaybeNull(m)) if n == m => Some(MaybeNull(n)),
            _ => None,
        }
    }

    /// How many references the vreg holds if its value is not null.
    fn refs(self) -> u32 {
        match self {
            Held::Null => 0,
            Held::Refs(n) | Held::MaybeNull(n) => n,
        }
    }

    /// The same value with `n` references.
    fn with(self, n: u32) -> Held {
        match self {
            Held::Null => Held::Null,
            Held::Refs(_) => Held::Refs(n),
            Held::MaybeNull(_) => Held::MaybeNull(n),
        }
    }
}

/// Returns the copies of `function` whose source nothing reads afterward, retains and releases
/// included, as `(block, index)`: such a copy moves whatever references its source held to its
/// destination, while any other copy is one more name for a value its source keeps holding.
fn moves(function: &Function) -> HashSet<(usize, usize)> {
    let (_, live_out) = block_liveness(function);
    let mut moves = HashSet::new();
    for (b, (block, live_out)) in function.blocks.iter().zip(live_out).enumerate() {
        let mut live = live_out;
        for reg in block.term.uses() {
            live.insert(reg);
        }
        for (i, inst) in block.insts.iter().enumerate().rev() {
            if let Inst::Copy {
                dst,
                src: Operand::Reg(src),
            } = inst
                && (src == dst || !live.contains(*src))
            {
                moves.insert((b, i));
            }
            for def in inst.defs() {
                live.remove(def);
            }
            for reg in inst.uses() {
                live.insert(reg);
            }
        }
    }
    moves
}

/// Whether, on every path, the web rooted at `web` releases only references it took, as the
/// module says, counting for each of its vregs the references it holds: a retain adds one, a
/// release takes one away and must find one (or null), a read out of a list or a parameter holds
/// none, and a copy moves them when its source is not read again.
///
/// For example, in `v2 = list_get v0, v1; retain v2; release_str v2` the release lets go of the
/// reference the retain took, while `v1 = load_global g; release_list v1` lets go of the
/// global's own, and so does the release of a parameter that was never retained.
fn owns_consistently(
    function: &Function,
    root: &[u32],
    web: u32,
    moves: &HashSet<(usize, usize)>,
) -> bool {
    let ours = |reg: VReg| root[reg.0 as usize] == web;
    let size = function.vreg_count as usize;
    // what each vreg holds on entry to each block
    let mut held: Vec<Option<Vec<Held>>> = vec![None; function.blocks.len()];
    let mut entry = vec![Held::Null; size];
    for param in &function.params {
        entry[param.0 as usize] = Held::Refs(0);
    }
    held[0] = Some(entry);
    let mut work = vec![0];
    while let Some(b) = work.pop() {
        let block = &function.blocks[b];
        let mut holds = held[b].clone().unwrap();
        for (i, inst) in block.insts.iter().enumerate() {
            match inst {
                Inst::Retain {
                    src: Operand::Reg(reg),
                } if ours(*reg) => {
                    let h = &mut holds[reg.0 as usize];
                    *h = h.with(h.refs() + 1);
                }
                Inst::Release {
                    src: Operand::Reg(reg),
                    ..
                } if ours(*reg) => {
                    let h = &mut holds[reg.0 as usize];
                    match *h {
                        Held::Null => {}
                        _ if h.refs() == 0 => return false,
                        _ => *h = h.with(h.refs() - 1),
                    }
                }
                _ => {
                    let defs = inst.defs();
                    if !defs.iter().any(|def| ours(*def)) {
                        continue;
                    }
                    let new = match inst {
                        Inst::Copy {
                            src: Operand::Reg(src),
                            ..
                        } => {
                            let from = holds[src.0 as usize];
                            if moves.contains(&(b, i)) {
                                holds[src.0 as usize] = from.with(0);
                                from
                            } else {
                                from.with(0)
                            }
                        }
                        Inst::Copy {
                            src: Operand::Imm(0),
                            ..
                        } => Held::Null,
                        _ => Held::Refs(0),
                    };
                    for def in defs {
                        // writing over a reference would lose it
                        let old = std::mem::replace(&mut holds[def.0 as usize], new);
                        if old.refs() > 0
                            && !matches!(inst, Inst::Copy { src, .. } if *src == Operand::Reg(def))
                        {
                            return false;
                        }
                    }
                }
            }
        }
        // a reference still held at a `ret` goes to the caller, as a lean copy's retain of a
        // parameter it no longer returns does
        if matches!(block.term, Terminator::Return(_))
            && (0..size).any(|v| ours(VReg(v as u32)) && holds[v].refs() > 0)
        {
            return false;
        }
        for succ in block.term.successors() {
            match &mut held[succ.0] {
                slot @ None => {
                    *slot = Some(holds.clone());
                    work.push(succ.0);
                }
                Some(seen) => {
                    let mut grew = false;
                    for (seen, now) in seen.iter_mut().zip(&holds) {
                        let Some(met) = seen.meet(*now) else {
                            return false;
                        };
                        grew |= met != *seen;
                        *seen = met;
                    }
                    if grew {
                        work.push(succ.0);
                    }
                }
            }
        }
    }
    true
}
