//! Slots of a list that a loop reads and writes in place, kept in vregs across the loop: in
//!
//! ```text
//! for j in range(i + 1, n):
//!     dx = bodies[i].x - bodies[j].x
//!     ...
//!     bodies[i].vx -= dx * mj
//!     bodies[j].vx += dx * mi
//! ```
//!
//! `bodies[i]`'s slots are the same on every turn, and the facts prove they never meet
//! `bodies[j]`'s, since `j - i >= 1` and each element is 7 slots (see [`facts::Question`]). So the
//! loop reads `bodies[i].vx` and the other slots it changes into vregs before it starts, works on
//! those, and writes them back when it ends, as C compilers do: each turn then stores only
//! `bodies[j]`'s slots, and the sum in `bodies[i].vx` no longer goes through memory from one
//! turn to the next. A slot the loop only reads, as `bodies[i].x`, stays a load on every turn,
//! which is cheap and off the way from one turn to the next, where a vreg would hold a register
//! through the whole loop.
//!
//! The same holds for a sum into one element, as `out[i] += row[j]` in a loop over `j`, which
//! then adds in a register rather than storing and loading `out[i]` again on every turn.
//!
//! Only a loop that does nothing else to memory qualifies: every list slot it reads or writes is
//! of one list, apart from reads of lists nothing changes while the function runs (see
//! [`facts::frozen`]), which a list the loop writes cannot be, since a change makes its list
//! unique first, with no call, retain, or release, and it leaves only through its header's test
//! (or by failing, which ends the program before anything reads the list again). The slots read
//! before the loop must lie within the list there, which the facts prove too, so a loop that
//! never runs reads nothing out of range and writes back what it read.
//!
//! With [`Options::verify`], each proof stays as [`Inst::Never`]s: a slot the facts showed in
//! range before the loop, and every other slot the loop reads or writes, compared with the one
//! kept in a vreg.

use super::facts::{self, Question};
use super::{
    BinOp, Block, BlockId, Cond, Function, Inst, Loop, Operand, Options, VReg, loops,
    never_outside, place_before, predecessors,
};
use crate::codegen::ir::Terminator;
use std::collections::{HashMap, HashSet};

/// A slot the loop reads or writes: `index + offset` of the loop's list.
type Slot = (Operand, usize);

/// One read or write of a slot, at instruction `at` of block `block`.
struct Access {
    block: usize,
    at: usize,
    slot: Slot,
    writes: bool,
}

/// Keeps slots of one loop in vregs, as the module describes, and returns whether it did, so the
/// caller runs it again until it does not.
pub(super) fn promote_slots(function: &mut Function, options: Options) -> bool {
    let preds = predecessors(function);
    let all = loops(function, &preds);
    let frozen = facts::frozen(function);
    for l in &all {
        let innermost = all
            .iter()
            .all(|other| other.header == l.header || !l.body[other.header]);
        if !innermost {
            continue;
        }
        let Some(preheader) = l.preheader(function, &preds) else {
            continue;
        };
        if promote(function, l, preheader, &frozen, options) {
            return true;
        }
    }
    false
}

/// Returns whether `inst` leaves memory alone, apart from reading a list's length, which nothing
/// in a qualifying loop changes.
fn leaves_memory(inst: &Inst) -> bool {
    matches!(
        inst,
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
            | Inst::ListLen { .. }
            | Inst::ElementSlot { .. }
            | Inst::DepthCheck
            | Inst::Never { .. }
    )
}

/// Returns the list the loop's slots belong to and every read and write of them, or `None` if
/// the loop does anything else to memory, reads slots of two lists that are not `frozen`, or
/// leaves other than through its header's test or a failure.
fn accesses(function: &Function, l: &Loop, frozen: &HashSet<VReg>) -> Option<(VReg, Vec<Access>)> {
    let header = &function.blocks[l.header];
    let Terminator::CmpBranch {
        then, otherwise, ..
    } = header.term
    else {
        return None;
    };
    if !header.insts.is_empty() || l.body[then.0] == l.body[otherwise.0] {
        return None;
    }
    let mut list: Option<VReg> = None;
    let mut found = Vec::new();
    for b in l.blocks() {
        let block = &function.blocks[b];
        for BlockId(to) in block.term.successors() {
            let fails = matches!(function.blocks[to].term, Terminator::Fail(..))
                && function.blocks[to].insts.iter().all(leaves_memory);
            if !l.body[to] && b != l.header && !fails {
                return None;
            }
        }
        for (at, inst) in block.insts.iter().enumerate() {
            let (of, slot, writes) = match *inst {
                Inst::ListGet {
                    list: Operand::Reg(of),
                    ..
                } if frozen.contains(&of) => continue,
                Inst::ListGet {
                    list: Operand::Reg(of),
                    index,
                    offset,
                    ..
                } => (of, (index, offset), false),
                Inst::ListSet {
                    list: Operand::Reg(of),
                    index,
                    offset,
                    ..
                } => (of, (index, offset), true),
                // a list nothing changes is never one the loop writes
                Inst::ListLoad {
                    list: Operand::Reg(of),
                    ..
                } if frozen.contains(&of) => continue,
                _ if leaves_memory(inst) => continue,
                _ => return None,
            };
            if list.is_some_and(|l| l != of) {
                return None;
            }
            list = Some(of);
            found.push(Access {
                block: b,
                at,
                slot,
                writes,
            });
        }
    }
    let list = list?;
    if frozen.contains(&list) || l.writes(function, list) {
        return None;
    }
    Some((list, found))
}

/// The slot `slot` plus `diff`, as an operand, with the instruction that computes it if it needs
/// one.
fn shifted(function: &mut Function, slot: Slot, diff: i64) -> (Operand, Option<Inst>) {
    let (index, offset) = slot;
    let diff = offset as i64 + diff;
    match index {
        Operand::Imm(n) => (Operand::Imm(n + diff), None),
        Operand::Reg(_) if diff == 0 => (index, None),
        Operand::Reg(_) => {
            let dst = VReg(function.vreg_count);
            function.vreg_count += 1;
            let add = Inst::Binary {
                op: BinOp::Add,
                dst,
                lhs: index,
                rhs: Operand::Imm(diff),
            };
            (Operand::Reg(dst), Some(add))
        }
    }
}

/// Keeps every slot of `l` that qualifies in a vreg, and returns whether any did.
fn promote(
    function: &mut Function,
    l: &Loop,
    preheader: usize,
    frozen: &HashSet<VReg>,
    options: Options,
) -> bool {
    let Some((list, found)) = accesses(function, l, frozen) else {
        return false;
    };
    let invariant = |o: Operand| match o {
        Operand::Imm(_) => true,
        Operand::Reg(r) => !l.writes(function, r),
    };
    // only slots the loop writes: one it only reads costs a load a turn, off the way from one
    // turn to the next, while a vreg kept across the loop costs a register in all of it
    let mut candidates: Vec<Slot> = Vec::new();
    for access in found.iter().filter(|a| a.writes) {
        if invariant(access.slot.0) && !candidates.contains(&access.slot) {
            candidates.push(access.slot);
        }
    }
    // each candidate needs its slot within the list before the loop, and apart from every other
    // slot the loop reads or writes, where it does
    let end = function.blocks[preheader].insts.len();
    let mut questions: Vec<(usize, usize, Question)> = Vec::new();
    let mut asked: Vec<Vec<usize>> = Vec::new();
    for &(index, offset) in &candidates {
        let mut mine = vec![questions.len()];
        questions.push((
            preheader,
            end,
            Question::Within {
                list,
                index,
                offset: offset as i64,
            },
        ));
        for access in found.iter().filter(|a| a.slot.0 != index) {
            mine.push(questions.len());
            questions.push((
                access.block,
                access.at,
                Question::Apart {
                    a: index,
                    ka: offset as i64,
                    b: access.slot.0,
                    kb: access.slot.1 as i64,
                },
            ));
        }
        asked.push(mine);
    }
    let answers = facts::answer(function, &questions);
    let kept: Vec<Slot> = candidates
        .iter()
        .zip(&asked)
        .filter(|(_, mine)| mine.iter().all(|&q| answers[q]))
        .map(|(&slot, _)| slot)
        .collect();
    if kept.is_empty() {
        return false;
    }

    let vreg_of: HashMap<Slot, VReg> = kept
        .iter()
        .enumerate()
        .map(|(i, &slot)| (slot, VReg(function.vreg_count + i as u32)))
        .collect();
    function.vreg_count += kept.len() as u32;
    let mut stored: Vec<Slot> = Vec::new();
    // what verifying puts before each access, later ones first so earlier indexes stay put
    let mut checks: Vec<(usize, usize, Vec<Inst>)> = Vec::new();
    for access in found.iter().rev() {
        let block = &mut function.blocks[access.block];
        let inst = &mut block.insts[access.at];
        if let Some(&kept_in) = vreg_of.get(&access.slot) {
            *inst = match *inst {
                Inst::ListGet { dst, .. } => Inst::Copy {
                    dst,
                    src: Operand::Reg(kept_in),
                },
                Inst::ListSet { value, .. } => {
                    if !stored.contains(&access.slot) {
                        stored.push(access.slot);
                    }
                    Inst::Copy {
                        dst: kept_in,
                        src: value,
                    }
                }
                _ => unreachable!("an access reads or writes a slot"),
            };
        } else if options.verify {
            let mut before = Vec::new();
            for &slot in kept.iter().filter(|slot| slot.0 != access.slot.0) {
                // the slots meet when the access's index is the kept one's, shifted
                let (meets, add) = shifted(function, slot, -(access.slot.1 as i64));
                let (lhs, rhs) = match (meets, access.slot.0) {
                    (Operand::Imm(_), Operand::Imm(_)) => continue,
                    (Operand::Imm(_), index) => (index, meets),
                    (_, index) => (meets, index),
                };
                before.extend(add);
                before.push(Inst::Never {
                    cond: Cond::Eq,
                    float: false,
                    lhs,
                    rhs,
                    what: "promote",
                });
            }
            checks.push((access.block, access.at, before));
        }
    }
    for (b, at, before) in checks {
        super::insert_before(&mut function.blocks[b], at, before);
    }

    // read the kept slots before the loop
    let mut loads = Vec::new();
    for &slot in &kept {
        if options.verify {
            let (index, add) = shifted(function, slot, 0);
            loads.extend(add);
            loads.extend(never_outside(
                function,
                Operand::Reg(list),
                index,
                1,
                "promote",
            ));
        }
        loads.push(Inst::ListGet {
            dst: vreg_of[&slot],
            list: Operand::Reg(list),
            index: slot.0,
            offset: slot.1,
        });
    }
    let block = &mut function.blocks[preheader];
    let span = block.term_span;
    block.spans.extend(std::iter::repeat_n(span, loads.len()));
    block.insts.extend(loads);

    // and write back the changed ones on the way out
    if stored.is_empty() {
        return true;
    }
    let Terminator::CmpBranch {
        then, otherwise, ..
    } = function.blocks[l.header].term
    else {
        unreachable!("the header ends in its test");
    };
    let exit = if l.body[then.0] { otherwise } else { then };
    let insts: Vec<Inst> = kept
        .iter()
        .filter(|slot| stored.contains(slot))
        .map(|&slot| Inst::ListSet {
            list: Operand::Reg(list),
            index: slot.0,
            value: Operand::Reg(vreg_of[&slot]),
            offset: slot.1,
        })
        .collect();
    let span = function.blocks[l.header].term_span;
    let writes = function.blocks.len();
    function.blocks.push(Block {
        spans: vec![span; insts.len()],
        insts,
        term: Terminator::Jump(exit),
        term_span: span,
        loop_depth: function.blocks[preheader].loop_depth,
    });
    if let Terminator::CmpBranch {
        then, otherwise, ..
    } = &mut function.blocks[l.header].term
    {
        for target in [then, otherwise] {
            if *target == exit {
                *target = BlockId(writes);
            }
        }
    }
    place_before(function, &[(writes, exit.0)]);
    true
}
