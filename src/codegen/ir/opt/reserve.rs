//! Room reserved before a loop for the appends its count bounds: in
//!
//! ```text
//! xs = []
//! for i in range(n):
//!     xs.append(i * 2)
//! ```
//!
//! every turn appends once and the loop turns `n` times, so the list needs room for `n` more
//! elements, which one call before the loop gives it, `stone.list_reserve(xs, n - i, 1)`, rather
//! than the appends doubling its block again and again as it fills.
//!
//! Only a loop whose number of turns its test bounds qualifies: its header tests a counter below
//! a bound the loop never writes, and the loop writes the counter once, adding 1, outside any
//! loop inside it. It leaves only through that test, or by failing, which ends the program, so it
//! turns exactly as many times as the bound is past the counter, or more if a turn skips adding.
//! Only appends that every turn makes count: each in a block that comes before every way back to
//! the header, outside any inner loop, so the list never gets room it will not fill, and a list
//! appended to only on some turns, as in a filter, gets none. The list's vreg is written in the
//! loop by nothing but making it unique, and an element of several values appends one slot for
//! each, so the reserve asks for that many slots per turn.
//!
//! Reserving changes no element and no length, so it is only a hint: the appends still check
//! their room, and a count that is not positive reserves nothing. `stone.list_reserve` makes the
//! list unique first, as the appends would, and returns it.

use super::{BinOp, BlockId, Function, Inst, Loop, Operand, Terminator, VReg};
use super::{dominators, loops, predecessors, ranges::Test};
use crate::codegen::ir::Callee;
use std::collections::BTreeMap;

/// A reserve to put at the end of `preheader`: room for `per_turn` more slots in `list` for each
/// turn the counter has left below the bound.
struct Reserve {
    preheader: usize,
    list: VReg,
    counter: VReg,
    bound: Operand,
    per_turn: i64,
}

/// Reserves room before each loop that appends to a list on every turn, as the module says, and
/// returns whether it reserved any.
pub(super) fn reserve_appends(function: &mut Function) -> bool {
    let preds = predecessors(function);
    let idom = dominators(function, &preds);
    let dominates = |a: usize, mut b: usize| loop {
        if a == b {
            return true;
        }
        match idom[b] {
            Some(up) if up != b => b = up,
            _ => return false,
        }
    };
    let all = loops(function, &preds);
    let mut reserves = Vec::new();
    for l in &all {
        let Some(preheader) = l.preheader(function, &preds) else {
            continue;
        };
        let header = &function.blocks[l.header];
        let Some(test) = Test::of(&header.term, l) else {
            continue;
        };
        if let Operand::Reg(bound) = test.bound
            && l.writes(function, bound)
        {
            continue;
        }
        // whether block b may run more than once in a turn, in a loop inside this one
        let inner = |b: usize| {
            all.iter()
                .any(|m| m.header != l.header && l.body[m.header] && m.body[b])
        };
        if !counts_by_one(function, l, test.counter, &inner) || leaves_early(function, l) {
            continue;
        }
        let latches: Vec<usize> = l
            .blocks()
            .filter(|&b| {
                function.blocks[b]
                    .term
                    .successors()
                    .contains(&BlockId(l.header))
            })
            .collect();
        let every_turn = |b: usize| !inner(b) && latches.iter().all(|&latch| dominates(b, latch));
        // the appends to each list, and whether every one comes on every turn
        let mut appends: BTreeMap<VReg, (i64, bool)> = BTreeMap::new();
        for b in l.blocks() {
            for inst in &function.blocks[b].insts {
                if let Some(list) = appended(inst) {
                    let entry = appends.entry(list).or_insert((0, true));
                    entry.0 += 1;
                    entry.1 &= every_turn(b);
                }
            }
        }
        for (list, (per_turn, always)) in appends {
            if !always || l.writes(function, list) || reserved(function, preheader, list) {
                continue;
            }
            reserves.push(Reserve {
                preheader,
                list,
                counter: test.counter,
                bound: test.bound,
                per_turn,
            });
        }
    }
    let any = !reserves.is_empty();
    for reserve in reserves {
        let turns = VReg(function.vreg_count);
        function.vreg_count += 1;
        let block = &mut function.blocks[reserve.preheader];
        let span = block.term_span;
        block.insts.push(Inst::Binary {
            op: BinOp::Sub,
            dst: turns,
            lhs: reserve.bound,
            rhs: Operand::Reg(reserve.counter),
        });
        block.insts.push(Inst::Call {
            dsts: vec![reserve.list],
            callee: Callee::Runtime("stone.list_reserve"),
            args: vec![
                Operand::Reg(reserve.list),
                Operand::Reg(turns),
                Operand::Imm(reserve.per_turn),
            ],
        });
        block.spans.extend([span, span]);
    }
    any
}

/// Returns the list `inst` appends a slot to, if it is an append.
fn appended(inst: &Inst) -> Option<VReg> {
    match inst {
        Inst::Call {
            dsts,
            callee: Callee::Runtime("stone.list_append"),
            args,
        } if dsts.is_empty() => match args.first() {
            Some(&Operand::Reg(list)) => Some(list),
            _ => None,
        },
        _ => None,
    }
}

/// Returns whether the loop writes `counter` exactly once, adding 1 to it, outside any loop
/// inside it.
fn counts_by_one(
    function: &Function,
    l: &Loop,
    counter: VReg,
    inner: &impl Fn(usize) -> bool,
) -> bool {
    let mut writes = l.blocks().flat_map(|b| {
        function.blocks[b]
            .insts
            .iter()
            .filter(|inst| inst.defs().contains(&counter))
            .map(move |inst| (b, inst))
    });
    let Some((b, inst)) = writes.next() else {
        return false;
    };
    writes.next().is_none()
        && !inner(b)
        && *inst
            == Inst::Binary {
                op: BinOp::Add,
                dst: counter,
                lhs: Operand::Reg(counter),
                rhs: Operand::Imm(1),
            }
}

/// Returns whether the loop can leave other than through its header's test or by failing.
fn leaves_early(function: &Function, l: &Loop) -> bool {
    l.blocks().filter(|&b| b != l.header).any(|b| {
        function.blocks[b].term.successors().iter().any(|next| {
            !l.body[next.0] && !matches!(function.blocks[next.0].term, Terminator::Fail(..))
        })
    })
}

/// Returns whether `preheader` already reserves room in `list`.
fn reserved(function: &Function, preheader: usize, list: VReg) -> bool {
    function.blocks[preheader].insts.iter().any(|inst| {
        matches!(inst, Inst::Call {
            callee: Callee::Runtime("stone.list_reserve"),
            args,
            ..
        } if args.first() == Some(&Operand::Reg(list)))
    })
}
