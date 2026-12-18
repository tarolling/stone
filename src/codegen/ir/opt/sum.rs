//! Sums of int lists a vector at a time: in
//!
//! ```text
//! t = 0
//! for x in xs:
//!     t += x
//! ```
//!
//! each turn adds one element, waiting on the add before, while the processor could add two or
//! four at once. Ints wrap, so adding them in another order gives the same sum to the last bit,
//! and the loop can hand all but its last few turns to one [`Inst::IntSum`] before it, which adds
//! whole vectors of elements and moves the counter past them.
//!
//! Only a loop of one block qualifies whose every instruction is one of these:
//!
//! - `x = data_get data, counter`, an element of a list whose elements are one slot each, read
//!   before the counter moves, with `data` unwritten in the loop;
//! - `total = add total, x` (or `add x, total`), and nothing else in the loop reads `total` or `x`;
//! - `counter = add counter, 1`;
//! - `bound = len list`, for a `for` loop that reads the length again on every turn, of a list
//!   the loop never writes.
//!
//! Its test is `br_lt counter, bound`, and its preheader jumps to it. The sum goes at the end of
//! the preheader, which reads the length itself if the loop does:
//!
//! ```text
//! b2:
//!   v6 = list_data v0
//!   v8 = len v0
//!   v9, v3 = int_sum v6, v3, v8
//!   v1 = add v1, v9
//!   jmp b3
//! b3:
//!   v2 = data_get v6, v3
//!   v3 = add v3, 1
//!   v1 = add v1, v2
//!   v7 = len v0
//!   br_lt v3, v7 -> b3, b4
//! ```
//!
//! The sum always leaves the loop at least one turn, so the loop, which tests at its end, turns
//! exactly as often in all as before.

use super::{BinOp, BlockId, Cond, Function, Inst, Operand, Terminator, VReg};
use super::{loops, predecessors};

/// Puts an [`Inst::IntSum`] before each loop that sums a list of ints, as the module says, and
/// returns whether it did.
pub(super) fn vector_sums(function: &mut Function) -> bool {
    let preds = predecessors(function);
    let mut found = Vec::new();
    for l in loops(function, &preds) {
        if l.blocks().count() != 1 {
            continue;
        }
        if let Some(preheader) = l.preheader(function, &preds)
            && let Some(sum) = summed(function, l.header)
        {
            found.push((preheader, sum));
        }
    }
    let any = !found.is_empty();
    for (preheader, sum) in found {
        let mut next = function.vreg_count;
        let mut fresh = || {
            next += 1;
            VReg(next - 1)
        };
        let mut insts = Vec::new();
        let to = match sum.bound {
            Bound::Fixed(bound) => bound,
            Bound::Length(list) => {
                let len = fresh();
                insts.push(Inst::ListLen { dst: len, list });
                Operand::Reg(len)
            }
        };
        let part = fresh();
        insts.push(Inst::IntSum {
            sum: part,
            done: sum.counter,
            data: sum.data,
            from: Operand::Reg(sum.counter),
            to,
            bytes: false,
        });
        insts.push(Inst::Binary {
            op: BinOp::Add,
            dst: sum.total,
            lhs: Operand::Reg(sum.total),
            rhs: Operand::Reg(part),
        });
        function.vreg_count = next;
        let block = &mut function.blocks[preheader];
        let span = block.term_span;
        block.spans.extend(std::iter::repeat_n(span, insts.len()));
        block.insts.extend(insts);
    }
    any
}

/// What a summing loop's test compares its counter with.
enum Bound {
    /// An operand the loop never writes.
    Fixed(Operand),
    /// The length of a list the loop never writes, which the loop reads on every turn.
    Length(Operand),
}

/// A loop that sums the elements of a list into `total`.
struct Sum {
    total: VReg,
    counter: VReg,
    data: Operand,
    bound: Bound,
}

/// Returns what the loop of the one block `header` sums, if it is a summing loop as the module
/// says.
fn summed(function: &Function, header: usize) -> Option<Sum> {
    let block = &function.blocks[header];
    let Terminator::CmpBranch {
        cond: Cond::Lt,
        float: false,
        lhs: Operand::Reg(counter),
        rhs: bound,
        then: BlockId(then),
        ..
    } = block.term
    else {
        return None;
    };
    if then != header {
        return None;
    }
    let (mut element, mut total, mut length) = (None, None, None);
    let mut moved = false;
    for inst in &block.insts {
        match *inst {
            Inst::DataGet {
                dst,
                data,
                index: Operand::Reg(index),
                offset: 0,
                bytes: false,
            } if index == counter && !moved && element.is_none() => element = Some((dst, data)),
            Inst::Binary {
                op: BinOp::Add,
                dst,
                lhs: Operand::Reg(lhs),
                rhs: Operand::Imm(1),
            } if dst == counter && lhs == counter && !moved => moved = true,
            Inst::Binary {
                op: BinOp::Add,
                dst,
                lhs: Operand::Reg(lhs),
                rhs: Operand::Reg(rhs),
            } if total.is_none() => {
                let (x, _) = element?;
                let other = match (lhs == dst, rhs == dst) {
                    (true, false) => rhs,
                    (false, true) => lhs,
                    _ => return None,
                };
                if other != x {
                    return None;
                }
                total = Some(dst);
            }
            Inst::ListLen { dst, list } if bound == Operand::Reg(dst) && length.is_none() => {
                length = Some(list);
            }
            _ => return None,
        }
    }
    let ((x, data), total) = (element?, total?);
    if !moved || total == counter || x == counter || x == total {
        return None;
    }
    // the element is the loop's own, and only the sum and the counter change
    let written = |operand: Operand| matches!(operand, Operand::Reg(reg) if reg == x || reg == total || reg == counter);
    let reads_outside = function.blocks.iter().enumerate().any(|(b, other)| {
        (b != header && other.insts.iter().any(|inst| inst.uses().contains(&x)))
            || other.term.uses().contains(&x)
    });
    if reads_outside || written(data) {
        return None;
    }
    let bound = match length {
        Some(list) if !written(list) => Bound::Length(list),
        Some(_) => return None,
        None if written(bound) => return None,
        None => Bound::Fixed(bound),
    };
    Some(Sum {
        total,
        counter,
        data,
        bound,
    })
}
