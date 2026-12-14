//! Two turns of a loop at once, for its square roots and divisions: in
//!
//! ```text
//! for j in range(xs.len()):
//!     d = xs[j] * xs[j] + 1.0
//!     t += 0.5 / (d * math.sqrt(d))
//! ```
//!
//! each turn waits on a square root and then a division, the slowest float instructions there
//! are, yet turn `j + 1`'s need nothing from turn `j`. So while two turns or more are left, the
//! loop runs turn `j` and turn `j + 1` together: turn `j + 1`'s work up to its square root moves
//! above turn `j`'s, and the two square roots become one [`Inst::FloatPair`], which the processor
//! computes in about the time of one, then the same for the divisions. The original loop runs
//! whatever turn is left over.
//!
//! Two turns keep both turns' values live at once, so a loop whose two turns would hold more
//! floats than [`FLOAT_REGISTERS`] stays as it was: spilling costs more than pairing saves.
//! `nbody`'s inner loop is one, holding 16.
//!
//! Each lane of a pair rounds on its own, so every value has the bits it had. What moves must not
//! depend on what it moves above: no vreg one writes that the other reads or writes, and no store
//! that may change what a load reads. Loads and stores of the same data at offsets that
//! [`strides`] proves apart, `index * 7 + 3` and `index' * 7 + 1`, are independent, and others are
//! not. A turn's failures keep their order, lane 0's before lane 1's, but a failure may move above
//! a store, since failing ends the program and nothing reads memory after.
//!
//! Only an innermost loop of one block qualifies, whose last instruction adds 1 to the counter its
//! test compares below a bound it never writes, and which holds only arithmetic, data loads and
//! stores, and checks (no calls, no counts). Turn `j + 1` reads `j + 1` for the counter, and gets
//! its own vreg for each value a turn makes and nothing outside the loop reads, so the two turns'
//! values can be live at once.
//!
//! For example, the loop
//!
//! ```text
//! b1:
//!   v3 = fsqrt v2
//!   v1 = add v1, 1
//!   br_lt v1, v0 -> b1, b2
//! ```
//!
//! becomes a guard, the paired loop, and a test of whether one more turn is left, before the
//! original loop:
//!
//! ```text
//! b1:
//!   v4 = add v1, 1
//!   br_lt v4, v0 -> b2, b4
//! b2:
//!   v5 = add v1, 1
//!   v3, v6 = fsqrt2 [v2, v2]
//!   v1 = add v1, 2
//!   v7 = add v1, 1
//!   br_lt v7, v0 -> b2, b3
//! b3:
//!   br_lt v1, v0 -> b4, b5
//! b4:
//!   v3 = fsqrt v2
//!   ...
//! ```

use super::{BinOp, Block, BlockId, Cond, Function, Inst, Operand, Terminator, VReg};
use super::{loops, may_fail, place_before, predecessors, rename_inst};
use std::collections::{HashMap, HashSet};

/// Pairs two turns of each loop that qualifies, as the module says, and returns whether any did.
pub(super) fn pair_turns(function: &mut Function) -> bool {
    let preds = predecessors(function);
    let mut found = Vec::new();
    for l in loops(function, &preds) {
        if l.blocks().count() != 1 {
            continue;
        }
        if let Some(preheader) = l.preheader(function, &preds) {
            found.push((l.header, preheader));
        }
    }
    let mut placements = Vec::new();
    for (header, preheader) in found {
        if let Some(blocks) = pair_loop(function, header, preheader) {
            placements.extend(blocks.into_iter().map(|b| (b, header)));
        }
    }
    let any = !placements.is_empty();
    place_before(function, &placements);
    any
}

/// One instruction of the two turns: which turn it came from (0, 1, or 2 for a pair of both)
/// and its index in the loop.
struct Item {
    inst: Inst,
    turn: u8,
    index: usize,
}

/// Pairs the turns of the loop of the one block `header`, which `preheader` goes to, returning
/// the blocks it added before the header, or `None` and changing nothing if the loop does not
/// qualify or nothing in it pairs.
fn pair_loop(function: &mut Function, header: usize, preheader: usize) -> Option<Vec<usize>> {
    let block = &function.blocks[header];
    let Terminator::CmpBranch {
        cond: Cond::Lt,
        float: false,
        lhs: Operand::Reg(counter),
        rhs: bound,
        then: BlockId(then),
        otherwise: exit,
    } = block.term
    else {
        return None;
    };
    let (
        Some(Inst::Binary {
            op: BinOp::Add,
            dst,
            lhs: Operand::Reg(src),
            rhs: Operand::Imm(1),
        }),
        body,
    ) = (
        block.insts.last(),
        &block.insts[..block.insts.len().saturating_sub(1)],
    )
    else {
        return None;
    };
    if then != header || *dst != counter || *src != counter || bound == Operand::Reg(counter) {
        return None;
    }
    let written = |reg: VReg| body.iter().any(|inst| inst.defs().contains(&reg));
    if written(counter) || matches!(bound, Operand::Reg(reg) if written(reg)) {
        return None;
    }
    if !body.iter().all(allowed) || !body.iter().any(pairable) {
        return None;
    }
    // the second turn gets its own vreg for each value a turn makes and only it reads
    let locals = turn_locals(function, header, body);
    let mut next = function.vreg_count;
    let mut fresh: HashMap<VReg, VReg> = HashMap::new();
    for &reg in &locals {
        fresh.insert(reg, VReg(next));
        next += 1;
    }
    let second_counter = VReg(next);
    next += 1;
    let rename_reg = |reg: VReg| fresh.get(&reg).copied().unwrap_or(reg);
    let rename = |operand: Operand| match operand {
        Operand::Reg(reg) if reg == counter => Operand::Reg(second_counter),
        Operand::Reg(reg) => Operand::Reg(rename_reg(reg)),
        imm => imm,
    };
    let mut items: Vec<Item> = body
        .iter()
        .enumerate()
        .map(|(index, inst)| Item {
            inst: inst.clone(),
            turn: 0,
            index,
        })
        .collect();
    items.extend(body.iter().enumerate().map(|(index, inst)| Item {
        inst: rename_inst(inst, &rename_reg, &rename),
        turn: 1,
        index,
    }));
    let strides = strides(function, items.iter().map(|item| &item.inst));
    let written: HashSet<VReg> = items.iter().flat_map(|item| item.inst.defs()).collect();
    let order = Order {
        strides: &strides,
        written: &written,
    };
    let mut paired = false;
    for (index, inst) in body.iter().enumerate() {
        if pairable(inst) {
            paired |= pair_at(&mut items, index, &order);
        }
    }
    // two turns whose floats do not fit in registers at once spill more than pairing saves
    if !paired || float_pressure(&items) > FLOAT_REGISTERS {
        return None;
    }

    // the guard, the paired loop, and the test for a turn left over
    let span = function.blocks[header].term_span;
    let spans = function.blocks[header].spans.clone();
    let depth = function.blocks[header].loop_depth;
    let mut new_reg = || {
        next += 1;
        VReg(next - 1)
    };
    let (ahead, again) = (new_reg(), new_reg());
    let guard = function.blocks.len();
    let pairs = guard + 1;
    let left = guard + 2;
    let add = |dst: VReg, n: i64| Inst::Binary {
        op: BinOp::Add,
        dst,
        lhs: Operand::Reg(counter),
        rhs: Operand::Imm(n),
    };
    let branch = |lhs: VReg, then: usize, otherwise: BlockId| Terminator::CmpBranch {
        cond: Cond::Lt,
        float: false,
        lhs: Operand::Reg(lhs),
        rhs: bound,
        then: BlockId(then),
        otherwise,
    };
    let mut insts = vec![add(second_counter, 1)];
    let mut pair_spans = vec![span];
    for item in items {
        insts.push(item.inst);
        pair_spans.push(spans[item.index]);
    }
    insts.extend([add(counter, 2), add(again, 1)]);
    pair_spans.extend([span, span]);
    function.blocks.push(Block {
        insts: vec![add(ahead, 1)],
        spans: vec![span],
        term: branch(ahead, pairs, BlockId(header)),
        term_span: span,
        loop_depth: depth.saturating_sub(1),
    });
    function.blocks.push(Block {
        insts,
        spans: pair_spans,
        term: branch(again, pairs, BlockId(left)),
        term_span: span,
        loop_depth: depth,
    });
    function.blocks.push(Block {
        insts: Vec::new(),
        spans: Vec::new(),
        term: Terminator::CmpBranch {
            cond: Cond::Lt,
            float: false,
            lhs: Operand::Reg(counter),
            rhs: bound,
            then: BlockId(header),
            otherwise: exit,
        },
        term_span: span,
        loop_depth: depth.saturating_sub(1),
    });
    function.blocks[preheader].term = Terminator::Jump(BlockId(guard));
    function.vreg_count = next;
    Some(vec![guard, pairs, left])
}

/// Returns whether the pass knows what `inst` reads, writes, and may do, so it can move it.
fn allowed(inst: &Inst) -> bool {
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
            | Inst::Compare { .. }
            | Inst::IntToFloat { .. }
            | Inst::DataGet { .. }
            | Inst::DataSet { .. }
            | Inst::Never { .. }
    )
}

/// Returns whether `inst` is worth computing for two turns at once: a square root or a division
/// of floats.
fn pairable(inst: &Inst) -> bool {
    matches!(
        inst,
        Inst::FloatSqrt { .. }
            | Inst::FloatBinary {
                op: BinOp::Div | BinOp::DivUnchecked,
                ..
            }
    )
}

/// Returns the vregs of the loop `body` (of the block `header`) that hold a value of one turn:
/// each written before anything in the body reads it, and read nowhere outside the body.
fn turn_locals(function: &Function, header: usize, body: &[Inst]) -> Vec<VReg> {
    let mut outside: HashSet<VReg> = HashSet::new();
    for (b, block) in function.blocks.iter().enumerate() {
        if b != header {
            outside.extend(block.insts.iter().flat_map(Inst::uses));
        }
        outside.extend(block.term.uses());
    }
    let mut seen: HashSet<VReg> = HashSet::new();
    let mut locals = Vec::new();
    for inst in body {
        for reg in inst.uses() {
            seen.insert(reg);
        }
        for reg in inst.defs() {
            if seen.insert(reg) && !outside.contains(&reg) {
                locals.push(reg);
            }
        }
    }
    locals
}

/// How many floats the two turns may keep in registers at once: x64 allocates `xmm3`-`xmm15`,
/// and arm64 has more.
const FLOAT_REGISTERS: usize = 13;

/// Returns the most floats live at once in `items`, a block that runs again after itself:
/// those live into it, which stay live throughout, as a loop's own values and what it never
/// changes do, plus those written in it before the point and read at or after it.
///
/// A vreg holds a float when a float instruction reads or writes it, or a copy moves it to or
/// from one that does. For example, in `v2 = fsqrt v1; v3 = fmul v2, v1; v4 = copy v3`, `v1` is
/// live into the block and `v2` from its write to its read, so two are live at most.
fn float_pressure(items: &[Item]) -> usize {
    let mut float: HashSet<VReg> = HashSet::new();
    for item in items {
        let regs = item.inst.defs().into_iter().chain(item.inst.uses());
        match &item.inst {
            Inst::FloatBinary { .. }
            | Inst::FloatSqrt { .. }
            | Inst::FloatNeg { .. }
            | Inst::FloatAbs { .. }
            | Inst::FloatPair { .. } => float.extend(regs),
            Inst::IntToFloat { dst, .. } => {
                float.insert(*dst);
            }
            _ => {}
        }
    }
    // a copy holds what it copies
    loop {
        let before = float.len();
        for item in items {
            if let Inst::Copy {
                dst,
                src: Operand::Reg(src),
            } = item.inst
                && (float.contains(&dst) || float.contains(&src))
            {
                float.extend([dst, src]);
            }
        }
        if float.len() == before {
            break;
        }
    }
    let mut written: HashSet<VReg> = HashSet::new();
    let mut live_in: HashSet<VReg> = HashSet::new();
    for item in items {
        live_in.extend(
            item.inst
                .uses()
                .into_iter()
                .filter(|r| !written.contains(r)),
        );
        written.extend(item.inst.defs());
    }
    live_in.retain(|reg| float.contains(reg));
    let last_read: HashMap<VReg, usize> = items
        .iter()
        .enumerate()
        .flat_map(|(at, item)| item.inst.uses().into_iter().map(move |reg| (reg, at)))
        .collect();
    let mut live: HashSet<VReg> = HashSet::new();
    let mut most = 0;
    for (at, item) in items.iter().enumerate() {
        live.retain(|reg| last_read.get(reg).is_some_and(|&last| last >= at));
        for reg in item.inst.defs() {
            if float.contains(&reg) && !live_in.contains(&reg) {
                live.insert(reg);
            }
        }
        most = most.max(live_in.len() + live.len());
    }
    most
}

/// Returns the vregs that only ever hold a multiple of some number, each with it: those every
/// write of which, in `function` and in `more`, is a `mul` by a positive constant, the same one.
///
/// For example, with `v24 = mul v20, 7` the only write of `v24`, it maps `v24` to 7, so the
/// slots at `v24 + 3` and `v124 + 1` differ whenever `v124` maps to 7 too.
fn strides<'a>(function: &'a Function, more: impl Iterator<Item = &'a Inst>) -> HashMap<VReg, i64> {
    let mut strides: HashMap<VReg, Option<i64>> = HashMap::new();
    let all = function
        .blocks
        .iter()
        .flat_map(|block| block.insts.iter())
        .chain(more);
    for inst in all {
        let stride = match inst {
            Inst::Binary {
                op: BinOp::Mul,
                lhs: Operand::Imm(n),
                ..
            }
            | Inst::Binary {
                op: BinOp::Mul,
                rhs: Operand::Imm(n),
                ..
            } if *n > 0 => Some(*n),
            _ => None,
        };
        for reg in inst.defs() {
            let entry = strides.entry(reg).or_insert(stride);
            if *entry != stride {
                *entry = None;
            }
        }
    }
    strides
        .into_iter()
        .filter_map(|(reg, stride)| Some((reg, stride?)))
        .collect()
}

/// A slot an instruction reads or writes: `data[index + offset]`.
#[derive(Clone, Copy)]
struct Slot {
    data: Operand,
    index: Operand,
    offset: usize,
}

/// What [`Order::conflicts`] needs to tell whether two instructions may trade places.
struct Order<'a> {
    strides: &'a HashMap<VReg, i64>,
    /// The vregs the two turns write, so a data pointer that is not among them is the same one
    /// whenever it is read.
    written: &'a HashSet<VReg>,
}

impl Order<'_> {
    /// Returns whether `later` may not move above `earlier`: one reads or writes a vreg the
    /// other writes, both may fail, or one writes a slot the other may read or write.
    fn conflicts(&self, earlier: &Inst, later: &Inst) -> bool {
        let (early_defs, late_defs) = (earlier.defs(), later.defs());
        let overlaps = |regs: &[VReg], others: &[VReg]| regs.iter().any(|r| others.contains(r));
        if overlaps(&later.uses(), &early_defs)
            || overlaps(&late_defs, &earlier.uses())
            || overlaps(&late_defs, &early_defs)
            || (fails(earlier) && fails(later))
        {
            return true;
        }
        match (access(earlier), access(later)) {
            (Some((a, a_writes)), Some((b, b_writes))) if a_writes || b_writes => !self.apart(a, b),
            _ => false,
        }
    }

    /// Returns whether two slots are never the same: in the same data, which no turn moves, at
    /// indexes that are both multiples of one number and offsets that differ below it.
    fn apart(&self, a: Slot, b: Slot) -> bool {
        let (Operand::Reg(data), Operand::Reg(a_index), Operand::Reg(b_index)) =
            (a.data, a.index, b.index)
        else {
            return false;
        };
        let stride = |reg: VReg| self.strides.get(&reg).copied();
        a.data == b.data
            && !self.written.contains(&data)
            && a.offset != b.offset
            && matches!(
                (stride(a_index), stride(b_index)),
                (Some(n), Some(m)) if n == m && (a.offset as i64) < n && (b.offset as i64) < n
            )
    }
}

/// Returns whether `inst` may stop the program.
fn fails(inst: &Inst) -> bool {
    match inst {
        Inst::Never { .. } => true,
        Inst::FloatPair { op, .. } => *op == Some(BinOp::Div),
        _ => may_fail(inst),
    }
}

/// Returns the slot `inst` reads or writes, if it touches memory, and whether it writes it.
fn access(inst: &Inst) -> Option<(Slot, bool)> {
    match *inst {
        Inst::DataGet {
            data,
            index,
            offset,
            ..
        } => Some((
            Slot {
                data,
                index,
                offset,
            },
            false,
        )),
        Inst::DataSet {
            data,
            index,
            offset,
            ..
        } => Some((
            Slot {
                data,
                index,
                offset,
            },
            true,
        )),
        _ => None,
    }
}

/// Pairs the first turn's instruction `index` of the loop with the second turn's, if what the
/// second turn's needs can move above the first's: it fuses the two into one [`Inst::FloatPair`]
/// where the first turn's was, with what it needs right before it, and returns whether it did.
fn pair_at(items: &mut Vec<Item>, index: usize, order: &Order) -> bool {
    let at = |turn: u8| {
        items
            .iter()
            .position(|item| item.turn == turn && item.index == index)
    };
    let (Some(first), Some(second)) = (at(0), at(1)) else {
        return false;
    };
    // what must move with the second turn's instruction, from the last back
    let mut moving = vec![second];
    for i in (first + 1..second).rev() {
        if moving
            .iter()
            .any(|&m| order.conflicts(&items[i].inst, &items[m].inst))
        {
            moving.push(i);
        }
    }
    let (a, b) = (&items[first].inst, &items[second].inst);
    // the pair fails for the first turn before the second, as the turns did
    let fused_apart = !a.uses().iter().any(|r| b.defs().contains(r))
        && !b.uses().iter().any(|r| a.defs().contains(r))
        && a.def() != b.def();
    if !fused_apart
        || moving[1..]
            .iter()
            .any(|&m| order.conflicts(a, &items[m].inst))
    {
        return false;
    }
    let pair = match (a, b) {
        (Inst::FloatSqrt { dst: d0, src: s0 }, Inst::FloatSqrt { dst: d1, src: s1 }) => {
            Inst::FloatPair {
                op: None,
                dsts: [*d0, *d1],
                lhs: [*s0, *s1],
                rhs: [Operand::Imm(0); 2],
            }
        }
        (
            Inst::FloatBinary {
                op,
                dst: d0,
                lhs: l0,
                rhs: r0,
            },
            Inst::FloatBinary {
                dst: d1,
                lhs: l1,
                rhs: r1,
                ..
            },
        ) => Inst::FloatPair {
            op: Some(*op),
            dsts: [*d0, *d1],
            lhs: [*l0, *l1],
            rhs: [*r0, *r1],
        },
        _ => return false,
    };
    moving.sort_unstable();
    let mut taken: Vec<Option<Item>> = std::mem::take(items).into_iter().map(Some).collect();
    let mut ahead: Vec<Item> = moving[..moving.len() - 1]
        .iter()
        .map(|&m| taken[m].take().expect("each moves once"))
        .collect();
    taken[second] = None;
    let fused = Item {
        inst: pair,
        turn: 2,
        index,
    };
    taken[first] = Some(fused);
    for (i, item) in taken.into_iter().enumerate() {
        if i == first {
            items.append(&mut ahead);
        }
        items.extend(item);
    }
    true
}
