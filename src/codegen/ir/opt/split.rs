//! Values given loops of their own: a value that lives across calls takes one of the few
//! registers calls keep, or a spill slot when those run out, for its whole life, so a loop that
//! calls nothing but reads it pays for calls elsewhere on every turn. In
//!
//! ```text
//! print("start")
//! for x in xs:
//!     t += x * k
//! print("end")
//! ret t * k
//! ```
//!
//! `k` and `t` live across both prints, so on x64 neither may be in a vector register, which calls
//! clobber, and each turn moves them into one and back. Given the loop a copy of each, as
//! `k2 = copy k` before it and `t = copy t2` on each way out, the copies cross no call, so they
//! get whatever register suits them, while `k` and `t` keep the values across the calls and are
//! not read in the loop at all.
//!
//! Only the vregs the caller asks about are split, and only around loops that call nothing and lie
//! in no larger such loop, each with one block before it that goes only to its header. The
//! backends ask about the vregs that a first allocation put in memory, or that hold floats and
//! cross a call, and allocate again when anything was split.

use super::{Block, BlockId, Function, Inst, Operand, Terminator, VReg};
use super::{loops, place_before, predecessors};
use crate::codegen::ir::inline::{rename_inst, retarget};
use crate::codegen::ir::liveness::block_liveness;
use std::collections::{HashMap, HashSet};

/// Returns `function` with each vreg of `wanted` that a loop calling nothing reads or writes
/// replaced in that loop by a copy of its own, as the module says, or `None` if no such loop
/// reads or writes one.
///
/// For example, with `wanted` holding `v1`, a loop that reads `v1` and calls nothing reads
/// `v9 = copy v1` instead, made in the block before the loop.
pub fn split_around_calls(function: &Function, wanted: &HashSet<VReg>) -> Option<Function> {
    if wanted.is_empty() {
        return None;
    }
    let preds = predecessors(function);
    let all = loops(function, &preds);
    let calls = |body: &[bool]| {
        body.iter()
            .enumerate()
            .filter(|(_, inside)| **inside)
            .any(|(b, _)| function.blocks[b].insts.iter().any(Inst::is_call))
    };
    // loops that call nothing and lie in no larger such loop, outermost first
    let mut chosen: Vec<(Vec<bool>, usize, usize)> = Vec::new();
    for l in all.iter().rev() {
        if calls(&l.body) {
            continue;
        }
        let inside_chosen = chosen.iter().any(|(body, _, _)| body[l.header]);
        if inside_chosen {
            continue;
        }
        let Some(preheader) = l.preheader(function, &preds) else {
            continue;
        };
        chosen.push((l.body.clone(), l.header, preheader));
    }
    if chosen.is_empty() {
        return None;
    }
    let (live_in, _) = block_liveness(function);
    let mut out = function.clone();
    let mut changed = false;
    // blocks to add on ways out, with the block each goes before
    let mut exits: Vec<(Block, usize)> = Vec::new();
    for (body, header, preheader) in &chosen {
        let mut touched: Vec<VReg> = Vec::new();
        for (b, block) in function.blocks.iter().enumerate() {
            if !body[b] {
                continue;
            }
            for reg in block.insts.iter().flat_map(|inst| {
                let mut regs = inst.uses();
                regs.extend(inst.defs());
                regs
            }) {
                if wanted.contains(&reg) && !touched.contains(&reg) {
                    touched.push(reg);
                }
            }
            for reg in block.term.uses() {
                if wanted.contains(&reg) && !touched.contains(&reg) {
                    touched.push(reg);
                }
            }
        }
        if touched.is_empty() {
            continue;
        }
        touched.sort();
        let mut renamed: HashMap<VReg, VReg> = HashMap::new();
        for &reg in &touched {
            renamed.insert(reg, VReg(out.vreg_count));
            out.vreg_count += 1;
        }
        let span = function.blocks[*preheader].term_span;
        // the copies before the loop, of what it reads on entry
        for &reg in &touched {
            if live_in[*header].contains(reg) {
                let block = &mut out.blocks[*preheader];
                block.insts.push(Inst::Copy {
                    dst: renamed[&reg],
                    src: Operand::Reg(reg),
                });
                block.spans.push(span);
            }
        }
        let rename = |reg: VReg| renamed.get(&reg).copied().unwrap_or(reg);
        let written: HashSet<VReg> = touched
            .iter()
            .copied()
            .filter(|reg| {
                body.iter()
                    .enumerate()
                    .filter(|(_, inside)| **inside)
                    .any(|(b, _)| {
                        function.blocks[b]
                            .insts
                            .iter()
                            .any(|inst| inst.defs().contains(reg))
                    })
            })
            .collect();
        for (b, inside) in body.iter().enumerate() {
            if !*inside {
                continue;
            }
            let block = &mut out.blocks[b];
            for inst in &mut block.insts {
                *inst = rename_inst(inst, &rename, &|operand| match operand {
                    Operand::Reg(reg) => Operand::Reg(rename(reg)),
                    imm => imm,
                });
            }
            block.term = retarget(
                &block.term,
                |target| target,
                |operand| match operand {
                    Operand::Reg(reg) => Operand::Reg(rename(reg)),
                    imm => imm,
                },
            );
            // the copies back, on each way out to a block that reads what the loop wrote
            let mut succs = function.blocks[b].term.successors();
            succs.dedup();
            for BlockId(succ) in succs {
                if body[succ] {
                    continue;
                }
                let back: Vec<VReg> = written
                    .iter()
                    .copied()
                    .filter(|reg| live_in[succ].contains(*reg))
                    .collect();
                if back.is_empty() {
                    continue;
                }
                let mut back = back;
                back.sort();
                let new = function.blocks.len() + exits.len();
                let span = function.blocks[b].term_span;
                let insts: Vec<Inst> = back
                    .iter()
                    .map(|reg| Inst::Copy {
                        dst: *reg,
                        src: Operand::Reg(renamed[reg]),
                    })
                    .collect();
                exits.push((
                    Block {
                        spans: vec![span; insts.len()],
                        insts,
                        term: Terminator::Jump(BlockId(succ)),
                        term_span: span,
                        loop_depth: function.blocks[succ].loop_depth,
                    },
                    succ,
                ));
                let block = &mut out.blocks[b];
                block.term = retarget(
                    &block.term,
                    |BlockId(t)| BlockId(if t == succ { new } else { t }),
                    |operand| operand,
                );
            }
        }
        changed = true;
    }
    if !changed {
        return None;
    }
    let placements: Vec<(usize, usize)> = exits
        .iter()
        .enumerate()
        .map(|(i, (_, before))| (function.blocks.len() + i, *before))
        .collect();
    out.blocks.extend(exits.into_iter().map(|(block, _)| block));
    place_before(&mut out, &placements);
    Some(out)
}
