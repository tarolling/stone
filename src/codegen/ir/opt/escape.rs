//! Values that live on the stack: an enum value that a function makes, reads, and lets go of,
//! without anything else ever holding it, as the boxed value in
//!
//! ```text
//! enum Shape:
//!     Leaf(int)
//!     Pair(Shape, Shape)
//!
//! for i in range(n):
//!     s = Pair(Leaf(i), Leaf(i + 1))
//!     match s:
//!         ...
//! ```
//!
//! needs no memory from the heap: it can live in the function's frame, and the frame's room serves
//! each turn of the loop, since each turn's value is gone before the next is made.
//!
//! The pass works on webs: vregs joined by copies, which together are one variable's values. A
//! `stone.enum_new` call moves to the frame when its web keeps every value it holds there:
//!
//! - Each of the web's vregs is written only by copies within the web, by null, or by such calls,
//!   so the web holds nothing else, and none is a parameter.
//! - The web is only filled (`field_init` into it, of something else), read for fields and tags,
//!   copied, retained, and released: never stored anywhere, passed to a call, or returned. So
//!   nothing but the web ever holds one of its values, and none outlives the function.
//! - No vreg of the web is live just before the call, so no value the call made before is still
//!   needed when it makes the next in the same room.
//!
//! Two steps come first. Each vreg is split into its webs ([`webs::split`]), so a variable's first
//! null, read by the release before its first value, is a web apart from its values. And
//! `x = node(...)` makes the new value before it releases the old, which leaves the old value's
//! vreg live at the call: when only the new value's `field_init`s come between, the release moves
//! above the call, since nothing between can see the old value.
//!
//! Each value keeps its count, so the releases that would have freed it still release what its
//! slots hold, and a value something leaked is just left behind, as on the heap. Freeing a value
//! whose header says it is in a frame gives no memory back (see [`Inst::StackEnum`]).
//!
//! A frame has room for at most [`MOST_BYTES`] bytes of such values, so 1,000 nested calls still
//! fit on a stack, and each has at most [`MOST_SLOTS`] slots.

use super::{Callee, Function, Inst, Operand, VReg};
use crate::codegen::ir::RcKind;
use crate::codegen::ir::liveness::block_liveness;
use crate::codegen::ir::webs;

/// The most slots a value made in a frame has.
const MOST_SLOTS: usize = 16;

/// The most bytes of a frame that values made in it take.
const MOST_BYTES: usize = 1024;

/// The bytes before a value's first slot: its allocator header, its count, its tag, and the
/// kinds of its slots.
const HEADER_BYTES: usize = 32;

/// Moves every `stone.enum_new` whose value never leaves the function's frame into it, as the
/// module says, and returns whether it moved any.
///
/// For example, `v3 = call stone.enum_new(1, 15, 2)` becomes `v3 = stack_enum 1, 15, 2 @0`.
pub(super) fn stack_values(function: &mut Function) -> bool {
    let mut insts = function.blocks.iter().flat_map(|block| &block.insts);
    if !insts.any(|inst| site(inst).is_some()) {
        return false;
    }
    // the values of a variable that never meet are separate webs, as its first null and the next
    webs::split(function);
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
    let web = |reg: VReg| root[reg.0 as usize] as usize;

    // whether something else writes or holds a value of each web, by root
    let mut leaves = vec![false; size];
    for param in &function.params {
        leaves[web(*param)] = true;
    }
    for block in &function.blocks {
        for inst in &block.insts {
            let brings = match inst {
                Inst::Copy {
                    src: Operand::Reg(_) | Operand::Imm(0),
                    ..
                } => true,
                _ => site(inst).is_some(),
            };
            if !brings {
                for def in inst.defs() {
                    leaves[web(def)] = true;
                }
            }
            for reg in inst.uses() {
                if !keeps(inst, reg) {
                    leaves[web(reg)] = true;
                }
            }
        }
        for reg in block.term.uses() {
            leaves[web(reg)] = true;
        }
    }

    // a variable's old value is released after its new one is made, which can go first
    for block in &mut function.blocks {
        let mut i = 0;
        while i < block.insts.len() {
            if let Some((dst, ..)) = site(&block.insts[i])
                && !leaves[web(dst)]
            {
                let mut j = i + 1;
                while matches!(&block.insts[j..], [Inst::FieldInit { value, .. }, ..]
                    if *value == Operand::Reg(dst))
                {
                    j += 1;
                }
                if let Some(Inst::Release {
                    src: Operand::Reg(old),
                    kind: RcKind::Enum,
                }) = block.insts.get(j)
                    && *old != dst
                    && web(*old) == web(dst)
                {
                    let release = block.insts.remove(j);
                    let span = block.spans.remove(j);
                    block.insts.insert(i, release);
                    block.spans.insert(i, span);
                    i += 1;
                }
            }
            i += 1;
        }
    }

    // the calls whose web nothing still needs just before them, by block and position
    let (_, live_out) = block_liveness(function);
    let mut moved: Vec<(usize, usize)> = Vec::new();
    for (b, (block, live_out)) in function.blocks.iter().zip(live_out).enumerate() {
        let mut live = live_out;
        for reg in block.term.uses() {
            live.insert(reg);
        }
        for (i, inst) in block.insts.iter().enumerate().rev() {
            for def in inst.defs() {
                live.remove(def);
            }
            for reg in inst.uses() {
                live.insert(reg);
            }
            if let Some((dst, _, _, slots)) = site(inst) {
                let root = web(dst);
                if !leaves[root] && slots <= MOST_SLOTS && !live.iter().any(|reg| web(reg) == root)
                {
                    moved.push((b, i));
                }
            }
        }
    }
    moved.sort_unstable();

    let mut at = 0;
    for (b, i) in moved {
        let inst = &mut function.blocks[b].insts[i];
        let Some((dst, tag, kinds, slots)) = site(inst) else {
            unreachable!("only calls of stone.enum_new move")
        };
        let bytes = HEADER_BYTES + 8 * slots.next_multiple_of(2);
        if at + bytes > MOST_BYTES {
            break;
        }
        *inst = Inst::StackEnum {
            dst,
            tag,
            kinds,
            slots,
            at,
        };
        at += bytes;
    }
    at > 0
}

/// Returns the vreg, tag, slot kinds, and number of slots of `inst` if it is a call of
/// `stone.enum_new` with known kinds and size.
///
/// For example, `v3 = call stone.enum_new(v2, 15, 2)` gives `v3`, `v2`, 15, and 2.
fn site(inst: &Inst) -> Option<(VReg, Operand, i64, usize)> {
    match inst {
        Inst::Call {
            dsts,
            callee: Callee::Runtime("stone.enum_new"),
            args,
        } => match (dsts.as_slice(), args.as_slice()) {
            ([dst], [tag, Operand::Imm(kinds), Operand::Imm(slots)]) if *slots >= 0 => {
                Some((*dst, *tag, *kinds, *slots as usize))
            }
            _ => None,
        },
        _ => None,
    }
}

/// Whether `inst` reads `reg` in a way that keeps its value in its own web: filling it, reading
/// a field or its tag, copying it, or counting it.
///
/// For example, `v2 = field_get v1, 0` keeps `v1`, while `field_init v4[0], v1` stores it.
fn keeps(inst: &Inst, reg: VReg) -> bool {
    let at = |operand: &Operand| *operand == Operand::Reg(reg);
    match inst {
        Inst::Copy { .. } | Inst::Retain { .. } => true,
        Inst::Release { kind, .. } => *kind == RcKind::Enum,
        Inst::FieldInit { value, src, .. } => at(value) && !at(src),
        Inst::FieldGet { value, .. } | Inst::EnumTag { value, .. } => at(value),
        _ => false,
    }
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
