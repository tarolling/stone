//! Lists of bytes: a list of ints or bools that never leaves its function, and that only ever
//! holds values the facts prove are from 0 to 255, keeps one byte for each element rather than a
//! slot of eight. In
//!
//! ```text
//! is_prime = []
//! for i in range(limit + 1):
//!     is_prime.append(1)
//! ```
//!
//! every element is 0 or 1, so the sieve's list takes an eighth of the memory, and its loops
//! touch an eighth of the cache lines.
//!
//! A list ualifies when it is made empty or with room by `stone.list_new` with elements that are
//! not counted, and every vreg that may hold it gets it only from making it, copying it, making
//! it unique, or reserving room in it. Those vregs may only be read to copy the list, make it
//! unique, reserve room in it, append to it, take its length, check an index, read or write an
//! element, take the address of its elements, or release it. Anything else, such as passing it
//! to a function, returning it, printing it, or retaining it, keeps its slots, since the code
//! that reads it there knows only slots. The address of its elements, in turn, may only be read
//! by element reads and writes and by a vector sum. Every value written to it must be a constant
//! from 0 to 255, a comparison's result, or something the facts prove is from 0 to 255 where it
//! is written, which a build with `STONE_VERIFY_FACTS` set then checks.
//!
//! Nothing else refers to such a list, so making it unique does nothing and becomes a copy. Its
//! header is a list's, so its length still counts elements, and `stone.free_list` frees it like
//! any list whose elements are not counted. It is made by `stone.byte_list_new`, grown by
//! `stone.byte_list_append` and `stone.byte_list_reserve`, and read and written by byte loads
//! and stores: an element read with its index checked, `v4 = list_load v0, v3`, becomes the
//! check, the address, and the read, `v5 = element_slot v0, v3, 1`, `v6 = list_data v0`,
//! `v4 = byte_get v6, v5`.

use super::facts::{self, Question};
use super::{Function, Inst, Operand, Options, VReg};
use crate::codegen::ir::{Callee, Cond, RcKind};
use std::collections::{HashMap, HashSet};

/// Where a value is written into a list of bytes: the list's group, the block, the
/// instruction's index, and the value.
struct Write {
    group: usize,
    block: usize,
    at: usize,
    value: Operand,
}

/// Turns every list of `function` that qualifies into a list of bytes, as the module describes,
/// and returns whether it turned any.
pub(super) fn byte_lists(function: &mut Function, options: Options) -> bool {
    let count = function.vreg_count as usize;
    // vregs joined by copies, by making a list unique, and by reserving room, which hold the
    // same list or the same address
    let mut parent: Vec<usize> = (0..count).collect();
    fn find(parent: &mut [usize], mut i: usize) -> usize {
        while parent[i] != i {
            parent[i] = parent[parent[i]];
            i = parent[i];
        }
        i
    }
    let mut made = Vec::new();
    for block in &function.blocks {
        for inst in &block.insts {
            let joined = match inst {
                Inst::Copy {
                    dst,
                    src: Operand::Reg(src),
                }
                | Inst::ListUnique {
                    dst,
                    src: Operand::Reg(src),
                    ..
                } => Some((*dst, *src)),
                Inst::Call {
                    dsts,
                    callee: Callee::Runtime("stone.list_reserve"),
                    args,
                } if dsts.len() == 1 => match args.first() {
                    Some(Operand::Reg(src)) => Some((dsts[0], *src)),
                    _ => None,
                },
                _ => None,
            };
            if let Some((a, b)) = joined {
                let (a, b) = (
                    find(&mut parent, a.0 as usize),
                    find(&mut parent, b.0 as usize),
                );
                parent[a] = b;
            }
            if let Some(dst) = new_list(inst) {
                made.push(dst);
            }
        }
    }
    if made.is_empty() {
        return false;
    }
    let mut root = |v: VReg| find(&mut parent, v.0 as usize);
    let lists: HashSet<usize> = made.iter().map(|&dst| root(dst)).collect();
    // the group of each address of a list's elements, by its own root
    let mut data: HashMap<usize, usize> = HashMap::new();
    for block in &function.blocks {
        for inst in &block.insts {
            if let Inst::ListData {
                dst,
                list: Operand::Reg(list),
            } = inst
                && lists.contains(&root(*list))
            {
                data.insert(root(*dst), root(*list));
            }
        }
    }
    let bools = bools(function);
    let mut bad: HashSet<usize> = HashSet::new();
    // a vreg that would be both a list and the address of one's elements
    for (address, list) in &data {
        if lists.contains(address) {
            bad.insert(*list);
        }
    }
    let mut writes: Vec<Write> = Vec::new();
    let (mut retained, mut uniqued) = (HashSet::new(), HashSet::new());
    for (b, block) in function.blocks.iter().enumerate() {
        for (at, inst) in block.insts.iter().enumerate() {
            let group = |v: &Operand, root: &mut dyn FnMut(VReg) -> usize| match v {
                Operand::Reg(v) => {
                    let r = root(*v);
                    lists.contains(&r).then_some(r)
                }
                Operand::Imm(_) => None,
            };
            let address = |v: &Operand, root: &mut dyn FnMut(VReg) -> usize| match v {
                Operand::Reg(v) => data.get(&root(*v)).copied(),
                Operand::Imm(_) => None,
            };
            // what this instruction lets through: the list or address it may read, and a value
            // it writes into that list
            let (allowed, written): (Option<usize>, Option<Operand>) = match inst {
                Inst::ListUnique { src, .. } => {
                    let g = group(src, &mut root);
                    uniqued.extend(g);
                    (g, None)
                }
                Inst::Copy { src, .. } => (group(src, &mut root).or(address(src, &mut root)), None),
                Inst::ListLen { list, .. } | Inst::ListData { list, .. } => {
                    (group(list, &mut root), None)
                }
                Inst::ElementSlot { list, width: 1, .. }
                | Inst::ListLoad { list, .. }
                | Inst::ListGet { list, .. } => (group(list, &mut root), None),
                Inst::ListStore {
                    old: None,
                    list,
                    value,
                    ..
                }
                | Inst::ListSet { list, value, .. }
                | Inst::ListInit { list, value, .. } => (group(list, &mut root), Some(*value)),
                Inst::DataGet { data, .. } | Inst::IntSum { data, .. } => {
                    (address(data, &mut root), None)
                }
                Inst::DataSet { data, value, .. } => (address(data, &mut root), Some(*value)),
                Inst::Release {
                    src,
                    kind: RcKind::List,
                } => (group(src, &mut root), None),
                // another holder, as a `for` loop over the list is, which is fine as long as
                // nothing makes the list unique, so no write could have had to copy it
                Inst::Retain { src } => {
                    let g = group(src, &mut root);
                    retained.extend(g);
                    (g, None)
                }
                Inst::Call {
                    dsts,
                    callee: Callee::Runtime("stone.list_reserve"),
                    args,
                } if dsts.len() == 1 => (args.first().and_then(|a| group(a, &mut root)), None),
                Inst::Call {
                    dsts,
                    callee: Callee::Runtime("stone.list_append"),
                    args,
                } if dsts.is_empty() && args.len() == 2 => {
                    (group(&args[0], &mut root), Some(args[1]))
                }
                _ => (None, None),
            };
            // every list or address the instruction reads beyond the one it may
            let mut reads: Vec<usize> = inst
                .operands()
                .iter()
                .filter_map(|v| group(v, &mut root).or(address(v, &mut root)))
                .collect();
            if let Some(allowed) = allowed
                && let Some(at) = reads.iter().position(|&g| g == allowed)
            {
                reads.remove(at);
            }
            bad.extend(reads);
            // a list made otherwise than these ways, which another vreg of its group holds
            for dst in inst.defs() {
                let r = root(dst);
                let kept = match inst {
                    _ if new_list(inst) == Some(dst) => true,
                    // a variable holds nothing before it holds the list
                    Inst::Copy {
                        src: Operand::Imm(0),
                        ..
                    } => true,
                    Inst::Copy { src, .. } | Inst::ListUnique { src, .. } => {
                        group(src, &mut root) == Some(r) || address(src, &mut root).is_some()
                    }
                    Inst::Call {
                        callee: Callee::Runtime("stone.list_reserve"),
                        args,
                        ..
                    } => args.first().and_then(|a| group(a, &mut root)) == Some(r),
                    Inst::ListData { list, .. } => group(list, &mut root).is_some(),
                    _ => false,
                };
                if lists.contains(&r) && !kept {
                    bad.insert(r);
                }
                if let Some(&g) = data.get(&r)
                    && !kept
                {
                    bad.insert(g);
                }
            }
            if let (Some(group), Some(value)) = (allowed, written) {
                match value {
                    Operand::Imm(n) if (0..=255).contains(&n) => {}
                    Operand::Reg(v) if bools.contains(&v) => {}
                    Operand::Reg(v) if lists.contains(&root(v)) || data.contains_key(&root(v)) => {
                        bad.insert(group);
                    }
                    Operand::Reg(_) => writes.push(Write {
                        group,
                        block: b,
                        at,
                        value,
                    }),
                    Operand::Imm(_) => {
                        bad.insert(group);
                    }
                }
            }
        }
        // a list a terminator reads leaves the function or decides where it goes
        for operand in block.term.operands() {
            if let Operand::Reg(v) = operand {
                let r = root(v);
                if lists.contains(&r) {
                    bad.insert(r);
                }
                if let Some(&g) = data.get(&r) {
                    bad.insert(g);
                }
            }
        }
    }
    bad.extend(retained.intersection(&uniqued));
    // the values the facts must prove fit in a byte
    let asked: Vec<&Write> = writes.iter().filter(|w| !bad.contains(&w.group)).collect();
    let questions: Vec<(usize, usize, Question)> = asked
        .iter()
        .map(|w| {
            let question = Question::Between {
                value: w.value,
                low: 0,
                high: 255,
            };
            (w.block, w.at, question)
        })
        .collect();
    let proven = facts::answer(function, &questions);
    for (w, proven) in asked.iter().zip(&proven) {
        if !proven {
            bad.insert(w.group);
        }
    }
    let chosen: HashSet<usize> = lists.difference(&bad).copied().collect();
    if chosen.is_empty() {
        return false;
    }
    let checked: HashSet<(usize, usize)> = asked
        .iter()
        .filter(|w| chosen.contains(&w.group))
        .map(|w| (w.block, w.at))
        .collect();
    // every vreg that holds a chosen list or the address of its elements
    let bytes: HashSet<VReg> = (0..count as u32)
        .map(VReg)
        .filter(|&v| {
            let r = root(v);
            chosen.contains(&r) || data.get(&r).is_some_and(|g| chosen.contains(g))
        })
        .collect();
    let ours = |v: &Operand| matches!(v, Operand::Reg(v) if bytes.contains(v));
    for b in 0..function.blocks.len() {
        let block = std::mem::take(&mut function.blocks[b].insts);
        let spans = std::mem::take(&mut function.blocks[b].spans);
        let mut insts = Vec::with_capacity(block.len());
        let mut kept_spans = Vec::with_capacity(block.len());
        for (at, (inst, span)) in block.into_iter().zip(spans).enumerate() {
            let mut out = Vec::new();
            if options.verify && checked.contains(&(b, at)) {
                let value = match &inst {
                    Inst::ListStore { value, .. }
                    | Inst::ListSet { value, .. }
                    | Inst::ListInit { value, .. }
                    | Inst::DataSet { value, .. } => *value,
                    Inst::Call { args, .. } => args[1],
                    _ => unreachable!("only writes are checked"),
                };
                for (cond, bound) in [(Cond::Lt, 0), (Cond::Gt, 255)] {
                    out.push(Inst::Never {
                        cond,
                        float: false,
                        lhs: value,
                        rhs: Operand::Imm(bound),
                        what: "bytes",
                    });
                }
            }
            out.extend(rewrite(function, inst, &ours));
            kept_spans.extend(std::iter::repeat_n(span, out.len()));
            insts.extend(out);
        }
        function.blocks[b].insts = insts;
        function.blocks[b].spans = kept_spans;
    }
    true
}

/// Returns the list `inst` makes, if it makes one that a list of bytes may start as: one of a
/// single value each, none of them counted.
fn new_list(inst: &Inst) -> Option<VReg> {
    match inst {
        Inst::Call {
            dsts,
            callee: Callee::Runtime("stone.list_new"),
            args,
        } if dsts.len() == 1 && args.len() == 2 && args[1] == Operand::Imm(0) => Some(dsts[0]),
        _ => None,
    }
}

/// Returns the vregs that only ever hold a comparison's result, 0 or 1.
fn bools(function: &Function) -> HashSet<VReg> {
    let mut compared = HashSet::new();
    let mut other = HashSet::new();
    for inst in function.blocks.iter().flat_map(|block| &block.insts) {
        for dst in inst.defs() {
            match inst {
                Inst::Compare { .. } => compared.insert(dst),
                _ => other.insert(dst),
            };
        }
    }
    for param in &function.params {
        other.insert(*param);
    }
    compared.difference(&other).copied().collect()
}

/// Returns what `inst` becomes when the lists and addresses `ours` says are of bytes: their
/// making, growing, and element reads and writes turned into those of bytes, and making them
/// unique into copies.
fn rewrite(function: &mut Function, inst: Inst, ours: &dyn Fn(&Operand) -> bool) -> Vec<Inst> {
    let mut fresh = || {
        let v = VReg(function.vreg_count);
        function.vreg_count += 1;
        v
    };
    match inst {
        Inst::Call {
            dsts,
            callee: Callee::Runtime(label),
            args,
        } if args.first().is_some_and(ours)
            || dsts.first().is_some_and(|d| ours(&Operand::Reg(*d))) =>
        {
            let label = match label {
                "stone.list_new" => "stone.byte_list_new",
                "stone.list_append" => "stone.byte_list_append",
                "stone.list_reserve" => "stone.byte_list_reserve",
                other => other,
            };
            vec![Inst::Call {
                dsts,
                callee: Callee::Runtime(label),
                args,
            }]
        }
        Inst::ListUnique { dst, src, .. } if ours(&src) => vec![Inst::Copy { dst, src }],
        Inst::ListLoad { dst, list, index } if ours(&list) => {
            let (slot, data) = (fresh(), fresh());
            vec![
                Inst::ElementSlot {
                    dst: slot,
                    list,
                    index,
                    width: 1,
                },
                Inst::ListData { dst: data, list },
                Inst::DataGet {
                    dst,
                    data: Operand::Reg(data),
                    index: Operand::Reg(slot),
                    offset: 0,
                    bytes: true,
                },
            ]
        }
        Inst::ListStore {
            old: None,
            list,
            index,
            value,
        } if ours(&list) => {
            let (slot, data) = (fresh(), fresh());
            vec![
                Inst::ElementSlot {
                    dst: slot,
                    list,
                    index,
                    width: 1,
                },
                Inst::ListData { dst: data, list },
                Inst::DataSet {
                    data: Operand::Reg(data),
                    index: Operand::Reg(slot),
                    value,
                    offset: 0,
                    bytes: true,
                },
            ]
        }
        Inst::ListGet {
            dst,
            list,
            index,
            offset,
        } if ours(&list) => {
            let data = fresh();
            vec![
                Inst::ListData { dst: data, list },
                Inst::DataGet {
                    dst,
                    data: Operand::Reg(data),
                    index,
                    offset,
                    bytes: true,
                },
            ]
        }
        Inst::ListSet {
            list,
            index,
            value,
            offset,
        } if ours(&list) => {
            let data = fresh();
            vec![
                Inst::ListData { dst: data, list },
                Inst::DataSet {
                    data: Operand::Reg(data),
                    index,
                    value,
                    offset,
                    bytes: true,
                },
            ]
        }
        Inst::ListInit { list, index, value } if ours(&list) => {
            let data = fresh();
            vec![
                Inst::ListData { dst: data, list },
                Inst::DataSet {
                    data: Operand::Reg(data),
                    index: Operand::Imm(index as i64),
                    value,
                    offset: 0,
                    bytes: true,
                },
            ]
        }
        Inst::DataGet {
            dst,
            data,
            index,
            offset,
            ..
        } if ours(&data) => vec![Inst::DataGet {
            dst,
            data,
            index,
            offset,
            bytes: true,
        }],
        Inst::DataSet {
            data,
            index,
            value,
            offset,
            ..
        } if ours(&data) => vec![Inst::DataSet {
            data,
            index,
            value,
            offset,
            bytes: true,
        }],
        Inst::IntSum {
            sum,
            done,
            data,
            from,
            to,
            ..
        } if ours(&data) => vec![Inst::IntSum {
            sum,
            done,
            data,
            from,
            to,
            bytes: true,
        }],
        inst => vec![inst],
    }
}
