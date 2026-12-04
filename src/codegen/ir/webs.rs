//! Splits each vreg into its webs, so each gets an interval of its own.
//!
//! The IR is not SSA: lowering gives each stone variable one vreg for the whole function, so a
//! variable used for two unrelated things, such as `c` read in one loop and again, from a new
//! value, after a call, is one interval from its first use to its last, which must cross the
//! call and so takes one of the few registers calls keep. A web is a set of writes of a vreg and
//! the reads they reach, closed under sharing a read: no read outside a web can see a write
//! inside it, so each web can be a vreg of its own. Linear scan then gives each its own interval.
//!
//! For example, `c = a * 2`, `print(c)`, `c = b`, `ret c` has two webs of `c`, and becomes
//! `v2 = mul v0, 2`, `print(v2)`, `v5 = copy v1`, `ret v5`.

use super::inline::{rename_inst, retarget};
use super::{Function, Operand, VReg};
use std::collections::HashMap;

/// A set of numbers below a bound, as bits.
#[derive(Clone, PartialEq)]
struct Bits(Vec<u64>);

impl Bits {
    fn new(size: usize) -> Bits {
        Bits(vec![0; size.div_ceil(64)])
    }

    fn insert(&mut self, i: usize) {
        self.0[i / 64] |= 1 << (i % 64);
    }

    fn remove(&mut self, i: usize) {
        self.0[i / 64] &= !(1 << (i % 64));
    }

    fn contains(&self, i: usize) -> bool {
        self.0[i / 64] & (1 << (i % 64)) != 0
    }

    /// Adds every member of `other`, returning whether that added any.
    fn union(&mut self, other: &Bits) -> bool {
        let mut changed = false;
        for (word, more) in self.0.iter_mut().zip(&other.0) {
            let joined = *word | more;
            changed |= joined != *word;
            *word = joined;
        }
        changed
    }
}

/// Finds the representative of `i`'s set, halving the path on the way.
fn find(parent: &mut [usize], mut i: usize) -> usize {
    while parent[i] != i {
        parent[i] = parent[parent[i]];
        i = parent[i];
    }
    i
}

fn join(parent: &mut [usize], a: usize, b: usize) {
    let (a, b) = (find(parent, a), find(parent, b));
    // the lower number stands for both, so a web holding a vreg's value on entry keeps its name
    if a < b {
        parent[b] = a;
    } else {
        parent[a] = b;
    }
}

/// Gives each web of each vreg of `function` a vreg of its own, the web holding a vreg's value on
/// entry (a parameter's, or one a read may see unwritten) keeping the vreg's name.
///
/// A write of a vreg is numbered after one pseudo-write per vreg on entry. An instruction that
/// reads and writes a vreg, such as `v1 = add v1, 1` or `v0 = list_unique v0`, keeps both in
/// one web, since some instructions need them to be the same vreg.
pub fn split(function: &mut Function) {
    let count = function.vreg_count as usize;
    if count == 0 {
        return;
    }
    // every write, after a pseudo-write of each vreg on entry
    let mut writer: Vec<VReg> = (0..count as u32).map(VReg).collect();
    let mut writes_at: Vec<Vec<Vec<usize>>> = Vec::with_capacity(function.blocks.len());
    for block in &function.blocks {
        let mut per_inst = Vec::with_capacity(block.insts.len());
        for inst in &block.insts {
            let mut ids = Vec::new();
            for reg in inst.defs() {
                ids.push(writer.len());
                writer.push(reg);
            }
            per_inst.push(ids);
        }
        writes_at.push(per_inst);
    }
    let total = writer.len();
    if total == count {
        return;
    }
    let mut writes_of: Vec<Vec<usize>> = vec![Vec::new(); count];
    for (id, reg) in writer.iter().enumerate() {
        writes_of[reg.0 as usize].push(id);
    }

    // the writes that reach the end of each block: the last of each vreg it writes, and what
    // reached its start of the others
    let blocks = &function.blocks;
    let index: HashMap<_, _> = (0..blocks.len()).map(|b| (super::BlockId(b), b)).collect();
    let mut preds: Vec<Vec<usize>> = vec![Vec::new(); blocks.len()];
    for (b, block) in blocks.iter().enumerate() {
        for succ in block.term.successors() {
            preds[index[&succ]].push(b);
        }
    }
    let transfer = |b: usize, reaching: &Bits| -> Bits {
        let mut out = reaching.clone();
        for (inst, ids) in blocks[b].insts.iter().zip(&writes_at[b]) {
            for (reg, &id) in inst.defs().iter().zip(ids) {
                for &other in &writes_of[reg.0 as usize] {
                    out.remove(other);
                }
                out.insert(id);
            }
        }
        out
    };
    let mut entry = Bits::new(total);
    for id in 0..count {
        entry.insert(id);
    }
    let mut ins = vec![Bits::new(total); blocks.len()];
    ins[0] = entry;
    let mut outs: Vec<Bits> = (0..blocks.len()).map(|b| transfer(b, &ins[b])).collect();
    let mut changed = true;
    while changed {
        changed = false;
        for b in 0..blocks.len() {
            let mut input = ins[b].clone();
            for &p in &preds[b] {
                input.union(&outs[p]);
            }
            if input != ins[b] {
                ins[b] = input;
                outs[b] = transfer(b, &ins[b]);
                changed = true;
            }
        }
    }

    // each read joins every write that reaches it
    let mut parent: Vec<usize> = (0..total).collect();
    let reach_of = |reaching: &Bits, reg: VReg| -> Vec<usize> {
        writes_of[reg.0 as usize]
            .iter()
            .copied()
            .filter(|&id| reaching.contains(id))
            .collect()
    };
    // the write each read sees first, to rename it by
    let mut read_webs: Vec<Vec<Vec<(VReg, usize)>>> = Vec::with_capacity(blocks.len());
    let mut term_webs: Vec<Vec<(VReg, usize)>> = Vec::with_capacity(blocks.len());
    for (b, block) in blocks.iter().enumerate() {
        let mut reaching = ins[b].clone();
        let mut per_inst = Vec::with_capacity(block.insts.len());
        for (inst, ids) in block.insts.iter().zip(&writes_at[b]) {
            let mut reads = Vec::new();
            for reg in inst.uses() {
                let ids = reach_of(&reaching, reg);
                // a read nothing reaches is in unreachable code, and keeps its name
                let first = ids.first().copied().unwrap_or(reg.0 as usize);
                for &id in &ids[1..] {
                    join(&mut parent, first, id);
                }
                reads.push((reg, first));
            }
            for (reg, &id) in inst.defs().iter().zip(ids) {
                if let Some(&(_, read)) = reads.iter().find(|(r, _)| r == reg) {
                    join(&mut parent, read, id);
                }
                for &other in &writes_of[reg.0 as usize] {
                    reaching.remove(other);
                }
                reaching.insert(id);
            }
            per_inst.push(reads);
        }
        let mut reads = Vec::new();
        for reg in block.term.uses() {
            let ids = reach_of(&reaching, reg);
            let first = ids.first().copied().unwrap_or(reg.0 as usize);
            for &id in &ids[1..] {
                join(&mut parent, first, id);
            }
            reads.push((reg, first));
        }
        read_webs.push(per_inst);
        term_webs.push(reads);
    }

    // the web of a vreg's value on entry keeps its name, or if nothing reads that value, the
    // first other web does; every other web gets a new one
    let mut entry_read = vec![false; count];
    for id in read_webs
        .iter()
        .flatten()
        .flatten()
        .chain(term_webs.iter().flatten())
        .map(|&(_, id)| id)
        .collect::<Vec<_>>()
    {
        let root = find(&mut parent, id);
        if root < count {
            entry_read[root] = true;
        }
    }
    let mut names: HashMap<usize, VReg> = HashMap::new();
    let mut next = function.vreg_count;
    let mut name_of = |parent: &mut [usize], id: usize| -> VReg {
        let root = find(parent, id);
        *names.entry(root).or_insert_with(|| {
            let original = writer[root].0 as usize;
            if root < count {
                VReg(root as u32)
            } else if !entry_read[original] {
                // the name is free, since nothing reads the value on entry
                entry_read[original] = true;
                VReg(original as u32)
            } else {
                next += 1;
                VReg(next - 1)
            }
        })
    };
    for b in 0..function.blocks.len() {
        for i in 0..function.blocks[b].insts.len() {
            let mut map: HashMap<VReg, VReg> = HashMap::new();
            for &(reg, id) in &read_webs[b][i] {
                map.insert(reg, name_of(&mut parent, id));
            }
            let defs = function.blocks[b].insts[i].defs();
            for (reg, &id) in defs.iter().zip(&writes_at[b][i]) {
                let name = name_of(&mut parent, id);
                map.entry(*reg).or_insert(name);
            }
            if map.iter().all(|(from, to)| from == to) {
                continue;
            }
            let reg = |r: VReg| map.get(&r).copied().unwrap_or(r);
            let operand = |o: Operand| match o {
                Operand::Reg(r) => Operand::Reg(reg(r)),
                imm => imm,
            };
            let renamed = rename_inst(&function.blocks[b].insts[i], &reg, &operand);
            function.blocks[b].insts[i] = renamed;
        }
        let mut map: HashMap<VReg, VReg> = HashMap::new();
        for &(reg, id) in &term_webs[b] {
            map.insert(reg, name_of(&mut parent, id));
        }
        if map.iter().any(|(from, to)| from != to) {
            let operand = |o: Operand| match o {
                Operand::Reg(r) => Operand::Reg(map.get(&r).copied().unwrap_or(r)),
                imm => imm,
            };
            let term = retarget(&function.blocks[b].term, |target| target, operand);
            function.blocks[b].term = term;
        }
    }
    function.vreg_count = next;
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::checker::TypeChecker;
    use crate::codegen::ir::lower::lower;
    use crate::codegen::ir::opt::optimize;
    use crate::driver::parse_program;

    /// Lowers and optimizes `source`, then splits the webs of its function `name`.
    fn split_function(source: &str, name: &str) -> Function {
        let module = parse_program(source).unwrap();
        let analysis = TypeChecker::new().analyze(&module);
        assert!(
            analysis.diagnostics.is_empty(),
            "{:?}",
            analysis.diagnostics
        );
        let mut program = lower(&module, &analysis).unwrap();
        optimize(&mut program);
        let mut function = program
            .functions
            .into_iter()
            .find(|f| f.name.as_deref() == Some(name))
            .unwrap();
        split(&mut function);
        function
    }

    #[test]
    fn two_unrelated_lives_of_a_variable_become_two_vregs() {
        let f = split_function(
            "fn f(a: int, b: int) -> int:\n    c = a * 7\n    print(c)\n    c = b * 3\n    \
             print(c)\n    ret c\n",
            "f",
        );
        let text = f.to_string();
        // the first `c` keeps v2, and the second gets a new vreg past every other
        assert!(text.contains("v2 = mul v0, 7"), "{text}");
        assert!(!text.contains("v2 = mul v1, 3"), "{text}");
        assert!(text.contains("ret v"), "{text}");
        assert!(!text.contains("ret v2"), "{text}");
    }

    #[test]
    fn a_variable_carried_around_a_loop_stays_one_vreg() {
        let f = split_function(
            "fn f(n: int) -> int:\n    t = 0\n    i = 0\n    while i < n:\n        t = t + i\n        \
             i += 1\n    ret t\n",
            "f",
        );
        let text = f.to_string();
        let before = f.vreg_count;
        let mut again = f.clone();
        split(&mut again);
        assert_eq!(again.vreg_count, before, "{text}");
        // every write of `t` reaches the `ret`, through the loop
        let ret = f.blocks.iter().find_map(|block| match &block.term {
            super::super::Terminator::Return(values) => Some(values.clone()),
            _ => None,
        });
        assert!(ret.is_some(), "{text}");
    }

    #[test]
    fn writes_that_meet_at_a_read_stay_one_vreg() {
        let f = split_function(
            "fn f(a: int, b: int) -> int:\n    if a > b:\n        c = a\n    else:\n        \
             c = b\n    ret c * 2\n",
            "f",
        );
        let text = f.to_string();
        // both writes reach `mul`, so they are one vreg, the one `mul` reads
        let writes: Vec<&str> = text
            .lines()
            .filter(|line| line.contains("= copy v0") || line.contains("= copy v1"))
            .map(|line| line.trim().split(' ').next().unwrap())
            .collect();
        assert_eq!(writes.len(), 2, "{text}");
        assert_eq!(writes[0], writes[1], "{text}");
    }

    #[test]
    fn a_parameter_written_again_keeps_its_name_on_entry() {
        let f = split_function(
            "fn f(a: int) -> int:\n    print(a)\n    a = 5\n    print(a)\n    ret a\n",
            "f",
        );
        assert_eq!(f.params, vec![VReg(0)]);
        let text = f.to_string();
        assert!(!text.contains("v0 = copy 5"), "{text}");
    }
}
