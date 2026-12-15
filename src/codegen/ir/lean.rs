//! Calls that pass values through: a function that returns a parameter it never writes, at the
//! same position on every `ret`, gets a copy without that result (and without the parameter,
//! if nothing else reads it), and every direct call of it calls the copy, keeping its own value
//! where the result went.
//!
//! A method that changes `self` takes every leaf of its receiver and gives every leaf back, so
//! `self.count += 1` on a struct of 30 leaves moves 60 values. Its untouched leaves come back as
//! the very parameter vregs they arrived in, so after this pass the call moves only what the
//! method reads or writes. Counting is unchanged, since the callee gave back the reference it
//! was given, and the call stays, so call depth and call chains are as before.

use super::{Callee, Function, Inst, Operand, Program, Terminator, VReg};
use std::collections::{HashMap, HashSet};

/// Returns the label of the copy of the function labeled `label` that [`lean`] makes. The last
/// segment starts with a digit, as no type in a label and no stone name does.
///
/// For example, `Acc.bump`'s copy is `Acc.bump..0lean`.
pub fn lean_label(label: &str) -> String {
    format!("{label}..0lean")
}

/// Gives every function that passes parameters through a lean copy and calls it wherever a
/// direct call can, dropping the original when nothing else names it.
///
/// Functions are planned callees first, each after its own calls go to their copies, so a
/// method that calls another on `self` passes through what that one does. A call around a
/// cycle is retargeted once every plan is known.
pub fn lean(program: &mut Program) {
    let mut plans: HashMap<String, Plan> = HashMap::new();
    let mut copies = Vec::new();
    for index in super::opt::callees_first(program) {
        let function = &mut program.functions[index];
        retarget(function, &plans);
        let Some(name) = function.name.clone() else {
            continue;
        };
        if let Some(plan) = plan(function) {
            copies.push(lean_copy(function, &plan));
            plans.insert(name, plan);
        }
    }
    if plans.is_empty() {
        return;
    }
    program.functions.extend(copies);
    for function in &mut program.functions {
        retarget(function, &plans);
    }
    remove_unnamed(program, &plans);
}

/// What a function passes through, as [`plan`] finds it.
#[derive(Debug)]
struct Plan {
    /// For each result, the parameter it gives back untouched, if it does.
    through: Vec<Option<usize>>,
    /// Whether the copy still takes each parameter, since something besides those results
    /// reads it.
    kept: Vec<bool>,
}

/// Which parameter's value each vreg holds at a point, through copies alone.
type Origins = HashMap<VReg, usize>;

/// Finds which results of `function` give back a parameter untouched, or `None` if none do or
/// the function is one this pass leaves alone: `main`, a helper, and a function whose
/// preconditions callers may prove (whose copies other passes find by label).
fn plan(function: &Function) -> Option<Plan> {
    let name = function.name.as_ref()?;
    if function.helper
        || !function.preconditions.is_empty()
        || name.ends_with(&lean_label(""))
        || name.ends_with(&super::proven_label(""))
    {
        return None;
    }
    let first = function.blocks.iter().find_map(|block| match &block.term {
        Terminator::Return(values) => Some(values.len()),
        _ => None,
    })?;
    let same_length = function.blocks.iter().all(|block| match &block.term {
        Terminator::Return(values) => values.len() == first,
        _ => true,
    });
    if !same_length {
        return None;
    }
    let outs = origins(function);
    let returns: Vec<(&Vec<Operand>, &Origins)> = function
        .blocks
        .iter()
        .zip(&outs)
        .filter_map(|(block, out)| match (&block.term, out) {
            (Terminator::Return(values), Some(out)) => Some((values, out)),
            _ => None,
        })
        .collect();
    if returns.is_empty() {
        return None;
    }
    let through: Vec<Option<usize>> = (0..first)
        .map(|j| {
            let origin = |(values, out): &(&Vec<Operand>, &Origins)| match values[j] {
                Operand::Reg(reg) => out.get(&reg).copied(),
                Operand::Imm(_) => None,
            };
            let i = origin(&returns[0])?;
            returns
                .iter()
                .all(|ret| origin(ret) == Some(i))
                .then_some(i)
        })
        .collect();
    if through.iter().all(Option::is_none) {
        return None;
    }
    let needed = needed(function, &through);
    let kept = function
        .params
        .iter()
        .map(|param| needed.contains(param))
        .collect();
    Some(Plan { through, kept })
}

/// Returns, for each block of `function`, which parameter's value each vreg holds at its end,
/// or `None` for a block no path reaches. A vreg holds one only through copies from the
/// parameter's own vreg, on every path.
fn origins(function: &Function) -> Vec<Option<Origins>> {
    let count = function.blocks.len();
    let mut ins: Vec<Option<Origins>> = vec![None; count];
    let mut outs: Vec<Option<Origins>> = vec![None; count];
    if count == 0 {
        return outs;
    }
    ins[0] = Some(
        function
            .params
            .iter()
            .enumerate()
            .map(|(i, param)| (*param, i))
            .collect(),
    );
    let mut work: Vec<usize> = vec![0];
    while let Some(b) = work.pop() {
        let Some(mut state) = ins[b].clone() else {
            continue;
        };
        for inst in &function.blocks[b].insts {
            match inst {
                Inst::Copy {
                    dst,
                    src: Operand::Reg(src),
                } => match state.get(src).copied() {
                    Some(i) => {
                        state.insert(*dst, i);
                    }
                    None => {
                        state.remove(dst);
                    }
                },
                inst => {
                    for def in inst.defs() {
                        state.remove(&def);
                    }
                }
            }
        }
        for next in function.blocks[b].term.successors() {
            let merged = match &ins[next.0] {
                None => state.clone(),
                Some(old) => old
                    .iter()
                    .filter(|(reg, i)| state.get(reg) == Some(i))
                    .map(|(reg, i)| (*reg, *i))
                    .collect(),
            };
            if ins[next.0].as_ref() != Some(&merged) {
                ins[next.0] = Some(merged);
                work.push(next.0);
            }
        }
        outs[b] = Some(state);
    }
    outs
}

/// Returns the vregs of `function` whose values matter once the results `through` names are
/// gone: those any instruction but a copy reads, any terminator reads but at a dropped result,
/// and those copied into a needed one.
fn needed(function: &Function, through: &[Option<usize>]) -> HashSet<VReg> {
    let mut needed: HashSet<VReg> = HashSet::new();
    let mut copies: Vec<(VReg, VReg)> = Vec::new();
    for block in &function.blocks {
        for inst in &block.insts {
            match inst {
                Inst::Copy { dst, src } => {
                    if let Operand::Reg(src) = src {
                        copies.push((*dst, *src));
                    }
                }
                inst => needed.extend(inst.uses()),
            }
        }
        match &block.term {
            Terminator::Return(values) => {
                for (value, through) in values.iter().zip(through) {
                    if let (Operand::Reg(reg), None) = (value, through) {
                        needed.insert(*reg);
                    }
                }
            }
            term => needed.extend(term.uses()),
        }
    }
    let mut changed = true;
    while changed {
        changed = false;
        for (dst, src) in &copies {
            if needed.contains(dst) && needed.insert(*src) {
                changed = true;
            }
        }
    }
    needed
}

/// Copies `function` as [`lean_label`] names it, without the results `plan` passes through, the
/// parameters it no longer takes, and the copies nothing needs any more (which may read a
/// parameter it no longer takes). Vregs keep their numbers.
fn lean_copy(function: &Function, plan: &Plan) -> Function {
    let needed = needed(function, &plan.through);
    let mut copy = function.clone();
    copy.name = function.name.as_deref().map(lean_label);
    copy.params = function
        .params
        .iter()
        .zip(&plan.kept)
        .filter_map(|(param, kept)| kept.then_some(*param))
        .collect();
    for block in &mut copy.blocks {
        let insts = std::mem::take(&mut block.insts);
        let spans = std::mem::take(&mut block.spans);
        for (inst, origin) in insts.into_iter().zip(spans) {
            if let Inst::Copy { dst, .. } = &inst
                && !needed.contains(dst)
            {
                continue;
            }
            block.insts.push(inst);
            block.spans.push(origin);
        }
        if let Terminator::Return(values) = &mut block.term {
            *values = values
                .iter()
                .zip(&plan.through)
                .filter_map(|(value, through)| through.is_none().then_some(*value))
                .collect();
        }
    }
    copy
}

/// Makes every direct call in `function` of a function `plans` covers, with as many arguments
/// and results as it has, call its copy instead, writing each result the copy no longer gives
/// from the argument it passed through. A source that the call or another of those writes
/// overwrites is saved in a new vreg before the call.
fn retarget(function: &mut Function, plans: &HashMap<String, Plan>) {
    let mut next = function.vreg_count;
    for block in &mut function.blocks {
        let calls = block.insts.iter().any(|inst| {
            matches!(inst, Inst::Call { callee: Callee::User(label), .. } if plans.contains_key(label))
        });
        if !calls {
            continue;
        }
        let old_insts = std::mem::take(&mut block.insts);
        let old_spans = std::mem::take(&mut block.spans);
        for (inst, origin) in old_insts.into_iter().zip(old_spans) {
            let Inst::Call {
                dsts,
                callee: Callee::User(label),
                args,
            } = &inst
            else {
                block.insts.push(inst);
                block.spans.push(origin);
                continue;
            };
            let Some(plan) = plans.get(label) else {
                block.insts.push(inst);
                block.spans.push(origin);
                continue;
            };
            if args.len() != plan.kept.len() || dsts.len() != plan.through.len() {
                block.insts.push(inst);
                block.spans.push(origin);
                continue;
            }
            let moves: Vec<(VReg, Operand)> = dsts
                .iter()
                .zip(&plan.through)
                .filter_map(|(dst, through)| Some((*dst, args[(*through)?])))
                .filter(|(dst, src)| *src != Operand::Reg(*dst))
                .collect();
            let kept_dsts: Vec<VReg> = dsts
                .iter()
                .zip(&plan.through)
                .filter_map(|(dst, through)| through.is_none().then_some(*dst))
                .collect();
            let overwritten: HashSet<VReg> = kept_dsts
                .iter()
                .copied()
                .chain(moves.iter().map(|(dst, _)| *dst))
                .collect();
            let mut after = Vec::with_capacity(moves.len());
            for (dst, src) in moves {
                let src = match src {
                    Operand::Reg(reg) if overwritten.contains(&reg) => {
                        let saved = VReg(next);
                        next += 1;
                        block.insts.push(Inst::Copy { dst: saved, src });
                        block.spans.push(origin);
                        Operand::Reg(saved)
                    }
                    src => src,
                };
                after.push(Inst::Copy { dst, src });
            }
            let kept_args = args
                .iter()
                .zip(&plan.kept)
                .filter_map(|(arg, kept)| kept.then_some(*arg))
                .collect();
            block.insts.push(Inst::Call {
                dsts: kept_dsts,
                callee: Callee::User(lean_label(label)),
                args: kept_args,
            });
            block.spans.push(origin);
            for inst in after {
                block.insts.push(inst);
                block.spans.push(origin);
            }
        }
    }
    function.vreg_count = next;
}

/// Removes every function `plans` covers that nothing calls or names any more, now that its
/// direct calls call its copy.
fn remove_unnamed(program: &mut Program, plans: &HashMap<String, Plan>) {
    let prefix = crate::codegen::context::FUNCTION_PREFIX;
    let mut named: HashSet<String> = HashSet::new();
    for inst in program
        .functions
        .iter()
        .flat_map(|function| &function.blocks)
        .flat_map(|block| &block.insts)
    {
        match inst {
            Inst::Call {
                callee: Callee::User(label),
                ..
            } => {
                named.insert(label.clone());
            }
            Inst::Call {
                callee: Callee::Helper(label),
                ..
            }
            | Inst::FunctionAddress { label, .. }
            | Inst::FunctionStatic { label, .. } => {
                named.insert(label.strip_prefix(prefix).unwrap_or(label).to_string());
            }
            _ => {}
        }
    }
    for (_, entries) in &program.tables {
        for label in entries {
            named.insert(label.strip_prefix(prefix).unwrap_or(label).to_string());
        }
    }
    program.functions.retain(|function| {
        function
            .name
            .as_ref()
            .is_none_or(|name| !plans.contains_key(name) || named.contains(name))
    });
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::checker::TypeChecker;
    use crate::codegen::ir::Origin;
    use crate::codegen::ir::lower::lower;
    use crate::driver::parse_program;

    /// Parses, checks, and lowers `source`, then runs [`lean`] over it.
    fn leaned(source: &str) -> Program {
        let mut program = lowered(source);
        lean(&mut program);
        program
    }

    /// Parses, checks, and lowers `source`.
    fn lowered(source: &str) -> Program {
        let module = parse_program(source).unwrap();
        let analysis = TypeChecker::new().analyze(&module);
        assert!(
            analysis.diagnostics.is_empty(),
            "{:?}",
            analysis.diagnostics
        );
        lower(&module, &analysis).unwrap()
    }

    fn function<'a>(program: &'a Program, name: Option<&str>) -> Option<&'a Function> {
        program.functions.iter().find(|f| f.name.as_deref() == name)
    }

    fn calls(function: &Function, name: &str) -> Vec<(usize, usize)> {
        function
            .blocks
            .iter()
            .flat_map(|block| &block.insts)
            .filter_map(|inst| match inst {
                Inst::Call {
                    dsts,
                    callee: Callee::User(n),
                    args,
                } if n == name => Some((dsts.len(), args.len())),
                _ => None,
            })
            .collect()
    }

    #[test]
    fn a_reference_a_copy_hands_back_keeps_its_retain_through_the_optimizer() {
        // `wrap` returns `b.name` as it came in, so its copy drops that result, and its retain
        // gives the caller the reference the result was
        let mut program = leaned(
            "struct box:\n    name: str\n    n: int\n\nstruct wrapped:\n    items: list[int]\n    \
             name: str\n\nfn wrap(b: box) -> wrapped:\n    ret wrapped(items=[b.n], name=b.name)\n\n\
             w = wrap(box(name=\"x\", n=1))\nprint(w.name, w.items)\n",
        );
        crate::codegen::ir::opt::optimize(&mut program);
        let copy = function(&program, Some("wrap..0lean")).unwrap();
        let retains = copy
            .blocks
            .iter()
            .flat_map(|block| &block.insts)
            .filter(|inst| matches!(inst, Inst::Retain { .. }))
            .count();
        assert_eq!(retains, 1, "{copy}");
    }

    const ACC: &str = "struct Acc:\n    a: int\n    b: int\n    c: str\n    items: list[int]\n\nimpl Acc:\n    fn bump(self, x: int):\n        self.a += x\n\n";

    #[test]
    fn untouched_leaves_leave_the_call() {
        let program = leaned(&format!(
            "{ACC}acc = Acc(a=0, b=0, c=\"hi\", items=[1, 2])\nacc.bump(3)\nprint(acc.a)\n"
        ));
        assert!(function(&program, Some("Acc.bump")).is_none());
        let copy = function(&program, Some("Acc.bump..0lean")).unwrap();
        assert_eq!(copy.params.len(), 2, "{copy}");
        let main = function(&program, None).unwrap();
        assert_eq!(calls(main, "Acc.bump..0lean"), [(2, 2)], "{main}");
        assert!(calls(main, "Acc.bump").is_empty(), "{main}");
    }

    #[test]
    fn a_method_calling_another_on_self_is_lean_too() {
        let program = leaned(&format!(
            "{ACC}    fn twice(self, x: int):\n        self.bump(x)\n        self.bump(x)\n\nacc = Acc(a=0, b=0, c=\"hi\", items=[1])\nacc.twice(3)\nprint(acc.a)\n"
        ));
        let copy = function(&program, Some("Acc.twice..0lean")).unwrap();
        assert_eq!(copy.params.len(), 2, "{copy}");
        assert_eq!(calls(copy, "Acc.bump..0lean"), [(2, 2), (2, 2)], "{copy}");
        let main = function(&program, None).unwrap();
        assert_eq!(calls(main, "Acc.twice..0lean"), [(2, 2)], "{main}");
    }

    #[test]
    fn a_leaf_read_but_not_written_stays_an_argument() {
        let program = leaned(&format!(
            "{ACC}    fn grow(self):\n        self.a += self.b\n\nacc = Acc(a=0, b=2, c=\"hi\", items=[1])\nacc.grow()\nprint(acc.a)\n"
        ));
        let copy = function(&program, Some("Acc.grow..0lean")).unwrap();
        // a and b come in, only a comes back
        assert_eq!(copy.params.len(), 2, "{copy}");
        let main = function(&program, None).unwrap();
        assert_eq!(calls(main, "Acc.grow..0lean"), [(2, 2)], "{main}");
    }

    #[test]
    fn a_parameter_returned_elsewhere_on_one_path_stays() {
        let program = leaned(
            "fn pick(a: int, b: int, c: bool) -> tuple[int, int]:\n    if c:\n        ret (a, b)\n    ret (a, a)\nprint(pick(1, 2, true))\n",
        );
        let copy = function(&program, Some("pick..0lean")).unwrap();
        assert_eq!(copy.params.len(), 3, "{copy}");
        let main = function(&program, None).unwrap();
        assert_eq!(calls(main, "pick..0lean"), [(1, 3)], "{main}");
    }

    #[test]
    fn a_parameter_written_on_one_path_or_in_a_loop_stays_a_result() {
        let program = leaned(
            "fn grow(xs: list[int], c: bool) -> list[int]:\n    if c:\n        xs.append(1)\n    ret xs\nfn spin(xs: list[int], n: int) -> list[int]:\n    i = 0\n    while i < n:\n        xs = [i]\n        i += 1\n    ret xs\nprint(grow([1], true))\nprint(spin([1], 2))\n",
        );
        assert!(function(&program, Some("grow..0lean")).is_none());
        assert!(function(&program, Some("spin..0lean")).is_none());
    }

    #[test]
    fn a_function_value_calls_the_copy_through_its_thunk() {
        let program = leaned(
            "fn same(xs: list[int]) -> list[int]:\n    ret xs\nf = same\nprint(f([1]))\nprint(same([2]))\n",
        );
        assert!(function(&program, Some("same")).is_none());
        let copy = function(&program, Some("same..0lean")).unwrap();
        assert_eq!(copy.params.len(), 1, "{copy}");
        let main = function(&program, None).unwrap();
        // the copy retains its parameter before giving it back, so it still takes it
        assert_eq!(calls(main, "same..0lean"), [(0, 1)], "{main}");
        let thunk = function(&program, Some("stone.fn_value.same")).unwrap();
        assert_eq!(calls(thunk, "same..0lean"), [(0, 1)], "{thunk}");
    }

    #[test]
    fn a_function_named_by_a_helper_call_keeps_the_original() {
        let mut program =
            lowered("fn same(xs: list[int]) -> list[int]:\n    ret xs\nprint(same([2]))\n");
        let main = program
            .functions
            .iter_mut()
            .find(|function| function.name.is_none())
            .unwrap();
        main.blocks[0].insts.push(Inst::Call {
            dsts: vec![],
            callee: Callee::Helper("fn.same".to_string()),
            args: vec![Operand::Imm(0)],
        });
        main.blocks[0].spans.push(Origin::default());
        lean(&mut program);
        assert!(function(&program, Some("same")).is_some());
    }

    #[test]
    fn a_function_with_nothing_to_pass_through_is_left_alone() {
        let program = leaned("fn sq(x: int) -> int:\n    ret x * x\nprint(sq(3))\n");
        assert!(function(&program, Some("sq..0lean")).is_none());
        let main = function(&program, None).unwrap();
        assert_eq!(calls(main, "sq"), [(1, 1)], "{main}");
    }

    #[test]
    fn a_result_written_over_an_argument_keeps_its_value() {
        let mut program = Program::default();
        // fn swap(v0, v1): ret v1, v0, so both pass through, crossed
        program.functions.push(Function {
            name: Some("swap".into()),
            params: vec![VReg(0), VReg(1)],
            blocks: vec![super::super::Block {
                insts: vec![],
                spans: vec![],
                term: Terminator::Return(vec![Operand::Reg(VReg(1)), Operand::Reg(VReg(0))]),
                term_span: Origin::default(),
                loop_depth: 0,
            }],
            vreg_count: 2,
            helper: false,
            inlined: vec![],
            preconditions: vec![],
        });
        // main: v0, v1 = call swap(v0, v1)
        program.functions.push(Function {
            name: None,
            params: vec![],
            blocks: vec![super::super::Block {
                insts: vec![Inst::Call {
                    dsts: vec![VReg(0), VReg(1)],
                    callee: Callee::User("swap".into()),
                    args: vec![Operand::Reg(VReg(0)), Operand::Reg(VReg(1))],
                }],
                spans: vec![Origin::default()],
                term: Terminator::Return(vec![Operand::Imm(0)]),
                term_span: Origin::default(),
                loop_depth: 0,
            }],
            vreg_count: 2,
            helper: false,
            inlined: vec![],
            preconditions: vec![],
        });
        lean(&mut program);
        let main = function(&program, None).unwrap();
        let text = main.to_string();
        assert_eq!(calls(main, "swap..0lean"), [(0, 0)], "{text}");
        // the old values are saved before the call and written after it
        assert_eq!(text.matches("copy").count(), 4, "{text}");
        let block = &main.blocks[0];
        assert_eq!(block.insts.len(), block.spans.len());
        let copies: Vec<_> = block
            .insts
            .iter()
            .filter_map(|inst| match inst {
                Inst::Copy { dst, src } => Some((*dst, *src)),
                _ => None,
            })
            .collect();
        let saved: HashMap<VReg, Operand> = copies[..2].iter().copied().collect();
        // v0 gets what v1 was, v1 what v0 was
        let after: HashMap<VReg, Operand> = copies[2..].iter().copied().collect();
        let Operand::Reg(from0) = after[&VReg(0)] else {
            panic!("{text}")
        };
        let Operand::Reg(from1) = after[&VReg(1)] else {
            panic!("{text}")
        };
        assert_eq!(saved[&from0], Operand::Reg(VReg(1)), "{text}");
        assert_eq!(saved[&from1], Operand::Reg(VReg(0)), "{text}");
    }
}
