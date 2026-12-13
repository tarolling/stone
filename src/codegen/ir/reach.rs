//! Drops the functions nothing a program runs can reach.
//!
//! Lowering defers a library's functions until lowered code reaches them, but it lowers every
//! function of the entry file. [`remove_unreachable`] walks from `main` through every call,
//! function value, trait table, and the prelude routine the trigonometric functions reduce with,
//! and drops the rest, with the tables only dropped functions filled, so neither they nor the
//! runtime routines only they call are emitted.
//!
//! For example, a program whose `main` calls `f`, which calls `g`, keeps `main`, `f`, and `g`, and
//! drops an `h` that nothing calls, or that only `h` itself calls.

use super::{Callee, Function, Inst, Program, proven_label};
use crate::codegen::context::FUNCTION_PREFIX;
use crate::stdlib::math;
use std::collections::{HashMap, HashSet};

/// Removes every function `main` cannot reach, and every trait table no kept function names.
///
/// A reached function keeps its copy that checks no precondition ([`proven_label`]), which the
/// optimizer may yet send calls to, so this runs before optimizing.
pub fn remove_unreachable(program: &mut Program) {
    let index: HashMap<&str, usize> = program
        .functions
        .iter()
        .enumerate()
        .filter_map(|(at, function)| Some((function.name.as_deref()?, at)))
        .collect();
    let tables: HashMap<&str, &[String]> = program
        .tables
        .iter()
        .map(|(label, entries)| (label.as_str(), entries.as_slice()))
        .collect();
    let mut reached = vec![false; program.functions.len()];
    let mut kept_tables: HashSet<String> = HashSet::new();
    let mut work: Vec<usize> = program
        .functions
        .iter()
        .enumerate()
        .filter(|(_, function)| function.name.is_none())
        .map(|(at, _)| at)
        .collect();
    for &at in &work {
        reached[at] = true;
    }
    while let Some(at) = work.pop() {
        let function = &program.functions[at];
        let mut names: Vec<String> = Vec::new();
        for name in referenced(function) {
            if let Some(entries) = tables.get(name) {
                if kept_tables.insert(name.to_string()) {
                    names.extend(entries.iter().map(|entry| unprefixed(entry).to_string()));
                }
                continue;
            }
            names.push(name.to_string());
        }
        if let Some(name) = &function.name {
            names.push(proven_label(name));
        }
        for name in names {
            if let Some(&next) = index.get(name.as_str())
                && !reached[next]
            {
                reached[next] = true;
                work.push(next);
            }
        }
    }
    let mut at = 0;
    program.functions.retain(|_| {
        at += 1;
        reached[at - 1]
    });
    program
        .tables
        .retain(|(label, _)| kept_tables.contains(label));
}

/// Returns `label` without the prefix of a stone function's label.
///
/// For example, `fn.f` gives `f`, and `stone.table.Shape.Circle` stays as it is.
fn unprefixed(label: &str) -> &str {
    label.strip_prefix(FUNCTION_PREFIX).unwrap_or(label)
}

/// Returns the functions and tables `function` calls, takes the address of, or reaches through
/// the runtime, by their names.
///
/// For example, `v1 = call f(v0)`, `v2 = fn_addr fn.g`, and `v3 = fn_addr stone.table.S.C` name
/// `f`, `g`, and `stone.table.S.C`.
fn referenced(function: &Function) -> impl Iterator<Item = &str> {
    function
        .blocks
        .iter()
        .flat_map(|block| &block.insts)
        .filter_map(|inst| match inst {
            Inst::Call {
                callee: Callee::User(name),
                ..
            } => Some(name.as_str()),
            Inst::Call {
                callee: Callee::Helper(label),
                ..
            }
            | Inst::FunctionAddress { label, .. }
            | Inst::FunctionStatic { label, .. } => Some(unprefixed(label)),
            // the runtime reduces a huge argument with the prelude's function
            Inst::Trig { func, .. } if func.reduces() => Some(math::trig::REDUCE_LARGE),
            Inst::SinCos { .. } | Inst::ReducePio2 { .. } => Some(math::trig::REDUCE_LARGE),
            _ => None,
        })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::checker::TypeChecker;
    use crate::codegen::ir::lower::lower;
    use crate::driver::parse_program;

    /// Parses, checks, and lowers `source`, then keeps what `main` reaches, returning the names
    /// of the functions left, `main` as `main`.
    fn kept(source: &str) -> Vec<String> {
        let module = parse_program(source).unwrap();
        let analysis = TypeChecker::new().analyze(&module);
        assert!(
            analysis.diagnostics.is_empty(),
            "{:?}",
            analysis.diagnostics
        );
        let mut program = lower(&module, &analysis).unwrap();
        remove_unreachable(&mut program);
        program
            .functions
            .iter()
            .map(|f| f.name.clone().unwrap_or_else(|| "main".to_string()))
            .collect()
    }

    #[test]
    fn functions_main_never_reaches_are_dropped() {
        let names = kept(
            "fn g(x: int) -> int:\n    ret x + 1\n\n\
             fn f(x: int) -> int:\n    ret g(x) * 2\n\n\
             fn h(x: int) -> int:\n    ret h(x - 1)\n\n\
             fn idle() -> int:\n    ret g(0)\n\n\
             print(f(1))\n",
        );
        assert_eq!(names, ["g", "f", "main"]);
    }

    #[test]
    fn function_values_and_methods_are_kept() {
        let names = kept(
            "struct P:\n    x: int\n\n\
             impl P:\n    fn get(self) -> int:\n        ret self.x\n\
             \n    fn unused(self) -> int:\n        ret 0\n\n\
             fn twice(x: int) -> int:\n    ret x * 2\n\n\
             fn apply(f: fn(int) -> int, x: int) -> int:\n    ret f(x)\n\n\
             g = twice\n\
             print(apply(g, P(x=1).get()))\n",
        );
        assert!(names.contains(&"twice".to_string()), "{names:?}");
        assert!(names.contains(&"apply".to_string()), "{names:?}");
        assert!(names.contains(&"P.get".to_string()), "{names:?}");
        assert!(!names.contains(&"P.unused".to_string()), "{names:?}");
    }

    #[test]
    fn a_trait_table_keeps_its_methods_while_a_value_needs_it() {
        let shapes = "trait Shape:\n    fn area(self) -> int\n\n\
                      struct Sq:\n    s: int\n\n\
                      impl Shape for Sq:\n    fn area(self) -> int:\n        ret self.s * self.s\n\n";
        let total = "fn total(xs: list[Shape]) -> int:\n    t = 0\n    for x in xs:\n        \
                     t += x.area()\n    ret t\n\n";
        let used = kept(&format!("{shapes}{total}print(total([Sq(s=2)]))\n"));
        assert!(used.contains(&"Sq.area".to_string()), "{used:?}");
        let unused = kept(&format!(
            "{shapes}{total}fn idle() -> int:\n    ret total([Sq(s=2)])\n\nprint(1)\n"
        ));
        assert_eq!(unused, ["main"]);
    }
}
