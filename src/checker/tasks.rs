//! Checks what a task may take: the rules that keep threads from sharing anything one of them
//! could change.
//!
//! A task runs a function value, such as the closure `|| total(left)`, on a thread of its own.
//! Its closure's copies are its own, but the functions it calls read globals live, and a handle
//! is shared by every copy of it, so three things are checked wherever a function value reaches
//! `thread_sys.spawn`, directly or through a parameter of a function that passes it on (as
//! `thread.spawn` and `thread.map` do):
//!
//! - Every global the task may read is settled: one top-level statement, outside any block,
//!   assigns it before any statement that may start a task, and nothing changes it after
//!   ([`Code::TaskGlobal`]).
//! - The task takes no handle, a socket, listener, window, or task, and gives none back
//!   ([`Code::TaskHandle`]).
//! - The task never reads input, which belongs to the main thread ([`Code::TaskInput`]).

use super::{Analysis, Type, collect_assigned, variants};
use crate::ast::{Expr, ExprKind, Stmt, StmtKind, is_lambda, target_names};
use crate::diagnostic::Diagnostic;
use crate::explain::Code;
use crate::last_use::{GlobalReads, global_reads};
use crate::stdlib::{changes_receiver, thread::SPAWN};
use std::collections::{BTreeSet, HashMap, HashSet};

/// The builtins that read the program's input, which no task may reach.
const INPUT: [&str; 2] = ["input", "eof"];

/// A function of the program: its linked name, its parameters, and its body.
struct Function<'a> {
    name: String,
    params: Vec<&'a str>,
    body: &'a [Stmt],
}

/// Returns every function of `body`, the program's top level, with its linked name.
fn functions(body: &[Stmt]) -> Vec<Function<'_>> {
    fn add<'a>(found: &mut Vec<Function<'a>>, name: String, stmt: &'a Stmt) {
        if let StmtKind::FunctionDef { args, body, .. } = &stmt.kind {
            let params = args.args.iter().map(|arg| arg.arg.as_str()).collect();
            found.push(Function { name, params, body });
        }
    }
    let mut found = Vec::new();
    for stmt in body {
        match &stmt.kind {
            StmtKind::FunctionDef { name, .. } => add(&mut found, name.clone(), stmt),
            StmtKind::ImplDef { name, methods, .. } => {
                for method in methods {
                    if let StmtKind::FunctionDef { name: own, .. } = &method.kind {
                        add(&mut found, format!("{name}.{own}"), method);
                    }
                }
            }
            _ => {}
        }
    }
    found
}

/// Returns the names a target of an assignment or a `for` loop assigns, such as `a` and `b`
/// for `a, b`.
fn names_of(target: &Expr) -> Vec<String> {
    let mut names = Vec::new();
    target_names(target, &mut names);
    names
        .into_iter()
        .filter_map(|name| match &name.kind {
            ExprKind::Name { id, .. } => Some(id.clone()),
            _ => None,
        })
        .collect()
}

/// Calls `f` with every expression in `body`, at any depth, in blocks too.
fn each_expr<'a>(body: &'a [Stmt], f: &mut impl FnMut(&'a Expr)) {
    let mut blocks = vec![body];
    while let Some(block) = blocks.pop() {
        for stmt in block {
            if is_definition(stmt) {
                continue;
            }
            for expr in stmt.exprs() {
                expr.visit(f);
            }
            blocks.extend(stmt.blocks());
        }
    }
}

/// Returns whether `stmt` defines something rather than running, so its body is not top-level
/// code.
fn is_definition(stmt: &Stmt) -> bool {
    matches!(
        stmt.kind,
        StmtKind::FunctionDef { .. }
            | StmtKind::ImplDef { .. }
            | StmtKind::TraitDef { .. }
            | StmtKind::StructDef { .. }
            | StmtKind::EnumDef { .. }
            | StmtKind::Test { .. }
            | StmtKind::ConstDef { .. }
    )
}

/// Returns the names an argument passes on: a name itself, or the copies a closure takes.
fn passed(arg: &Expr) -> Vec<&str> {
    match &arg.kind {
        ExprKind::Name { id, .. } => vec![id.as_str()],
        ExprKind::Closure { captures, .. } => captures
            .iter()
            .filter_map(|capture| match &capture.kind {
                ExprKind::Name { id, .. } => Some(id.as_str()),
                _ => None,
            })
            .collect(),
        _ => vec![],
    }
}

/// Returns, for each function, the positions of its parameters whose values run in a task:
/// `thread_sys.spawn`'s function, and any parameter a function passes to such a position, as
/// itself or as a closure's copy.
fn spawned_params(functions: &[Function<'_>]) -> HashMap<String, HashSet<usize>> {
    let mut spawned: HashMap<String, HashSet<usize>> = HashMap::new();
    spawned.insert(SPAWN.to_string(), HashSet::from([0]));
    let mut changed = true;
    while changed {
        changed = false;
        for function in functions {
            let sources = sources(function);
            let mut found = Vec::new();
            each_expr(function.body, &mut |expr| {
                let ExprKind::Call { func, args, .. } = &expr.kind else {
                    return;
                };
                let ExprKind::Name { id, .. } = &func.kind else {
                    return;
                };
                let Some(positions) = spawned.get(id.as_str()) else {
                    return;
                };
                for &position in positions {
                    let Some(arg) = args.get(position) else {
                        continue;
                    };
                    for name in passed(arg) {
                        found.extend(sources.get(name).into_iter().flatten().copied());
                    }
                }
            });
            let entry = spawned.entry(function.name.clone()).or_default();
            for param in found {
                changed |= entry.insert(param);
            }
        }
    }
    spawned
}

/// Returns, for each variable of `function`, the positions of the parameters its value may come
/// from: a parameter's own, and for a local, those of every variable the values assigned to it
/// read, as `chunk = xs[a:b]` takes `xs`'s.
fn sources<'a>(function: &Function<'a>) -> HashMap<&'a str, HashSet<usize>> {
    let mut sources: HashMap<&str, HashSet<usize>> = function
        .params
        .iter()
        .enumerate()
        .map(|(i, param)| (*param, HashSet::from([i])))
        .collect();
    let mut assignments: Vec<(&str, Vec<&str>)> = Vec::new();
    let mut blocks = vec![function.body];
    while let Some(block) = blocks.pop() {
        for stmt in block {
            let (targets, value): (Vec<&str>, Option<&Expr>) = match &stmt.kind {
                StmtKind::Assign { targets, value } => {
                    (targets.iter().filter_map(root).collect(), Some(&**value))
                }
                StmtKind::AugAssign { target, value, .. } => {
                    (root(target).into_iter().collect(), Some(&**value))
                }
                // its names are found below, since they borrow from the target
                StmtKind::For { iter, .. } => (vec![], Some(&**iter)),
                _ => (vec![], None),
            };
            let targets: Vec<&str> = match &stmt.kind {
                StmtKind::For { target, .. } => {
                    let mut names = Vec::new();
                    target_names(target, &mut names);
                    names
                        .into_iter()
                        .filter_map(|name| match &name.kind {
                            ExprKind::Name { id, .. } => Some(id.as_str()),
                            _ => None,
                        })
                        .collect()
                }
                _ => targets,
            };
            if let Some(value) = value {
                let mut read = Vec::new();
                value.visit(&mut |expr| {
                    if let ExprKind::Name { id, .. } = &expr.kind {
                        read.push(id.as_str());
                    }
                });
                for target in targets {
                    assignments.push((target, read.clone()));
                }
            }
            blocks.extend(stmt.blocks());
        }
    }
    let mut changed = true;
    while changed {
        changed = false;
        for (target, read) in &assignments {
            let from: HashSet<usize> = read
                .iter()
                .filter_map(|name| sources.get(name))
                .flatten()
                .copied()
                .collect();
            let entry = sources.entry(target).or_default();
            let before = entry.len();
            entry.extend(from);
            changed |= entry.len() != before;
        }
    }
    sources
}

/// The globals tasks may read: those one top-level statement, outside any block, assigns before
/// the first statement that may start a task, and that nothing assigns or changes again.
fn settled_globals(body: &[Stmt], reads: &GlobalReads, analysis: &Analysis) -> HashSet<String> {
    let first_task = body
        .iter()
        .position(|stmt| {
            !is_definition(stmt)
                && reads
                    .of_statements(std::slice::from_ref(stmt))
                    .contains(SPAWN)
        })
        .unwrap_or(body.len());
    // every write of each global: the top-level statement it is in, and whether it is that
    // statement itself, a plain assignment of the name
    let mut writes: HashMap<String, Vec<(usize, bool)>> = HashMap::new();
    for (index, stmt) in body.iter().enumerate() {
        if is_definition(stmt) {
            continue;
        }
        if let StmtKind::Assign { targets, .. } = &stmt.kind
            && let [target] = &targets[..]
            && let ExprKind::Name { id, .. } = &target.kind
        {
            writes.entry(id.clone()).or_default().push((index, true));
        } else {
            for name in written(std::slice::from_ref(stmt), analysis) {
                writes.entry(name).or_default().push((index, false));
            }
            continue;
        }
        // a plain assignment's value may change other globals, as `pop` does
        for name in changed_in(stmt, analysis) {
            writes.entry(name).or_default().push((index, false));
        }
    }
    writes
        .into_iter()
        .filter(|(_, writes)| matches!(writes[..], [(index, true)] if index < first_task))
        .map(|(name, _)| name)
        .collect()
}

/// Returns the root variable of a place, such as `g` for `g[i].x`.
fn root(target: &Expr) -> Option<&str> {
    match &target.kind {
        ExprKind::Name { id, .. } => Some(id),
        ExprKind::Subscript { value, .. } | ExprKind::Attribute { value, .. } => root(value),
        _ => None,
    }
}

/// Returns the variables that `body`'s statements, at any depth, assign or change.
fn written(body: &[Stmt], analysis: &Analysis) -> Vec<String> {
    let mut names = Vec::new();
    let mut blocks = vec![body];
    while let Some(block) = blocks.pop() {
        for stmt in block {
            if is_definition(stmt) {
                continue;
            }
            match &stmt.kind {
                StmtKind::Assign { targets, .. } => {
                    for target in targets {
                        match &target.kind {
                            ExprKind::Tuple { .. } => names.extend(names_of(target)),
                            _ => names.extend(root(target).map(str::to_string)),
                        }
                    }
                }
                StmtKind::AugAssign { target, .. } => {
                    names.extend(root(target).map(str::to_string));
                }
                StmtKind::For { target, .. } => names.extend(names_of(target)),
                _ => {}
            }
            names.extend(changed_in(stmt, analysis));
            blocks.extend(stmt.blocks());
        }
    }
    let mut assigned = Vec::new();
    collect_assigned(body, &mut assigned);
    names.extend(assigned.into_iter().map(|(name, _)| name));
    names
}

/// Returns the variables the changing calls in `stmt`'s own expressions change, such as `g` in
/// `g.append(1)` or `p.shift(1.0)` for a method that changes `self`.
fn changed_in(stmt: &Stmt, analysis: &Analysis) -> Vec<String> {
    let mut names = Vec::new();
    for expr in stmt.exprs() {
        expr.visit(&mut |expr| {
            let ExprKind::Call { func, .. } = &expr.kind else {
                return;
            };
            let ExprKind::Attribute { value, attr, .. } = &func.kind else {
                return;
            };
            let changes = match analysis.methods.get(&expr.span) {
                Some(method) => method.changes,
                None => changes_receiver(attr),
            };
            if changes && let Some(name) = root(value) {
                names.push(name.to_string());
            }
        });
    }
    names
}

/// Returns the handle a value of `ty` may hold, such as `socket` for `list[socket]`, looking
/// through structs, enums, and tuples, but not into what a trait value holds.
fn handle_in(ty: &Type, analysis: &Analysis) -> Option<&'static str> {
    let mut seen = HashSet::new();
    let mut types = vec![ty.clone()];
    while let Some(ty) = types.pop() {
        match &ty {
            Type::Handle(handle) => return Some(handle.name()),
            Type::List(element) => types.push((**element).clone()),
            Type::Map(key, value) => types.extend([(**key).clone(), (**value).clone()]),
            Type::Tuple(fields) => types.extend(fields.iter().cloned()),
            Type::Struct { name, .. } => {
                // the module's own task holds its thread, which no task may take
                if name == "thread.task" {
                    return Some("task");
                }
                if seen.insert(ty.to_string()) {
                    types.extend(
                        ty.struct_fields(&analysis.structs)
                            .into_iter()
                            .map(|(_, ty)| ty),
                    );
                }
            }
            Type::Enum { .. } => {
                if seen.insert(ty.to_string()) {
                    for (_, fields) in variants(&analysis.enums, &ty) {
                        types.extend(fields);
                    }
                }
            }
            Type::Function { ret, .. } => types.push((**ret).clone()),
            _ => {}
        }
    }
    None
}

/// Returns how a function reaches what it reads: ` (through 'f')`, or nothing if it reads it
/// itself or only through a lambda.
fn through(reads: &GlobalReads, function: &str, global: &str) -> String {
    match reads.read_by(function, global) {
        Some(Some(callee)) if !is_lambda(callee) => format!(" (through '{callee}')"),
        _ => String::new(),
    }
}

/// Returns the errors of the tasks `body`, a whole linked program, starts, and the settled
/// globals they may read, sorted.
pub(super) fn check<'a>(body: &'a [Stmt], analysis: &Analysis) -> (Vec<Diagnostic>, Vec<String>) {
    let functions = functions(body);
    if !functions.iter().any(|f| f.name == "thread.spawn") {
        return (Vec::new(), Vec::new());
    }
    let mut assigned = Vec::new();
    collect_assigned(body, &mut assigned);
    let mut globals: HashSet<String> = assigned.into_iter().map(|(name, _)| name).collect();
    // what a task must not reach, found as if they were globals that functions read
    globals.extend(INPUT.iter().map(|name| name.to_string()));
    globals.insert(SPAWN.to_string());
    let reads = global_reads(body, &globals);
    let settled = settled_globals(body, &reads, analysis);
    let spawned = spawned_params(&functions);
    let names: HashSet<&str> = functions.iter().map(|f| f.name.as_str()).collect();

    let mut errors = Vec::new();
    let mut shared = BTreeSet::new();
    let top = Function {
        name: String::new(),
        params: vec![],
        body,
    };
    for function in functions.iter().chain([&top]) {
        // the module's own functions pass on only what their callers give them, which is
        // checked where they are called
        if function.name.starts_with("thread.") {
            continue;
        }
        let mut sites = Vec::new();
        let mut collect = |expr: &'a Expr| {
            let ExprKind::Call { func, args, .. } = &expr.kind else {
                return;
            };
            let ExprKind::Name { id, .. } = &func.kind else {
                return;
            };
            if let Some(positions) = spawned.get(id.as_str()) {
                let mut positions: Vec<usize> = positions.iter().copied().collect();
                positions.sort();
                sites.extend(positions.into_iter().filter_map(|p| args.get(p)));
            }
        };
        if function.name.is_empty() {
            // the top level, without the functions' bodies
            each_expr(body, &mut collect);
        } else {
            each_expr(function.body, &mut collect);
        }
        for arg in sites {
            let is_param = |expr: &Expr| matches!(&expr.kind, ExprKind::Name { id, .. } if function.params.contains(&id.as_str()));
            if is_param(arg) {
                // whoever calls this function passes its value, and is checked there
                continue;
            }
            check_site(
                arg,
                &is_param,
                &names,
                &reads,
                &globals,
                &settled,
                analysis,
                &mut errors,
                &mut shared,
            );
        }
    }
    (errors, shared.into_iter().collect())
}

/// Checks one argument whose value runs in a task, `arg`, given `is_param`, which tells the
/// enclosing function's parameters, whose values its callers are checked for.
#[allow(clippy::too_many_arguments)]
fn check_site(
    arg: &Expr,
    is_param: &dyn Fn(&Expr) -> bool,
    functions: &HashSet<&str>,
    reads: &GlobalReads,
    globals: &HashSet<String>,
    settled: &HashSet<String>,
    analysis: &Analysis,
    errors: &mut Vec<Diagnostic>,
    shared: &mut BTreeSet<String>,
) {
    // the code the task runs, and what it may read
    let code: Option<&str> = match &arg.kind {
        ExprKind::Name { id, .. } if functions.contains(id.as_str()) => Some(id),
        ExprKind::Closure { function, .. } => Some(function),
        _ => None,
    };
    let ty = analysis.types.get(&arg.span);
    let read: Vec<String> = match code {
        Some(function) => reads.get(function).into_iter().flatten().cloned().collect(),
        None if matches!(ty, Some(Type::Function { .. })) => {
            reads.of_values().iter().cloned().collect()
        }
        None => Vec::new(),
    };
    let mut read: Vec<&String> = read
        .iter()
        .filter(|name| globals.contains(*name) && name.as_str() != SPAWN)
        .collect();
    read.sort();
    shared.extend(
        read.iter()
            .filter(|name| settled.contains(name.as_str()))
            .map(|name| name.to_string()),
    );
    let via = |global: &str| code.map_or(String::new(), |f| through(reads, f, global));
    if let Some(input) = read.iter().find(|name| INPUT.contains(&name.as_str())) {
        errors.push(
            Code::TaskInput
                .error(
                    arg.span,
                    format!(
                        "this task may read input{}, but only the main thread does",
                        via(input)
                    ),
                )
                .with_help("read the input before starting the task, and pass it in"),
        );
    }
    if let Some(global) = read
        .iter()
        .find(|name| !INPUT.contains(&name.as_str()) && !settled.contains(name.as_str()))
    {
        errors.push(
            Code::TaskGlobal
                .error(
                    arg.span,
                    format!(
                        "this task may read the global '{global}'{}, which may change while it runs",
                        via(global)
                    ),
                )
                .with_note(
                    "a task may read only globals that one top-level statement assigns before \
                     any task starts, and that nothing changes after",
                )
                .with_help(format!(
                    "pass the value in: a closure such as `|| f({global})` takes a copy"
                )),
        );
    }
    // what the task takes and gives back
    let mut taken: Vec<(&Expr, Type)> = Vec::new();
    match &arg.kind {
        ExprKind::Closure { captures, .. } => {
            for capture in captures {
                if !is_param(capture)
                    && let Some(ty) = analysis.types.get(&capture.span)
                {
                    taken.push((capture, ty.clone()));
                }
            }
        }
        _ if is_param(arg) => {}
        _ => {
            if let Some(ty) = ty
                && !matches!(ty, Type::Function { .. })
            {
                taken.push((arg, ty.clone()));
            }
        }
    }
    for (expr, ty) in taken {
        if let Some(handle) = handle_in(&ty, analysis) {
            errors.push(
                Code::TaskHandle
                    .error(
                        expr.span,
                        format!("a task cannot take a {handle}, which every copy shares"),
                    )
                    .with_help("make it in the task, or pass what it holds instead"),
            );
            return;
        }
    }
    if let Some(Type::Function { ret, .. }) = ty
        && let Some(handle) = handle_in(ret, analysis)
    {
        errors.push(
            Code::TaskHandle
                .error(
                    arg.span,
                    format!("a task cannot give back a {handle}, which every copy shares"),
                )
                .with_help("give back what it holds instead"),
        );
    }
}
