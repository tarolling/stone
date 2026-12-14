//! Lowers a checked AST to [`ir`](super) functions.
//!
//! Names resolve the way the checker resolves them: a function's parameters and assigned names
//! are its locals, each one vreg, and every name assigned at the top level is a global that lives
//! in memory. Evaluation is left to right, like the interpreter, so runtime errors happen in the
//! same order. For example, `x = x + 1` in a function lowers to `v0 = add v0, 1`.
//!
//! Strings, lists, and enum values are counted (see [`RcKind`]), and lowering keeps every count
//! exact:
//!
//! - every variable and list slot owns one reference to the value it holds
//! - an expression's value is either borrowed, like a variable's or a literal's, or a temporary
//!   that owns a reference, like a call's result or a list element (which is retained when read,
//!   since a later call could replace it in the list)
//! - whatever uses a temporary releases it right after, and storing a value moves a temporary's
//!   reference or retains a borrowed value
//! - a parameter is borrowed from the caller, unless the function assigns or changes it: then
//!   the function owns it, and the caller gives it a reference, a temporary's own, a retained
//!   one, or a variable's own when nothing reads the variable after the call (`xs = f(xs)` or
//!   `ret f(xs)`), which moves the value in so the function can change it in place
//! - lists are values, so before a statement changes one (`xs[i] = v` or `xs.append(v)`), each
//!   list from the variable to it is made unique (`list_unique`): copied if anything else refers
//!   to it, so the change shows through no other variable
//! - returning releases every local, every list a `for` loop is walking, and every value a
//!   `match` holds
//! - the end of `main` releases every global, so nothing is left when the program ends
//!
//! Globals can be borrowed because only top-level statements assign them, and a statement's
//! assignment happens after everything it evaluates. For example, `s = s + "x"` in a function
//! lowers to `v2 = call stone.str_concat(v0, v1)`, then `release_str v0`, then `v0 = copy v2`.

mod resident;
#[cfg(test)]
mod tests;

use super::inline::retarget;
use super::layout::{FlatLayout, Layouts};
use super::{
    BinOp, Block, BlockId, Callee, Cond, DeviceKernel, Function, Inst, Kernel, Operand, Origin,
    Precondition, Program, RcKind, Rounding, Terminator, TrigFunc, VReg, leaf_name, proven_copy,
    variable_of,
};
use crate::ast::{
    Arg, BoolOp, Constant, Expr, ExprKind, Keyword, MatchCase, Mod, Operator, Pattern,
    PatternField, PatternKind, Stmt, StmtKind, TypeExprKind, UnaryOp, constant_int, is_lambda,
    is_test,
};
use crate::checker::{
    Analysis, Coercion, Conversion, Converter, DISPLAY, EQ, Enums, INVERT, Instance, Method,
    Methods, OPERATOR_TRAITS, OPTION, ORD, ORDERING, RESULT, Step, Structs, SymbolKind,
    TraitValueMethod, Type, collect_assigned, collect_changed, may_name_enum, may_name_struct,
    place, place_root, place_spans, range_args, struct_display, trait_operator, type_text,
    variant_display, variants,
};
use crate::codegen::Os;
use crate::codegen::context::{FUNCTION_PREFIX, function_label, module_routine};
use crate::codegen::gpu::Launch;
use crate::codegen::gpu::kernel::{Argument, arguments};
use crate::constant::ConstValue;
use crate::last_use::{GlobalReads, LiveAfter, global_reads, kept_at_exit, live_after, locals};
use crate::project::PRELUDE_MODULE;
use crate::span::{FileId, Span};
use crate::stdlib::spec::{Align, FormatSpec, Presentation, Sign};
use crate::stdlib::{
    ASSERTION_FAILED, BYTE_RANGE, BYTES_INDEX_RANGE, CLAMP_RANGE, COMPARE_DEPTH, CUT_CHARACTER,
    END_OF_INPUT, INDEX_RANGE, LENGTHS_DIFFER, MAX_PRINT_DEPTH, MAX_SHIFT, POP_EMPTY, POP_RANGE,
    PRELUDE_CLAMP, PRELUDE_SORT, PRINT_DEPTH, SHIFT_OVERFLOW, SHIFT_RANGE, SLICE_STEP_ZERO,
    STRING_INDEX_RANGE, UNWRAP_ERR, UNWRAP_NONE, UNWRAP_OK, bytes_read_range, bytes_read_width,
    math, module_constant, random,
};
use std::cell::RefCell;
use std::collections::{HashMap, HashSet};

/// The type of each variable, keyed by the function it belongs to (`None` for globals) and name.
type Variables = HashMap<(Option<String>, String), Type>;

/// The environment variable that names the test a build for `stone test` runs, as in
/// `STONE_TEST=test.4.1`.
pub const TEST_VARIABLE: &str = "STONE_TEST";

/// Lowers every function in `module`, then its top-level code as `main`, using what the checker
/// learned about it in `analysis`: the types it inferred for every expression, for every
/// variable, for the values of every variant, and for the fields of every struct, and the
/// function each method call calls. Last come the functions that print enum values, which
/// lowering makes for each enum type the program prints.
///
/// Fails only on input the checker rejects, such as a constant type no backend supports.
pub fn lower(module: &Mod, analysis: &Analysis) -> Result<Program, String> {
    lower_for(module, analysis, Os::Linux)
}

/// Lowers `module` as [`lower`] does, for a program that runs on `os`, which
/// `gui_sys.on_windows()` and `net_sys.on_windows()` read as a constant: an `if` on one lowers
/// only the branch taken, so a Windows program never reaches the X11 and Wayland code, and a
/// Linux one never the Win32 windows or Windows' resolver.
pub fn lower_for(module: &Mod, analysis: &Analysis, os: Os) -> Result<Program, String> {
    lower_with(module, analysis, os, Launch::Never, None)
}

/// Lowers `module` as [`lower_for`] does and, if `gpu_launch` launches, has each piece of arithmetic on
/// lists that a GPU could compute ([`Program::device_kernels`]) first call the planner's
/// `gpu_plan.launch`, which gives 1 if the GPU computed the result and 0 if the processor must,
/// as it does with the loop that follows.
///
/// For example, `c = a * 2.0 + b` then lowers to `v9 = call fn.gpu_plan.launch(0, v8, 0)`,
/// where `v8` is the list of the kernel's arguments, and a branch on `v9` that skips the loop.
///
/// With `tests`, the linked names of test functions such as `test.4.1`, it lowers a build for
/// `stone test` instead: `main` runs none of the top-level statements, but calls the one test
/// that the `STONE_TEST` environment variable names, failing if it names none of them.
pub fn lower_with(
    module: &Mod,
    analysis: &Analysis,
    os: Os,
    gpu_launch: Launch,
    tests: Option<&[String]>,
) -> Result<Program, String> {
    let Mod::Module { body } = module;
    let Analysis {
        types,
        symbols,
        enums,
        structs,
        methods,
        instances,
        type_params,
        implemented,
        function_values,
        indirect_calls,
        conversions,
        held_types,
        coercions,
        trait_values,
        type_patterns,
        constants,
        preconditions,
        task_globals,
        ..
    } = analysis;
    let layouts = Layouts::new(enums, structs, held_types);
    // the type each function returns, by its linked name, which `?` builds its way out for
    let returns: HashMap<String, Type> = symbols
        .iter()
        .enumerate()
        .filter_map(|(i, symbol)| {
            let name = match symbol.kind {
                SymbolKind::Function => symbol.name.clone(),
                SymbolKind::Method => analysis.method_function(i),
                _ => return None,
            };
            match &symbol.ty {
                Type::Function { ret, .. } => Some((name, (**ret).clone())),
                _ => None,
            }
        })
        .collect();

    let mut assigned = Vec::new();
    collect_assigned(body, &mut assigned);

    let mut variables: Variables = symbols
        .iter()
        .filter(|symbol| {
            !matches!(
                symbol.kind,
                SymbolKind::Function
                    | SymbolKind::Enum
                    | SymbolKind::Variant
                    | SymbolKind::Struct
                    | SymbolKind::Field
                    | SymbolKind::Method
                    | SymbolKind::Trait
                    | SymbolKind::TypeParam
                    | SymbolKind::Constant
            )
        })
        .map(|symbol| {
            (
                (symbol.scope.clone(), symbol.name.clone()),
                symbol.ty.clone(),
            )
        })
        .collect();
    // a lambda's copies of variables are its own, though their symbols are those variables'
    for stmt in body {
        if let StmtKind::FunctionDef { name, args, .. } = &stmt.kind {
            for arg in &args.args[..args.captures.min(args.args.len())] {
                if let Some(ty) = types.get(&arg.span) {
                    variables.insert((Some(name.clone()), arg.arg.clone()), ty.clone());
                }
            }
        }
    }
    // each value of a tuple or struct is a variable of its own, so neither is ever stored as one
    let tuples: Vec<_> = variables
        .iter()
        .filter(|(_, ty)| layouts.is_flat(ty))
        .map(|(key, ty)| (key.clone(), ty.clone()))
        .collect();
    for ((scope, name), ty) in tuples {
        for (i, leaf) in layouts.leaves(&ty).into_iter().enumerate() {
            variables.insert((scope.clone(), leaf_name(&name, i)), leaf);
        }
    }
    let stone_globals: HashSet<String> = assigned.iter().map(|(name, _)| name.clone()).collect();
    let globals: Vec<String> = assigned
        .into_iter()
        .flat_map(|(name, _)| match variables.get(&(None, name.clone())) {
            Some(ty) if layouts.is_flat(ty) => (0..layouts.leaves(ty).len())
                .map(|i| leaf_name(&name, i))
                .collect(),
            _ => vec![name],
        })
        .collect();
    let global_set: HashSet<String> = globals.iter().cloned().collect();
    let global_reads = global_reads(body, &stone_globals);
    let context = Context {
        os,
        gpu_launch,
        types,
        variables: &variables,
        globals: &globals,
        owned_params: owned_params(body, methods),
        constant_globals: constant_globals(body, &global_reads),
        constants,
        shrinks_maps: pops_maps(body, types),
        global_reads,
        global_set,
        handles: types
            .values()
            .any(|ty| holds_handle(ty, (structs, enums), false, &mut HashSet::new())),
        enums,
        structs,
        methods,
        instances,
        implemented,
        function_values,
        indirect_calls,
        conversions,
        coercions,
        trait_values,
        type_patterns,
        tables: RefCell::new(Vec::new()),
        helpers: RefCell::new(Vec::new()),
        requested: RefCell::new(Vec::new()),
        device_kernels: RefCell::new(Vec::new()),
        layouts,
        returns,
        preconditions,
        task_globals,
    };

    let mut functions = Vec::new();
    let mut top_level = Vec::new();
    // a generic function is lowered once for each set of types it is called with, and any
    // function again for each function value a call binds a parameter of it to
    let mut generic = HashMap::new();
    let mut bodies = HashMap::new();
    // a function of another file (the prelude, a library, or a module of the standard library
    // written in stone), or a lambda, is lowered only once lowered code calls it or takes its
    // address, and a test block's function never is, since nothing outside `stone test` calls it
    let mut deferred = HashSet::new();
    for stmt in body {
        match &stmt.kind {
            StmtKind::FunctionDef {
                name,
                type_params: params,
                args,
                body,
                ..
            // a lambda in generic code shares its enclosing function's type parameters
            } if !params.is_empty() || type_params.contains_key(name) => {
                generic.insert(name.clone(), (&args.args, body));
            }
            StmtKind::FunctionDef {
                name, args, body, ..
            } => {
                bodies.insert(name.clone(), (&args.args, body));
                if stmt.span.file != FileId::ENTRY || is_test(name) || is_lambda(name) {
                    deferred.insert(name.clone());
                    continue;
                }
                let lowerer = Lowerer::new(&context, Some(name.clone()));
                functions.push(lowerer.function(&args.args, body)?);
            }
            StmtKind::ImplDef { name, methods, .. } => {
                for method in methods {
                    if let StmtKind::FunctionDef {
                        name: method,
                        args,
                        body,
                        ..
                    } = &method.kind
                    {
                        let function = format!("{name}.{method}");
                        // a generic struct's methods are generic over its type parameters,
                        // and a method may have its own
                        if type_params.contains_key(&function) {
                            generic.insert(function, (&args.args, body));
                            continue;
                        }
                        bodies.insert(function.clone(), (&args.args, body));
                        if stmt.span.file != FileId::ENTRY {
                            deferred.insert(function);
                            continue;
                        }
                        let lowerer = Lowerer::new(&context, Some(function));
                        functions.push(lowerer.function(&args.args, body)?);
                    }
                }
            }
            // a trait's default methods are generic over `Self`, and the others have no body
            StmtKind::TraitDef { name, methods, .. } => {
                for method in methods {
                    if let StmtKind::FunctionDef {
                        name: method,
                        args,
                        body,
                        ..
                    } = &method.kind
                        && !body.is_empty()
                    {
                        generic.insert(format!("{name}.{method}"), (&args.args, body));
                    }
                }
            }
            _ => top_level.push(stmt.clone()),
        }
    }
    let main = Lowerer::new(&context, None);
    let main_index = functions.len();
    functions.push(match tests {
        Some(tests) => main.test_main(tests),
        None => main.function(&[], &top_level)?,
    });
    let mut prepared = false;
    // an instance can call other instances, and both instances and helpers can ask for the
    // helpers of the enums and structs their values hold, so this runs until none is left
    let (mut made, mut instanced, mut scanned) = (0, 0, 0);
    loop {
        let reached: Vec<String> = functions[scanned..]
            .iter()
            .flat_map(referenced_functions)
            .filter(|name| deferred.contains(*name))
            .map(str::to_string)
            .collect();
        scanned = functions.len();
        if !reached.is_empty() {
            for name in reached {
                if !deferred.remove(&name) {
                    continue;
                }
                let (args, body) = bodies[&name];
                let lowerer = Lowerer::new(&context, Some(name));
                functions.push(lowerer.function(args, body)?);
            }
            continue;
        }
        let next = context.requested.borrow().get(instanced).cloned();
        if let Some(copy) = next {
            instanced += 1;
            let function = &copy.instance.function;
            let Some(&(args, body)) = generic.get(function).or_else(|| bodies.get(function)) else {
                return Err(format!("'{function}' has no body to copy"));
            };
            let names = match generic.contains_key(function) {
                true => type_params
                    .get(function)
                    .ok_or_else(|| format!("'{function}' has no type parameters"))?
                    .as_slice(),
                false => &[],
            };
            let lowerer = Lowerer::new_instance(&context, &copy, names, args);
            functions.push(lowerer.function(args, body)?);
            continue;
        }
        let next = context.helpers.borrow().get(made).cloned();
        let Some(helper) = next else {
            // once every kernel is known, a program that launches any readies the planner
            // before its first statement, which then lowers in turn
            let launches = gpu_launch.launches() && !context.device_kernels.borrow().is_empty();
            if prepared || !launches {
                break;
            }
            prepared = true;
            prepare_planner(&mut functions[main_index]);
            scanned = main_index;
            continue;
        };
        made += 1;
        let lowerer = Lowerer::new(&context, Some(helper.label()));
        functions.push(match helper {
            Helper::Print(ty @ Type::Struct { .. }) => lowerer.struct_printer(&ty)?,
            Helper::Print(ty) => lowerer.enum_printer(&ty)?,
            Helper::Equal(Type::List(elem)) => lowerer.list_comparer(&elem)?,
            Helper::Equal(Type::Map(key, value)) => lowerer.map_comparer(&key, &value)?,
            Helper::Equal(ty) => lowerer.enum_comparer(&ty)?,
            Helper::FunctionValue {
                function,
                captures,
                owned,
                params,
                ret,
            } => lowerer.function_value_thunk(&function, &captures, &owned, &params, &ret)?,
            Helper::TraitPrint { ty, nested } => lowerer.trait_printer(&ty, nested)?,
            Helper::TraitMethod { trait_, ty, index } => {
                lowerer.trait_method_thunk(&trait_, &ty, index)?
            }
            Helper::TaskEntry(ty) => lowerer.task_entry(&ty)?,
        });
    }

    // the copy that checks no precondition, made before anything moves the checks' blocks
    let proven: Vec<Function> = functions.iter().filter_map(proven_copy).collect();
    functions.extend(proven);
    let device_kernels = context.device_kernels.take();
    let tables = context.tables.take();
    Ok(Program {
        functions,
        globals,
        device_kernels,
        tables,
    })
}

/// Makes `main` call the planner's `gpu_plan.prepare` first, which reads `STONE_GPU` and readies
/// the table of each kernel's shortest list worth a launch before any arithmetic compares a
/// length with it.
///
/// For example, `main`'s first instruction becomes `call fn.gpu_plan.prepare()`.
fn prepare_planner(main: &mut Function) {
    let Some(entry) = main.blocks.first_mut() else {
        return;
    };
    let span = entry.spans.first().copied().unwrap_or(entry.term_span);
    entry.insts.insert(
        0,
        Inst::Call {
            dsts: vec![],
            callee: Callee::Helper(function_label(&format!(
                "{}.prepare",
                crate::stdlib::gpu::PLAN_MODULE
            ))),
            args: vec![],
        },
    );
    entry.spans.insert(0, span);
}

/// Returns the stone functions `function` calls directly or takes the address of, by their stone
/// names.
///
/// For example, a function with `v1 = call f(v0)` and `v2 = fn_addr fn.g` names `f` and `g`.
fn referenced_functions(function: &Function) -> impl Iterator<Item = &str> {
    function
        .blocks
        .iter()
        .flat_map(|block| &block.insts)
        .filter_map(|inst| match inst {
            Inst::Call {
                callee: Callee::User(name),
                ..
            } => Some(name.as_str()),
            Inst::FunctionAddress { label, .. } => label.strip_prefix(FUNCTION_PREFIX),
            // a prelude function a format spec calls
            Inst::Call {
                callee: Callee::Helper(label),
                ..
            } => label.strip_prefix(FUNCTION_PREFIX),
            // expanded later, when one may reduce through the prelude
            Inst::Trig { func, .. } if func.reduces() => Some(math::trig::REDUCE_LARGE),
            Inst::SinCos { .. } | Inst::ReducePio2 { .. } => Some(math::trig::REDUCE_LARGE),
            _ => None,
        })
}

/// Returns the globals of the top-level code `body` that read as the same int, float, or bool
/// literal everywhere, with the immediate each reads as, so that reading one needs no load and no
/// check that it was assigned, and a divisor held in one divides like a literal.
///
/// A global qualifies when one statement of the top level itself, not inside a block, assigns it
/// a literal, nothing else assigns it anywhere (a function never assigns a global), and no
/// statement before that one can call a function that reads it, which would fail because the
/// global is not assigned yet. For example, `m = 7` at the start of a program makes every `m`
/// read as `7`.
fn constant_globals(body: &[Stmt], reads: &GlobalReads) -> HashMap<String, i64> {
    // a method that changes `self`, such as a trait's on `int`, changes its receiver without
    // assigning it
    let mut receivers = HashSet::new();
    method_receivers(body, &mut receivers);
    let mut constants = HashMap::new();
    for (i, stmt) in body.iter().enumerate() {
        let StmtKind::Assign { targets, value } = &stmt.kind else {
            continue;
        };
        let [target] = targets.as_slice() else {
            continue;
        };
        let ExprKind::Name { id, .. } = &target.kind else {
            continue;
        };
        let literal = match &value.kind {
            ExprKind::Constant {
                value: constant, ..
            } => match **constant {
                Constant::Float(x) => Some(x.to_bits() as i64),
                Constant::Bool(b) => Some(b as i64),
                _ => constant_int(value),
            },
            // a module's constant, as `math.pi`
            ExprKind::Name { id, .. } => module_constant(id).map(|x| x.to_bits() as i64),
            ExprKind::UnaryOp {
                op: UnaryOp::UnarySub,
                operand,
            } => match &operand.kind {
                ExprKind::Constant {
                    value: constant, ..
                } => match **constant {
                    Constant::Float(x) => Some((-x).to_bits() as i64),
                    _ => constant_int(value),
                },
                ExprKind::Name { id, .. } => module_constant(id).map(|x| (-x).to_bits() as i64),
                _ => None,
            },
            _ => None,
        };
        let Some(literal) = literal else {
            continue;
        };
        let assigned_elsewhere = body.iter().enumerate().any(|(j, other)| {
            let mut assigned = Vec::new();
            collect_assigned(std::slice::from_ref(other), &mut assigned);
            j != i && assigned.iter().any(|(name, _)| name == id)
        });
        if !assigned_elsewhere
            && !receivers.contains(id.as_str())
            && !reads.of_statements(&body[..i]).contains(id)
        {
            constants.insert(id.clone(), literal);
        }
    }
    constants
}

/// Returns whether any code in `body`, functions included, calls `pop` with a key on a map or
/// `remove` on a set, whose type `types` gives by span.
fn pops_maps(body: &[Stmt], types: &HashMap<Span, Type>) -> bool {
    let mut found = false;
    visit_statements(body, &mut |stmt| {
        for expr in stmt.exprs() {
            expr.visit(&mut |expr| {
                if let ExprKind::Call { func, args, .. } = &expr.kind
                    && let ExprKind::Attribute { value, attr, .. } = &func.kind
                    && (attr == "pop" || attr == "remove")
                    && args.len() == 1
                    && matches!(types.get(&value.span), Some(Type::Map(..)))
                {
                    found = true;
                }
            });
        }
    });
    found
}

/// Calls `f` on every statement of `body`, in blocks and function bodies too.
fn visit_statements<'a>(body: &'a [Stmt], f: &mut impl FnMut(&'a Stmt)) {
    for stmt in body {
        f(stmt);
        match &stmt.kind {
            StmtKind::If { body, orelse, .. } => {
                visit_statements(body, f);
                visit_statements(orelse, f);
            }
            StmtKind::While { body, .. }
            | StmtKind::For { body, .. }
            | StmtKind::FunctionDef { body, .. } => visit_statements(body, f),
            StmtKind::ImplDef { methods, .. } | StmtKind::TraitDef { methods, .. } => {
                visit_statements(methods, f)
            }
            StmtKind::Match { cases, .. } => {
                for case in cases {
                    visit_statements(&case.body, f);
                }
            }
            _ => {}
        }
    }
}

/// Adds to `out` every variable that top-level code `body`, in blocks too, calls a method on,
/// as `n` in `n.bump()`.
fn method_receivers<'a>(body: &'a [Stmt], out: &mut HashSet<&'a str>) {
    for stmt in body {
        for expr in stmt.exprs() {
            expr.visit(&mut |expr| {
                if let ExprKind::Call { func, .. } = &expr.kind
                    && let ExprKind::Attribute { value, .. } = &func.kind
                    && let ExprKind::Name { id, .. } = &value.kind
                {
                    out.insert(id);
                }
            });
        }
        match &stmt.kind {
            StmtKind::If { body, orelse, .. } => {
                method_receivers(body, out);
                method_receivers(orelse, out);
            }
            StmtKind::While { body, .. } | StmtKind::For { body, .. } => {
                method_receivers(body, out)
            }
            StmtKind::Match { cases, .. } => {
                for case in cases {
                    method_receivers(&case.body, out);
                }
            }
            _ => {}
        }
    }
}

/// A function lowering makes for a type some code needs it for, called through
/// [`Callee::Helper`].
#[derive(Clone, PartialEq)]
enum Helper {
    /// Prints a value of an enum or struct type.
    Print(Type),
    /// Compares two values of an enum, list, or map type with `==`.
    Equal(Type),
    /// The code of a function value of the stone function `function` (the label of its copy,
    /// for a generic one), which takes the value first and then arguments of types `params`, and
    /// calls the function with the copies of types `captures` the value holds, if it is a
    /// closure, and then the arguments, giving each the function owns, as `owned` says from
    /// the copies on, a reference first, since a call through a value borrows them all.
    FunctionValue {
        function: String,
        captures: Vec<Type>,
        owned: Vec<bool>,
        params: Vec<Type>,
        ret: Type,
    },
    /// Prints the value of type `ty` a trait value holds, with strings quoted if `nested`,
    /// taking the trait value and the print depth: an entry of the type's table.
    TraitPrint { ty: Type, nested: bool },
    /// Calls the method at `index` of `trait_` for the value of type `ty` a trait value holds,
    /// taking the trait value and then the method's arguments: an entry of the type's table.
    TraitMethod {
        trait_: String,
        ty: Type,
        index: usize,
    },
    /// Runs a task: calls the function value it takes, which returns a value of type `T`, and
    /// returns an object holding the values of what it returned, or 0 for a function without a
    /// value, which the runtime keeps for the task's joins.
    TaskEntry(Type),
}

impl Helper {
    /// Returns the helper's label.
    ///
    /// For example, `option[list[int]]` is printed by `stone.print_enum.option.list_int`, `Point`
    /// by `stone.print_struct.Point`, two `option[int]`s are compared by
    /// `stone.eq_enum.option.int`, and two `list[str]`s by `stone.eq_list.str`.
    fn label(&self) -> String {
        match self {
            Helper::Print(ty @ Type::Struct { .. }) => {
                format!("stone.print_struct.{}", mangle(ty))
            }
            Helper::Print(ty) => format!("stone.print_enum.{}", mangle(ty)),
            Helper::Equal(Type::List(elem)) => format!("stone.eq_list.{}", mangle(elem)),
            Helper::Equal(ty @ Type::Map(..)) => format!("stone.eq_map.{}", mangle(ty)),
            Helper::Equal(ty) => format!("stone.eq_enum.{}", mangle(ty)),
            Helper::FunctionValue { function, .. } => format!("stone.fn_value.{function}"),
            Helper::TraitPrint { ty, nested: false } => format!("stone.dyn_print.{}", mangle(ty)),
            Helper::TraitPrint { ty, nested: true } => {
                format!("stone.dyn_print_nested.{}", mangle(ty))
            }
            Helper::TraitMethod { trait_, ty, index } => {
                format!("stone.dyn.{trait_}.{}.{index}", mangle(ty))
            }
            Helper::TaskEntry(ty) => format!("stone.task_entry.{}", mangle(ty)),
        }
    }
}

/// Returns the label of the copy of the generic function `function` whose type parameters are
/// `args`: its name, then each type as [`mangle`] names it, each after two dots, which no linked
/// name or mangled type holds.
///
/// For example, `first` called with `list[int]` is `first..list_int`, and `zoo.pair` with `str`
/// and `int` is `zoo.pair..str..int`.
fn instance_label(function: &str, args: &[Type]) -> String {
    let args: Vec<String> = args.iter().map(mangle).collect();
    format!("{function}..{}", args.join(".."))
}

/// Names the type `ty` in a label.
///
/// For example, `option[tuple[int, str]]` is `option.tuple2_int_str`, and
/// `option[map[str, float]]` is `option.map_str_float`.
fn mangle(ty: &Type) -> String {
    match ty {
        Type::List(elem) => format!("list_{}", mangle(elem)),
        Type::Map(key, _) if ty.is_set() => format!("set_{}", mangle(key)),
        Type::Map(key, value) => format!("map_{}_{}", mangle(key), mangle(value)),
        Type::Tuple(fields) => {
            let fields: Vec<String> = fields.iter().map(mangle).collect();
            format!("tuple{}_{}", fields.len(), fields.join("_"))
        }
        Type::Enum { name, args } | Type::Struct { name, args } if args.is_empty() => name.clone(),
        Type::Enum { name, args } | Type::Struct { name, args } => {
            let args: Vec<String> = args.iter().map(mangle).collect();
            format!("{name}.{}", args.join("_"))
        }
        // the parameters, then what it returns
        Type::Function { params, ret } => {
            let params: Vec<String> = params.iter().map(mangle).collect();
            let ret = match **ret {
                Type::Unit => "unit".to_string(),
                _ => mangle(ret),
            };
            format!("fn{}_{}_{ret}", params.len(), params.join("_"))
        }
        Type::Trait(name) => format!("dyn_{name}"),
        // a generic function over what a function without a value gives, as `thread.spawn`
        Type::Unit => "unit".to_string(),
        other => other.to_string(),
    }
}

/// How many bytes apart the entries of a trait value's table are: each is a jump, padded to 8.
pub const TABLE_ENTRY: usize = 8;
/// The entry of a trait value's table that prints the value it holds.
const TABLE_PRINT: usize = 0;
/// The entry that prints it inside a list, with strings quoted.
const TABLE_PRINT_NESTED: usize = 1;
/// The entry of the trait's first method, after which the others follow in order.
const TABLE_METHODS: usize = 2;

/// What lowering each function shares.
struct Context<'a> {
    /// Whether a piece of arithmetic on lists that a GPU could compute first tries one, and
    /// whether that GPU is simulated, which `gpu_sys.simulated()` tells.
    gpu_launch: Launch,
    /// The system the program runs on, which `gui_sys.on_windows()` tells.
    os: Os,
    types: &'a HashMap<Span, Type>,
    /// The type of each variable, including one for each value of a tuple variable, such as
    /// `t.0` for `t`.
    variables: &'a Variables,
    /// Every global, in the order they are first assigned, each value of a tuple as its own.
    globals: &'a [String],
    global_set: HashSet<String>,
    /// The globals that hold one literal for the whole program, with the immediate each reads as
    /// (see [`constant_globals`]).
    constant_globals: HashMap<String, i64>,
    /// The value of every constant, by its linked name (`Analysis::constants`), which every read
    /// of one lowers to.
    constants: &'a HashMap<String, ConstValue>,
    /// Whether the program removes entries from maps, which can leave holes in a map's entries
    /// that must close up before anything reads them as a list (see `builtins::map_runtime`).
    shrinks_maps: bool,
    /// For each function, whether it owns each parameter, which it does if it assigns or changes
    /// it. A caller gives an owned parameter a reference of its own.
    owned_params: HashMap<String, Vec<bool>>,
    /// For each function, the globals it or any function it calls may read, which a caller must
    /// not move into it, by their stone names.
    global_reads: GlobalReads,
    /// The variants of every enum the program defines.
    enums: &'a Enums,
    /// Whether any variable holds a socket or listener, which is released at its last use.
    handles: bool,
    /// The fields of every struct the program defines.
    structs: &'a Structs,
    /// How every call of a function of an `impl` block was resolved, by the call's span.
    methods: &'a Methods,
    /// The type arguments of every call of a generic function, by the call's span.
    instances: &'a HashMap<Span, Instance>,
    /// The traits each type implements, by the type's linked name, which say whether a struct
    /// compares and orders by methods of its own.
    implemented: &'a HashMap<String, Vec<String>>,
    /// Every function named as a value, by the name's span, with its linked name.
    function_values: &'a HashMap<Span, String>,
    /// The span of every call of a function value.
    indirect_calls: &'a HashSet<Span>,
    /// Every conversion `Type(value)`, by the call's span.
    conversions: &'a HashMap<Span, Conversion>,
    /// Every value that becomes a trait value, by the value's span.
    coercions: &'a HashMap<Span, Coercion>,
    /// The type each pattern of a trait value tests for, by the pattern's span.
    type_patterns: &'a HashMap<Span, Type>,
    /// The methods of each trait that is a type of values, in the order of its tables.
    trait_values: &'a HashMap<String, Vec<TraitValueMethod>>,
    /// The table of methods of each type some trait value holds, in the order lowering first
    /// needed it: its label and the label of each entry ([`Lowerer::table`]).
    tables: RefCell<Vec<(String, Vec<String>)>>,
    /// Each copy of a function some code calls, in the order it was first called: one for each
    /// set of types a generic function is called with, and for each function value a function
    /// is passed for a parameter it never assigns.
    requested: RefCell<Vec<Request>>,
    /// Each helper some code calls, in the order it was first called: one that prints values of
    /// each enum and struct type the program prints, and one that compares values of each enum
    /// type it compares.
    helpers: RefCell<Vec<Helper>>,
    /// Each piece of arithmetic on lists a GPU could compute, in the order lowering met it.
    device_kernels: RefCell<Vec<DeviceKernel>>,
    /// How the values of each enum type are laid out, boxed or flat.
    layouts: Layouts,
    /// The type each function returns, by its linked name.
    returns: HashMap<String, Type>,
    /// The span of each test of the asserts a function starts with, by its linked name
    /// (`Analysis::preconditions`), which lowering records for callers to prove.
    preconditions: &'a HashMap<String, Vec<Span>>,
    /// The globals a task may read (`Analysis::task_globals`), which each start of a task marks
    /// as shared.
    task_globals: &'a [String],
}

/// A copy of a function lowering makes: of a generic function for the types `instance` gives
/// its type parameters, and with each parameter `constants` names bound to the function value
/// a call passed it, which the copy then calls directly, without taking it as an argument.
///
/// For example, `xs.map(double)` with `xs` a `list[int]` calls the copy of `prelude.map` with
/// `int` for both `T` and `U`, and `f`, its parameter 1, bound to `double`.
#[derive(Clone, Debug, PartialEq)]
struct Request {
    instance: Instance,
    constants: Vec<(usize, BoundFunction)>,
}

impl Request {
    /// Returns the copy's label: its instance's, as [`instance_label`] names it, or the
    /// function's own name if it is not generic, then each bound parameter's position and
    /// function's label after two dots.
    ///
    /// For example, `prelude.map` for `int` and `str` with `f` bound to `show` is
    /// `prelude.map..int..str..fn1.show`.
    fn label(&self) -> String {
        let mut label = match self.instance.args.is_empty() {
            true => self.instance.function.clone(),
            false => instance_label(&self.instance.function, &self.instance.args),
        };
        for (position, constant) in &self.constants {
            label.push_str(&format!("..fn{position}.{}", constant.label));
        }
        label
    }
}

/// The function a parameter of a copy holds, which every call of the parameter calls directly:
/// its stone name, for what it owns and reads, the label of its copy, and, for a closure's
/// lambda, the types of the copies it takes first, which the copy takes in the parameter's place.
///
/// For example, `first` used for `list[int]` is `first` with the label `first..list_int`, and
/// `|x| x > limit` is `lambda.2.12` taking an `int` first.
#[derive(Clone, Debug, PartialEq)]
struct BoundFunction {
    base: String,
    label: String,
    captures: Vec<Type>,
}

/// A name a `match` case binds, the values it takes, one for each value of a tuple, and how each
/// is counted.
type Binding = (String, Vec<Operand>, Vec<Option<RcKind>>);

/// What [`Lowerer::unwrapped`] finds for `unwrap`, `unwrap_or`, or `unwrap_err`: the tag of the
/// variant whose value it gives, that value's position among the enum's type arguments, the
/// error it stops the program with otherwise, and, for a result, the position of the other
/// variant's value, which the error goes on with.
type Unwrapped = (usize, usize, &'static str, Option<usize>);

/// What a `for` loop walks: a range up to an end, or a list.
#[derive(Clone, Copy)]
enum Iterable {
    Range(Operand),
    List(Operand),
    /// A string or, if `bytes`, bytes, and its length, which cannot change while the loop holds
    /// it.
    Str(Operand, Operand, bool),
}

/// A loop that `break` and `cont` can leave.
struct Loop {
    exit: BlockId,
    header: BlockId,
    /// The list or string a `for` loop walks, which it holds a reference to until it ends.
    held: Option<(Operand, RcKind)>,
}

/// A block being built, which may not have a terminator yet.
struct PendingBlock {
    insts: Vec<Inst>,
    spans: Vec<Span>,
    term: Option<Terminator>,
    term_span: Span,
    loop_depth: u32,
}

/// Lowers one function body.
struct Lowerer<'a> {
    context: &'a Context<'a>,
    /// The function's label, or `None` for `main`.
    name: Option<String>,
    /// The function's stone name, which is its label except in a copy of a generic function,
    /// whose label also names its types.
    base: Option<String>,
    /// The type each type parameter stands for in a copy of a generic function, by name.
    substitution: HashMap<String, Type>,
    /// The type of each variable of a copy of a generic function, with its type parameters
    /// filled in, including one for each value of a tuple or struct.
    instance_variables: HashMap<String, Type>,
    /// The label a call through a bound resolved to in this copy, by the call's span, which
    /// [`Lowerer::callee_label`] gives instead of the trait's method.
    dispatched: Option<(Span, String)>,
    /// The function each parameter bound in this copy holds, by the parameter's name, which
    /// the copy takes no argument for.
    constants: HashMap<String, BoundFunction>,
    /// The values of the copies a closure's lambda takes, which this copy takes in place of each
    /// parameter bound to one, by the parameter's name.
    bound_captures: HashMap<String, Vec<Operand>>,
    /// Each local's vreg. Empty in `main`, where assigned names are globals.
    locals: HashMap<String, VReg>,
    /// The locals that own a reference, which are released when the function returns.
    counted_locals: Vec<(VReg, RcKind)>,
    /// Temporaries that own a reference, which whatever uses them must give away or release.
    owned: HashMap<VReg, RcKind>,
    /// References an assignment took for its target but has not stored yet, while it evaluates
    /// the target's indexes, which a `?` there releases before returning.
    pending: Vec<(Operand, RcKind)>,
    vreg_count: u32,
    blocks: Vec<PendingBlock>,
    /// Block ids in the order they were started, which becomes the layout order.
    order: Vec<BlockId>,
    /// The block instructions go to, or `None` after a terminator, until the next block starts.
    current: Option<BlockId>,
    /// Each enclosing loop, innermost last.
    loops: Vec<Loop>,
    loop_depth: u32,
    /// The variables whose value the next call to a stone function, or elementwise arithmetic,
    /// may move into it, since nothing reads them after the call: the target of `x = f(...)`, or
    /// every counted local for `ret f(...)`.
    movable: Vec<String>,
    /// The locals and globals a call moved, whose old value the assignment or return that follows
    /// must not release.
    moved_locals: HashSet<VReg>,
    moved_globals: HashSet<String>,
    /// The variables still read after each statement of the body being lowered.
    live_after: LiveAfter,
    /// The region whose lists stay on a GPU that is being lowered, if any.
    region: Option<resident::Region>,
    /// The variables the expression statement being lowered uses for the last time, which an
    /// `append` it makes may move into the list.
    statement_last_uses: Vec<String>,
    /// The local variables a closure in the statement being lowered may take, rather than
    /// copy: those it uses for the last time and mentions only once.
    closure_moves: Vec<String>,
    /// The innermost statement or expression being lowered, which each instruction records as
    /// where a runtime error at it points.
    span: Span,
    /// The values the `match` statements being lowered hold, which they release when they end,
    /// each with how many loops enclose it, so `ret` releases them all and `break` and `cont`
    /// those inside the loop they leave.
    held: Vec<(Operand, RcKind, usize)>,
    /// How many enum values the value being printed is inside, which a printer of an enum
    /// passes on to the printers of the enum values it holds.
    print_depth: Operand,
    /// How many enum values the values being compared are inside, which a comparer of an enum
    /// passes on to the comparers of the enum values it holds.
    compare_depth: Operand,
    /// Whether this is a method that changes `self`, which returns the values of `self` after
    /// its own, for the caller to store back into the receiver.
    returns_self: bool,
    /// The keys that [`Lowerer::place_indexes`] evaluated to owned strings for the statement
    /// being lowered, which it releases once the change is made.
    place_keys: Vec<Operand>,
    /// Whether the next expression lowered with [`Lowerer::expr_into`] may be a flat enum,
    /// which [`Lowerer::flat_enum`] asks for.
    allow_flat: bool,
    /// The values of a flat enum a builtin lowered, with the span of the expression they are the
    /// value of, which [`Lowerer::flat_enum`] takes ([`Lowerer::flat_result`]).
    flat_out: Option<(Span, Vec<Operand>)>,
    /// The expression whose value becomes a trait value, by its span, while its own value is
    /// lowered, and that value's type, which the span has instead of the trait value's.
    uncoerced: Option<(Span, Type)>,
    /// The vregs of the function's parameters, which a precondition may read.
    params: Vec<VReg>,
    /// The preconditions a caller may prove, as [`Lowerer::record_precondition`] found them, each
    /// `check` the block as lowering numbers it until the layout.
    preconditions: Vec<Precondition>,
}

impl<'a> Lowerer<'a> {
    fn new(context: &'a Context<'a>, name: Option<String>) -> Self {
        Lowerer {
            context,
            base: name.clone(),
            name,
            substitution: HashMap::new(),
            instance_variables: HashMap::new(),
            dispatched: None,
            constants: HashMap::new(),
            bound_captures: HashMap::new(),
            locals: HashMap::new(),
            counted_locals: Vec::new(),
            owned: HashMap::new(),
            pending: Vec::new(),
            vreg_count: 0,
            blocks: Vec::new(),
            order: Vec::new(),
            current: None,
            loops: Vec::new(),
            loop_depth: 0,
            movable: Vec::new(),
            moved_locals: HashSet::new(),
            moved_globals: HashSet::new(),
            live_after: LiveAfter::new(),
            region: None,
            statement_last_uses: Vec::new(),
            closure_moves: Vec::new(),
            place_keys: Vec::new(),
            allow_flat: false,
            flat_out: None,
            uncoerced: None,
            span: Span::default(),
            held: Vec::new(),
            print_depth: Operand::Imm(0),
            compare_depth: Operand::Imm(0),
            returns_self: false,
            params: Vec::new(),
            preconditions: Vec::new(),
        }
    }

    /// Returns a lowerer for `copy` of a function, whose type parameters, named `names`, stand
    /// for the copy's types, and whose parameters it binds hold their functions.
    fn new_instance(
        context: &'a Context<'a>,
        copy: &Request,
        names: &[String],
        args: &[Arg],
    ) -> Self {
        let instance = &copy.instance;
        let function = &instance.function;
        let substitution: HashMap<String, Type> =
            names.iter().cloned().zip(instance.args.clone()).collect();
        let mut lowerer = Lowerer::new(context, Some(copy.label()));
        lowerer.base = Some(function.clone());
        for (position, constant) in &copy.constants {
            if let Some(arg) = args.get(*position) {
                lowerer.constants.insert(arg.arg.clone(), constant.clone());
            }
        }
        let scope = Some(function.clone());
        let mut own: Vec<(&String, Type)> = context
            .variables
            .iter()
            .filter(|((owner, _), _)| *owner == scope)
            .map(|((_, name), ty)| (name, ty.substitute(&substitution)))
            .collect();
        own.sort_by(|a, b| a.0.cmp(b.0));
        for (name, ty) in &own {
            lowerer
                .instance_variables
                .insert((*name).clone(), ty.clone());
        }
        // the generic body's leaves of a variable whose type holds a type parameter are not the
        // copy's: in a Node[T] with T a tuple of two values, the second leaf is the tuple's
        // second value, not the next field, so each variable's leaves come from its own type
        for (name, ty) in &own {
            if context.layouts.is_flat(ty) {
                for (i, leaf) in context.layouts.leaves(ty).into_iter().enumerate() {
                    lowerer.instance_variables.insert(leaf_name(name, i), leaf);
                }
            }
        }
        lowerer.substitution = substitution;
        lowerer
    }

    /// Returns `ty` with the type parameters of this copy of a generic function filled in.
    fn fill(&self, ty: &Type) -> Type {
        match self.substitution.is_empty() {
            true => ty.clone(),
            false => ty.substitute(&self.substitution),
        }
    }

    /// Returns the type the checker gave the expression at `span`, with the type parameters of
    /// this copy of a generic function filled in.
    fn span_type(&self, span: Span) -> Option<Type> {
        if let Some((coerced, ty)) = &self.uncoerced
            && *coerced == span
        {
            return Some(ty.clone());
        }
        self.context.types.get(&span).map(|ty| self.fill(ty))
    }

    /// Returns the coercion that makes the value of `expr` a trait value, unless its own value
    /// is being lowered.
    fn coercion(&self, expr: &Expr) -> Option<&'a Coercion> {
        if self
            .uncoerced
            .as_ref()
            .is_some_and(|(span, _)| *span == expr.span)
        {
            return None;
        }
        self.context.coercions.get(&expr.span)
    }

    /// Returns the label to call for the stone function `name` at the call `call`: its own, or
    /// for a generic function the label of its copy for the call's types, which this asks
    /// lowering to make.
    fn callee_label(&self, name: &str, call: Span) -> String {
        if let Some((span, label)) = &self.dispatched
            && *span == call
        {
            return label.clone();
        }
        let Some(instance) = self.context.instances.get(&call) else {
            return name.to_string();
        };
        let instance = Instance {
            function: instance.function.clone(),
            args: instance.args.iter().map(|a| self.fill(a)).collect(),
        };
        self.request(instance)
    }

    /// Returns the label of the copy `instance` of a generic function, asking lowering to make
    /// it.
    fn request(&self, instance: Instance) -> String {
        self.request_copy(Request {
            instance,
            constants: vec![],
        })
    }

    /// Returns the label of `copy`, asking lowering to make it.
    fn request_copy(&self, copy: Request) -> String {
        let label = copy.label();
        let mut requested = self.context.requested.borrow_mut();
        if !requested.contains(&copy) {
            requested.push(copy);
        }
        label
    }

    /// Returns the label to call for the stone function `name` at `call`, where the arguments
    /// `args` go to its parameters from `first` on, and which of those it binds: none, and the
    /// label [`Lowerer::callee_label`] gives, unless an argument is a function value known here,
    /// a function named as a value or a parameter this copy binds, for a parameter `name` never
    /// assigns. Then the label is of the copy that calls that function directly.
    ///
    /// For example, `apply(double, 1)` calls `apply..fn0.double`, binding parameter 0.
    fn specialized_label(
        &self,
        name: &str,
        call: Span,
        args: &[Expr],
        first: usize,
    ) -> (String, HashSet<usize>) {
        let through_bound = self
            .dispatched
            .as_ref()
            .is_some_and(|(span, _)| *span == call);
        let owned = self.context.owned_params.get(name);
        let mut constants = vec![];
        for (i, arg) in args.iter().enumerate() {
            if through_bound || owned.and_then(|owned| owned.get(first + i)) != Some(&false) {
                continue;
            }
            let constant = match (&arg.kind, self.context.function_values.get(&arg.span)) {
                (ExprKind::Name { .. }, Some(base)) => BoundFunction {
                    base: base.clone(),
                    label: self.callee_label(base, arg.span),
                    captures: vec![],
                },
                // a closure's copies are passed in its place
                (ExprKind::Closure { captures, .. }, Some(base)) => {
                    let Some(types) = captures
                        .iter()
                        .map(|capture| self.span_type(capture.span))
                        .collect::<Option<Vec<Type>>>()
                    else {
                        continue;
                    };
                    BoundFunction {
                        base: base.clone(),
                        label: self.callee_label(base, arg.span),
                        captures: types,
                    }
                }
                (ExprKind::Name { id, .. }, None) => match self.constants.get(id) {
                    Some(constant) => constant.clone(),
                    None => continue,
                },
                _ => continue,
            };
            constants.push((first + i, constant));
        }
        if constants.is_empty() {
            return (self.callee_label(name, call), HashSet::new());
        }
        let instance = match self.context.instances.get(&call) {
            Some(instance) => Instance {
                function: instance.function.clone(),
                args: instance.args.iter().map(|a| self.fill(a)).collect(),
            },
            None => Instance {
                function: name.to_string(),
                args: vec![],
            },
        };
        let bound = constants.iter().map(|(i, _)| i - first).collect();
        (
            self.request_copy(Request {
                instance,
                constants,
            }),
            bound,
        )
    }

    fn function(mut self, args: &[Arg], body: &[Stmt]) -> Result<Function, String> {
        let mut params = Vec::new();
        let mut assigned = Vec::new();
        let mut changed = HashSet::new();
        if self.name.is_some() {
            // a tuple is passed as each of its values
            for arg in args {
                for leaf in self.leaf_names(&arg.arg) {
                    let reg = self.local(&leaf);
                    // a parameter this copy binds takes no argument
                    if !self.constants.contains_key(&arg.arg) {
                        params.push(reg);
                    }
                }
                // but the copies of a closure bound to it, if any
                if let Some(bound) = self.constants.get(&arg.arg).cloned() {
                    let mut taken = vec![];
                    for ty in &bound.captures {
                        for _ in self.leaves(ty) {
                            let reg = self.fresh();
                            params.push(reg);
                            taken.push(Operand::Reg(reg));
                        }
                    }
                    self.bound_captures.insert(arg.arg.clone(), taken);
                }
            }
            collect_assigned(body, &mut assigned);
            collect_changed(body, &mut changed, self.context.methods);
            // a parameter a sum starts from is owned too (`sum_starts`)
            if let Some(owned) = self
                .base
                .as_ref()
                .and_then(|base| self.context.owned_params.get(base))
            {
                for (arg, &owned) in args.iter().zip(owned) {
                    if owned {
                        changed.insert(arg.arg.clone());
                    }
                }
            }
            for (name, _) in &assigned {
                for leaf in self.leaf_names(name) {
                    self.local(&leaf);
                }
            }
        }

        self.live_after = live_after(
            body,
            &self.context.global_reads,
            &kept_at_exit(args),
            &locals(args, body),
        );
        // a method owns `self` exactly when it changes it
        self.returns_self = args.first().is_some_and(|arg| arg.arg == "self")
            && self.base.as_ref().is_some_and(|name| {
                self.context
                    .owned_params
                    .get(name)
                    .is_some_and(|owned| owned.first() == Some(&true))
            });
        let entry = self.new_block();
        self.start(entry);
        // the caller gives a parameter the function assigns or changes a reference of its own to
        // release, and other counted locals start null, since they may not be assigned on every
        // path
        let names: Vec<String> = args
            .iter()
            .map(|arg| &arg.arg)
            .chain(assigned.iter().map(|(name, _)| name))
            .flat_map(|name| self.leaf_names(name))
            .collect();
        let mut seen = HashSet::new();
        for name in &names {
            let reg = self.locals[name];
            let Some(kind) = self.variable_kind(name) else {
                continue;
            };
            let name = variable_of(name);
            if !seen.insert(reg) {
                continue;
            }
            if !params.contains(&reg) {
                self.push(Inst::Copy {
                    dst: reg,
                    src: Operand::Imm(0),
                });
            } else if !assigned.iter().any(|(assigned, _)| assigned == name)
                && !changed.contains(name)
            {
                continue;
            }
            self.counted_locals.push((reg, kind));
        }

        self.params = params.clone();
        self.stmts(body)?;
        // falling off the end returns none, and main exits with 0
        if self.current.is_some() {
            self.leave(&[Operand::Imm(0)]);
        }

        let blocks = self.layout();
        // each check's block where the layout put it
        let mut preconditions = std::mem::take(&mut self.preconditions);
        for precondition in &mut preconditions {
            let at = self.order.iter().position(|&id| id == precondition.check);
            precondition.check = BlockId(at.ok_or("a precondition's block was never placed")?);
        }
        Ok(Function {
            name: self.name.clone(),
            params,
            blocks,
            vreg_count: self.vreg_count,
            helper: false,
            inlined: Vec::new(),
            preconditions,
        })
    }

    /// Makes the `main` of a build for `stone test`, which calls the test function of `tests`
    /// that the `STONE_TEST` environment variable names, such as `test.4.1`, and runs none of
    /// the program's top-level statements, or stops the program if it names none of them.
    fn test_main(mut self, tests: &[String]) -> Function {
        let entry = self.new_block();
        self.start(entry);
        let key = self.fresh();
        self.push(Inst::StrAddr {
            dst: key,
            text: TEST_VARIABLE.to_string(),
        });
        // a new string, or 0 when the variable is not set
        let name = self.runtime_call("stone.os_env", vec![Operand::Reg(key)], None);
        let (missing, done) = (self.new_block(), self.new_block());
        let first = self.new_block();
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Eq,
            float: false,
            lhs: name,
            rhs: Operand::Imm(0),
            then: missing,
            otherwise: first,
        });
        self.start(first);
        for test in tests {
            let text = self.fresh();
            self.push(Inst::StrAddr {
                dst: text,
                text: test.clone(),
            });
            let same = self.runtime_call("stone.str_eq", vec![name, Operand::Reg(text)], None);
            let (run, next) = (self.new_block(), self.new_block());
            self.terminate(Terminator::Branch {
                cond: same,
                then: run,
                otherwise: next,
            });
            self.start(run);
            let result = self.fresh();
            self.push(Inst::Call {
                dsts: vec![result],
                callee: Callee::User(test.clone()),
                args: vec![],
            });
            self.jump(done);
            self.start(next);
        }
        self.jump(missing);
        self.start(missing);
        self.terminate(Terminator::Fail(
            format!("{TEST_VARIABLE} names no test of this program"),
            vec![],
        ));
        self.start(done);
        self.push(Inst::Release {
            src: name,
            kind: RcKind::Str,
        });
        self.leave(&[Operand::Imm(0)]);
        Function {
            name: None,
            params: vec![],
            blocks: self.layout(),
            vreg_count: self.vreg_count,
            helper: false,
            inlined: Vec::new(),
            preconditions: Vec::new(),
        }
    }

    /// Makes the function that prints a value of the enum type `ty` as the interpreter does, such
    /// as `Shape.Rect(2.0, 3.0)` or `some('a')`, given the value and how many enum values it is
    /// inside. Printing one nested too deeply stops the program, pointing at the `print` that
    /// called it, which recorded its site.
    fn enum_printer(mut self, ty: &Type) -> Result<Function, String> {
        let params = self.fresh_leaves(ty);
        let values: Vec<Operand> = params.iter().copied().map(Operand::Reg).collect();
        let depth = self.fresh();
        let entry = self.new_block();
        self.start(entry);
        self.print_depth = self.enter_level(Operand::Reg(depth), PRINT_DEPTH);
        let all = variants(self.context.enums, ty);
        let tag = self.tag_value(ty, &values);
        let def = match ty {
            Type::Enum { name, .. } => self.context.enums.get(name),
            _ => None,
        };
        let names: Vec<Option<Vec<String>>> = (0..all.len())
            .map(|k| {
                def.and_then(|def| def.field_names(k))
                    .map(<[String]>::to_vec)
            })
            .collect();
        for (k, (name, fields)) in all.iter().enumerate() {
            let names = names[k].as_deref();
            if k + 1 < all.len() {
                let (this, next) = (self.new_block(), self.new_block());
                self.terminate(Terminator::CmpBranch {
                    cond: Cond::Eq,
                    float: false,
                    lhs: tag,
                    rhs: Operand::Imm(k as i64),
                    then: this,
                    otherwise: next,
                });
                self.start(this);
                self.print_variant(ty, k, name, fields, names, &values);
                self.terminate(Terminator::Return(vec![Operand::Imm(0)]));
                self.start(next);
            } else {
                self.print_variant(ty, k, name, fields, names, &values);
                self.terminate(Terminator::Return(vec![Operand::Imm(0)]));
            }
        }
        let mut params = params;
        params.push(depth);
        Ok(Function {
            name: self.name.clone(),
            params,
            blocks: self.layout(),
            vreg_count: self.vreg_count,
            helper: true,
            inlined: Vec::new(),
            preconditions: Vec::new(),
        })
    }

    /// Makes the function that prints a value of the struct type `ty` as the interpreter does,
    /// such as `Point(x=1.0, y=2.0)`, given the struct's values and how many enum and struct
    /// values it is inside. Printing one nested too deeply stops the program, as for enums.
    fn struct_printer(mut self, ty: &Type) -> Result<Function, String> {
        let Type::Struct { name, .. } = ty else {
            return Err("only a struct has fields to print".to_string());
        };
        let values: Vec<VReg> = self.leaves(ty).iter().map(|_| self.fresh()).collect();
        let depth = self.fresh();
        let entry = self.new_block();
        self.start(entry);
        self.print_depth = self.enter_level(Operand::Reg(depth), PRINT_DEPTH);
        self.print_text(&format!("{}(", struct_display(name)));
        let mut start = 0;
        for (k, (field, field_ty)) in ty.struct_fields(self.context.structs).iter().enumerate() {
            if k > 0 {
                self.print_char(',');
                self.print_char(' ');
            }
            self.print_text(&format!("{field}="));
            let end = start + self.leaves(field_ty).len();
            let field_values: Vec<Operand> = values[start..end]
                .iter()
                .copied()
                .map(Operand::Reg)
                .collect();
            self.print_flat(field_ty, &field_values, true);
            start = end;
        }
        self.print_char(')');
        self.terminate(Terminator::Return(vec![Operand::Imm(0)]));
        let mut params = values;
        params.push(depth);
        Ok(Function {
            name: self.name.clone(),
            params,
            blocks: self.layout(),
            vreg_count: self.vreg_count,
            helper: true,
            inlined: Vec::new(),
            preconditions: Vec::new(),
        })
    }

    /// Stops the program with `message` if a printer or comparer was called inside `depth` enum
    /// and struct values, which is more than it may go into, and otherwise returns the depth one
    /// level deeper, for the helpers it calls.
    fn enter_level(&mut self, depth: Operand, message: &str) -> Operand {
        let (deep, shallow) = (self.new_block(), self.new_block());
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Ge,
            float: false,
            lhs: depth,
            rhs: Operand::Imm(MAX_PRINT_DEPTH as i64),
            then: deep,
            otherwise: shallow,
        });
        self.start(deep);
        self.terminate(Terminator::Fail(message.to_string(), vec![]));
        self.start(shallow);
        let inner = self.fresh();
        self.push(Inst::Binary {
            op: BinOp::Add,
            dst: inner,
            lhs: depth,
            rhs: Operand::Imm(1),
        });
        Operand::Reg(inner)
    }

    /// Makes the function that compares two values of the enum type `ty` with `==`, given the two
    /// and how many enum values they are inside, returning 1 if they are equal and 0 if not: the
    /// same variant, and then the same values, compared in turn until two differ. Comparing ones
    /// nested too deeply stops the program, pointing at the comparison that called it, which
    /// recorded its site.
    fn enum_comparer(mut self, ty: &Type) -> Result<Function, String> {
        let (a, b) = (self.fresh_leaves(ty), self.fresh_leaves(ty));
        let depth = self.fresh();
        let a_values: Vec<Operand> = a.iter().copied().map(Operand::Reg).collect();
        let b_values: Vec<Operand> = b.iter().copied().map(Operand::Reg).collect();
        let entry = self.new_block();
        self.start(entry);
        self.compare_depth = self.enter_level(Operand::Reg(depth), COMPARE_DEPTH);
        let tag_a = self.tag_value(ty, &a_values);
        let tag_b = self.tag_value(ty, &b_values);
        let (same, equal, differ) = (self.new_block(), self.new_block(), self.new_block());
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Eq,
            float: false,
            lhs: tag_a,
            rhs: tag_b,
            then: same,
            otherwise: differ,
        });
        self.start(same);
        // a variant without values is equal to itself, so only the others need their own block
        for (k, (_, fields)) in variants(self.context.enums, ty).iter().enumerate() {
            let leaves: Vec<Type> = fields.iter().flat_map(|field| self.leaves(field)).collect();
            if leaves.is_empty() {
                continue;
            }
            let compared: Vec<Compared> = fields.iter().flat_map(|f| self.compared(f)).collect();
            let (this, next) = (self.new_block(), self.new_block());
            self.terminate(Terminator::CmpBranch {
                cond: Cond::Eq,
                float: false,
                lhs: tag_a,
                rhs: Operand::Imm(k as i64),
                then: this,
                otherwise: next,
            });
            self.start(this);
            // comparing changes nothing, so the values are borrowed
            let lhs = self.variant_values(ty, k, &a_values);
            let rhs = self.variant_values(ty, k, &b_values);
            self.equal_leaves(&compared, &lhs, &rhs, equal, differ);
            self.start(next);
        }
        self.jump(equal);
        self.start(equal);
        self.terminate(Terminator::Return(vec![Operand::Imm(1)]));
        self.start(differ);
        self.terminate(Terminator::Return(vec![Operand::Imm(0)]));
        let mut params = a;
        params.extend(b);
        params.push(depth);
        Ok(Function {
            name: self.name.clone(),
            params,
            blocks: self.layout(),
            vreg_count: self.vreg_count,
            helper: true,
            inlined: Vec::new(),
            preconditions: Vec::new(),
        })
    }

    /// Makes the function that compares two lists whose elements are of type `elem` with `==`,
    /// given the two and how many enum values, lists, and maps they are inside, returning 1 if
    /// they are equal and 0 if not: the same length, and then the same elements, compared in
    /// turn until two differ. Comparing ones nested too deeply stops the program, as
    /// [`Lowerer::enum_comparer`] does.
    fn list_comparer(mut self, elem: &Type) -> Result<Function, String> {
        let (a, b, depth) = (self.fresh(), self.fresh(), self.fresh());
        let entry = self.new_block();
        self.start(entry);
        self.compare_depth = self.enter_level(Operand::Reg(depth), COMPARE_DEPTH);
        let width = self.leaves(elem).len();
        let compared = self.compared(elem);
        // the lengths in slots, which are equal exactly when the counts of elements are
        let (len_a, len_b) = (self.fresh(), self.fresh());
        self.push(Inst::ListLen {
            dst: len_a,
            list: Operand::Reg(a),
        });
        self.push(Inst::ListLen {
            dst: len_b,
            list: Operand::Reg(b),
        });
        let (same, equal, differ) = (self.new_block(), self.new_block(), self.new_block());
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Eq,
            float: false,
            lhs: Operand::Reg(len_a),
            rhs: Operand::Reg(len_b),
            then: same,
            otherwise: differ,
        });
        self.start(same);
        // values compared by their bits, or floats, compare a vector of slots at a time
        let routine = match compared.as_slice() {
            all if all
                .iter()
                .all(|c| matches!(c, Compared::Value(Type::Int | Type::Bool))) =>
            {
                Some("stone.slots_eq")
            }
            all if all
                .iter()
                .all(|c| matches!(c, Compared::Value(Type::Float))) =>
            {
                Some("stone.floats_eq")
            }
            _ => None,
        };
        if let Some(routine) = routine {
            let result = self.fresh();
            self.push(Inst::Call {
                dsts: vec![result],
                callee: Callee::Runtime(routine),
                args: vec![Operand::Reg(a), Operand::Reg(b)],
            });
            self.terminate(Terminator::Return(vec![Operand::Reg(result)]));
            self.start(equal);
            self.terminate(Terminator::Return(vec![Operand::Imm(1)]));
            self.start(differ);
            self.terminate(Terminator::Return(vec![Operand::Imm(0)]));
            return Ok(Function {
                name: self.name.clone(),
                params: vec![a, b, depth],
                blocks: self.layout(),
                vreg_count: self.vreg_count,
                helper: true,
                inlined: Vec::new(),
                preconditions: Vec::new(),
            });
        }
        let next = self.fresh();
        self.push(Inst::Copy {
            dst: next,
            src: Operand::Imm(0),
        });
        let (header, body, step) = (self.new_block(), self.new_block(), self.new_block());
        self.loop_depth += 1;
        self.jump(header);
        self.start(header);
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Lt,
            float: false,
            lhs: Operand::Reg(next),
            rhs: Operand::Reg(len_a),
            then: body,
            otherwise: equal,
        });
        self.start(body);
        // comparing changes nothing, so the values are borrowed
        let lhs = self.borrowed_slots(Operand::Reg(a), Operand::Reg(next), width);
        let rhs = self.borrowed_slots(Operand::Reg(b), Operand::Reg(next), width);
        self.equal_leaves(&compared, &lhs, &rhs, step, differ);
        self.start(step);
        self.push(Inst::Binary {
            op: BinOp::Add,
            dst: next,
            lhs: Operand::Reg(next),
            rhs: Operand::Imm(width as i64),
        });
        self.jump(header);
        self.loop_depth -= 1;
        self.start(equal);
        self.terminate(Terminator::Return(vec![Operand::Imm(1)]));
        self.start(differ);
        self.terminate(Terminator::Return(vec![Operand::Imm(0)]));
        Ok(Function {
            name: self.name.clone(),
            params: vec![a, b, depth],
            blocks: self.layout(),
            vreg_count: self.vreg_count,
            helper: true,
            inlined: Vec::new(),
            preconditions: Vec::new(),
        })
    }

    /// Makes the function that compares two maps from `key` to `value` with `==`, given the two
    /// and how many enum values, lists, and maps they are inside, returning 1 if they are equal
    /// and 0 if not: the same number of entries, and then, for each entry of the first in order,
    /// an entry for its key in the second whose value is equal, stopping at the first that is
    /// missing or differs. Comparing ones nested too deeply stops the program, as
    /// [`Lowerer::enum_comparer`] does.
    fn map_comparer(mut self, key: &Type, value: &Type) -> Result<Function, String> {
        let (a, b, depth) = (self.fresh(), self.fresh(), self.fresh());
        let entry = self.new_block();
        self.start(entry);
        self.compare_depth = self.enter_level(Operand::Reg(depth), COMPARE_DEPTH);
        // an entry is its key, then its value's values
        let width = 1 + self.leaves(value).len();
        let compared = self.compared(value);
        // removed entries are left out of both, so each holds exactly its entries
        self.close_up(Operand::Reg(a));
        self.close_up(Operand::Reg(b));
        let (len_a, len_b) = (self.fresh(), self.fresh());
        self.push(Inst::ListLen {
            dst: len_a,
            list: Operand::Reg(a),
        });
        self.push(Inst::ListLen {
            dst: len_b,
            list: Operand::Reg(b),
        });
        let (same, equal, differ) = (self.new_block(), self.new_block(), self.new_block());
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Eq,
            float: false,
            lhs: Operand::Reg(len_a),
            rhs: Operand::Reg(len_b),
            then: same,
            otherwise: differ,
        });
        self.start(same);
        let next = self.fresh();
        self.push(Inst::Copy {
            dst: next,
            src: Operand::Imm(0),
        });
        let (header, body, found, step) = (
            self.new_block(),
            self.new_block(),
            self.new_block(),
            self.new_block(),
        );
        self.loop_depth += 1;
        self.jump(header);
        self.start(header);
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Lt,
            float: false,
            lhs: Operand::Reg(next),
            rhs: Operand::Reg(len_a),
            then: body,
            otherwise: equal,
        });
        self.start(body);
        let entry_key = self.fresh();
        self.push(Inst::ListGet {
            dst: entry_key,
            list: Operand::Reg(a),
            index: Operand::Reg(next),
            offset: 0,
        });
        let other = self.map_find(Operand::Reg(b), Operand::Reg(entry_key), key, None);
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Ge,
            float: false,
            lhs: other,
            rhs: Operand::Imm(0),
            then: found,
            otherwise: differ,
        });
        self.start(found);
        let first = self.slot(Operand::Reg(next), 1);
        let lhs = self.borrowed_slots(Operand::Reg(a), first, width - 1);
        let first = self.slot(other, 1);
        let rhs = self.borrowed_slots(Operand::Reg(b), first, width - 1);
        self.equal_leaves(&compared, &lhs, &rhs, step, differ);
        self.start(step);
        self.push(Inst::Binary {
            op: BinOp::Add,
            dst: next,
            lhs: Operand::Reg(next),
            rhs: Operand::Imm(width as i64),
        });
        self.jump(header);
        self.loop_depth -= 1;
        self.start(equal);
        self.terminate(Terminator::Return(vec![Operand::Imm(1)]));
        self.start(differ);
        self.terminate(Terminator::Return(vec![Operand::Imm(0)]));
        Ok(Function {
            name: self.name.clone(),
            params: vec![a, b, depth],
            blocks: self.layout(),
            vreg_count: self.vreg_count,
            helper: true,
            inlined: Vec::new(),
            preconditions: Vec::new(),
        })
    }

    /// Reads the `count` slots of `list` from slot `first` on, borrowed rather than retained,
    /// for code that only looks at them while the list is alive and unchanged.
    fn borrowed_slots(&mut self, list: Operand, first: Operand, count: usize) -> Vec<Operand> {
        (0..count)
            .map(|field| {
                let index = self.slot(first, field);
                let dst = self.fresh();
                self.push(Inst::ListGet {
                    dst,
                    list,
                    index,
                    offset: 0,
                });
                Operand::Reg(dst)
            })
            .collect()
    }

    /// Asks for `helper` to be made, unless something asked for it before, and returns its label.
    fn helper(&self, helper: Helper) -> String {
        let label = helper.label();
        let mut helpers = self.context.helpers.borrow_mut();
        if !helpers.contains(&helper) {
            helpers.push(helper);
        }
        label
    }

    /// Jumps to `then` if `lhs` and `rhs`, the values of two values of type `ty`, are equal, and
    /// to `otherwise` as soon as two of them differ, comparing them in turn.
    fn equal_branch(
        &mut self,
        ty: &Type,
        lhs: &[Operand],
        rhs: &[Operand],
        then: BlockId,
        otherwise: BlockId,
    ) {
        let compared = self.compared(ty);
        self.equal_leaves(&compared, lhs, rhs, then, otherwise);
    }

    /// Returns whether the struct type `ty` implements the trait `name`, as `eq` or `ord`.
    fn implements(&self, ty: &Type, name: &str) -> bool {
        let Type::Struct { name: owner, .. } = ty else {
            return false;
        };
        self.context
            .implemented
            .get(owner)
            .is_some_and(|traits| traits.iter().any(|t| t == name))
    }

    /// Returns what `==` compares in turn for values of type `ty`, in the order of their values:
    /// each value on its own, except the values of a struct that implements `eq`, which its
    /// `eq` compares together.
    fn compared(&self, ty: &Type) -> Vec<Compared> {
        if self.implements(ty, EQ) {
            return vec![Compared::Custom(ty.clone(), self.leaves(ty).len())];
        }
        match ty {
            Type::Tuple(fields) => fields.iter().flat_map(|f| self.compared(f)).collect(),
            Type::Struct { .. } => ty
                .struct_fields(self.context.structs)
                .iter()
                .flat_map(|(_, f)| self.compared(f))
                .collect(),
            _ => vec![Compared::Value(ty.clone())],
        }
    }

    /// Calls the method `name` of the struct type `ty`, which takes its values `lhs` as `self`
    /// and `rhs` as its other value, borrowing both unless it owns them, as `eq` and `cmp` do,
    /// and returns its result. `display` takes no other value, so its `rhs` is empty.
    fn compare_call(&mut self, ty: &Type, name: &str, lhs: &[Operand], rhs: &[Operand]) -> VReg {
        let Type::Struct { name: owner, args } = ty else {
            unreachable!("only a struct has its own '{name}'")
        };
        let function = format!("{owner}.{name}");
        let label = match args.is_empty() {
            true => function.clone(),
            false => self.request(Instance {
                function: function.clone(),
                args: args.clone(),
            }),
        };
        // a parameter it assigns is its own, so it gets a reference
        let owned = self
            .context
            .owned_params
            .get(&function)
            .cloned()
            .unwrap_or_default();
        let kinds: Vec<Option<RcKind>> = self.leaves(ty).iter().map(RcKind::of).collect();
        for (i, values) in [lhs, rhs].into_iter().enumerate() {
            if owned.get(i) == Some(&true) {
                for (&value, kind) in values.iter().zip(&kinds) {
                    if kind.is_some() {
                        self.push(Inst::Retain { src: value });
                    }
                }
            }
        }
        let result = self.fresh();
        self.push(Inst::Call {
            dsts: vec![result],
            callee: Callee::User(label),
            args: lhs.iter().chain(rhs).copied().collect(),
        });
        result
    }

    /// Jumps to `then` if each of `lhs` equals the one of `rhs` in the same place, where each
    /// pair is what `compared` says, and to `otherwise` at the first pair that differs:
    /// numbers and bools compare directly, strings by their contents, enum values through a
    /// comparer made for their type, and the values of a struct that implements `eq` by its
    /// `eq`.
    fn equal_leaves(
        &mut self,
        compared: &[Compared],
        lhs: &[Operand],
        rhs: &[Operand],
        then: BlockId,
        otherwise: BlockId,
    ) {
        if compared.is_empty() {
            self.jump(then);
            return;
        }
        let mut k = 0;
        for (i, part) in compared.iter().enumerate() {
            let next = if i + 1 < compared.len() {
                self.new_block()
            } else {
                then
            };
            let leaf = match part {
                Compared::Custom(ty, count) => {
                    let range = k..k + count;
                    let equal = self.compare_call(ty, "eq", &lhs[range.clone()], &rhs[range]);
                    self.terminate(Terminator::Branch {
                        cond: Operand::Reg(equal),
                        then: next,
                        otherwise,
                    });
                    k += count;
                    if next != then {
                        self.start(next);
                    }
                    continue;
                }
                Compared::Value(leaf) => leaf,
            };
            match leaf {
                Type::Str | Type::Bytes => {
                    let routine = equality_routine(leaf);
                    let equal = self.runtime_call(routine, vec![lhs[k], rhs[k]], None);
                    self.terminate(Terminator::Branch {
                        cond: equal,
                        then: next,
                        otherwise,
                    });
                }
                Type::Enum { .. } | Type::List(_) | Type::Map(..) => {
                    // a flat enum is several values, all handed over
                    let width = self.leaves(leaf).len();
                    let label = self.helper(Helper::Equal(leaf.clone()));
                    let equal = self.fresh();
                    let mut args = lhs[k..k + width].to_vec();
                    args.extend_from_slice(&rhs[k..k + width]);
                    args.push(self.compare_depth);
                    self.push(Inst::Call {
                        dsts: vec![equal],
                        callee: Callee::Helper(label),
                        args,
                    });
                    self.terminate(Terminator::Branch {
                        cond: Operand::Reg(equal),
                        then: next,
                        otherwise,
                    });
                    k += width;
                    if next != then {
                        self.start(next);
                    }
                    continue;
                }
                _ => self.terminate(Terminator::CmpBranch {
                    cond: Cond::Eq,
                    float: *leaf == Type::Float,
                    lhs: lhs[k],
                    rhs: rhs[k],
                    then: next,
                    otherwise,
                }),
            }
            k += 1;
            if next != then {
                self.start(next);
            }
        }
    }

    /// Prints `value`, a value of the variant `name` of the enum type `ty` whose values have the
    /// types `fields`, with its values in parentheses, the way the interpreter writes it.
    fn print_variant(
        &mut self,
        ty: &Type,
        tag: usize,
        name: &str,
        fields: &[Type],
        names: Option<&[String]>,
        values: &[Operand],
    ) {
        let text = self.fresh();
        self.push(Inst::StrAddr {
            dst: text,
            text: variant_display(ty, name),
        });
        self.push(Inst::Call {
            dsts: vec![],
            callee: Callee::Print(Type::Str),
            args: vec![Operand::Reg(text)],
        });
        if fields.is_empty() {
            return;
        }
        self.print_char('(');
        // printing changes nothing, so the values are borrowed
        let held = self.variant_values(ty, tag, values);
        let mut slot = 0;
        for (k, field) in fields.iter().enumerate() {
            if k > 0 {
                self.print_char(',');
                self.print_char(' ');
            }
            if let Some(name) = names.and_then(|names| names.get(k)) {
                let text = self.fresh();
                self.push(Inst::StrAddr {
                    dst: text,
                    text: format!("{name}="),
                });
                self.push(Inst::Call {
                    dsts: vec![],
                    callee: Callee::Print(Type::Str),
                    args: vec![Operand::Reg(text)],
                });
            }
            let width = self.leaves(field).len();
            self.print_flat(field, &held[slot..slot + width], true);
            slot += width;
        }
        self.print_char(')');
    }

    /// Reads slots `slot` up to `slot + width` of the enum value `value`, borrowed.
    fn field_values(&mut self, value: Operand, slot: usize, width: usize) -> Vec<Operand> {
        (slot..slot + width)
            .map(|slot| {
                let dst = self.fresh();
                self.push(Inst::FieldGet { dst, value, slot });
                Operand::Reg(dst)
            })
            .collect()
    }

    /// Returns the vreg of local `name`, creating it the first time.
    fn local(&mut self, name: &str) -> VReg {
        if let Some(reg) = self.locals.get(name) {
            return *reg;
        }
        let reg = self.fresh();
        self.locals.insert(name.to_string(), reg);
        reg
    }

    /// Returns the type of the stone variable `name` where this code reads it: a local of this
    /// function, or else a global.
    fn variable_type(&self, name: &str) -> Option<&Type> {
        if let Some(ty) = self.instance_variables.get(name) {
            return Some(ty);
        }
        self.context
            .variables
            .get(&(self.base.clone(), name.to_string()))
            .or_else(|| self.context.variables.get(&(None, name.to_string())))
    }

    /// Returns the variables lowering keeps for the stone variable `name`: one for each value of
    /// a tuple or struct, or `name` itself.
    ///
    /// For example, a `t` of type `tuple[int, tuple[str, float]]` is `t.0`, `t.1`, and `t.2`.
    fn leaf_names(&self, name: &str) -> Vec<String> {
        match self.variable_type(name) {
            Some(ty) if self.context.layouts.is_flat(ty) => (0..self.leaves(ty).len())
                .map(|i| leaf_name(name, i))
                .collect(),
            _ => vec![name.to_string()],
        }
    }

    /// Returns the values a value of type `ty` is made of, from [`Type::leaves`].
    fn leaves(&self, ty: &Type) -> Vec<Type> {
        self.context.layouts.leaves(ty)
    }

    /// Returns how each value of `expr` is counted: one for each value of a tuple or struct, or
    /// one.
    fn leaf_kinds(&self, expr: &Expr) -> Result<Vec<Option<RcKind>>, String> {
        let ty = self.type_of(expr)?;
        Ok(self.leaves(&ty).iter().map(RcKind::of).collect())
    }

    /// Returns how variable `name` of this function, or global `name` in `main`, is counted.
    fn variable_kind(&self, name: &str) -> Option<RcKind> {
        if let Some(ty) = self.instance_variables.get(name) {
            return RcKind::of(ty);
        }
        self.context
            .variables
            .get(&(self.base.clone(), name.to_string()))
            .and_then(RcKind::of)
    }

    /// Returns how global `name` is counted.
    fn global_kind(&self, name: &str) -> Option<RcKind> {
        self.context
            .variables
            .get(&(None, name.to_string()))
            .and_then(RcKind::of)
    }

    /// Returns how the value of `expr` is counted.
    fn counted(&self, expr: &Expr) -> Option<RcKind> {
        self.span_type(expr.span).as_ref().and_then(RcKind::of)
    }

    /// Returns how many values each element of the list `expr` holds, one for each value of a
    /// tuple, and how each is counted, two bits apiece, as the list's header records them (see
    /// `builtins::list_runtime`).
    ///
    /// For example, a `list[str]` is `(1, 1)`, and a `list[tuple[int, str, list[int]]]` is
    /// `(3, 0b10_01_00)`.
    fn element_layout(&self, expr: &Expr) -> (usize, i64) {
        let kinds = self.element_kinds(expr);
        (kinds.len(), RcKind::codes(&kinds))
    }

    /// Returns how each value of an element of the list `expr` is counted: one for each value of
    /// a tuple, or one.
    fn element_kinds(&self, expr: &Expr) -> Vec<Option<RcKind>> {
        match self.span_type(expr.span) {
            Some(Type::List(elem)) => self.leaves(&elem).iter().map(RcKind::of).collect(),
            // an entry of a map is its key, then its value
            Some(Type::Map(key, value)) => std::iter::once(RcKind::of(&key))
                .chain(self.leaves(&value).iter().map(RcKind::of))
                .collect(),
            _ => vec![None],
        }
    }

    /// Returns whether each element of the list `expr` is several values lowering keeps apart:
    /// a tuple or a struct.
    fn holds_flat(&self, expr: &Expr) -> bool {
        matches!(self.span_type(expr.span), Some(Type::List(elem)) if self.context.layouts.is_flat(&elem))
    }

    /// Returns the type of the keys of `expr` if it is a map.
    fn map_key(&self, expr: &Expr) -> Option<Type> {
        match self.span_type(expr.span) {
            Some(Type::Map(key, _)) => Some(*key),
            _ => None,
        }
    }

    /// Returns whether the place `expr` steps into a map's entry on its way from its variable,
    /// as `m[k]`, `m[k].x`, and `grid[i][k]` for a list of maps do, which
    /// [`Lowerer::locate`] walks.
    fn through_map(&self, expr: &Expr) -> bool {
        match &expr.kind {
            ExprKind::Subscript { value, .. } => {
                self.map_key(value).is_some() || self.through_map(value)
            }
            ExprKind::Attribute { value, .. } => self.through_map(value),
            _ => false,
        }
    }

    /// Returns how the elements of the list `expr` are counted.
    fn element_kind(&self, expr: &Expr) -> Option<RcKind> {
        match self.span_type(expr.span) {
            Some(Type::List(elem)) => RcKind::of(&elem),
            _ => None,
        }
    }

    fn fresh(&mut self) -> VReg {
        let reg = VReg(self.vreg_count);
        self.vreg_count += 1;
        reg
    }

    /// Returns `into` if the caller wants the result there, or else a fresh vreg.
    fn dst(&mut self, into: Option<VReg>) -> VReg {
        into.unwrap_or_else(|| self.fresh())
    }

    /// Moves `value` into `into` when the caller asked for a destination, and returns where the
    /// result is. A temporary's reference moves with it.
    fn finish(&mut self, value: Operand, into: Option<VReg>) -> Operand {
        match into {
            Some(dst) => {
                if value != Operand::Reg(dst) {
                    self.push(Inst::Copy { dst, src: value });
                    if let Operand::Reg(src) = value
                        && let Some(kind) = self.owned.remove(&src)
                    {
                        self.owned.insert(dst, kind);
                    }
                }
                Operand::Reg(dst)
            }
            None => value,
        }
    }

    /// Records that `value`, a fresh result, owns a reference if it is counted as `kind`.
    fn own(&mut self, value: Operand, kind: Option<RcKind>) {
        if let (Operand::Reg(reg), Some(kind)) = (value, kind) {
            self.owned.insert(reg, kind);
        }
    }

    /// Returns each of `values` that is a temporary owning a reference, with how it is counted,
    /// still owned.
    fn owned_values(&self, values: &[Operand]) -> Vec<(Operand, RcKind)> {
        values
            .iter()
            .filter_map(|&value| match value {
                Operand::Reg(reg) => self.owned.get(&reg).map(|&kind| (value, kind)),
                Operand::Imm(_) => None,
            })
            .collect()
    }

    /// Releases `value` if it is a temporary that owns a reference, once nothing needs it.
    fn release_temp(&mut self, value: Operand) {
        if let Operand::Reg(reg) = value
            && let Some(kind) = self.owned.remove(&reg)
        {
            self.push(Inst::Release { src: value, kind });
        }
    }

    /// Makes `value`, counted as `kind`, carry a reference for whatever stores it: a temporary
    /// gives up its own, and anything else is retained.
    fn take(&mut self, value: Operand, kind: Option<RcKind>) {
        if kind.is_none() {
            return;
        }
        if let Operand::Reg(reg) = value
            && self.owned.remove(&reg).is_some()
        {
            return;
        }
        self.push(Inst::Retain { src: value });
    }

    /// Returns whether `value` is a local variable's vreg, which a later assignment can change.
    fn is_variable(&self, value: Operand) -> bool {
        matches!(value, Operand::Reg(reg) if self.locals.values().any(|&local| local == reg))
    }

    /// Returns `value` in a vreg that nothing else writes, copying a local variable so that
    /// reassigning the variable cannot change it.
    fn snapshot(&mut self, value: Operand) -> Operand {
        if self.is_variable(value) {
            let copy = self.fresh();
            self.push(Inst::Copy {
                dst: copy,
                src: value,
            });
            Operand::Reg(copy)
        } else {
            value
        }
    }

    fn type_of(&self, expr: &Expr) -> Result<Type, String> {
        self.span_type(expr.span)
            .ok_or_else(|| format!("expression at {:?} has no type", expr.span.start))
    }

    fn new_block(&mut self) -> BlockId {
        self.blocks.push(PendingBlock {
            insts: Vec::new(),
            spans: Vec::new(),
            term: None,
            term_span: Span::default(),
            loop_depth: 0,
        });
        BlockId(self.blocks.len() - 1)
    }

    /// Makes `block` the current block, placing it next in layout order. If the previous block
    /// has no terminator yet, control falls through into `block`.
    fn start(&mut self, block: BlockId) {
        if self.current.is_some() {
            self.terminate(Terminator::Jump(block));
        }
        self.blocks[block.0].loop_depth = self.loop_depth;
        self.order.push(block);
        self.current = Some(block);
    }

    fn push(&mut self, inst: Inst) {
        // code after `ret`, `break`, or `cont` is unreachable, but still lowered
        let block = match self.current {
            Some(block) => block,
            None => {
                let block = self.new_block();
                self.start(block);
                block
            }
        };
        self.blocks[block.0].insts.push(inst);
        self.blocks[block.0].spans.push(self.span);
    }

    fn terminate(&mut self, term: Terminator) {
        let block = match self.current.take() {
            Some(block) => block,
            None => {
                let block = self.new_block();
                self.start(block);
                self.current = None;
                block
            }
        };
        self.blocks[block.0].term = Some(term);
        self.blocks[block.0].term_span = self.span;
    }

    fn jump(&mut self, target: BlockId) {
        self.terminate(Terminator::Jump(target));
    }

    /// Returns `values` from the function, one for each value of a tuple, first releasing the
    /// lists and strings of the loops it is in and the references its locals own, except those
    /// among `values`, which the caller takes. `main` releases every global instead and exits
    /// with 0.
    fn leave(&mut self, values: &[Operand]) {
        let mut values = values.to_vec();
        if self.returns_self {
            values.extend(self.self_leaves());
        }
        let values = values.as_slice();
        let held: Vec<(Operand, RcKind)> = self.loops.iter().rev().filter_map(|l| l.held).collect();
        for (src, kind) in held {
            self.push(Inst::Release { src, kind });
        }
        self.release_held(0);
        if self.name.is_some() {
            let moved = std::mem::take(&mut self.moved_locals);
            for (reg, kind) in self.counted_locals.clone() {
                // a local moved into a call no longer holds a reference
                if values.contains(&Operand::Reg(reg)) || moved.contains(&reg) {
                    continue;
                }
                self.push(Inst::Release {
                    src: Operand::Reg(reg),
                    kind,
                });
            }
            self.terminate(Terminator::Return(values.to_vec()));
            return;
        }
        for name in self.context.globals {
            let Some(kind) = self.global_kind(name) else {
                continue;
            };
            let global = self.fresh();
            self.push(Inst::LoadGlobal {
                dst: global,
                name: name.clone(),
                checked: false,
            });
            self.push(Inst::Release {
                src: Operand::Reg(global),
                kind,
            });
        }
        self.terminate(Terminator::Return(vec![Operand::Imm(0)]));
    }

    /// Returns the values of `self` in a method, each a local.
    fn self_leaves(&self) -> Vec<Operand> {
        self.leaf_names("self")
            .iter()
            .filter_map(|name| self.locals.get(name))
            .map(|&local| Operand::Reg(local))
            .collect()
    }

    /// Releases each value a `match` holds inside at least `loops` loops, innermost first, where
    /// `ret` leaves them all and `break` or `cont` the innermost loop.
    fn release_held(&mut self, loops: usize) {
        let held: Vec<(Operand, RcKind)> = self
            .held
            .iter()
            .rev()
            .filter(|(_, _, depth)| *depth >= loops)
            .map(|&(value, kind, _)| (value, kind))
            .collect();
        for (src, kind) in held {
            self.push(Inst::Release { src, kind });
        }
    }

    /// Renumbers the blocks into the order they were started.
    fn layout(&mut self) -> Vec<Block> {
        // a block nothing started can only be an unused target, so it goes last
        for id in 0..self.blocks.len() {
            if !self.order.contains(&BlockId(id)) {
                self.order.push(BlockId(id));
            }
        }
        let mut position = vec![0; self.blocks.len()];
        for (pos, id) in self.order.iter().enumerate() {
            position[id.0] = pos;
        }
        let renumber = |id: BlockId| BlockId(position[id.0]);

        let mut pending: Vec<Option<PendingBlock>> = std::mem::take(&mut self.blocks)
            .into_iter()
            .map(Some)
            .collect();
        self.order
            .iter()
            .map(|id| {
                let block = pending[id.0].take().expect("each block is placed once");
                let term = block
                    .term
                    .unwrap_or(Terminator::Return(vec![Operand::Imm(0)]));
                let term = retarget(&term, renumber, |operand| operand);
                Block {
                    insts: block.insts,
                    spans: block.spans.into_iter().map(Origin::from).collect(),
                    term,
                    term_span: block.term_span.into(),
                    loop_depth: block.loop_depth,
                }
            })
            .collect()
    }

    /// Lowers `stmt`, whose instructions point at it unless an expression inside it is more
    /// precise.
    fn stmt(&mut self, stmt: &Stmt) -> Result<(), String> {
        let outer = std::mem::replace(&mut self.span, stmt.span);
        let moves = self.closure_moves_of(stmt);
        let outer_moves = std::mem::replace(&mut self.closure_moves, moves);
        let result = self.stmt_unspanned(stmt);
        self.closure_moves = outer_moves;
        // a change through a map's entry may have evaluated a key to a new string
        for key in std::mem::take(&mut self.place_keys) {
            if self.current.is_some() {
                self.release_temp(key);
            }
        }
        if result.is_ok() && self.current.is_some() {
            self.release_handles(stmt);
        }
        self.span = outer;
        result
    }

    /// Releases each variable that holds a socket or listener and that `stmt` used for the last
    /// time, leaving it null, so the connection closes right after the statement, where the
    /// interpreter drops it, and the other end sees it close at the same point in both backends.
    /// A variable `stmt` moved into a call is left to the callee.
    fn release_handles(&mut self, stmt: &Stmt) {
        // a function value may be a closure that captured one, so it goes too
        let holds = |name: &str| {
            self.variable_type(variable_of(name)).is_some_and(|ty| {
                holds_handle(
                    ty,
                    (self.context.structs, self.context.enums),
                    true,
                    &mut HashSet::new(),
                )
            })
        };
        if !self.context.handles {
            return;
        }
        let names: Vec<String> = self
            .last_uses(stmt)
            .into_iter()
            .filter(|name| holds(name))
            .collect();
        for name in names {
            match self.locals.get(&name) {
                Some(&local) => {
                    if self.moved_locals.contains(&local) {
                        continue;
                    }
                    let Some(&(_, kind)) =
                        self.counted_locals.iter().find(|(reg, _)| *reg == local)
                    else {
                        continue;
                    };
                    self.push(Inst::Release {
                        src: Operand::Reg(local),
                        kind,
                    });
                    self.push(Inst::Copy {
                        dst: local,
                        src: Operand::Imm(0),
                    });
                }
                None => {
                    let Some(kind) = self.global_kind(&name) else {
                        continue;
                    };
                    if self.moved_globals.contains(&name) {
                        continue;
                    }
                    let global = self.fresh();
                    self.push(Inst::LoadGlobal {
                        dst: global,
                        name: name.clone(),
                        checked: false,
                    });
                    self.push(Inst::Release {
                        src: Operand::Reg(global),
                        kind,
                    });
                    self.push(Inst::StoreGlobal {
                        name,
                        src: Operand::Imm(0),
                    });
                }
            }
        }
    }

    /// Returns the local variables a closure written in `stmt`, an assignment, an expression, or
    /// a `ret`, after which moved variables are cleared or not released, may take
    /// rather than copy: ones the statement uses for the last time and mentions only once, so
    /// nothing after the closure reads them.
    ///
    /// For example, in `ret |s: str| q + s`, `q` moves into the closure.
    fn closure_moves_of(&self, stmt: &Stmt) -> Vec<String> {
        let simple = matches!(
            stmt.kind,
            StmtKind::Assign { .. } | StmtKind::Expr { .. } | StmtKind::Return { .. }
        );
        let mut closures = false;
        let mut mentions: HashMap<&str, usize> = HashMap::new();
        for expr in stmt.exprs() {
            expr.visit(&mut |e| match &e.kind {
                ExprKind::Closure { .. } => closures = true,
                ExprKind::Name { id, .. } => *mentions.entry(id.as_str()).or_default() += 1,
                _ => {}
            });
        }
        if !simple || !closures {
            return vec![];
        }
        self.last_uses(stmt)
            .into_iter()
            .filter(|name| mentions.get(name.as_str()) == Some(&1))
            .filter(|name| {
                self.leaf_names(name)
                    .iter()
                    .any(|leaf| self.locals.contains_key(leaf))
            })
            .collect()
    }

    fn stmt_unspanned(&mut self, stmt: &Stmt) -> Result<(), String> {
        match &stmt.kind {
            StmtKind::Assign { targets, value } if self.is_flat(value) => {
                self.assign_tuple(stmt, targets, value)?;
            }

            StmtKind::Assign { targets, value } => {
                let last_uses = self.last_uses(stmt);
                // a call can also take a target's old value, which the assignment replaces, but
                // not what a target's indexes read after it
                if (self.is_stone_call(value)
                    || self.is_elementwise(value)
                    || self.is_string_sum(value))
                    && targets.iter().all(is_variable_target)
                {
                    self.movable = last_uses.clone();
                    for target in targets {
                        for source in self.flat_sources(target).into_iter().flatten() {
                            if self.is_counted_variable(&source) {
                                self.movable.push(source);
                            }
                        }
                    }
                }
                let kind = self.counted(value);
                if kind.is_none()
                    && let [target] = targets.as_slice()
                    && let ExprKind::Name { id, .. } = &target.kind
                    && let Some(&local) = self.locals.get(id)
                {
                    self.expr_into(value, Some(local))?;
                } else {
                    let result = self.expr(value)?;
                    // every target gets a reference of its own, the last one the temporary's
                    for (i, target) in targets.iter().enumerate() {
                        if i + 1 < targets.len() {
                            if kind.is_some() {
                                self.push(Inst::Retain { src: result });
                            }
                        } else {
                            self.take_from(value, result, kind, &last_uses);
                        }
                        // a `?` in the target's indexes drops the reference it would store
                        if let Some(kind) = kind {
                            self.pending.push((result, kind));
                        }
                        self.assign(target, result, kind)?;
                        if kind.is_some() {
                            self.pending.pop();
                        }
                    }
                }
                self.clear_moved();
            }

            StmtKind::AugAssign { target, op, value } => {
                self.aug_assign(stmt, target, *op, value)?;
            }

            StmtKind::Expr { value } => {
                let last_uses = self.last_uses(stmt);
                if self.is_stone_call(value) {
                    self.movable = last_uses.clone();
                }
                // `xs.append(row)` can take `row` at its last use
                self.statement_last_uses = last_uses;
                let results = self.expr_flat(value)?;
                self.statement_last_uses.clear();
                for result in results {
                    self.release_temp(result);
                }
                self.clear_moved();
            }

            StmtKind::Return { value } => {
                let values = match value {
                    // `ret` at the top level ends the program normally
                    Some(value) if self.name.is_none() => {
                        for result in self.expr_flat(value)? {
                            self.release_temp(result);
                        }
                        vec![Operand::Imm(0)]
                    }
                    Some(value) => {
                        // returning releases every local, so a call can take any of them
                        if self.is_stone_call(value)
                            || self.is_elementwise(value)
                            || self.is_string_sum(value)
                        {
                            self.movable = self.last_uses(stmt);
                        }
                        let kinds = self.leaf_kinds(value)?;
                        let results = self.expr_flat(value)?;
                        // a counted local gives its own reference to the caller, once, so that
                        // `ret (s, s)` gives a second one, and `self`, which a method that
                        // changes it returns too, gives its own there
                        let mut given: HashSet<Operand> = match self.returns_self {
                            true => self.self_leaves().into_iter().collect(),
                            false => HashSet::new(),
                        };
                        for (&result, kind) in results.iter().zip(kinds) {
                            let local = self
                                .counted_locals
                                .iter()
                                .any(|(reg, _)| result == Operand::Reg(*reg));
                            if !(local && given.insert(result)) {
                                self.take(result, kind);
                            }
                        }
                        results
                    }
                    None => vec![Operand::Imm(0)],
                };
                self.leave(&values);
            }

            StmtKind::If { test, body, orelse } if let Some(taken) = self.on_windows(test) => {
                let branch = if taken { body } else { orelse };
                self.stmts(branch)?;
            }

            StmtKind::If { test, body, orelse } => {
                let then = self.new_block();
                let end = self.new_block();
                let otherwise = if orelse.is_empty() {
                    end
                } else {
                    self.new_block()
                };
                self.cond(test, then, otherwise)?;
                self.start(then);
                self.stmts(body)?;
                if !orelse.is_empty() {
                    if self.current.is_some() {
                        self.jump(end);
                    }
                    self.start(otherwise);
                    self.stmts(orelse)?;
                }
                self.start(end);
            }

            StmtKind::While { test, body } => {
                let header = self.new_block();
                let loop_body = self.new_block();
                let exit = self.new_block();
                self.loop_depth += 1;
                self.start(header);
                self.cond(test, loop_body, exit)?;
                self.start(loop_body);
                self.loops.push(Loop {
                    exit,
                    header,
                    held: None,
                });
                self.stmts(body)?;
                self.loops.pop();
                if self.current.is_some() {
                    self.jump(header);
                }
                self.loop_depth -= 1;
                self.start(exit);
            }

            StmtKind::For { target, iter, body } => self.for_loop(target, iter, body)?,

            StmtKind::Break => {
                if let Some(exit) = self.loops.last().map(|l| l.exit) {
                    self.release_held(self.loops.len());
                    self.jump(exit);
                }
            }

            StmtKind::Assert { test, msg } => self.assert_stmt(test, msg.as_deref())?,

            StmtKind::Continue => {
                if let Some(header) = self.loops.last().map(|l| l.header) {
                    self.release_held(self.loops.len());
                    self.jump(header);
                }
            }

            StmtKind::FunctionDef { .. }
            | StmtKind::Test { .. }
            | StmtKind::ImplDef { .. }
            | StmtKind::TraitDef { .. } => {
                return Err("functions must be defined at the top level".to_string());
            }
            // every read of a constant is its value (`Analysis::constants`)
            StmtKind::EnumDef { .. } | StmtKind::StructDef { .. } | StmtKind::ConstDef { .. } => {}
            StmtKind::Match { subject, cases } => self.match_stmt(subject, cases)?,
            StmtKind::Use { .. } => {
                return Err("use is only allowed at the top level of a file".to_string());
            }
        }
        Ok(())
    }

    /// Lowers a `match`: its subject once, then each case's pattern in turn, a chain of tag
    /// checks down the variants it names, and the first case whose pattern fits binds its names
    /// and runs. A subject that is not a variable is held until the `match` ends, so the values
    /// bound from it are retained before anything can release it.
    ///
    /// For example, `case some(x):` checks `enum_tag v0` against 1, then binds `x` to
    /// `field_get v0, 0`.
    fn match_stmt(&mut self, subject: &Expr, cases: &[MatchCase]) -> Result<(), String> {
        let ty = self.type_of(subject)?;
        let found = self.expr_flat(subject)?;
        // a case can assign the variable it matches, so it is read through a copy
        let values: Vec<Operand> = found.into_iter().map(|v| self.snapshot(v)).collect();
        let before = self.held.len();
        for &value in &values {
            if let Operand::Reg(reg) = value
                && let Some(kind) = self.owned.remove(&reg)
            {
                self.held.push((value, kind, self.loops.len()));
            }
        }
        let held: Vec<(Operand, RcKind, usize)> = self.held[before..].to_vec();
        let end = self.new_block();
        for case in cases {
            let next = self.new_block();
            // each alternative of the pattern tests and binds on its own way to the one body
            let alternatives = case.pattern.expand();
            let body = match alternatives.len() {
                1 => None,
                _ => Some(self.new_block()),
            };
            for (k, alternative) in alternatives.iter().enumerate() {
                let otherwise = match k + 1 == alternatives.len() {
                    true => next,
                    false => self.new_block(),
                };
                self.pattern_test(alternative, &values, &ty, otherwise);
                // every value is read and retained before any name is assigned, since assigning
                // one can release the value the others come from
                let mut bindings = Vec::new();
                self.pattern_bindings(alternative, &values, &ty, &mut bindings);
                for (_, values, kinds) in &bindings {
                    for (&value, &kind) in values.iter().zip(kinds) {
                        self.take(value, kind);
                    }
                }
                for (name, values, kinds) in bindings {
                    let leaves = self.leaf_names(&name);
                    for ((leaf, value), kind) in leaves.iter().zip(values).zip(kinds) {
                        self.assign_name(leaf, value, kind);
                    }
                }
                if let Some(body) = body {
                    self.jump(body);
                    if otherwise != next {
                        self.start(otherwise);
                    }
                }
            }
            if let Some(body) = body {
                self.start(body);
            }
            self.stmts(&case.body)?;
            if self.current.is_some() {
                self.jump(end);
            }
            self.start(next);
        }
        // the checker made sure some case fits every value
        self.terminate(Terminator::Fail(
            "no case of the match fits the value".to_string(),
            vec![],
        ));
        self.start(end);
        self.held.truncate(before);
        for (src, kind, _) in held {
            self.push(Inst::Release { src, kind });
        }
        Ok(())
    }

    /// Checks that `value`, of type `ty`, fits `pattern`, going on in a new block if it does and
    /// to `otherwise` if not. Only variants check anything, each its tag, then its values that
    /// are variants in turn.
    fn pattern_test(
        &mut self,
        pattern: &Pattern,
        values: &[Operand],
        ty: &Type,
        otherwise: BlockId,
    ) {
        if let PatternKind::As { pattern, .. } = &pattern.kind {
            return self.pattern_test(pattern, values, ty, otherwise);
        }
        if let Some(tested) = self.context.type_patterns.get(&pattern.span)
            && let PatternKind::Variant { fields, .. } = &pattern.kind
            && let Type::Trait(trait_) = ty
        {
            let tested = self.fill(tested);
            self.type_test(trait_, &tested, fields, values[0], otherwise);
            return;
        }
        if let PatternKind::Literal(literal) = &pattern.kind {
            let value = values[0];
            let fits = self.new_block();
            match literal {
                Constant::Str(text) => {
                    let found = self.fresh();
                    self.push(Inst::StrAddr {
                        dst: found,
                        text: text.clone(),
                    });
                    self.equal_branch(
                        &Type::Str,
                        &[value],
                        &[Operand::Reg(found)],
                        fits,
                        otherwise,
                    );
                }
                _ => {
                    let expected = match literal {
                        Constant::Bool(b) => *b as i64,
                        Constant::Int(n) => *n,
                        _ => 0,
                    };
                    self.terminate(Terminator::CmpBranch {
                        cond: Cond::Eq,
                        float: false,
                        lhs: value,
                        rhs: Operand::Imm(expected),
                        then: fits,
                        otherwise,
                    });
                }
            }
            self.start(fits);
            return;
        }
        let PatternKind::Variant { path, fields } = &pattern.kind else {
            return;
        };
        let all = variants(self.context.enums, ty);
        let Some(tag) = path
            .last()
            .and_then(|(name, _)| all.iter().position(|(variant, _)| variant == name))
        else {
            return;
        };
        if all.len() > 1 {
            let found = self.tag_value(ty, values);
            let fits = self.new_block();
            self.terminate(Terminator::CmpBranch {
                cond: Cond::Eq,
                float: false,
                lhs: found,
                rhs: Operand::Imm(tag as i64),
                then: fits,
                otherwise,
            });
            self.start(fits);
        }
        let fields = self.arranged(ty, tag, fields);
        if !fields.iter().any(|field| field.is_some_and(tests)) {
            return;
        }
        let held = self.variant_values(ty, tag, values);
        let mut slot = 0;
        for (field, field_ty) in fields.into_iter().zip(&all[tag].1) {
            let width = self.leaves(field_ty).len();
            if let Some(field) = field
                && tests(field)
            {
                self.pattern_test(field, &held[slot..slot + width], field_ty, otherwise);
            }
            slot += width;
        }
    }

    /// Goes on if the trait value `value` of `trait_` holds a value of type `tested` whose values
    /// match `fields`, a struct's by name or a builtin type's value itself, and jumps to
    /// `otherwise` if not. A trait value's tag is the table of its value's type, so the test
    /// compares it with the table of `tested`.
    fn type_test(
        &mut self,
        trait_: &str,
        tested: &Type,
        fields: &[PatternField],
        value: Operand,
        otherwise: BlockId,
    ) {
        let Ok(label) = self.table(trait_, tested) else {
            self.terminate(Terminator::Jump(otherwise));
            return;
        };
        let found = self.fresh();
        self.push(Inst::EnumTag { dst: found, value });
        let expected = self.fresh();
        self.push(Inst::FunctionAddress {
            dst: expected,
            label,
        });
        let fits = self.new_block();
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Eq,
            float: false,
            lhs: Operand::Reg(found),
            rhs: Operand::Reg(expected),
            then: fits,
            otherwise,
        });
        self.start(fits);
        let parts = self.type_fields(tested, fields);
        if !parts.iter().any(|(field, _, _)| field.is_some_and(tests)) {
            return;
        }
        let held = self.held_values(value, tested);
        for (field, range, field_ty) in parts {
            if let Some(field) = field
                && tests(field)
            {
                self.pattern_test(field, &held[range], &field_ty, otherwise);
            }
        }
    }

    /// Returns, for each value of a value of type `tested` that a type pattern's `fields` match,
    /// in order, the pattern of it, if any, which of the value's values it is, and its type: a
    /// struct's fields by name, or a builtin type's value itself.
    fn type_fields<'p>(
        &self,
        tested: &Type,
        fields: &'p [PatternField],
    ) -> Vec<(Option<&'p Pattern>, std::ops::Range<usize>, Type)> {
        let Type::Struct { .. } = tested else {
            let field = fields.first().map(|f| &f.pattern);
            return vec![(field, 0..1, tested.clone())];
        };
        let struct_fields = tested.struct_fields(self.context.structs);
        let names: Vec<&str> = struct_fields
            .iter()
            .map(|(name, _)| name.as_str())
            .collect();
        let arranged = crate::ast::arrange_fields(fields, Some(&names));
        let mut start = 0;
        let mut out = vec![];
        for (field, (_, field_ty)) in arranged.into_iter().zip(&struct_fields) {
            let width = self.leaves(field_ty).len();
            out.push((field, start..start + width, field_ty.clone()));
            start += width;
        }
        out
    }

    /// Returns the patterns of `fields`, the values of a pattern of the variant `tag` of the enum
    /// type `ty`, in the order of the variant's fields, `None` for a field a named variant's
    /// pattern leaves out ([`crate::ast::arrange_fields`]).
    fn arranged<'p>(
        &self,
        ty: &Type,
        tag: usize,
        fields: &'p [PatternField],
    ) -> Vec<Option<&'p Pattern>> {
        let names = match ty {
            Type::Enum { name, .. } => self
                .context
                .enums
                .get(name)
                .and_then(|def| def.field_names(tag)),
            _ => None,
        };
        crate::ast::arrange_fields(fields, names)
    }

    /// Pushes each name `pattern` binds, with the values of `values`, of type `ty`, it takes,
    /// borrowed, and how each is counted.
    fn pattern_bindings(
        &mut self,
        pattern: &Pattern,
        values: &[Operand],
        ty: &Type,
        out: &mut Vec<Binding>,
    ) {
        match &pattern.kind {
            // the alternatives are expanded before any pattern binds
            PatternKind::Wildcard | PatternKind::Literal(_) | PatternKind::Or(_) => {}
            PatternKind::Name(name) => {
                let kinds = self.leaves(ty).iter().map(RcKind::of).collect();
                out.push((name.clone(), values.to_vec(), kinds));
            }
            PatternKind::As {
                pattern: inner,
                name,
                ..
            } => {
                self.pattern_bindings(inner, values, ty, out);
                // a pattern that tests a trait value's type binds the value it holds
                match self.context.type_patterns.get(&inner.span) {
                    Some(tested) => {
                        let tested = self.fill(tested);
                        let held = self.held_values(values[0], &tested);
                        let kinds = self.leaves(&tested).iter().map(RcKind::of).collect();
                        out.push((name.clone(), held, kinds));
                    }
                    None => {
                        let kinds = self.leaves(ty).iter().map(RcKind::of).collect();
                        out.push((name.clone(), values.to_vec(), kinds));
                    }
                }
            }
            PatternKind::Variant { fields, .. }
                if self.context.type_patterns.contains_key(&pattern.span) =>
            {
                let tested = self.fill(&self.context.type_patterns[&pattern.span]);
                let parts = self.type_fields(&tested, fields);
                if !parts.iter().any(|(field, _, _)| field.is_some_and(binds)) {
                    return;
                }
                let held = self.held_values(values[0], &tested);
                for (field, range, field_ty) in parts {
                    if let Some(field) = field
                        && binds(field)
                    {
                        self.pattern_bindings(field, &held[range], &field_ty, out);
                    }
                }
            }
            PatternKind::Variant { path, fields } => {
                let all = variants(self.context.enums, ty);
                let Some(tag) = path
                    .last()
                    .and_then(|(name, _)| all.iter().position(|(variant, _)| variant == name))
                else {
                    return;
                };
                let fields = self.arranged(ty, tag, fields);
                if !fields.iter().any(|field| field.is_some_and(binds)) {
                    return;
                }
                let held = self.variant_values(ty, tag, values);
                let mut slot = 0;
                for (field, field_ty) in fields.into_iter().zip(&all[tag].1) {
                    let width = self.leaves(field_ty).len();
                    if let Some(field) = field
                        && binds(field)
                    {
                        self.pattern_bindings(field, &held[slot..slot + width], field_ty, out);
                    }
                    slot += width;
                }
            }
        }
    }

    /// Makes a value of the variant `tag` of the enum type `ty` holding `args`, or for a named
    /// variant `keywords`, evaluated left to right: a new value with a count of 1, or the static
    /// value of a variant without values.
    fn variant(
        &mut self,
        ty: &Type,
        tag: usize,
        args: &[Expr],
        keywords: &[Keyword],
        into: Option<VReg>,
    ) -> Result<Operand, String> {
        let all = variants(self.context.enums, ty);
        let kinds: Vec<Option<RcKind>> = all[tag]
            .1
            .iter()
            .flat_map(|field| self.leaves(field))
            .map(|leaf| RcKind::of(&leaf))
            .collect();
        if kinds.is_empty() {
            let dst = self.fresh();
            self.push(Inst::VariantStatic { dst, tag });
            return Ok(self.finish(Operand::Reg(dst), into));
        }
        let mut values = Vec::new();
        for arg in args {
            values.extend(self.expr_flat(arg)?);
        }
        if !keywords.is_empty() {
            values = self.named_values(ty, tag, keywords)?;
        }
        // the value keeps a reference to what it holds
        for (&value, &kind) in values.iter().zip(&kinds) {
            self.take(value, kind);
        }
        let dst = self.fresh();
        self.new_variant(dst, tag, values, &kinds);
        self.own(Operand::Reg(dst), Some(RcKind::Enum));
        Ok(self.finish(Operand::Reg(dst), into))
    }

    /// Lowers the named values `keywords` of the named variant `tag` of the enum type `ty` to its
    /// values in the order of its fields, evaluating them in the order they are written, as
    /// [`Lowerer::construct`] does for a struct.
    ///
    /// For example, `Shape.Rect(h=f(), w=1.0)` calls `f` and gives `1.0`, then the call's result.
    fn named_values(
        &mut self,
        ty: &Type,
        tag: usize,
        keywords: &[Keyword],
    ) -> Result<Vec<Operand>, String> {
        let Type::Enum { name, .. } = ty else {
            return Err(format!("{ty} is not an enum"));
        };
        let names: Vec<String> = self
            .context
            .enums
            .get(name)
            .and_then(|def| def.field_names(tag))
            .ok_or_else(|| format!("variant {tag} of '{name}' names no values"))?
            .to_vec();
        let mut given: Vec<Option<Vec<Operand>>> = vec![None; names.len()];
        for keyword in keywords {
            let values = self.expr_flat(&keyword.value)?;
            let position = names
                .iter()
                .position(|field| *field == keyword.arg)
                .ok_or_else(|| format!("'{name}' has no field '{}'", keyword.arg))?;
            given[position] = Some(values);
        }
        let mut values = Vec::new();
        for (field, name) in given.into_iter().zip(&names) {
            values.extend(field.ok_or_else(|| format!("field '{name}' has no value"))?);
        }
        Ok(values)
    }

    /// Returns the flat layout of `ty`, if it is an enum type laid out flat.
    fn flat_layout(&self, ty: &Type) -> Option<FlatLayout> {
        self.context.layouts.flat(ty)
    }

    /// Returns whether `expr` is a value of an enum laid out flat.
    fn is_flat_enum(&self, expr: &Expr) -> bool {
        self.span_type(expr.span)
            .is_some_and(|ty| self.flat_layout(&ty).is_some())
    }

    /// Returns how each value of a value of type `ty` is counted, one for each of its leaves.
    fn leaf_kinds_of(&self, ty: &Type) -> Vec<Option<RcKind>> {
        self.leaves(ty).iter().map(RcKind::of).collect()
    }

    /// Returns how each value the variant `tag` of the enum type `ty` holds is counted, one for
    /// each leaf of its values.
    fn variant_kinds(&self, ty: &Type, tag: usize) -> Vec<Option<RcKind>> {
        variants(self.context.enums, ty)
            .get(tag)
            .map(|(_, fields)| fields.iter().flat_map(|f| self.leaf_kinds_of(f)).collect())
            .unwrap_or_default()
    }

    /// Returns the tag of `values`, a value of the enum type `ty`: its first value if it is flat,
    /// or the tag its object holds.
    fn tag_value(&mut self, ty: &Type, values: &[Operand]) -> Operand {
        if self.flat_layout(ty).is_some() {
            return values[0];
        }
        let tag = self.fresh();
        self.push(Inst::EnumTag {
            dst: tag,
            value: values[0],
        });
        Operand::Reg(tag)
    }

    /// Returns the leaves of the values the variant `tag` holds in `values`, a value of the
    /// enum type `ty` known to be that variant, borrowed.
    ///
    /// For example, `some` of a flat `option[str]` is its second value, and of a boxed one its
    /// object's slot 0.
    fn variant_values(&mut self, ty: &Type, tag: usize, values: &[Operand]) -> Vec<Operand> {
        match self.flat_layout(ty) {
            Some(layout) => layout.variant_slots[tag]
                .iter()
                .map(|&slot| values[slot])
                .collect(),
            None => {
                let width = self.variant_kinds(ty, tag).len();
                self.field_values(values[0], 0, width)
            }
        }
    }

    /// Writes the value of the variant `tag` of the enum type `ty` holding `payload`, which
    /// already carries the references the value keeps, into `dsts`, one for each of its values:
    /// a flat one's tag and slots, 0 in the slots the variant does not use, or a boxed one's new
    /// object, or its static one, retained.
    fn variant_into(&mut self, ty: &Type, tag: usize, payload: Vec<Operand>, dsts: &[VReg]) {
        match self.flat_layout(ty) {
            Some(layout) => {
                let mut slots = vec![Operand::Imm(0); layout.leaves.len()];
                slots[0] = Operand::Imm(tag as i64);
                for (value, &slot) in payload.into_iter().zip(&layout.variant_slots[tag]) {
                    slots[slot] = value;
                }
                for (&dst, src) in dsts.iter().zip(slots) {
                    self.push(Inst::Copy { dst, src });
                }
            }
            None => {
                let kinds = self.variant_kinds(ty, tag);
                if kinds.is_empty() {
                    self.push(Inst::VariantStatic { dst: dsts[0], tag });
                    self.push(Inst::Retain {
                        src: Operand::Reg(dsts[0]),
                    });
                } else {
                    self.new_variant(dsts[0], tag, payload, &kinds);
                }
            }
        }
    }

    /// Returns new vregs for the values of a value of type `ty`.
    fn fresh_leaves(&mut self, ty: &Type) -> Vec<VReg> {
        (0..self.leaves(ty).len()).map(|_| self.fresh()).collect()
    }

    /// Marks `values`, the values of a value of type `ty`, as temporaries owning a reference,
    /// and returns them.
    fn own_leaves(&mut self, ty: &Type, values: Vec<VReg>) -> Vec<Operand> {
        let kinds = self.leaf_kinds_of(ty);
        let values: Vec<Operand> = values.into_iter().map(Operand::Reg).collect();
        for (&value, kind) in values.iter().zip(kinds) {
            self.own(value, kind);
        }
        values
    }

    /// Makes a value of the variant `tag` of the enum type `ty` holding `payload`, which already
    /// carries the references it keeps, and returns its values, owned.
    fn make_variant(&mut self, ty: &Type, tag: usize, payload: Vec<Operand>) -> Vec<Operand> {
        let dsts = self.fresh_leaves(ty);
        self.variant_into(ty, tag, payload, &dsts);
        self.own_leaves(ty, dsts)
    }

    /// Returns where a builtin that makes an enum value on several ways writes it: the values of
    /// a flat enum, with its type, if the expression being lowered is one, or else one vreg,
    /// `into` if given.
    fn enum_dsts(&mut self, into: Option<VReg>) -> (Option<Type>, Vec<VReg>) {
        match self.flat_target() {
            Some(ty) => {
                let dsts = self.fresh_leaves(&ty);
                (Some(ty), dsts)
            }
            None => (None, vec![self.dst(into)]),
        }
    }

    /// Writes the variant `tag` holding `payload`, counted as `kinds`, into `dsts`, from
    /// [`Lowerer::enum_dsts`], on one of the ways a builtin makes an enum value.
    fn branch_variant(
        &mut self,
        flat: &Option<Type>,
        dsts: &[VReg],
        tag: usize,
        payload: Vec<Operand>,
        kinds: &[Option<RcKind>],
    ) {
        match flat {
            Some(ty) => self.variant_into(ty, tag, payload, dsts),
            None => self.new_variant(dsts[0], tag, payload, kinds),
        }
    }

    /// Returns the enum value a builtin wrote into `dsts` on every way, owned: the placeholder of
    /// a flat one, whose values go to [`Lowerer::flat_enum`], or the one object.
    fn enum_done(&mut self, flat: Option<Type>, dsts: Vec<VReg>) -> Operand {
        match flat {
            Some(ty) => {
                let values = self.own_leaves(&ty, dsts);
                self.flat_result(values)
            }
            None => {
                self.own(Operand::Reg(dsts[0]), Some(RcKind::Enum));
                Operand::Reg(dsts[0])
            }
        }
    }

    /// Hands the values of a flat enum a builtin made, owned, to [`Lowerer::flat_enum`], which
    /// asked for the expression being lowered, and returns a placeholder for its one value,
    /// which owns nothing.
    fn flat_result(&mut self, values: Vec<Operand>) -> Operand {
        // a flat enum of its tag alone, such as `ordering`, is that one value
        if let [value] = values[..] {
            return value;
        }
        self.flat_out = Some((self.span, values));
        Operand::Imm(0)
    }

    /// Returns the type of the expression being lowered if it is an enum laid out flat, whose
    /// values a builtin making it hands over with [`Lowerer::flat_result`].
    fn flat_target(&self) -> Option<Type> {
        self.span_type(self.span)
            .filter(|ty| self.flat_layout(ty).is_some())
    }

    /// Lowers `expr`, a value of a flat enum that a builtin, a method, or the runtime makes, to
    /// its values: those the builtin handed over, or else the values of the object it returned,
    /// laid out as the runtime lays out enums, which it releases.
    fn flat_enum(&mut self, expr: &Expr) -> Result<Vec<Operand>, String> {
        let ty = self.type_of(expr)?;
        self.flat_out = None;
        self.allow_flat = true;
        let value = self.expr_into(expr, None)?;
        self.allow_flat = false;
        match self.flat_out.take() {
            Some((span, values)) if span == expr.span => Ok(values),
            // no runtime routine makes an enum of its tag alone, which is its one value
            _ if self.leaves(&ty).len() == 1 => Ok(vec![value]),
            _ => self.unbox_runtime(&ty, value),
        }
    }

    /// Converts `value`, an owned object of the enum type `ty` laid out as the runtime makes
    /// every enum value, boxed with its values' enums boxed too, into the values this program
    /// lays `ty` out as, owned, releasing the object.
    ///
    /// For example, `input()`'s `result[str, str]` comes back as an object holding a tag and a
    /// string, which becomes the tag and the string, retained, before the object is released.
    fn unbox_runtime(&mut self, ty: &Type, value: Operand) -> Result<Vec<Operand>, String> {
        if !self.differs_from_runtime(ty, &mut HashSet::new()) {
            return Ok(vec![value]);
        }
        if self.flat_layout(ty).is_none() {
            return Err(format!(
                "the runtime makes values of {ty} that this program lays out otherwise"
            ));
        }
        let view = self.runtime_view(ty, &[value])?;
        let kinds = self.leaf_kinds_of(ty);
        let results: Vec<VReg> = view.iter().map(|_| self.fresh()).collect();
        for ((&result, &leaf), kind) in results.iter().zip(&view).zip(&kinds) {
            self.push(Inst::Copy {
                dst: result,
                src: leaf,
            });
            if kind.is_some() {
                self.push(Inst::Retain {
                    src: Operand::Reg(result),
                });
            }
        }
        match value {
            Operand::Reg(reg) if self.owned.remove(&reg).is_some() => self.push(Inst::Release {
                src: value,
                kind: RcKind::Enum,
            }),
            _ => {}
        }
        Ok(self.own_leaves(ty, results))
    }

    /// Returns whether this program lays out values of type `ty` other than the runtime does,
    /// which boxes every enum: if it is or holds, outside lists and maps, an enum laid out flat.
    fn differs_from_runtime(&self, ty: &Type, seen: &mut HashSet<String>) -> bool {
        match ty {
            Type::Tuple(fields) => fields.iter().any(|f| self.differs_from_runtime(f, seen)),
            Type::Struct { .. } => ty
                .struct_fields(self.context.structs)
                .iter()
                .any(|(_, f)| self.differs_from_runtime(f, seen)),
            Type::Enum { .. } => {
                self.flat_layout(ty).is_some()
                    || (seen.insert(format!("{ty:?}"))
                        && variants(self.context.enums, ty)
                            .iter()
                            .flat_map(|(_, fields)| fields)
                            .any(|f| self.differs_from_runtime(f, seen)))
            }
            _ => false,
        }
    }

    /// Returns the values this program lays a value of type `ty` out as, borrowed, given
    /// `values`, the values the runtime lays it out as, which [`Type::leaves`] counts, every
    /// enum one object.
    fn runtime_view(&mut self, ty: &Type, values: &[Operand]) -> Result<Vec<Operand>, String> {
        let width = |ty: &Type, structs| ty.leaves(structs).len();
        match ty {
            Type::Tuple(_) | Type::Struct { .. } => {
                let fields: Vec<Type> = match ty {
                    Type::Tuple(fields) => fields.clone(),
                    _ => ty
                        .struct_fields(self.context.structs)
                        .into_iter()
                        .map(|(_, f)| f)
                        .collect(),
                };
                let mut out = vec![];
                let mut start = 0;
                for field in fields {
                    let end = start + width(&field, self.context.structs);
                    out.extend(self.runtime_view(&field, &values[start..end])?);
                    start = end;
                }
                Ok(out)
            }
            Type::Enum { .. } if self.flat_layout(ty).is_some() => {
                let object = values[0];
                let tag = self.fresh();
                self.push(Inst::EnumTag {
                    dst: tag,
                    value: object,
                });
                let results = self.fresh_leaves(ty);
                let all = variants(self.context.enums, ty);
                let end = self.new_block();
                for (k, (_, fields)) in all.iter().enumerate() {
                    let next = self.new_block();
                    if k + 1 < all.len() {
                        let this = self.new_block();
                        self.terminate(Terminator::CmpBranch {
                            cond: Cond::Eq,
                            float: false,
                            lhs: Operand::Reg(tag),
                            rhs: Operand::Imm(k as i64),
                            then: this,
                            otherwise: next,
                        });
                        self.start(this);
                    }
                    let count: usize = fields.iter().map(|f| width(f, self.context.structs)).sum();
                    let slots = self.field_values(object, 0, count);
                    let mut payload = vec![];
                    let mut start = 0;
                    for field in fields {
                        let end = start + width(field, self.context.structs);
                        payload.extend(self.runtime_view(field, &slots[start..end])?);
                        start = end;
                    }
                    // borrowed, so nothing is retained here
                    let layout = self.flat_layout(ty).ok_or("a flat enum has a layout")?;
                    let mut leaves = vec![Operand::Imm(0); layout.leaves.len()];
                    leaves[0] = Operand::Imm(k as i64);
                    for (value, &slot) in payload.into_iter().zip(&layout.variant_slots[k]) {
                        leaves[slot] = value;
                    }
                    for (&dst, src) in results.iter().zip(leaves) {
                        self.push(Inst::Copy { dst, src });
                    }
                    self.jump(end);
                    self.start(next);
                    if k + 1 == all.len() {
                        // every tag was one of the variants
                        self.jump(end);
                    }
                }
                self.start(end);
                Ok(results.into_iter().map(Operand::Reg).collect())
            }
            Type::Enum { .. } if self.differs_from_runtime(ty, &mut HashSet::new()) => Err(
                format!("the runtime makes values of {ty} that this program lays out otherwise"),
            ),
            _ => Ok(values.to_vec()),
        }
    }

    /// Makes a new value of the variant `tag` in `dst` holding `values`, counted as `kinds`
    /// say, which already carry the references it keeps.
    ///
    /// For example, `some("a")` is `dst = call stone.enum_new(1, 1, 1)` and
    /// `field_init dst[0], v0`.
    fn new_variant(
        &mut self,
        dst: VReg,
        tag: usize,
        values: Vec<Operand>,
        kinds: &[Option<RcKind>],
    ) {
        self.new_object(dst, Operand::Imm(tag as i64), values, kinds);
    }

    /// Makes a new object laid out as an enum value in `dst`, with the tag `tag` and holding
    /// `values`, as [`Lowerer::new_variant`] does.
    fn new_object(
        &mut self,
        dst: VReg,
        tag: Operand,
        values: Vec<Operand>,
        kinds: &[Option<RcKind>],
    ) {
        self.push(Inst::Call {
            dsts: vec![dst],
            callee: Callee::Runtime("stone.enum_new"),
            args: vec![
                tag,
                Operand::Imm(RcKind::codes(kinds)),
                Operand::Imm(kinds.len() as i64),
            ],
        });
        for (slot, src) in values.into_iter().enumerate() {
            self.push(Inst::FieldInit {
                value: Operand::Reg(dst),
                slot,
                src,
            });
        }
    }

    /// Lowers an option that is `some` of what `values` gives when `lhs cond rhs` holds, and
    /// `none` otherwise, owned either way, into `into` if given. `values` runs only when the
    /// condition holds and gives each value with how it is counted, already carrying the
    /// reference the option keeps.
    ///
    /// For example, `s.find(t)` is `some(position)` when the position is at least 0.
    fn option_if(
        &mut self,
        (cond, lhs, rhs): (Cond, Operand, Operand),
        into: Option<VReg>,
        values: impl FnOnce(&mut Self) -> Vec<(Operand, Option<RcKind>)>,
    ) -> Operand {
        let flat = self.flat_target();
        let dsts = match &flat {
            Some(ty) => self.fresh_leaves(ty),
            None => vec![self.dst(into)],
        };
        let dst = dsts[0];
        let (holds, empty, end) = (self.new_block(), self.new_block(), self.new_block());
        self.terminate(Terminator::CmpBranch {
            cond,
            float: false,
            lhs,
            rhs,
            then: holds,
            otherwise: empty,
        });
        self.start(holds);
        let (values, kinds): (Vec<Operand>, Vec<Option<RcKind>>) = values(self).into_iter().unzip();
        if let Some(ty) = &flat {
            self.variant_into(ty, 1, values, &dsts);
            self.jump(end);
            self.start(empty);
            self.variant_into(ty, 0, vec![], &dsts);
            self.jump(end);
            self.start(end);
            let values = self.own_leaves(ty, dsts);
            return self.flat_result(values);
        }
        self.new_variant(dst, 1, values, &kinds);
        self.jump(end);
        self.start(empty);
        // the static none, retained so both ways give an owned value
        self.push(Inst::VariantStatic { dst, tag: 0 });
        self.push(Inst::Retain {
            src: Operand::Reg(dst),
        });
        self.jump(end);
        self.start(end);
        self.own(Operand::Reg(dst), Some(RcKind::Enum));
        Operand::Reg(dst)
    }

    /// Returns the tag of the variant `variant` of the enum the program calls `enum_name`.
    fn tag_of(&self, enum_name: &str, variant: &str) -> Result<usize, String> {
        self.context
            .enums
            .get(enum_name)
            .and_then(|all| all.variants.iter().position(|(name, _)| name == variant))
            .ok_or_else(|| format!("'{enum_name}' has no variant '{variant}'"))
    }

    /// Returns, for the method `method` (`unwrap`, `unwrap_or`, or `unwrap_err`) of an option
    /// or a result of type `ty`, the tag of the variant whose value it gives, the position of
    /// that value's type among the enum's type arguments, and the error it stops the program
    /// with on the other variant, with the position of the other variant's value for a result,
    /// whose failure goes on with that value.
    ///
    /// For example, `unwrap` of a `result[int, str]` gives `ok`'s value, the first argument, and
    /// stops with `cannot unwrap err: ` and the `err`'s value, the second.
    fn unwrapped(&self, ty: &Type, method: &str) -> Result<Unwrapped, String> {
        let Type::Enum { name, .. } = ty else {
            return Err("only an option or a result holds a value".to_string());
        };
        Ok(match (name.as_str(), method) {
            (RESULT, "unwrap_err") => (self.tag_of(RESULT, "err")?, 1, UNWRAP_OK, Some(0)),
            (RESULT, _) => (self.tag_of(RESULT, "ok")?, 0, UNWRAP_ERR, Some(1)),
            _ => (self.tag_of(OPTION, "some")?, 0, UNWRAP_NONE, None),
        })
    }

    /// Lowers `receiver.unwrap()`, `receiver.unwrap_err()`, or `receiver.unwrap_or(default)` with
    /// a `default`, to the values the option or result holds, owned, one for each value of a
    /// tuple: the receiver is evaluated, then the default, and `unwrap` of `none` or of an `err`,
    /// or `unwrap_err` of an `ok`, stops the program.
    fn option_value(
        &mut self,
        receiver: &Expr,
        method: &str,
        default: Option<&Expr>,
    ) -> Result<Vec<Operand>, String> {
        let ty = self.type_of(receiver)?;
        let (holding, position, failure, other) = self.unwrapped(&ty, method)?;
        let Type::Enum { args, .. } = &ty else {
            return Err("only an option or a result holds a value".to_string());
        };
        let held = args.get(position).cloned().unwrap_or(Type::Int);
        let kinds: Vec<Option<RcKind>> = self.leaves(&held).iter().map(RcKind::of).collect();
        if let Some((map, key)) = self.map_get(receiver) {
            return self.map_get_value(receiver, (map, key), default, &kinds);
        }
        let option = self.expr_flat(receiver)?;
        let defaults = match default {
            Some(default) => {
                let values = self.expr_flat(default)?;
                // the default carries a reference, which a `some` gives up
                for (&value, &kind) in values.iter().zip(&kinds) {
                    self.take(value, kind);
                }
                Some(values)
            }
            None => None,
        };
        let tag = self.tag_value(&ty, &option);
        let results: Vec<VReg> = kinds.iter().map(|_| self.fresh()).collect();
        let (holds, empty, end) = (self.new_block(), self.new_block(), self.new_block());
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Eq,
            float: false,
            lhs: tag,
            rhs: Operand::Imm(holding as i64),
            then: holds,
            otherwise: empty,
        });
        self.start(holds);
        let values = self.variant_values(&ty, holding, &option);
        for ((&result, value), &kind) in results.iter().zip(values).zip(&kinds) {
            self.push(Inst::Copy {
                dst: result,
                src: value,
            });
            if kind.is_some() {
                self.push(Inst::Retain {
                    src: Operand::Reg(result),
                });
            }
        }
        if let Some(defaults) = &defaults {
            for (&value, &kind) in defaults.iter().zip(&kinds) {
                if let Some(kind) = kind {
                    self.push(Inst::Release { src: value, kind });
                }
            }
        }
        self.jump(end);
        self.start(empty);
        match &defaults {
            Some(defaults) => {
                for (&result, &value) in results.iter().zip(defaults) {
                    self.push(Inst::Copy {
                        dst: result,
                        src: value,
                    });
                }
                self.jump(end);
            }
            None => {
                if let Some(other) = other {
                    // the message goes on with the other variant's value, as print writes it
                    let other_ty = args.get(other).cloned().unwrap_or(Type::Int);
                    // a result's other variant is the one of its two tags it does not hold
                    let values = self.variant_values(&ty, 1 - holding, &option);
                    let outer = self.runtime_call("stone.text_begin", vec![], None);
                    self.print_text(&format!("{failure}: "));
                    self.print_flat(&other_ty, &values, false);
                    let message = self.runtime_call("stone.text_end", vec![outer], None);
                    self.push(Inst::Call {
                        dsts: vec![],
                        callee: Callee::Runtime("stone.fail"),
                        args: vec![message],
                    });
                }
                // the call above stops the program first
                self.terminate(Terminator::Fail(failure.to_string(), vec![]));
            }
        }
        self.start(end);
        for value in option {
            self.release_temp(value);
        }
        let results: Vec<Operand> = results.into_iter().map(Operand::Reg).collect();
        for (&result, &kind) in results.iter().zip(&kinds) {
            self.own(result, kind);
        }
        Ok(results)
    }

    /// Returns the map and the key of `receiver` if it is `m.get(k)` of a map, which
    /// [`Lowerer::map_get_value`] unwraps without making the option.
    fn map_get<'e>(&self, receiver: &'e Expr) -> Option<(&'e Expr, &'e Expr)> {
        let ExprKind::Call { func, args, .. } = &receiver.kind else {
            return None;
        };
        let ExprKind::Attribute { value, attr, .. } = &func.kind else {
            return None;
        };
        (attr.as_str() == "get" && args.len() == 1 && self.map_key(value).is_some())
            .then(|| (&**value, &args[0]))
    }

    /// Lowers `map.get(key).unwrap_or(default)`, or `.unwrap()` without a default, to the values
    /// of `key`'s entry or the default, as [`Lowerer::option_value`] would, but branching on where
    /// the key was found rather than making an option and reading it back. The map, the key, and
    /// then the default are evaluated, as before.
    ///
    /// For example, `m.get(k).unwrap_or(0)` finds `k` and copies its value, or 0 when it is
    /// missing, with no `stone.enum_new`.
    fn map_get_value(
        &mut self,
        receiver: &Expr,
        (map, key): (&Expr, &Expr),
        default: Option<&Expr>,
        kinds: &[Option<RcKind>],
    ) -> Result<Vec<Operand>, String> {
        let key_ty = self.map_key(map).ok_or("only a map has 'get'")?;
        let entry_kinds = self.element_kinds(map);
        let outer = std::mem::replace(&mut self.span, receiver.span);
        let list = self.list_operand(map, &[key])?;
        let key = self.expr(key)?;
        let first = self.map_find(list, key, &key_ty, None);
        self.release_temp(key);
        self.span = outer;
        let defaults = match default {
            Some(default) => {
                let values = self.expr_flat(default)?;
                // the default carries a reference, which a found value gives up
                for (&value, &kind) in values.iter().zip(kinds) {
                    self.take(value, kind);
                }
                Some(values)
            }
            None => None,
        };
        let results: Vec<VReg> = kinds.iter().map(|_| self.fresh()).collect();
        let (found, missing, end) = (self.new_block(), self.new_block(), self.new_block());
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Ge,
            float: false,
            lhs: first,
            rhs: Operand::Imm(0),
            then: found,
            otherwise: missing,
        });
        self.start(found);
        // the key is slot 0 of an entry, and reading a value retains it
        let values = self.load_slots(list, first, 1, 1..entry_kinds.len(), &entry_kinds);
        for (&result, value) in results.iter().zip(values) {
            self.push(Inst::Copy {
                dst: result,
                src: value,
            });
        }
        if let Some(defaults) = &defaults {
            for (&value, &kind) in defaults.iter().zip(kinds) {
                if let Some(kind) = kind {
                    self.push(Inst::Release { src: value, kind });
                }
            }
        }
        self.jump(end);
        self.start(missing);
        match &defaults {
            Some(defaults) => {
                for (&result, &value) in results.iter().zip(defaults) {
                    self.push(Inst::Copy {
                        dst: result,
                        src: value,
                    });
                }
                self.jump(end);
            }
            None => self.terminate(Terminator::Fail(UNWRAP_NONE.to_string(), vec![])),
        }
        self.start(end);
        self.release_temp(list);
        let results: Vec<Operand> = results.into_iter().map(Operand::Reg).collect();
        for (&result, &kind) in results.iter().zip(kinds) {
            self.own(result, kind);
        }
        Ok(results)
    }

    /// Lowers `value?` to the values an `ok` or a `some` holds, owned, one for each value of a
    /// tuple, after returning an `err` or `none` from the function. That way out releases what
    /// the statement owns so far, as `ret` releases the locals: the temporaries in `owned`,
    /// which the way on still owns, and the references in `pending`.
    ///
    /// An `err` returns the very value `?` found, since a variant's layout depends only on its
    /// own values, so an `err` of a `result[int, str]` is one of a `result[float, str]` too, and
    /// the static `none` is every option's.
    fn try_values(&mut self, value: &Expr) -> Result<Vec<Operand>, String> {
        let ty = self.type_of(value)?;
        let Type::Enum { name, args } = &ty else {
            return Err("'?' needs a result or an option".to_string());
        };
        let leaving = match name.as_str() {
            RESULT => self.tag_of(RESULT, "err")?,
            _ => self.tag_of(OPTION, "none")?,
        };
        let holding = 1 - leaving;
        let held = args.first().cloned().unwrap_or(Type::Int);
        let kinds = self.leaf_kinds_of(&held);
        // the function's own result, whose `err` or `none` this one becomes
        let returned = self
            .base
            .as_ref()
            .and_then(|base| self.context.returns.get(base))
            .map(|ty| self.fill(ty));
        let found = self.expr_flat(value)?;
        let tag = self.tag_value(&ty, &found);
        let (leave, holds) = (self.new_block(), self.new_block());
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Eq,
            float: false,
            lhs: tag,
            rhs: Operand::Imm(leaving as i64),
            then: leave,
            otherwise: holds,
        });

        self.start(leave);
        // an err of the function's own type, or any err while both are objects, goes as it is
        let rebuilt = match &returned {
            Some(returned) => {
                *returned != ty
                    && (self.flat_layout(&ty).is_some() || self.flat_layout(returned).is_some())
            }
            None => false,
        };
        let given: Vec<Operand> = if rebuilt {
            let returned = returned.ok_or("a function's result has a type")?;
            // the value carried out gets its own references to what it holds
            let payload = self.variant_values(&ty, leaving, &found);
            let payload_kinds = self.variant_kinds(&ty, leaving);
            let copies: Vec<Operand> = payload
                .into_iter()
                .zip(&payload_kinds)
                .map(|(value, kind)| {
                    let copy = self.fresh();
                    self.push(Inst::Copy {
                        dst: copy,
                        src: value,
                    });
                    if kind.is_some() {
                        self.push(Inst::Retain {
                            src: Operand::Reg(copy),
                        });
                    }
                    Operand::Reg(copy)
                })
                .collect();
            let dsts = self.fresh_leaves(&returned);
            self.variant_into(&returned, leaving, copies, &dsts);
            let mut releases: Vec<(VReg, RcKind)> =
                self.owned.iter().map(|(&reg, &kind)| (reg, kind)).collect();
            releases.sort_by_key(|(reg, _)| reg.0);
            for (reg, kind) in releases {
                self.push(Inst::Release {
                    src: Operand::Reg(reg),
                    kind,
                });
            }
            dsts.into_iter().map(Operand::Reg).collect()
        } else {
            let found_regs: Vec<VReg> = found
                .iter()
                .filter_map(|value| match value {
                    Operand::Reg(reg) => Some(*reg),
                    Operand::Imm(_) => None,
                })
                .collect();
            let mut releases: Vec<(VReg, RcKind)> = self
                .owned
                .iter()
                .filter(|(reg, _)| !found_regs.contains(reg))
                .map(|(&reg, &kind)| (reg, kind))
                .collect();
            releases.sort_by_key(|(reg, _)| reg.0);
            for (reg, kind) in releases {
                self.push(Inst::Release {
                    src: Operand::Reg(reg),
                    kind,
                });
            }
            // the caller gets a reference: a temporary's or a counted local's own, else a new one
            for (&value, kind) in found.iter().zip(self.leaf_kinds_of(&ty)) {
                let Operand::Reg(reg) = value else {
                    continue;
                };
                let local = self.counted_locals.iter().any(|(r, _)| *r == reg);
                if kind.is_some() && !local && !self.owned.contains_key(&reg) {
                    self.push(Inst::Retain { src: value });
                }
            }
            found.clone()
        };
        for (src, kind) in self.pending.clone() {
            self.push(Inst::Release { src, kind });
        }
        // the way on still has the statement's moves to make
        let moved = self.moved_locals.clone();
        self.leave(&given);
        self.moved_locals = moved;

        self.start(holds);
        let values = self.variant_values(&ty, holding, &found);
        let results: Vec<Operand> = values
            .into_iter()
            .zip(&kinds)
            .map(|(value, &kind)| {
                let result = self.fresh();
                self.push(Inst::Copy {
                    dst: result,
                    src: value,
                });
                if kind.is_some() {
                    self.push(Inst::Retain {
                        src: Operand::Reg(result),
                    });
                }
                Operand::Reg(result)
            })
            .collect();
        for value in found {
            self.release_temp(value);
        }
        for (&result, &kind) in results.iter().zip(&kinds) {
            self.own(result, kind);
        }
        Ok(results)
    }

    /// Stores `value` in an assignment target: a local, a global, a list element, or a struct's
    /// field. A value counted as `kind` already carries the reference the target takes, and the
    /// target's old value is released once it is replaced.
    fn assign(
        &mut self,
        target: &Expr,
        value: Operand,
        kind: Option<RcKind>,
    ) -> Result<(), String> {
        match &target.kind {
            ExprKind::Name { id, .. } => self.assign_name(id, value, kind),
            ExprKind::Subscript { value: map, .. } if self.map_key(map).is_some() => {
                self.map_store(target, &[value])?
            }
            ExprKind::Subscript {
                value: list, slice, ..
            } => {
                // the value was evaluated first, then the indexes, like the interpreter
                let indexes = self.place_indexes(list)?;
                let index = self.expr(slice)?;
                self.store_element(target, &indexes, index, value, kind)?;
            }
            ExprKind::Attribute { .. } => self.store_place(target, &[value], &[kind])?,
            _ => return Err("cannot assign to this expression".to_string()),
        }
        Ok(())
    }

    /// Stores `value` in the variable `name`, a local or a global, or a value of a tuple variable,
    /// such as `t.0`, releasing its old value if it is counted as `kind`.
    fn assign_name(&mut self, name: &str, value: Operand, kind: Option<RcKind>) {
        if let Some(&local) = self.locals.get(name) {
            // a value moved into the call that computed the new one is not ours to release
            if let Some(kind) = kind
                && !self.moved_locals.remove(&local)
            {
                self.push(Inst::Release {
                    src: Operand::Reg(local),
                    kind,
                });
            }
            if value != Operand::Reg(local) {
                self.push(Inst::Copy {
                    dst: local,
                    src: value,
                });
            }
        } else if self.context.global_set.contains(name) {
            let kind = kind.filter(|_| !self.moved_globals.remove(name));
            self.store_global(name, value, kind);
        }
    }

    /// Lowers `targets = value` for a tuple `value`, whose values each target takes: a tuple
    /// variable each of its own, and names to unpack into one each, as in `q, r = divide(7, 2)`.
    ///
    /// Every value is computed before any target changes, so `a, b = (b, a)` swaps. A local
    /// variable among the values is copied first, since assigning one target could change it.
    fn assign_tuple(&mut self, stmt: &Stmt, targets: &[Expr], value: &Expr) -> Result<(), String> {
        let last_uses = self.last_uses(stmt);
        if self.is_stone_call(value) && targets.iter().all(is_variable_target) {
            self.movable = last_uses.clone();
            for target in targets {
                for leaf in self.flat_sources(target).into_iter().flatten() {
                    if self.is_counted_variable(&leaf) {
                        self.movable.push(leaf);
                    }
                }
            }
        }
        let kinds = self.leaf_kinds(value)?;
        let sources = self.flat_sources(value);
        let values = self.expr_flat(value)?;
        let values: Vec<Operand> = values.into_iter().map(|v| self.snapshot(v)).collect();
        // every target gets a reference of its own, the last one each temporary's
        for (i, target) in targets.iter().enumerate() {
            for (j, (&value, &kind)) in values.iter().zip(&kinds).enumerate() {
                if i + 1 < targets.len() {
                    if kind.is_some() {
                        self.push(Inst::Retain { src: value });
                    }
                } else {
                    self.take_leaf(sources[j].as_deref(), value, kind, &last_uses);
                }
            }
            self.assign_flat(target, &values, &kinds)?;
        }
        self.clear_moved();
        Ok(())
    }

    /// Stores the values of a tuple or struct, which already carry the references they need, in
    /// `target`: a variable, names to unpack them into, at any depth, a list element, or a
    /// field.
    fn assign_flat(
        &mut self,
        target: &Expr,
        values: &[Operand],
        kinds: &[Option<RcKind>],
    ) -> Result<(), String> {
        match &target.kind {
            ExprKind::Name { id, .. } => {
                for ((leaf, &value), &kind) in self.leaf_names(id).iter().zip(values).zip(kinds) {
                    self.assign_name(leaf, value, kind);
                }
            }
            ExprKind::Tuple { elts, .. } => {
                let mut start = 0;
                for elt in elts {
                    let end = start + self.leaves(&self.type_of(elt)?).len();
                    self.assign_flat(elt, &values[start..end], &kinds[start..end])?;
                    start = end;
                }
            }
            ExprKind::Subscript { value: map, .. } if self.map_key(map).is_some() => {
                self.map_store(target, values)?
            }
            ExprKind::Subscript { value: list, .. } if self.holds_flat(list) => {
                self.store_values(target, values, kinds)?
            }
            ExprKind::Subscript { .. } => self.assign(target, values[0], kinds[0])?,
            ExprKind::Attribute { .. } => self.store_place(target, values, kinds)?,
            _ => return Err("only names can be unpacked into".to_string()),
        }
        Ok(())
    }

    /// Lowers the augmented assignment `stmt`, `target op= value`.
    ///
    /// A name has no indexes to evaluate twice, so `x += v` lowers as `x = x + v`, which writes
    /// an int's vreg directly and lets `a += b` on lists write over `a`. An element evaluates its
    /// indexes once, then reads the old element, borrowed since nothing the value runs can change
    /// the list holding it, then the value, then computes the new element and stores it. For
    /// example, `xs[i] *= 3` lowers to `v2 = list_load v0, v1`, `v3 = mul v2, 3`,
    /// `v0 = list_unique v0`, and `list_store v0, v1, v3`.
    fn aug_assign(
        &mut self,
        stmt: &Stmt,
        target: &Expr,
        op: Operator,
        value: &Expr,
    ) -> Result<(), String> {
        // an element that is a struct has several slots, which only a place reaches
        if has_field(target) || self.through_map(target) || self.is_flat(target) {
            return self.aug_assign_place(stmt.span, target, op, value);
        }
        let ExprKind::Subscript {
            value: list, slice, ..
        } = &target.kind
        else {
            // the checker gives the operation the statement's span
            let operation = ExprKind::BinOp {
                op,
                left: Box::new(target.clone()),
                right: Box::new(value.clone()),
            };
            let assign = StmtKind::Assign {
                targets: vec![target.clone()],
                value: Box::new(Expr::new(operation, stmt.span)),
            };
            return self.stmt_unspanned(&Stmt::new(assign, stmt.span));
        };
        let indexes = self.place_indexes(list)?;
        let index = self.expr(slice)?;
        // an index out of range points at its own subscript, as when reading it
        let mut current = self.expr(place_root(list))?;
        let spans = place_spans(list).into_iter().chain([target.span]);
        for (&index, span) in indexes.iter().chain([&index]).zip(spans) {
            let outer = std::mem::replace(&mut self.span, span);
            let element = self.fresh();
            self.push(Inst::ListLoad {
                dst: element,
                list: current,
                index,
            });
            self.span = outer;
            current = Operand::Reg(element);
        }
        let old = current;
        let ty = self.type_of(target)?;
        let kind = RcKind::of(&ty);
        let new = match &ty {
            Type::List(elem) => {
                let float = **elem == Type::Float;
                let rhs = self.fused(value)?;
                let tree = Fused::Binary {
                    op: bin_op(op),
                    float,
                    lhs: Box::new(Fused::List(FusedList {
                        value: old,
                        float,
                        name: None,
                    })),
                    rhs: Box::new(rhs),
                };
                self.elementwise_tree(&tree, float, &[], kind)?
            }
            _ => {
                let rhs = self.expr(value)?;
                self.binary(op, &ty, old, rhs, None)
            }
        };
        self.take(new, kind);
        self.store_element(target, &indexes, index, new, kind)
    }

    /// Lowers `target op= value` for a target reached through a struct's field or a map's entry,
    /// such as `p.x += 1.0`, `ps[i].x *= 2.0`, or `m[k] += 1`: the indexes and keys once, then
    /// the old value, which an index out of range or a missing key fails at, then the value, then
    /// the new value is stored.
    fn aug_assign_place(
        &mut self,
        span: Span,
        target: &Expr,
        op: Operator,
        value: &Expr,
    ) -> Result<(), String> {
        let indexes = self.place_indexes(target)?;
        let location = self.locate(target, &indexes)?;
        let ty = self.type_of(target)?;
        // a struct's operator calls the impl of its trait, the old value as `self`
        if let Some(method) = self.context.methods.get(&span)
            && !is_builtin_operand(&ty)
        {
            let kinds = self.leaf_kinds(target)?;
            // borrowed, since nothing the value runs can change the variable holding it
            let this = self.location_values(&location);
            let new = self.operator_impl_call(span, method, &ty, (this, &kinds), value)?;
            for (&value, &kind) in new.iter().zip(&kinds) {
                self.take(value, kind);
            }
            self.store_location(location, &new, &kinds);
            return Ok(());
        }
        let kind = RcKind::of(&ty);
        if op == Operator::Add
            && matches!(ty, Type::Str | Type::Bytes)
            && let Location::Leaves(names) = &location
            && let [name] = &names[..]
            && self.is_counted_variable(name)
        {
            // the statement overwrites the field, so its reference goes to `stone.str_append`,
            // which writes onto it when nothing else refers to it, after the value is read
            if ty == Type::Bytes
                && let Some(arg) = self.byte_piece(value)
            {
                let outer = std::mem::replace(&mut self.span, value.span);
                let byte = self.expr(arg);
                let byte = byte.inspect(|&byte| self.check_byte(byte));
                self.span = outer;
                let byte = byte?;
                let old = self.location_values(&location)[0];
                let name = name.clone();
                // a field this code cannot move is retained, so the routine copies it
                if !self.mark_moved(&name) {
                    self.push(Inst::Retain { src: old });
                }
                let new = self.fresh();
                self.push(Inst::Call {
                    dsts: vec![new],
                    callee: Callee::Runtime("stone.bytes_push"),
                    args: vec![old, byte],
                });
                self.store_location(location, &[Operand::Reg(new)], &[kind]);
                return Ok(());
            }
            let rhs = self.expr(value)?;
            let old = self.location_values(&location)[0];
            let name = name.clone();
            if self.mark_moved(&name) {
                let new = self.fresh();
                self.push(Inst::Call {
                    dsts: vec![new],
                    callee: Callee::Runtime("stone.str_append"),
                    args: vec![old, rhs],
                });
                self.release_temp(rhs);
                self.store_location(location, &[Operand::Reg(new)], &[kind]);
                return Ok(());
            }
            let new = self.binary(op, &ty, old, rhs, None);
            self.take(new, kind);
            self.store_location(location, &[new], &[kind]);
            return Ok(());
        }
        // borrowed, since nothing the value runs can change the variable holding it
        let old = self.location_values(&location)[0];
        let new = match &ty {
            Type::List(elem) => {
                let float = **elem == Type::Float;
                let rhs = self.fused(value)?;
                let tree = Fused::Binary {
                    op: bin_op(op),
                    float,
                    lhs: Box::new(Fused::List(FusedList {
                        value: old,
                        float,
                        name: None,
                    })),
                    rhs: Box::new(rhs),
                };
                self.elementwise_tree(&tree, float, &[], kind)?
            }
            _ => {
                let rhs = self.expr(value)?;
                self.binary(op, &ty, old, rhs, None)
            }
        };
        self.take(new, kind);
        self.store_location(location, &[new], &[kind]);
        Ok(())
    }

    /// Stores `values`, which already carry the references they need, in `target`, a place
    /// reached through a struct's field, such as `p.x` or `ps[i].x`, evaluating its indexes first.
    fn store_place(
        &mut self,
        target: &Expr,
        values: &[Operand],
        kinds: &[Option<RcKind>],
    ) -> Result<(), String> {
        let indexes = self.place_indexes(target)?;
        let location = self.locate(target, &indexes)?;
        self.store_location(location, values, kinds);
        Ok(())
    }

    /// Walks from the variable `place_expr` starts from through its steps, with the values of its
    /// indexes from [`Lowerer::place_indexes`], to where the value it names lives, making each
    /// list on the way unique, as [`Lowerer::unique_place`] does, and checking each index.
    ///
    /// For example, `p.y` of a local `Point` is the variable `p.1`, and `ps[i].y` is slot
    /// `i * 2 + 1` of the list `ps`, made unique.
    fn locate(&mut self, place_expr: &Expr, indexes: &[Operand]) -> Result<Location, String> {
        let Some((root, steps)) = place(place_expr) else {
            return Err("only a value in a variable can be changed".to_string());
        };
        let mut ty = self
            .variable_type(root)
            .cloned()
            .ok_or_else(|| format!("'{root}' has no type"))?;
        let mut location = Location::Leaves(self.leaf_names(root));
        let mut indexes = indexes.iter().copied();
        let outer = self.span;
        for (step, span) in steps.into_iter().zip(place_spans(place_expr)) {
            match step {
                Step::Field(name) => {
                    let (range, field) = self
                        .context
                        .layouts
                        .struct_field(&ty, name)
                        .ok_or_else(|| format!("{ty} has no field '{name}'"))?;
                    location = match location {
                        Location::Leaves(names) => Location::Leaves(names[range].to_vec()),
                        Location::Slots { list, first, .. } => Location::Slots {
                            list,
                            first: self.slot(first, range.start),
                            count: range.len(),
                        },
                    };
                    ty = field;
                }
                Step::Index(_) if matches!(ty, Type::Map(..)) => {
                    let key = indexes.next().ok_or("a key was not evaluated")?;
                    let Type::Map(key_ty, value) = ty else {
                        unreachable!("the step is into a map")
                    };
                    let map = self.unique_location(location)?;
                    // a missing key points at its own subscript
                    self.span = span;
                    let first = self.map_find(map, key, &key_ty, None);
                    self.fail_missing_key(first, key, &key_ty);
                    self.span = outer;
                    // the key is slot 0 of an entry
                    location = Location::Slots {
                        list: map,
                        first: self.slot(first, 1),
                        count: self.leaves(&value).len(),
                    };
                    ty = *value;
                }
                Step::Index(_) => {
                    let index = indexes.next().ok_or("an index was not evaluated")?;
                    let Type::List(elem) = ty else {
                        return Err(format!("{ty} cannot be indexed"));
                    };
                    let list = self.unique_location(location)?;
                    let width = self.leaves(&elem).len();
                    // an index out of range points at its own subscript
                    self.span = span;
                    let first = self.element_slot(list, index, width);
                    self.span = outer;
                    location = Location::Slots {
                        list,
                        first,
                        count: width,
                    };
                    ty = *elem;
                }
            }
        }
        Ok(location)
    }

    /// Makes the list at `location`, one value, unique, writing it back where it came from, and
    /// returns it, borrowed. Only `main` changes globals.
    fn unique_location(&mut self, location: Location) -> Result<Operand, String> {
        match location {
            Location::Leaves(names) => {
                let [name] = names.as_slice() else {
                    return Err("only a list can be indexed".to_string());
                };
                if let Some(&local) = self.locals.get(name) {
                    self.push(Inst::ListUnique {
                        dst: local,
                        src: Operand::Reg(local),
                        maybe_null: false,
                    });
                    return Ok(Operand::Reg(local));
                }
                if self.name.is_some() || !self.context.global_set.contains(name) {
                    return Err(format!(
                        "a function cannot change the global '{}'",
                        variable_of(name)
                    ));
                }
                let loaded = self.fresh();
                self.push(Inst::LoadGlobal {
                    dst: loaded,
                    name: name.clone(),
                    checked: false,
                });
                let unique = self.fresh();
                self.push(Inst::ListUnique {
                    dst: unique,
                    src: Operand::Reg(loaded),
                    maybe_null: false,
                });
                self.push(Inst::StoreGlobal {
                    name: name.clone(),
                    src: Operand::Reg(unique),
                });
                Ok(Operand::Reg(unique))
            }
            Location::Slots { list, first, .. } => {
                let row = self.fresh();
                self.push(Inst::ListGet {
                    dst: row,
                    list,
                    index: first,
                    offset: 0,
                });
                self.push(Inst::ListUnique {
                    dst: row,
                    src: Operand::Reg(row),
                    maybe_null: false,
                });
                // the slot's reference moves to the unique row, which may be a copy
                self.push(Inst::ListSet {
                    list,
                    index: first,
                    value: Operand::Reg(row),
                    offset: 0,
                });
                Ok(Operand::Reg(row))
            }
        }
    }

    /// Reads the values at `location`, borrowed.
    fn location_values(&mut self, location: &Location) -> Vec<Operand> {
        match location {
            Location::Leaves(names) => names
                .iter()
                .map(|name| {
                    if let Some(&local) = self.locals.get(name) {
                        return Operand::Reg(local);
                    }
                    let dst = self.fresh();
                    self.push(Inst::LoadGlobal {
                        dst,
                        name: name.clone(),
                        checked: false,
                    });
                    Operand::Reg(dst)
                })
                .collect(),
            Location::Slots { list, first, count } => (0..*count)
                .map(|field| {
                    let index = self.slot(*first, field);
                    let dst = self.fresh();
                    self.push(Inst::ListGet {
                        dst,
                        list: *list,
                        index,
                        offset: 0,
                    });
                    Operand::Reg(dst)
                })
                .collect(),
        }
    }

    /// Stores `values`, counted as `kinds`, which already carry the references they need, at
    /// `location`, releasing the values they replace.
    fn store_location(&mut self, location: Location, values: &[Operand], kinds: &[Option<RcKind>]) {
        match location {
            Location::Leaves(names) => {
                for ((name, &value), &kind) in names.iter().zip(values).zip(kinds) {
                    self.assign_name(name, value, kind);
                }
            }
            Location::Slots { list, first, .. } => {
                let mut old = Vec::new();
                for (field, (&value, &kind)) in values.iter().zip(kinds).enumerate() {
                    let index = self.slot(first, field);
                    if let Some(kind) = kind {
                        let dst = self.fresh();
                        self.push(Inst::ListGet {
                            dst,
                            list,
                            index,
                            offset: 0,
                        });
                        old.push((dst, kind));
                    }
                    self.push(Inst::ListSet {
                        list,
                        index,
                        value,
                        offset: 0,
                    });
                }
                for (src, kind) in old {
                    self.push(Inst::Release {
                        src: Operand::Reg(src),
                        kind,
                    });
                }
            }
        }
    }

    /// Stores `value` at `index` of the list that the subscript `target` changes, whose other
    /// indexes, from [`Lowerer::place_indexes`], are `indexes`, making every list on the way
    /// unique first. A value counted as `kind` carries the reference the element takes, and the
    /// old element is released.
    fn store_element(
        &mut self,
        target: &Expr,
        indexes: &[Operand],
        index: Operand,
        value: Operand,
        kind: Option<RcKind>,
    ) -> Result<(), String> {
        let ExprKind::Subscript { value: list, .. } = &target.kind else {
            return Err("only an element of a list can be changed".to_string());
        };
        let list = self.unique_place(list, indexes)?;
        let old = kind.map(|_| self.fresh());
        let outer = std::mem::replace(&mut self.span, target.span);
        self.push(Inst::ListStore {
            old,
            list,
            index,
            value,
        });
        self.span = outer;
        if let (Some(old), Some(kind)) = (old, kind) {
            self.push(Inst::Release {
                src: Operand::Reg(old),
                kind,
            });
        }
        Ok(())
    }

    /// Evaluates the indexes that lead from a variable to `list`, which a statement is about to
    /// change, outermost first. For example, `grid[i][j]` and `ps[i].items[j]` evaluate `i` and
    /// `j`.
    fn place_indexes(&mut self, list: &Expr) -> Result<Vec<Operand>, String> {
        let Some((_, steps)) = place(list) else {
            return Err("only a value in a variable can be changed".to_string());
        };
        let mut indexes = Vec::new();
        for step in steps {
            if let Step::Index(index) = step {
                let index = self.expr(index)?;
                if matches!(index, Operand::Reg(reg) if self.owned.contains_key(&reg)) {
                    self.place_keys.push(index);
                }
                indexes.push(index);
            }
        }
        Ok(indexes)
    }

    /// Walks from the variable `list` starts from through `indexes`, from
    /// [`Lowerer::place_indexes`], and returns `list` once nothing else refers to it, borrowed
    /// from whatever holds it.
    ///
    /// Each list on the way is made unique and written back where it came from, since making it
    /// unique may copy it. For example, `grid[0].append(1)` in a function lowers to
    /// `v0 = list_unique v0`, `v1 = list_load v0, 0`, `v1 = list_unique v1`, and
    /// `list_store v0, 0, v1` before the append. Only `main` changes globals.
    fn unique_place(&mut self, list: &Expr, indexes: &[Operand]) -> Result<Operand, String> {
        if has_field(list) || self.through_map(list) {
            let location = self.locate(list, indexes)?;
            return self.unique_location(location);
        }
        let Some((root, _)) = place(list) else {
            return Err("only a list in a variable can be changed".to_string());
        };
        let mut current = if let Some(&local) = self.locals.get(root) {
            self.push(Inst::ListUnique {
                dst: local,
                src: Operand::Reg(local),
                maybe_null: false,
            });
            Operand::Reg(local)
        } else if self.name.is_none() && self.context.global_set.contains(root) {
            let loaded = self.fresh();
            self.push(Inst::LoadGlobal {
                dst: loaded,
                name: root.to_string(),
                checked: false,
            });
            let unique = self.fresh();
            self.push(Inst::ListUnique {
                dst: unique,
                src: Operand::Reg(loaded),
                maybe_null: false,
            });
            self.push(Inst::StoreGlobal {
                name: root.to_string(),
                src: Operand::Reg(unique),
            });
            Operand::Reg(unique)
        } else {
            return Err(format!("a function cannot change the global '{root}'"));
        };
        // an index out of range points at its own subscript
        let outer = self.span;
        for (&index, span) in indexes.iter().zip(place_spans(list)) {
            self.span = span;
            let row = self.fresh();
            self.push(Inst::ListLoad {
                dst: row,
                list: current,
                index,
            });
            self.push(Inst::ListUnique {
                dst: row,
                src: Operand::Reg(row),
                maybe_null: false,
            });
            // the slot's reference moves to the unique row, which may be a copy
            self.push(Inst::ListStore {
                old: None,
                list: current,
                index,
                value: Operand::Reg(row),
            });
            current = Operand::Reg(row);
        }
        self.span = outer;
        Ok(current)
    }

    /// Writes global `name`, releasing its old value if it is counted as `kind`.
    fn store_global(&mut self, name: &str, value: Operand, kind: Option<RcKind>) {
        let old = kind.map(|_| self.fresh());
        if let Some(old) = old {
            self.push(Inst::LoadGlobal {
                dst: old,
                name: name.to_string(),
                checked: false,
            });
        }
        self.push(Inst::StoreGlobal {
            name: name.to_string(),
            src: value,
        });
        if let (Some(old), Some(kind)) = (old, kind) {
            self.push(Inst::Release {
                src: Operand::Reg(old),
                kind,
            });
        }
    }

    /// Lowers `for target in iter:`, counting with hidden vregs that the body cannot assign, so
    /// assigning the loop variable never changes the iteration.
    ///
    /// A range's bounds are evaluated once, left to right. A list's length is reread every
    /// iteration, so a list that grows while it is iterated keeps going, like in the interpreter.
    /// A string steps by whole characters: `stone.str_char` returns the one at the position, and
    /// its length is the step. The loop holds a reference to the list or string until it ends, so
    /// reassigning the variable it came from cannot free it.
    fn for_loop(&mut self, target: &Expr, iter: &Expr, body: &[Stmt]) -> Result<(), String> {
        let header = self.new_block();
        let loop_body = self.new_block();
        let exit = self.new_block();

        let next = self.fresh();
        let iterable = match range_args(iter) {
            Some([limit]) => {
                self.push(Inst::Copy {
                    dst: next,
                    src: Operand::Imm(0),
                });
                let end = self.expr(limit)?;
                Iterable::Range(self.snapshot(end))
            }
            Some([start, limit]) => {
                self.expr_into(start, Some(next))?;
                let end = self.expr(limit)?;
                Iterable::Range(self.snapshot(end))
            }
            Some(_) => return Err("range() takes 1 or 2 arguments".to_string()),
            None if matches!(self.type_of(iter)?, Type::Str | Type::Bytes) => {
                let bytes = self.type_of(iter)? == Type::Bytes;
                let text = self.expr(iter)?;
                let text = self.snapshot(text);
                self.take(text, Some(RcKind::Str));
                let len = self.str_len(text, None);
                self.push(Inst::Copy {
                    dst: next,
                    src: Operand::Imm(0),
                });
                Iterable::Str(text, len, bytes)
            }
            None => {
                let list = self.expr(iter)?;
                let list = self.snapshot(list);
                if self.map_key(iter).is_some() {
                    self.close_up(list);
                }
                self.take(list, Some(RcKind::List));
                self.push(Inst::Copy {
                    dst: next,
                    src: Operand::Imm(0),
                });
                Iterable::List(list)
            }
        };
        let (held, elem) = match iterable {
            Iterable::List(list) => (Some((list, RcKind::List)), self.element_kind(iter)),
            Iterable::Str(text, _, false) => (Some((text, RcKind::Str)), Some(RcKind::Str)),
            // a byte is an int
            Iterable::Str(text, _, true) => (Some((text, RcKind::Str)), None),
            Iterable::Range(_) => (None, None),
        };

        // each element of a list of tuples or structs is several values, and a map's entries
        // are its key and then its value's, of which the loop takes the key
        let width = self.element_layout(iter).0;
        let keyed = self.map_key(iter).is_some();
        let flat = self.holds_flat(iter) || keyed;
        self.loop_depth += 1;
        self.start(header);
        let end = match iterable {
            Iterable::List(list) if flat => self.element_count(list, width),
            Iterable::List(list) => {
                let len = self.fresh();
                self.push(Inst::ListLen { dst: len, list });
                Operand::Reg(len)
            }
            Iterable::Str(_, len, _) => len,
            Iterable::Range(end) => end,
        };
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Lt,
            float: false,
            lhs: Operand::Reg(next),
            rhs: end,
            then: loop_body,
            otherwise: exit,
        });

        self.start(loop_body);
        if let Iterable::List(list) = iterable
            && flat
        {
            // each value is retained for the variable that takes it
            let kinds = self.element_kinds(iter);
            let leaves = if keyed { 0..1 } else { 0..width };
            let values = self.load_slots(list, Operand::Reg(next), width, leaves.clone(), &kinds);
            self.assign_flat(target, &values, &kinds[leaves])?;
            self.push(Inst::Binary {
                op: BinOp::Add,
                dst: next,
                lhs: Operand::Reg(next),
                rhs: Operand::Imm(1),
            });
            return self.loop_body(exit, header, held, body);
        }
        let local = match &target.kind {
            ExprKind::Name { id, .. } => self.locals.get(id).copied(),
            _ => return Err("a 'for' loop's variable must be a name".to_string()),
        };
        let value = match iterable {
            Iterable::List(list) => {
                // a counted element is retained for the variable, which releases its old value
                let dst = match elem {
                    Some(_) => self.fresh(),
                    None => self.dst(local),
                };
                self.push(Inst::ListGet {
                    dst,
                    list,
                    index: Operand::Reg(next),
                    offset: 0,
                });
                if elem.is_some() {
                    self.push(Inst::Retain {
                        src: Operand::Reg(dst),
                    });
                }
                Operand::Reg(dst)
            }
            Iterable::Str(..) => Operand::Reg(self.fresh()),
            Iterable::Range(_) => Operand::Reg(next),
        };
        let step = match iterable {
            Iterable::Str(text, _, true) => {
                let Operand::Reg(dst) = value else {
                    unreachable!("a byte is a register")
                };
                self.push(Inst::StrByte {
                    dst,
                    text,
                    index: Operand::Reg(next),
                    width: 1,
                });
                Operand::Imm(1)
            }
            Iterable::Str(text, _, false) => {
                // the character is a new reference, which the variable takes
                let Operand::Reg(dst) = value else {
                    unreachable!("a character is a register")
                };
                self.push(Inst::Call {
                    dsts: vec![dst],
                    callee: Callee::Runtime("stone.str_char"),
                    args: vec![text, Operand::Reg(next)],
                });
                self.str_len(value, None)
            }
            _ => Operand::Imm(1),
        };
        self.assign(target, value, elem)?;
        self.push(Inst::Binary {
            op: BinOp::Add,
            dst: next,
            lhs: Operand::Reg(next),
            rhs: step,
        });
        self.loop_body(exit, header, held, body)
    }

    /// Lowers the body of a `for` loop whose variable is assigned, then the loop's end, which
    /// releases the list or string it holds.
    fn loop_body(
        &mut self,
        exit: BlockId,
        header: BlockId,
        held: Option<(Operand, RcKind)>,
        body: &[Stmt],
    ) -> Result<(), String> {
        self.loops.push(Loop { exit, header, held });
        self.stmts(body)?;
        self.loops.pop();
        if self.current.is_some() {
            self.jump(header);
        }
        self.loop_depth -= 1;
        self.start(exit);
        if let Some((src, kind)) = held {
            self.push(Inst::Release { src, kind });
        }
        Ok(())
    }

    /// Returns whether `gui` may draw on a GPU, which `gui_sys.gpu()` tells: whenever the program
    /// could launch kernels, so not for macOS, with `--no-gpu`, or in a program that starts tasks,
    /// whose other threads could not call into the system's libraries on Linux.
    fn gui_gpu(&self) -> bool {
        self.context.gpu_launch != Launch::Never
    }

    /// Returns whether `test` is true, if it is `gui_sys.on_windows()`, `net_sys.on_windows()`,
    /// or `gpu_sys.on_windows()`, which are constants for the system the program is lowered for,
    /// or `gpu_sys.simulated()` or `gui_sys.gpu()`, constants for the build, or `not` of one.
    ///
    /// For example, `not gui_sys.on_windows()` is `Some(false)` for Windows.
    fn on_windows(&self, test: &Expr) -> Option<bool> {
        match &test.kind {
            ExprKind::Call { func, args, .. } if args.is_empty() => match &func.kind {
                ExprKind::Name { id, .. }
                    if matches!(
                        id.as_str(),
                        "gui_sys.on_windows" | "net_sys.on_windows" | "gpu_sys.on_windows"
                    ) =>
                {
                    Some(self.context.os == Os::Windows)
                }
                ExprKind::Name { id, .. } if id == "gpu_sys.simulated" => {
                    Some(self.context.gpu_launch == Launch::Simulated)
                }
                ExprKind::Name { id, .. } if id == "gui_sys.gpu" => Some(self.gui_gpu()),
                _ => None,
            },
            ExprKind::UnaryOp {
                op: UnaryOp::Not,
                operand,
            } => self.on_windows(operand).map(|taken| !taken),
            _ => None,
        }
    }

    /// Lowers a test, going to `then` if it is true and to `otherwise` if not, and ends the
    /// current block.
    ///
    /// Comparisons branch on the flags directly, and `and`, `or`, and `not` become branches, so
    /// `if a < b and c:` never materializes a bool.
    fn cond(&mut self, test: &Expr, then: BlockId, otherwise: BlockId) -> Result<(), String> {
        match &test.kind {
            // a single == or != of tuples, structs, or enum values branches as it compares, then
            // releases the temporaries it compared on either way out
            ExprKind::Compare {
                left,
                ops,
                comparators,
            } if ops.len() == 1
                && matches!(
                    ops[0],
                    crate::ast::CompOp::Equal | crate::ast::CompOp::NotEqual
                )
                && self
                    .type_of(&comparators[0])
                    .is_ok_and(|ty| is_compound(&ty)) =>
            {
                let ty = self.type_of(&comparators[0])?;
                let lhs = self.expr_flat(left)?;
                let rhs = self.expr_flat(&comparators[0])?;
                let (then, otherwise) = match ops[0] {
                    crate::ast::CompOp::NotEqual => (otherwise, then),
                    _ => (then, otherwise),
                };
                let values: Vec<Operand> = lhs.iter().chain(&rhs).copied().collect();
                let owned = self.owned_values(&values);
                if owned.is_empty() {
                    self.equal_branch(&ty, &lhs, &rhs, then, otherwise);
                    return Ok(());
                }
                for (value, _) in &owned {
                    if let Operand::Reg(reg) = value {
                        self.owned.remove(reg);
                    }
                }
                let (yes, no) = (self.new_block(), self.new_block());
                self.equal_branch(&ty, &lhs, &rhs, yes, no);
                for (block, target) in [(yes, then), (no, otherwise)] {
                    self.start(block);
                    for &(src, kind) in &owned {
                        self.push(Inst::Release { src, kind });
                    }
                    self.jump(target);
                }
            }

            // one character against another, or against a one-byte literal, compares bytes
            ExprKind::Compare {
                left,
                ops,
                comparators,
            } if ops.len() == 1
                && matches!(
                    ops[0],
                    crate::ast::CompOp::Equal | crate::ast::CompOp::NotEqual
                )
                && self.char_kind(left).is_some()
                && self.char_kind(&comparators[0]).is_some()
                && (self.char_kind(left) == Some(true)
                    || self.char_kind(&comparators[0]) == Some(true)) =>
            {
                let lhs = self.char_byte(left)?;
                let rhs = self.char_byte(&comparators[0])?;
                let cond = Cond::of(&ops[0]).ok_or("== is a comparison of two values")?;
                self.terminate(Terminator::CmpBranch {
                    cond,
                    float: false,
                    lhs,
                    rhs,
                    then,
                    otherwise,
                });
            }

            // strings are compared by a call, which compare handles with their references, and
            // tuples, structs, and enum values by several
            ExprKind::Compare {
                left,
                ops,
                comparators,
            } if !ops.iter().any(crate::ast::CompOp::is_membership)
                && comparators.iter().all(|c| {
                    self.type_of(c)
                        .is_ok_and(|ty| !matches!(ty, Type::Str | Type::Bytes) && !is_compound(&ty))
                }) =>
            {
                // a < b < c means a < b and b < c, with b evaluated once and c skipped once false
                let mut lhs = self.expr(left)?;
                for (i, (op, comparator)) in ops.iter().zip(comparators).enumerate() {
                    let rhs = self.expr(comparator)?;
                    let float = self.type_of(comparator)? == Type::Float;
                    let next = if i + 1 < ops.len() {
                        self.new_block()
                    } else {
                        then
                    };
                    let cond = Cond::of(op).ok_or("'in' is not a comparison of two values")?;
                    self.terminate(Terminator::CmpBranch {
                        cond,
                        float,
                        lhs,
                        rhs,
                        then: next,
                        otherwise,
                    });
                    if next != then {
                        self.start(next);
                    }
                    lhs = rhs;
                }
            }

            ExprKind::BoolOp { op, values } if !values.is_empty() => {
                let (last, rest) = values.split_last().expect("values is not empty");
                for value in rest {
                    let next = self.new_block();
                    match op {
                        BoolOp::And => self.cond(value, next, otherwise)?,
                        BoolOp::Or => self.cond(value, then, next)?,
                    }
                    self.start(next);
                }
                self.cond(last, then, otherwise)?;
            }

            ExprKind::UnaryOp {
                op: UnaryOp::Not,
                operand,
            } => self.cond(operand, otherwise, then)?,

            ExprKind::Constant { value, .. } if let Constant::Bool(b) = **value => {
                self.jump(if b { then } else { otherwise });
            }

            _ => {
                let cond = self.expr(test)?;
                self.terminate(Terminator::Branch {
                    cond,
                    then,
                    otherwise,
                });
            }
        }
        Ok(())
    }

    fn expr(&mut self, expr: &Expr) -> Result<Operand, String> {
        self.expr_into(expr, None)
    }

    /// Lowers `expr` and returns where its value is. With `into`, the value ends up in that vreg,
    /// and instructions that read all their inputs before writing write it directly.
    ///
    /// A counted value comes back borrowed, or as a temporary in [`Lowerer::owned`] that the
    /// caller must release or give away.
    fn expr_into(&mut self, expr: &Expr, into: Option<VReg>) -> Result<Operand, String> {
        let outer = std::mem::replace(&mut self.span, expr.span);
        let result = self.expr_into_unspanned(expr, into);
        self.span = outer;
        result
    }

    fn expr_into_unspanned(&mut self, expr: &Expr, into: Option<VReg>) -> Result<Operand, String> {
        if let Some(coercion) = self.coercion(expr) {
            self.allow_flat = false;
            let value = self.coerce(expr, coercion)?;
            return Ok(self.finish(value, into));
        }
        let allow_flat = std::mem::take(&mut self.allow_flat);
        if self.is_flat(expr) && !(allow_flat && self.is_flat_enum(expr)) {
            return Err(
                "a tuple or struct has several values, which `expr_flat` lowers".to_string(),
            );
        }
        let kind = self.counted(expr);
        if into.is_some() && kind.is_some() {
            // computed apart, so the destination's old value is still there to release
            let value = self.expr(expr)?;
            return Ok(self.finish(value, into));
        }
        match &expr.kind {
            ExprKind::Lambda { .. } => {
                Err("a lambda must be linked before it is lowered".to_string())
            }
            ExprKind::Closure { function, captures } => {
                self.closure(function, captures, expr.span, into)
            }
            ExprKind::Try { value } => {
                let values = self.try_values(value)?;
                Ok(self.finish(values[0], into))
            }
            ExprKind::JoinedStr { values } => self.joined(values, into, kind),
            // only a string's values have specs, so this is a string of one value
            ExprKind::FormattedValue { .. } => self.joined(std::slice::from_ref(expr), into, kind),
            ExprKind::Dict { keys, values } => {
                let (width, codes) = self.element_layout(expr);
                let kinds = self.element_kinds(expr);
                let key_ty = self.map_key(expr).ok_or("a map literal is a map")?;
                let map = self.fresh();
                self.push(Inst::Call {
                    dsts: vec![map],
                    callee: Callee::Runtime("stone.list_new_wide"),
                    args: vec![
                        Operand::Imm(0),
                        Operand::Imm(codes),
                        Operand::Imm(width as i64),
                    ],
                });
                // owned from the start, so a `?` in a later entry frees it and what it holds
                self.own(Operand::Reg(map), kind);
                // each key, then its value, left to right, and a later key wins
                for (key_expr, value) in keys.iter().zip(values) {
                    let key = self.expr(key_expr)?;
                    let values = self.expr_flat(value)?;
                    for (&value, &kind) in values.iter().zip(&kinds[1..]) {
                        self.take(value, kind);
                    }
                    self.map_put(Operand::Reg(map), key, &key_ty, &values, &kinds);
                    self.release_temp(key);
                }
                Ok(Operand::Reg(map))
            }
            ExprKind::Set { elts } => {
                let key_ty = self.map_key(expr).ok_or("a set literal is a set")?;
                let set = self.new_set(&key_ty);
                // owned from the start, so a `?` in a later element frees it and what it holds
                self.own(set, kind);
                for elt in elts {
                    let value = self.expr(elt)?;
                    self.map_put(set, value, &key_ty, &[], &[RcKind::of(&key_ty)]);
                    self.release_temp(value);
                }
                Ok(set)
            }
            ExprKind::Constant { value, .. } => {
                let value = match &**value {
                    Constant::Int(n) => Operand::Imm(*n),
                    Constant::Float(x) => Operand::Imm(x.to_bits() as i64),
                    Constant::Bool(b) => Operand::Imm(*b as i64),
                    Constant::Str(s) => {
                        // literals are never freed, so they are borrowed
                        let dst = self.fresh();
                        self.push(Inst::StrAddr {
                            dst,
                            text: s.clone(),
                        });
                        Operand::Reg(dst)
                    }
                    Constant::Bytes(bytes) => {
                        let dst = self.fresh();
                        self.push(Inst::BytesAddr {
                            dst,
                            bytes: bytes.clone(),
                        });
                        Operand::Reg(dst)
                    }
                    other => return Err(format!("unsupported constant value {:?}", other)),
                };
                Ok(self.finish(value, into))
            }

            ExprKind::Name { id, .. } => {
                if let Some(function) = self.context.function_values.get(&expr.span) {
                    let copy = self.callee_label(function, expr.span);
                    return self.function_value(function, &copy, expr.span, into);
                }
                // a parameter this copy binds holds its function
                if let Some(bound) = self.constants.get(id).cloned() {
                    if let Some(values) = self.bound_captures.get(id).cloned()
                        && !bound.captures.is_empty()
                    {
                        let (base, label, types) = (&bound.base, &bound.label, bound.captures);
                        return self.closure_of((base, label), expr.span, types, values, &[], into);
                    }
                    return self.function_value(&bound.base, &bound.label, expr.span, into);
                }
                if let Some(&local) = self.locals.get(id) {
                    return Ok(self.finish(Operand::Reg(local), into));
                }
                if let Some(value) = self.constant_read(id) {
                    let mut leaves = vec![];
                    self.constant_leaves(value, &mut leaves);
                    let [leaf] = leaves[..] else {
                        return Err(format!("the constant '{id}' is a tuple"));
                    };
                    return Ok(self.finish(leaf, into));
                }
                if let Some(value) = module_constant(id) {
                    return Ok(self.finish(Operand::Imm(value.to_bits() as i64), into));
                }
                if let Some(&literal) = self.context.constant_globals.get(id) {
                    return Ok(self.finish(Operand::Imm(literal), into));
                }
                if self.context.global_set.contains(id) {
                    let dst = self.dst(into);
                    // top-level code is checked to assign before reading, but a function can run
                    // before a global it reads is assigned
                    self.push(Inst::LoadGlobal {
                        dst,
                        name: id.clone(),
                        checked: self.name.is_some(),
                    });
                    return Ok(Operand::Reg(dst));
                }
                Ok(self.finish(Operand::Imm(0), into))
            }

            ExprKind::BinOp { .. } | ExprKind::UnaryOp { .. } if self.is_elementwise(expr) => {
                self.elementwise(expr, kind)
            }

            ExprKind::BinOp { .. } if self.is_string_sum(expr) => self.string_sum(expr, into),

            ExprKind::BinOp { op, left, right } => {
                let ty = self.type_of(expr)?;
                let lhs = self.expr(left)?;
                let rhs = self.expr(right)?;
                Ok(self.binary(*op, &ty, lhs, rhs, into))
            }

            ExprKind::UnaryOp { op, operand } => {
                if *op == UnaryOp::UnaryAdd {
                    let value = self.expr(operand)?;
                    return Ok(self.finish(value, into));
                }
                let float = self.type_of(operand)? == Type::Float;
                if *op == UnaryOp::UnarySub {
                    if let Some(n) = constant_int(expr) {
                        return Ok(self.finish(Operand::Imm(n), into));
                    }
                    if let ExprKind::Constant { value, .. } = &operand.kind
                        && let Constant::Float(x) = **value
                    {
                        // the same bits flipping the sign bit gives
                        return Ok(self.finish(Operand::Imm((-x).to_bits() as i64), into));
                    }
                }
                let src = self.expr(operand)?;
                let dst = self.dst(into);
                self.push(match op {
                    UnaryOp::Not => Inst::Not { dst, src },
                    // every bit flipped
                    UnaryOp::Invert => Inst::Binary {
                        op: BinOp::Xor,
                        dst,
                        lhs: src,
                        rhs: Operand::Imm(-1),
                    },
                    _ if float => Inst::FloatNeg { dst, src },
                    _ => Inst::Neg { dst, src },
                });
                Ok(Operand::Reg(dst))
            }

            ExprKind::BoolOp { values, .. } if values.is_empty() => {
                Ok(self.finish(Operand::Imm(0), into))
            }

            ExprKind::BoolOp { op, values } => {
                // a fresh vreg, since a later value may read the variable being assigned
                let result = self.fresh();
                let end = self.new_block();
                for (i, value) in values.iter().enumerate() {
                    self.expr_into(value, Some(result))?;
                    if i + 1 < values.len() {
                        let next = self.new_block();
                        let (then, otherwise) = match op {
                            BoolOp::And => (next, end),
                            BoolOp::Or => (end, next),
                        };
                        self.terminate(Terminator::Branch {
                            cond: Operand::Reg(result),
                            then,
                            otherwise,
                        });
                        self.start(next);
                    }
                }
                self.start(end);
                Ok(self.finish(Operand::Reg(result), into))
            }

            ExprKind::Compare {
                left,
                ops,
                comparators,
            } => self.compare(left, ops, comparators, into),

            ExprKind::Call {
                func,
                args,
                keywords,
            } => {
                if let Some(conversion) = self.context.conversions.get(&expr.span) {
                    return Ok(self.conversion(expr, conversion, &args[0], into, kind)?[0]);
                }
                if self.context.indirect_calls.contains(&expr.span) {
                    let kinds = self.leaf_kinds(expr)?;
                    return Ok(self.value_call(func, expr.span, args, into, &kinds)?[0]);
                }
                if let ExprKind::Attribute { value, .. } = &func.kind
                    && let Some(method) = self.context.methods.get(&expr.span)
                {
                    return Ok(self.struct_call(expr, method, value, args, into)?[0]);
                }
                if let ExprKind::Attribute { value, attr, .. } = &func.kind {
                    if let ExprKind::Name { id, .. } = &value.kind
                        && self.context.enums.contains_key(id)
                        && may_name_enum(value)
                    {
                        let ty = self.type_of(expr)?;
                        let tag = self.tag_of(id, attr)?;
                        return self.variant(&ty, tag, args, keywords, into);
                    }
                    // the prelude's function moves the list in and gives it back sorted, as a
                    // method changing `self` does
                    if attr == "sort_by_key" {
                        self.changing_call(
                            ("prelude.sort_by_key", expr.span),
                            value,
                            args,
                            None,
                            &[],
                        )?;
                        return Ok(self.finish(Operand::Imm(0), into));
                    }
                    return self.method(value, attr, args, into, kind);
                }
                let ExprKind::Name { id, .. } = &func.kind else {
                    return Err("only a function or a function value can be called".to_string());
                };
                self.call(id, expr.span, args, into, kind)
            }

            ExprKind::Attribute { value, attr, .. } => match &value.kind {
                ExprKind::Name { id, .. }
                    if self.context.enums.contains_key(id) && may_name_enum(value) =>
                {
                    let ty = self.type_of(expr)?;
                    let tag = self.tag_of(id, attr)?;
                    self.variant(&ty, tag, &[], &[], into)
                }
                // one value, since the field is not a tuple or struct itself
                _ => {
                    let field = self.struct_field(value, attr)?;
                    Ok(self.finish(field[0], into))
                }
            },

            ExprKind::Subscript { value, slice, .. } if self.is_flat(value) => {
                // one value, since the field is not a tuple itself
                let field = self.tuple_field(value, slice)?;
                Ok(self.finish(field[0], into))
            }

            ExprKind::Subscript { value, slice, .. } if self.map_key(value).is_some() => {
                let values = self.map_values(expr, 0..1)?;
                Ok(self.finish(values[0], into))
            }

            ExprKind::Subscript { value, slice, .. } => {
                let indexed = self.type_of(value)?;
                let string = indexed == Type::Str;
                if let ExprKind::Slice { lower, upper, step } = &slice.kind {
                    let label = match indexed {
                        Type::Str => "stone.str_slice_of",
                        Type::Bytes => "stone.bytes_slice_of",
                        _ => "stone.list_slice",
                    };
                    return self.slice(value, [lower, upper, step], label, into, kind);
                }
                if indexed == Type::Bytes {
                    return self.bytes_index(value, slice, into);
                }
                if string {
                    return self.string_index(value, slice, into, kind);
                }
                let list = self.list_operand(value, &[slice])?;
                let index = self.expr(slice)?;
                let dst = self.dst(into);
                self.push(Inst::ListLoad { dst, list, index });
                // a later call could replace the element in the list, so it gets a reference
                if kind.is_some() {
                    self.push(Inst::Retain {
                        src: Operand::Reg(dst),
                    });
                    self.own(Operand::Reg(dst), kind);
                }
                self.release_temp(list);
                Ok(Operand::Reg(dst))
            }

            ExprKind::List { elts, .. } => {
                let (width, kinds) = self.element_layout(expr);
                let leaf_kinds = self.element_kinds(expr);
                let mut values = Vec::new();
                for elt in elts {
                    values.extend(self.expr_flat(elt)?);
                }
                for (i, value) in values.iter().enumerate() {
                    self.take(*value, leaf_kinds[i % width]);
                }
                let list = self.fresh();
                // a list of tuples records how wide its elements are
                let (label, mut args) = match width {
                    1 => ("stone.list_new", vec![]),
                    _ => ("stone.list_new_wide", vec![Operand::Imm(width as i64)]),
                };
                args.insert(0, Operand::Imm(kinds));
                args.insert(0, Operand::Imm(values.len() as i64));
                self.push(Inst::Call {
                    dsts: vec![list],
                    callee: Callee::Runtime(label),
                    args,
                });
                for (index, value) in values.into_iter().enumerate() {
                    self.push(Inst::ListInit {
                        list: Operand::Reg(list),
                        index,
                        value,
                    });
                }
                self.own(Operand::Reg(list), kind);
                Ok(Operand::Reg(list))
            }

            ExprKind::Tuple { .. } => Err("a tuple has several values".to_string()),
            ExprKind::Slice { .. } => Err("a slice can only appear in brackets".to_string()),
        }
    }

    /// Lowers arithmetic on lists to one loop over their elements, with no list for any
    /// intermediate result and no index checks, as the interpreter's `elementwise` defines it:
    /// every operand that is not itself arithmetic on lists is evaluated once, left to right, then
    /// the lists' lengths are checked, then the whole expression is computed for each element in
    /// turn.
    ///
    /// The result goes in a new list, unless an operand is a variable in [`Lowerer::movable`] with
    /// the result's element type, which moves into `stone.list_reuse`: when nothing else refers
    /// to its list, the loop writes the result over it, so `a = a * 2 + b` allocates nothing.
    fn elementwise(&mut self, expr: &Expr, kind: Option<RcKind>) -> Result<Operand, String> {
        // taken first, so that no call among the operands moves what the loop reads
        let movable = std::mem::take(&mut self.movable);
        let tree = self.fused(expr)?;
        let float = matches!(self.type_of(expr)?, Type::List(elem) if *elem == Type::Float);
        self.elementwise_tree(&tree, float, &movable, kind)
    }

    /// Computes `tree`, from [`Lowerer::fused`], for each element, as [`Lowerer::elementwise`]
    /// describes, into a list of floats if `float` and of ints otherwise. The result may reuse
    /// the list of a variable in `movable`.
    fn elementwise_tree(
        &mut self,
        tree: &Fused,
        float: bool,
        movable: &[String],
        kind: Option<RcKind>,
    ) -> Result<Operand, String> {
        let mut lists = Vec::new();
        tree.lists(&mut lists);
        // a list used twice, as in `a * a`, is checked and read once
        let mut seen = HashSet::new();
        lists.retain(|leaf| seen.insert(leaf.value));
        let first = lists
            .first()
            .ok_or("arithmetic on lists has no list")?
            .value;
        let len = self.fresh();
        self.push(Inst::ListLen {
            dst: len,
            list: first,
        });
        for leaf in &lists[1..] {
            let other = self.fresh();
            self.push(Inst::ListLen {
                dst: other,
                list: leaf.value,
            });
            self.fail_unless_with(
                Cond::Eq,
                Operand::Reg(len),
                Operand::Reg(other),
                LENGTHS_DIFFER,
                vec![Operand::Reg(len), Operand::Reg(other)],
            );
        }
        let reused = lists.iter().find(|leaf| {
            leaf.float == float
                && leaf
                    .name
                    .as_ref()
                    .is_some_and(|name| movable.contains(name))
        });
        let result = self.fresh();
        let call = match reused {
            Some(leaf) if self.mark_moved(leaf.name.as_deref().unwrap_or_default()) => Inst::Call {
                dsts: vec![result],
                callee: Callee::Runtime("stone.list_reuse"),
                args: vec![leaf.value, Operand::Reg(len)],
            },
            _ => Inst::Call {
                dsts: vec![result],
                callee: Callee::Runtime("stone.list_new"),
                args: vec![Operand::Reg(len), Operand::Imm(0)],
            },
        };
        self.push(call);
        let temporaries: Vec<Operand> = lists.iter().map(|leaf| leaf.value).collect();
        // where control goes when a GPU computed the elements, which is where the loop ends
        let mut launched = None;
        // a GPU has no register limit to keep under, and multiplies ints at every level
        if tree.packable(float) {
            // each read of a global is a value of its own, but a variable cannot change within
            // an expression, so a kernel takes each variable's list once
            let mut first = HashMap::new();
            let lists = lists
                .iter()
                .map(|leaf| match &leaf.name {
                    Some(name) => (leaf.value, *first.entry(name).or_insert(leaf.value)),
                    None => (leaf.value, leaf.value),
                })
                .collect();
            let kernel = tree.kernel(&lists);
            // the variable holding each list the kernel takes, for a region's slots
            let names: HashMap<Operand, String> = first
                .iter()
                .map(|(name, &value)| (value, (*name).clone()))
                .collect();
            let record = self.context.device_kernels.borrow().len();
            self.context.device_kernels.borrow_mut().push(DeviceKernel {
                span: self.span,
                float,
                kernel: kernel.clone(),
            });
            if self.context.gpu_launch.launches() {
                launched = Some(self.launch(record, &kernel, &names, result, len));
            }
        }

        // pairs of elements first, when the operations allow, then one at a time from where that
        // stopped
        let mut start = Operand::Imm(0);
        if tree.packable(float) && tree.size() <= MAX_PACKED_SIZE {
            let mut data = HashMap::new();
            for leaf in &lists {
                let dst = self.fresh();
                self.push(Inst::ListData {
                    dst,
                    list: leaf.value,
                });
                data.insert(leaf.value, Operand::Reg(dst));
            }
            let out = self.fresh();
            self.push(Inst::ListData {
                dst: out,
                list: Operand::Reg(result),
            });
            let done = self.fresh();
            self.push(Inst::Packed {
                done,
                float,
                kernel: tree.kernel(&data),
                out: Operand::Reg(out),
                len: Operand::Reg(len),
            });
            start = Operand::Reg(done);
        }
        let index = self.fresh();
        self.push(Inst::Copy {
            dst: index,
            src: start,
        });
        let (header, body) = (self.new_block(), self.new_block());
        let exit = launched.unwrap_or_else(|| self.new_block());
        self.loop_depth += 1;
        self.start(header);
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Lt,
            float: false,
            lhs: Operand::Reg(index),
            rhs: Operand::Reg(len),
            then: body,
            otherwise: exit,
        });
        self.start(body);
        let value = self.element(tree, Operand::Reg(index), &mut HashMap::new());
        self.push(Inst::ListSet {
            list: Operand::Reg(result),
            index: Operand::Reg(index),
            value,
            offset: 0,
        });
        self.push(Inst::Binary {
            op: BinOp::Add,
            dst: index,
            lhs: Operand::Reg(index),
            rhs: Operand::Imm(1),
        });
        self.jump(header);
        self.loop_depth -= 1;
        self.start(exit);
        for value in temporaries {
            self.release_temp(value);
        }
        self.own(Operand::Reg(result), kind);
        Ok(Operand::Reg(result))
    }

    /// Tries kernel number `record`, which computes `kernel` for `len` elements into the list
    /// `result`, on a GPU: calls `gpu_plan.launch` (stone code, which drives the GPU through
    /// `gpu_cuda` on Linux and Windows) with the kernel's number, a list of its
    /// arguments (the result's and the lists' element addresses and the length and numbers, in
    /// the order the kernel takes them), and its residency in a region, then branches. Control
    /// continues in a new block, where the processor computes the elements, if the call gives 0,
    /// goes to the block it returns, which the caller makes the end of that computation, if it
    /// gives 1, and fails at the arithmetic if it gives a refusal. Outside a region, a list
    /// shorter than the shortest the planner found worth a launch (`gpu_min_len`) goes to the
    /// processor without the call.
    fn launch(
        &mut self,
        record: usize,
        kernel: &Kernel,
        names: &HashMap<Operand, String>,
        result: VReg,
        len: VReg,
    ) -> BlockId {
        let processor = self.new_block();
        // in a region a list may be newer on the device, so only the runtime may decide
        if self.region.is_none() {
            let (shortest, tried) = (self.fresh(), self.new_block());
            self.push(Inst::GpuMinLen {
                dst: shortest,
                record: record as u32,
            });
            self.terminate(Terminator::CmpBranch {
                cond: Cond::Lt,
                float: false,
                lhs: Operand::Reg(len),
                rhs: Operand::Reg(shortest),
                then: processor,
                otherwise: tried,
            });
            self.start(tried);
        }
        let out = self.fresh();
        self.push(Inst::ListData {
            dst: out,
            list: Operand::Reg(result),
        });
        let mut params = vec![Operand::Reg(out), Operand::Reg(len)];
        for argument in arguments(kernel) {
            match argument {
                Argument::List(list) => {
                    let data = self.fresh();
                    self.push(Inst::ListData { dst: data, list });
                    params.push(Operand::Reg(data));
                }
                Argument::Number(number) => params.push(number),
            }
        }
        let list = self.fresh();
        self.push(Inst::Call {
            dsts: vec![list],
            callee: Callee::Runtime("stone.list_new"),
            args: vec![Operand::Imm(params.len() as i64), Operand::Imm(0)],
        });
        for (index, value) in params.into_iter().enumerate() {
            self.push(Inst::ListSet {
                list: Operand::Reg(list),
                index: Operand::Imm(index as i64),
                value,
                offset: 0,
            });
        }
        let lists: Vec<Option<String>> = arguments(kernel)
            .into_iter()
            .filter_map(|argument| match argument {
                Argument::List(list) => Some(names.get(&list).cloned()),
                Argument::Number(_) => None,
            })
            .collect();
        let residency = self.residency(&lists);
        let ran = self.fresh();
        // the planner and the driver are stone code, linked into every build with GPUs
        let callee = Callee::Helper(function_label(&format!(
            "{}.launch",
            crate::stdlib::gpu::PLAN_MODULE
        )));
        self.push(Inst::Call {
            dsts: vec![ran],
            callee,
            args: vec![
                Operand::Imm(record as i64),
                Operand::Reg(list),
                Operand::Imm(residency),
            ],
        });
        self.push(Inst::Release {
            src: Operand::Reg(list),
            kind: RcKind::List,
        });
        let (refused, answered) = (self.new_block(), self.new_block());
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Lt,
            float: false,
            lhs: Operand::Reg(ran),
            rhs: Operand::Imm(0),
            then: refused,
            otherwise: answered,
        });
        self.start(refused);
        self.refuse(ran);
        self.start(answered);
        let done = self.new_block();
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Ne,
            float: false,
            lhs: Operand::Reg(ran),
            rhs: Operand::Imm(0),
            then: done,
            otherwise: processor,
        });
        self.start(processor);
        done
    }

    /// Stops the program with the error of a launch that `gpu_plan.launch` refused under
    /// `STONE_GPU=require`, which it gives in `ran` as minus its kind plus 16 times its detail.
    ///
    /// For example, -36 979 is kind 3 with detail 2 313, which is `8 * 256 + 9`: no code for
    /// compute capability 8.9.
    fn refuse(&mut self, ran: VReg) {
        let code = self.fresh();
        self.push(Inst::Binary {
            op: BinOp::Sub,
            dst: code,
            lhs: Operand::Imm(0),
            rhs: Operand::Reg(ran),
        });
        let (kind, detail) = (self.fresh(), self.fresh());
        self.push(Inst::Binary {
            op: BinOp::And,
            dst: kind,
            lhs: Operand::Reg(code),
            rhs: Operand::Imm(15),
        });
        self.push(Inst::Binary {
            op: BinOp::Shr,
            dst: detail,
            lhs: Operand::Reg(code),
            rhs: Operand::Imm(4),
        });
        use crate::codegen::gpu;
        // every system reaches the GPU through CUDA's driver library, whose errors are CUDA's
        let kinds = [
            (
                1,
                match self.context.os == Os::Windows {
                    true => gpu::NO_DRIVER,
                    false => gpu::NO_LINUX_DRIVER,
                },
            ),
            (2, gpu::NO_DEVICE),
            (3, gpu::NO_CODE),
            (4, gpu::CUDA_ERROR),
            (5, gpu::TOO_MANY_VALUES),
        ];
        for (number, message) in kinds {
            let (fail, next) = (self.new_block(), self.new_block());
            self.terminate(Terminator::CmpBranch {
                cond: Cond::Eq,
                float: false,
                lhs: Operand::Reg(kind),
                rhs: Operand::Imm(number),
                then: fail,
                otherwise: next,
            });
            self.start(fail);
            let values = match number {
                3 => {
                    let (major, minor) = (self.fresh(), self.fresh());
                    self.push(Inst::Binary {
                        op: BinOp::Shr,
                        dst: major,
                        lhs: Operand::Reg(detail),
                        rhs: Operand::Imm(8),
                    });
                    self.push(Inst::Binary {
                        op: BinOp::And,
                        dst: minor,
                        lhs: Operand::Reg(detail),
                        rhs: Operand::Imm(255),
                    });
                    vec![Operand::Reg(major), Operand::Reg(minor)]
                }
                4 => vec![Operand::Reg(detail)],
                _ => vec![],
            };
            self.terminate(Terminator::Fail(message.to_string(), values));
            self.start(next);
        }
        self.terminate(Terminator::Fail(gpu::PROBE_FAILED.to_string(), vec![]));
    }

    /// Computes `lhs op rhs` on two numbers or, for `+`, two strings, both of type `ty`, into
    /// `into` if given, and releases either operand that is a temporary. A string result is a
    /// temporary.
    ///
    /// For example, adding two ints is `v2 = add v0, v1`, and two strings call
    /// `stone.str_concat`.
    fn binary(
        &mut self,
        op: Operator,
        ty: &Type,
        lhs: Operand,
        rhs: Operand,
        into: Option<VReg>,
    ) -> Operand {
        let dst = self.dst(into);
        let op = bin_op(op);
        if matches!(op, BinOp::Shl | BinOp::Shr) {
            self.shift(op, dst, lhs, rhs);
            return Operand::Reg(dst);
        }
        self.push(match ty {
            // only `+` applies to strings and bytes
            Type::Str | Type::Bytes => Inst::Call {
                dsts: vec![dst],
                callee: Callee::Runtime("stone.str_concat"),
                args: vec![lhs, rhs],
            },
            Type::Float => Inst::FloatBinary { op, dst, lhs, rhs },
            _ => Inst::Binary { op, dst, lhs, rhs },
        });
        self.release_temp(lhs);
        self.release_temp(rhs);
        self.own(Operand::Reg(dst), RcKind::of(ty));
        Operand::Reg(dst)
    }

    /// Shifts the int `lhs` by `rhs` into `dst`, as `<<` or `>>` (`op` is `BinOp::Shl` or
    /// `BinOp::Shr`), failing with [`SHIFT_RANGE`] unless the count is from 0 to 63 and, for
    /// `<<`, with [`SHIFT_OVERFLOW`] unless shifting the result back gives `lhs`, so the exact
    /// result fits.
    ///
    /// For example, `x << n` lowers to checks of `n` against 0 and 63, then
    /// `v3 = shl v0, v1`, `v4 = shr v3, v1`, a check that `v4` is `v0`, and `v2 = copy v3`; a
    /// constant count in range needs no check of its own.
    fn shift(&mut self, op: BinOp, dst: VReg, lhs: Operand, rhs: Operand) {
        if !matches!(rhs, Operand::Imm(n) if (0..=MAX_SHIFT).contains(&n)) {
            let count = vec![rhs];
            self.fail_unless_with(Cond::Ge, rhs, Operand::Imm(0), SHIFT_RANGE, count.clone());
            self.fail_unless_with(Cond::Le, rhs, Operand::Imm(MAX_SHIFT), SHIFT_RANGE, count);
        }
        if op == BinOp::Shr {
            self.push(Inst::Binary { op, dst, lhs, rhs });
            return;
        }
        // into a vreg of its own, since `dst` may be either operand
        let shifted = self.fresh();
        self.push(Inst::Binary {
            op,
            dst: shifted,
            lhs,
            rhs,
        });
        let back = self.fresh();
        self.push(Inst::Binary {
            op: BinOp::Shr,
            dst: back,
            lhs: Operand::Reg(shifted),
            rhs,
        });
        self.fail_unless(Cond::Eq, Operand::Reg(back), lhs, SHIFT_OVERFLOW);
        self.push(Inst::Copy {
            dst,
            src: Operand::Reg(shifted),
        });
    }

    /// Returns whether `expr` adds strings or bytes, which [`Lowerer::string_sum`] lowers.
    fn is_string_sum(&self, expr: &Expr) -> bool {
        matches!(
            expr.kind,
            ExprKind::BinOp {
                op: Operator::Add,
                ..
            }
        ) && self
            .type_of(expr)
            .is_ok_and(|ty| matches!(ty, Type::Str | Type::Bytes))
    }

    /// Lowers a chain of `+` on strings or bytes, such as `s + a + b`, evaluating every operand
    /// left to right and then adding each to the sum so far in turn.
    ///
    /// The sum grows in place through `stone.str_append`, which takes the sum's reference and
    /// writes onto it when nothing else refers to it, whenever this code owns the sum: after the
    /// first addition, from the start if the leftmost operand is a temporary, and from the start
    /// too if it is a variable in [`Lowerer::movable`], which moves into the sum. So `s += t`, at
    /// a variable's assignment as in a loop, and `s = s + a + b` copy only what they add, while
    /// `t = s + a` with `s` read later copies `s` once, through `stone.str_concat`.
    fn string_sum(&mut self, expr: &Expr, into: Option<VReg>) -> Result<Operand, String> {
        let ty = self.type_of(expr)?;
        let mut pieces = Vec::new();
        let mut first = expr;
        while let ExprKind::BinOp {
            op: Operator::Add,
            left,
            right,
        } = &first.kind
        {
            pieces.push(&**right);
            first = left;
        }
        pieces.reverse();
        // taken first, so that no call among the operands moves the variable the sum starts from
        let movable = std::mem::take(&mut self.movable);
        let mut sum = self.expr(first)?;
        if let [piece] = pieces[..]
            && ty == Type::Bytes
            && let ExprKind::Subscript { value, slice, .. } = &piece.kind
            && let ExprKind::Slice { lower, upper, step } = &slice.kind
            && step
                .as_deref()
                .is_none_or(|step| constant_int(step) == Some(1))
        {
            return self.append_slice(sum, first, &movable, value, [lower, upper], into);
        }
        // a piece `byte(e)` is its checked value alone, which `stone.bytes_push` appends
        let mut values = Vec::with_capacity(pieces.len());
        let mut pushed = Vec::with_capacity(pieces.len());
        for piece in &pieces {
            match self.byte_piece(piece) {
                Some(arg) => {
                    let outer = std::mem::replace(&mut self.span, piece.span);
                    let value = self.expr(arg);
                    let value = value.inspect(|&value| self.check_byte(value));
                    self.span = outer;
                    values.push(value?);
                    pushed.push(true);
                }
                None => {
                    values.push(self.expr(piece)?);
                    pushed.push(false);
                }
            }
        }
        let mut owned = match sum {
            Operand::Reg(reg) => self.owned.remove(&reg).is_some(),
            Operand::Imm(_) => false,
        };
        if !owned
            && let ExprKind::Name { id, .. } = &first.kind
            && movable.contains(id)
            && self.is_counted_variable(id)
        {
            owned = self.mark_moved(id);
        }
        let last = values.len() - 1;
        for (i, (value, pushed)) in values.into_iter().zip(pushed).enumerate() {
            let dst = if i == last {
                self.dst(into)
            } else {
                self.fresh()
            };
            if pushed {
                // the routine takes the sum's reference, so one this code does not own is
                // retained first, and the routine copies it
                if !owned {
                    self.push(Inst::Retain { src: sum });
                }
                self.push(Inst::Call {
                    dsts: vec![dst],
                    callee: Callee::Runtime("stone.bytes_push"),
                    args: vec![sum, value],
                });
                sum = Operand::Reg(dst);
                owned = true;
                continue;
            }
            let routine = if owned {
                "stone.str_append"
            } else {
                "stone.str_concat"
            };
            self.push(Inst::Call {
                dsts: vec![dst],
                callee: Callee::Runtime(routine),
                args: vec![sum, value],
            });
            self.release_temp(value);
            sum = Operand::Reg(dst);
            owned = true;
        }
        self.own(sum, RcKind::of(&ty));
        Ok(sum)
    }

    /// Returns the argument of `piece` when it is a call of the builtin `byte`, such as `e` in
    /// `out + byte(e)`, which [`Lowerer::string_sum`] appends with `stone.bytes_push` rather than
    /// making a one-byte value first.
    fn byte_piece<'e>(&self, piece: &'e Expr) -> Option<&'e Expr> {
        let ExprKind::Call {
            func,
            args,
            keywords,
        } = &piece.kind
        else {
            return None;
        };
        let ExprKind::Name { id, .. } = &func.kind else {
            return None;
        };
        let builtin = id == "byte"
            && keywords.is_empty()
            && !self.context.conversions.contains_key(&piece.span)
            && !self.context.indirect_calls.contains(&piece.span);
        match &args[..] {
            [arg] if builtin => Some(arg),
            _ => None,
        }
    }

    /// Fails with `stdlib::BYTE_RANGE` at the current span unless `value` is from 0 to 255, as
    /// `byte` checks its argument.
    fn check_byte(&mut self, value: Operand) {
        let values = vec![value];
        self.fail_unless_with(Cond::Ge, value, Operand::Imm(0), BYTE_RANGE, values.clone());
        self.fail_unless_with(Cond::Le, value, Operand::Imm(255), BYTE_RANGE, values);
    }

    /// Lowers `first + source[lower:upper]` on bytes, whose `first` is already `sum`, through
    /// `stone.bytes_append_slice`, which copies the bytes the slice picks onto the sum without
    /// making the slice, in place when nothing else refers to the sum. So `out += src[a:b]`
    /// allocates nothing once `out` has room. A sum this code does not own is retained first,
    /// so the routine copies it, as `stone.str_concat` would.
    fn append_slice(
        &mut self,
        sum: Operand,
        first: &Expr,
        movable: &[String],
        source: &Expr,
        bounds: [&Option<Box<Expr>>; 2],
        into: Option<VReg>,
    ) -> Result<Operand, String> {
        let present: Vec<&Expr> = bounds.iter().filter_map(|b| b.as_deref()).collect();
        let source = self.list_operand(source, &present)?;
        let mut args = vec![sum, source];
        // bit 2 says the step is missing, so it is 1
        let mut omitted = 4;
        for (bit, bound) in bounds.into_iter().enumerate() {
            match bound {
                Some(bound) => args.push(self.expr(bound)?),
                None => {
                    args.push(Operand::Imm(0));
                    omitted |= 1 << bit;
                }
            }
        }
        args.push(Operand::Imm(omitted));
        let mut owned = match sum {
            Operand::Reg(reg) => self.owned.remove(&reg).is_some(),
            Operand::Imm(_) => false,
        };
        if !owned
            && let ExprKind::Name { id, .. } = &first.kind
            && movable.contains(id)
            && self.is_counted_variable(id)
        {
            owned = self.mark_moved(id);
        }
        if !owned {
            self.push(Inst::Retain { src: sum });
        }
        let dst = self.dst(into);
        self.push(Inst::Call {
            dsts: vec![dst],
            callee: Callee::Runtime("stone.bytes_append_slice"),
            args,
        });
        self.release_temp(source);
        let sum = Operand::Reg(dst);
        self.own(sum, Some(RcKind::Str));
        Ok(sum)
    }

    /// Evaluates the operands of the arithmetic on lists `expr`, left to right, into a tree that
    /// [`Lowerer::element`] computes one element of. An operand that is a number, including
    /// arithmetic on numbers such as `2 + 3` in `a * (2 + 3)`, is computed here, once.
    fn fused(&mut self, expr: &Expr) -> Result<Fused, String> {
        let ty = self.type_of(expr)?;
        if let Type::List(elem) = &ty {
            let float = **elem == Type::Float;
            match &expr.kind {
                ExprKind::BinOp { op, left, right } => {
                    let lhs = self.fused(left)?;
                    let rhs = self.fused(right)?;
                    return Ok(Fused::Binary {
                        op: bin_op(*op),
                        float,
                        lhs: Box::new(lhs),
                        rhs: Box::new(rhs),
                    });
                }
                ExprKind::UnaryOp {
                    op: UnaryOp::UnaryAdd,
                    operand,
                } => return self.fused(operand),
                ExprKind::UnaryOp {
                    op: UnaryOp::UnarySub,
                    operand,
                } => {
                    let operand = self.fused(operand)?;
                    return Ok(Fused::Neg {
                        float,
                        operand: Box::new(operand),
                    });
                }
                // `~x` is `x ^ -1`, element by element
                ExprKind::UnaryOp {
                    op: UnaryOp::Invert,
                    operand,
                } => {
                    let operand = self.fused(operand)?;
                    return Ok(Fused::Binary {
                        op: BinOp::Xor,
                        float,
                        lhs: Box::new(operand),
                        rhs: Box::new(Fused::Number(Operand::Imm(-1))),
                    });
                }
                _ => {}
            }
        }
        let value = self.expr(expr)?;
        Ok(match ty {
            Type::List(elem) => Fused::List(FusedList {
                value,
                float: *elem == Type::Float,
                name: match &expr.kind {
                    ExprKind::Name { id, .. } => Some(id.clone()),
                    _ => None,
                },
            }),
            _ => Fused::Number(value),
        })
    }

    /// Computes the element at `index` of `tree`, from [`Lowerer::fused`], whose lists all have
    /// more than `index` elements, with the same instructions as arithmetic on single numbers.
    /// `loaded` holds the element already read from each list.
    fn element(
        &mut self,
        tree: &Fused,
        index: Operand,
        loaded: &mut HashMap<Operand, Operand>,
    ) -> Operand {
        match tree {
            Fused::Number(value) => *value,
            Fused::List(leaf) => {
                if let Some(&element) = loaded.get(&leaf.value) {
                    return element;
                }
                let dst = self.fresh();
                self.push(Inst::ListGet {
                    dst,
                    list: leaf.value,
                    index,
                    offset: 0,
                });
                loaded.insert(leaf.value, Operand::Reg(dst));
                Operand::Reg(dst)
            }
            Fused::Binary {
                op,
                float,
                lhs,
                rhs,
            } => {
                let lhs = self.element(lhs, index, loaded);
                let rhs = self.element(rhs, index, loaded);
                let dst = self.fresh();
                if matches!(op, BinOp::Shl | BinOp::Shr) {
                    self.shift(*op, dst, lhs, rhs);
                    return Operand::Reg(dst);
                }
                self.push(match float {
                    true => Inst::FloatBinary {
                        op: *op,
                        dst,
                        lhs,
                        rhs,
                    },
                    false => Inst::Binary {
                        op: *op,
                        dst,
                        lhs,
                        rhs,
                    },
                });
                Operand::Reg(dst)
            }
            Fused::Neg { float, operand } => {
                let src = self.element(operand, index, loaded);
                let dst = self.fresh();
                self.push(match float {
                    true => Inst::FloatNeg { dst, src },
                    false => Inst::Neg { dst, src },
                });
                Operand::Reg(dst)
            }
        }
    }

    /// Stops the program with the runtime error `message` unless `lhs cond rhs` holds for ints.
    fn fail_unless(&mut self, cond: Cond, lhs: Operand, rhs: Operand, message: &str) {
        self.fail_unless_with(cond, lhs, rhs, message, Vec::new());
    }

    /// Stops the program with the runtime error `template` filled with `values` unless
    /// `lhs cond rhs` holds for ints.
    ///
    /// For example, checking that two lengths are equal fails with
    /// `fail "lists have different lengths ({} and {})", v2, v3`.
    fn fail_unless_with(
        &mut self,
        cond: Cond,
        lhs: Operand,
        rhs: Operand,
        template: &str,
        values: Vec<Operand>,
    ) {
        let (holds, fails) = (self.new_block(), self.new_block());
        self.terminate(Terminator::CmpBranch {
            cond,
            float: false,
            lhs,
            rhs,
            then: holds,
            otherwise: fails,
        });
        self.start(fails);
        self.terminate(Terminator::Fail(template.to_string(), values));
        self.start(holds);
    }

    /// Returns where `index` points in a list of `len` elements, counting a negative index from
    /// the end, and stops the program with `message` unless that is an element, or with `end`,
    /// an element or the end of the list. A message with holes, such as [`INDEX_RANGE`], is
    /// filled with the index as written and the length.
    ///
    /// For example, `xs.insert(-1, x)` puts `x` at position `len - 1`, and `xs.insert(len, x)` at
    /// the end, but `xs.pop(len)` fails.
    fn list_position(&mut self, index: Operand, len: Operand, end: bool, message: &str) -> Operand {
        let values = match message.contains("{}") {
            true => vec![index, len],
            false => Vec::new(),
        };
        let below = if end { Cond::Le } else { Cond::Lt };
        // a constant index needs only the check on its own side of 0
        match index {
            Operand::Imm(n) if n >= 0 => {
                self.fail_unless_with(below, index, len, message, values);
                return index;
            }
            Operand::Imm(_) => {
                let position = self.fresh();
                self.push(Inst::Binary {
                    op: BinOp::Add,
                    dst: position,
                    lhs: len,
                    rhs: index,
                });
                let position = Operand::Reg(position);
                self.fail_unless_with(Cond::Ge, position, Operand::Imm(0), message, values);
                return position;
            }
            Operand::Reg(_) => {}
        }
        let position = self.fresh();
        self.push(Inst::Copy {
            dst: position,
            src: index,
        });
        let (negative, check) = (self.new_block(), self.new_block());
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Lt,
            float: false,
            lhs: Operand::Reg(position),
            rhs: Operand::Imm(0),
            then: negative,
            otherwise: check,
        });
        // only an index counted from the end can still be below 0
        self.start(negative);
        self.push(Inst::Binary {
            op: BinOp::Add,
            dst: position,
            lhs: Operand::Reg(position),
            rhs: len,
        });
        self.fail_unless_with(
            Cond::Ge,
            Operand::Reg(position),
            Operand::Imm(0),
            message,
            values.clone(),
        );
        self.terminate(Terminator::Jump(check));
        self.start(check);
        self.fail_unless_with(below, Operand::Reg(position), len, message, values);
        Operand::Reg(position)
    }

    /// Lowers the bytes index `bytes[index]`, as [`Lowerer::string_index`] lowers a string's,
    /// into a check that the index is in range and a `str_byte`, which reads the byte as an int
    /// with no call, so a loop scanning bytes calls nothing.
    fn bytes_index(
        &mut self,
        bytes: &Expr,
        index: &Expr,
        into: Option<VReg>,
    ) -> Result<Operand, String> {
        let bytes = self.list_operand(bytes, &[index])?;
        let index = self.expr(index)?;
        let len = self.str_len(bytes, None);
        let position = self.list_position(index, len, false, BYTES_INDEX_RANGE);
        let dst = into.unwrap_or_else(|| self.fresh());
        self.push(Inst::StrByte {
            dst,
            text: bytes,
            index: position,
            width: 1,
        });
        self.release_temp(bytes);
        Ok(Operand::Reg(dst))
    }

    /// Lowers a read of `width` bytes from `index` on, such as `b.u32_le(i)`, into checks that
    /// `index` is at least 0 and at most the length less `width`, which cannot overflow, and one
    /// `bytes_load`, releasing a temporary `bytes`.
    ///
    /// For example, `b.u32_le(i)` becomes `v2 = str_len v0`, `v3 = sub v2, 4`, checks of `v1`
    /// against 0 and `v3`, then `v4 = bytes_load4 v0, v1`.
    fn bytes_read(
        &mut self,
        bytes: Operand,
        index: Operand,
        width: usize,
        into: Option<VReg>,
    ) -> Result<Operand, String> {
        let len = self.str_len(bytes, None);
        let message = bytes_read_range(width);
        let values = vec![index, len];
        self.fail_unless_with(Cond::Ge, index, Operand::Imm(0), message, values.clone());
        let limit = self.fresh();
        self.push(Inst::Binary {
            op: BinOp::Sub,
            dst: limit,
            lhs: len,
            rhs: Operand::Imm(width as i64),
        });
        self.fail_unless_with(Cond::Le, index, Operand::Reg(limit), message, values);
        let dst = self.dst(into);
        self.push(Inst::StrByte {
            dst,
            text: bytes,
            index,
            width: width as u8,
        });
        self.release_temp(bytes);
        Ok(Operand::Reg(dst))
    }

    /// Returns `Some(true)` if `expr` is one character of a string, `s[i]`, `Some(false)` if it is
    /// a string literal of one ASCII byte, and `None` otherwise: the operands [`Lowerer::char_byte`]
    /// lowers to a byte, so that comparing two needs no string.
    fn char_kind(&self, expr: &Expr) -> Option<bool> {
        match &expr.kind {
            ExprKind::Subscript { value, slice, .. }
                if !matches!(slice.kind, ExprKind::Slice { .. })
                    && self.type_of(value).is_ok_and(|ty| ty == Type::Str) =>
            {
                Some(true)
            }
            ExprKind::Constant { value, .. }
                if let Constant::Str(text) = &**value
                    && text.len() == 1
                    && text.is_ascii() =>
            {
                Some(false)
            }
            _ => None,
        }
    }

    /// Lowers an operand [`Lowerer::char_kind`] accepts to its byte: a literal's as an immediate,
    /// and `s[i]` as the checks of [`Lowerer::string_index`], a `str_byte`, and the failure
    /// `stone.str_at` gives for a byte past ASCII, which is part of a longer character.
    ///
    /// For example, `w[0]` becomes `v2 = str_byte v0, 0` after checking 0 against the length,
    /// then `br_lt v2, 128` to the rest or to `fail "cannot cut a string inside a character"`.
    fn char_byte(&mut self, expr: &Expr) -> Result<Operand, String> {
        let ExprKind::Subscript { value, slice, .. } = &expr.kind else {
            let ExprKind::Constant { value, .. } = &expr.kind else {
                return Err("not a character".to_string());
            };
            let Constant::Str(text) = &**value else {
                return Err("not a character".to_string());
            };
            return Ok(Operand::Imm(i64::from(text.as_bytes()[0])));
        };
        let outer = std::mem::replace(&mut self.span, expr.span);
        let text = self.list_operand(value, &[slice])?;
        let index = self.expr(slice)?;
        let len = self.str_len(text, None);
        let position = self.list_position(index, len, false, STRING_INDEX_RANGE);
        let byte = self.fresh();
        self.push(Inst::StrByte {
            dst: byte,
            text,
            index: position,
            width: 1,
        });
        self.release_temp(text);
        self.fail_unless_with(
            Cond::Lt,
            Operand::Reg(byte),
            Operand::Imm(128),
            CUT_CHARACTER,
            Vec::new(),
        );
        self.span = outer;
        Ok(Operand::Reg(byte))
    }

    /// Lowers the string index `text[index]`, evaluating the string and then the index, into a
    /// check that the index is in range followed by a call to `stone.str_at`, which fails if the
    /// byte there is part of a longer character.
    ///
    /// For example, `s[i]` becomes `v2 = call stone.str_len(v0)`, the steps of
    /// [`Lowerer::list_position`], and `v4 = call stone.str_at(v0, v3)`.
    fn string_index(
        &mut self,
        text: &Expr,
        index: &Expr,
        into: Option<VReg>,
        kind: Option<RcKind>,
    ) -> Result<Operand, String> {
        let text = self.list_operand(text, &[index])?;
        let index = self.expr(index)?;
        let len = self.str_len(text, None);
        let position = self.list_position(index, len, false, STRING_INDEX_RANGE);
        let result = self.runtime_call("stone.str_at", vec![text, position], into);
        self.release_temp(text);
        self.own(result, kind);
        Ok(result)
    }

    /// Lowers the slice `list[lower:upper:step]` of a list or a string, evaluating it and then
    /// each bound that is there, then failing on a step of 0, into a call to `label`:
    /// `stone.list_slice` or `stone.str_slice_of`. A missing bound is passed as 0 with its bit set
    /// in the last argument: 1 for `lower`, 2 for `upper`, and 4 for `step`.
    ///
    /// For example, `xs[1:]` becomes `v1 = call stone.list_slice(v0, 1, 0, 0, 6)`.
    fn slice(
        &mut self,
        list: &Expr,
        bounds: [&Option<Box<Expr>>; 3],
        label: &'static str,
        into: Option<VReg>,
        kind: Option<RcKind>,
    ) -> Result<Operand, String> {
        let present: Vec<&Expr> = bounds.iter().filter_map(|b| b.as_deref()).collect();
        let list = self.list_operand(list, &present)?;
        let mut args = vec![list];
        let mut omitted = 0;
        for (bit, bound) in bounds.into_iter().enumerate() {
            match bound {
                Some(bound) => args.push(self.expr(bound)?),
                None => {
                    args.push(Operand::Imm(0));
                    omitted |= 1 << bit;
                }
            }
        }
        if let Some(step) = bounds[2]
            && constant_int(step).is_none_or(|n| n == 0)
        {
            let (zero, nonzero) = (self.new_block(), self.new_block());
            self.terminate(Terminator::CmpBranch {
                cond: Cond::Eq,
                float: false,
                lhs: args[3],
                rhs: Operand::Imm(0),
                then: zero,
                otherwise: nonzero,
            });
            self.start(zero);
            self.terminate(Terminator::Fail(SLICE_STEP_ZERO.to_string(), Vec::new()));
            self.start(nonzero);
        }
        args.push(Operand::Imm(omitted));
        let result = self.runtime_call(label, args, into);
        self.release_temp(list);
        self.own(result, kind);
        Ok(result)
    }

    /// Lowers `list`, the list an operation reads once `before` are evaluated.
    ///
    /// An element of another list is borrowed rather than retained when `before` makes no calls,
    /// since nothing else can change a list until the operation reads it, so `a[i][k]` adds no
    /// reference to the row `a[i]`. The list it came from must be borrowed too, since releasing
    /// a temporary like the result of `f()` in `f()[0][1]` could free the row with it.
    fn list_operand(&mut self, list: &Expr, before: &[&Expr]) -> Result<Operand, String> {
        let ExprKind::Subscript { value, slice, .. } = &list.kind else {
            return self.expr(list);
        };
        // a slice is a new list, which the operation must release, and a tuple's field is one of
        // its values
        if matches!(slice.kind, ExprKind::Slice { .. })
            || before.iter().any(|expr| has_call(expr))
            || self.is_flat(value)
            || self.map_key(value).is_some()
        {
            return self.expr(list);
        }
        let outer = self.list_operand(value, &[slice])?;
        let index = self.expr(slice)?;
        let dst = self.fresh();
        self.push(Inst::ListLoad {
            dst,
            list: outer,
            index,
        });
        if matches!(outer, Operand::Reg(reg) if self.owned.contains_key(&reg)) {
            self.push(Inst::Retain {
                src: Operand::Reg(dst),
            });
            self.own(Operand::Reg(dst), Some(RcKind::List));
            self.release_temp(outer);
        }
        Ok(Operand::Reg(dst))
    }

    /// Lowers `container`, a map, list, or string of type `ty` that a test of membership reads
    /// once `before` are evaluated, borrowing a list's element as [`Lowerer::list_operand`] does.
    fn container(
        &mut self,
        container: &Expr,
        ty: &Type,
        before: &[&Expr],
    ) -> Result<Operand, String> {
        match ty {
            Type::List(_) | Type::Map(..) => self.list_operand(container, before),
            _ => self.expr(container),
        }
    }

    /// Lowers a test of whether `container`, a value of type `ty`, holds the value whose values
    /// are `needle`, as `needle in container` and `container.contains(needle)` make, to 1 or 0:
    /// a map's key through `stone.map_find`, a string's text through `stone.str_position`, and
    /// a list's element by a loop that compares each element with `needle` as `==` does, from
    /// the first, stopping at the first that is equal. The elements stay borrowed from the list.
    ///
    /// For example, `x in xs` of a `list[int]`, with `xs` in `v0` and `x` in `v1`, loops over
    /// `v5 = list_get v0, v4` and `br_eq v1, v5`.
    fn contains_values(
        &mut self,
        container: Operand,
        ty: &Type,
        needle: &[Operand],
        into: Option<VReg>,
    ) -> Result<Operand, String> {
        let elem = match ty {
            Type::Map(key, _) => {
                let first = self.map_find(container, needle[0], key, None);
                return Ok(self.at_least_zero(first, into));
            }
            Type::Str | Type::Bytes => {
                // the routine gives -1 when the text never appears
                let routine = match ty {
                    Type::Str => "stone.str_position",
                    _ => "stone.bytes_find",
                };
                let position = self.runtime_call(routine, vec![container, needle[0]], None);
                return Ok(self.at_least_zero(position, into));
            }
            Type::List(elem) => (**elem).clone(),
            _ => return Err("'in' needs a str, bytes, list, or map".to_string()),
        };
        let width = self.leaves(&elem).len();
        let count = self.element_count(container, width);
        // a fresh vreg, since the loop still reads `needle` after it writes the result
        let result = self.fresh();
        let index = self.fresh();
        self.push(Inst::Copy {
            dst: index,
            src: Operand::Imm(0),
        });
        let (header, body, next) = (self.new_block(), self.new_block(), self.new_block());
        let (found, missing, done) = (self.new_block(), self.new_block(), self.new_block());
        self.loop_depth += 1;
        self.start(header);
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Lt,
            float: false,
            lhs: Operand::Reg(index),
            rhs: count,
            then: body,
            otherwise: missing,
        });
        self.start(body);
        let uncounted = vec![None; width];
        let element = self.load_slots(container, Operand::Reg(index), width, 0..width, &uncounted);
        self.equal_branch(&elem, needle, &element, found, next);
        self.start(next);
        self.push(Inst::Binary {
            op: BinOp::Add,
            dst: index,
            lhs: Operand::Reg(index),
            rhs: Operand::Imm(1),
        });
        self.jump(header);
        self.loop_depth -= 1;
        self.start(found);
        self.push(Inst::Copy {
            dst: result,
            src: Operand::Imm(1),
        });
        self.jump(done);
        self.start(missing);
        self.push(Inst::Copy {
            dst: result,
            src: Operand::Imm(0),
        });
        self.start(done);
        Ok(self.finish(Operand::Reg(result), into))
    }

    /// Writes 1 if `value` is at least 0 and 0 if not, as for a position that is -1 when
    /// something is missing.
    fn at_least_zero(&mut self, value: Operand, into: Option<VReg>) -> Operand {
        let dst = self.dst(into);
        self.push(Inst::Compare {
            cond: Cond::Ge,
            float: false,
            dst,
            lhs: value,
            rhs: Operand::Imm(0),
        });
        Operand::Reg(dst)
    }

    /// Lowers `needle in container` or `needle not in container`, evaluating the value it looks
    /// for before the container, to 1 or 0.
    fn membership(
        &mut self,
        needle: &Expr,
        op: &crate::ast::CompOp,
        container: &Expr,
        into: Option<VReg>,
    ) -> Result<Operand, String> {
        let values = self.expr_flat(needle)?;
        let ty = self.type_of(container)?;
        let held = self.container(container, &ty, &[])?;
        let negated = *op == crate::ast::CompOp::NotIn;
        let found =
            self.contains_values(held, &ty, &values, (!negated).then_some(into).flatten())?;
        for value in values {
            self.release_temp(value);
        }
        self.release_temp(held);
        if !negated {
            return Ok(found);
        }
        let dst = self.dst(into);
        self.push(Inst::Not { dst, src: found });
        Ok(Operand::Reg(dst))
    }

    /// Lowers `assert test, msg`, which goes on if `test` is true and otherwise stops the program
    /// at `test` with [`ASSERTION_FAILED`], followed by the message, evaluated only then,
    /// or, for a test that is one comparison, by its two sides as `print` writes them in a list,
    /// each evaluated once, left first, as the interpreter's `assert` does.
    fn assert_stmt(&mut self, test: &Expr, msg: Option<&Expr>) -> Result<(), String> {
        let (pass, failed) = (self.new_block(), self.new_block());
        let mark = self.precondition_mark(test);
        let compared = match &test.kind {
            ExprKind::Compare {
                left,
                ops,
                comparators,
            } if ops.len() == 1 && msg.is_none() => Some((left, &ops[0], &comparators[0])),
            _ => None,
        };
        let Some((left, op, right)) = compared else {
            self.cond(test, pass, failed)?;
            self.record_precondition(mark, failed);
            self.start(failed);
            if let Some(msg) = msg {
                let text = self.expr(msg)?;
                self.fail_assertion(test.span, Some((&Type::Str, &[text])), None);
                // never runs, but the text is no longer owned on the way on
                self.release_temp(text);
            }
            self.stop_assertion(test.span);
            self.start(pass);
            return Ok(());
        };
        let left_ty = self.type_of(left)?;
        let right_ty = self.type_of(right)?;
        let lhs = self.expr_flat(left)?;
        let result = self.fresh();
        let done = self.new_block();
        // a number or bool compared branches on the comparison itself, which tells the
        // optimizer that it holds on the way on, as an `if` does
        let scalar = |ty: &Type| matches!(ty, Type::Int | Type::Float | Type::Bool);
        if !op.is_membership() && scalar(&left_ty) && scalar(&right_ty) {
            let rhs = self.expr_flat(right)?;
            let cond = Cond::of(op).ok_or("'in' is not a comparison of two values")?;
            let outer = std::mem::replace(&mut self.span, test.span);
            self.terminate(Terminator::CmpBranch {
                cond,
                float: right_ty == Type::Float,
                lhs: lhs[0],
                rhs: rhs[0],
                then: done,
                otherwise: failed,
            });
            self.span = outer;
            self.record_precondition(mark, failed);
            self.start(failed);
            self.fail_assertion(
                test.span,
                Some((&left_ty, &lhs)),
                Some((crate::stdlib::comparison_text(op), &right_ty, &rhs)),
            );
            self.stop_assertion(test.span);
            self.start(done);
            self.jump(pass);
            self.start(pass);
            return Ok(());
        }
        let rhs = if op.is_membership() {
            let held = self.container(right, &right_ty, &[])?;
            let outer = std::mem::replace(&mut self.span, test.span);
            let found = self.contains_values(held, &right_ty, &lhs, None)?;
            self.span = outer;
            match op {
                crate::ast::CompOp::NotIn => self.push(Inst::Not {
                    dst: result,
                    src: found,
                }),
                _ => self.push(Inst::Copy {
                    dst: result,
                    src: found,
                }),
            }
            vec![held]
        } else {
            let rhs = self.expr_flat(right)?;
            let cond = Cond::of(op).ok_or("'in' is not a comparison of two values")?;
            let outer = std::mem::replace(&mut self.span, test.span);
            self.compare_link(cond, &right_ty, &lhs, &rhs, result);
            self.span = outer;
            rhs
        };
        self.terminate(Terminator::Branch {
            cond: Operand::Reg(result),
            then: done,
            otherwise: failed,
        });
        self.start(failed);
        self.fail_assertion(
            test.span,
            Some((&left_ty, &lhs)),
            Some((crate::stdlib::comparison_text(op), &right_ty, &rhs)),
        );
        self.stop_assertion(test.span);
        self.start(done);
        for value in lhs.into_iter().chain(rhs) {
            self.release_temp(value);
        }
        self.jump(pass);
        self.start(pass);
        Ok(())
    }

    /// Returns where the instructions of the assert of `test` start, its block and position, if
    /// it is a precondition of this function that a caller may prove: one comparison of a
    /// function's leading assert (`Analysis::preconditions`).
    fn precondition_mark(&self, test: &Expr) -> Option<(BlockId, usize)> {
        let base = self.base.as_ref()?;
        let one = matches!(&test.kind, ExprKind::Compare { ops, .. } if ops.len() == 1);
        let leading = self
            .context
            .preconditions
            .get(base)
            .is_some_and(|tests| tests.contains(&test.span));
        let block = self.current?;
        (one && leading).then(|| (block, self.blocks[block.0].insts.len()))
    }

    /// Records the precondition whose instructions start at `mark`, if the block it started in
    /// ends by going to `failed` when the comparison of two ints fails, and every instruction
    /// since computes from parameters, constants, and lengths alone, so that a caller can compute
    /// the same with its arguments.
    ///
    /// For example, `assert n <= xs.len()` records `v2 = len v0` and `le v1, v2`.
    fn record_precondition(&mut self, mark: Option<(BlockId, usize)>, failed: BlockId) {
        let Some((block, start)) = mark else {
            return;
        };
        let pending = &self.blocks[block.0];
        let Some(Terminator::CmpBranch {
            cond,
            float: false,
            lhs,
            rhs,
            otherwise,
            ..
        }) = pending.term
        else {
            return;
        };
        if otherwise != failed {
            return;
        }
        let insts = pending.insts[start..].to_vec();
        // what a caller can know: the arguments, and what earlier preconditions computed
        let mut known: HashSet<VReg> = self.params.iter().copied().collect();
        for precondition in &self.preconditions {
            known.extend(precondition.insts.iter().flat_map(Inst::defs));
        }
        for inst in &insts {
            let pure = super::opt::is_arithmetic(inst)
                || matches!(inst, Inst::Copy { .. } | Inst::ListLen { .. });
            let defs = inst.defs();
            if !pure
                || !inst.uses().iter().all(|reg| known.contains(reg))
                || defs.iter().any(|reg| self.params.contains(reg))
            {
                return;
            }
            known.extend(defs);
        }
        let reads = |operand: Operand| match operand {
            Operand::Reg(reg) => known.contains(&reg),
            Operand::Imm(_) => true,
        };
        if !reads(lhs) || !reads(rhs) {
            return;
        }
        self.preconditions.push(Precondition {
            insts,
            cond,
            lhs,
            rhs,
            check: block,
        });
    }

    /// Stops the program at `span` with [`ASSERTION_FAILED`], then `: ` and `first`'s values as
    /// `print` writes them, a string as written in a list when `second` follows it, and then
    /// the comparison and `second`'s values, if given. Nothing is written without `first`, and
    /// [`Lowerer::stop_assertion`] then ends the block.
    fn fail_assertion(
        &mut self,
        span: Span,
        first: Option<(&Type, &[Operand])>,
        second: Option<(&str, &Type, &[Operand])>,
    ) {
        let outer_span = std::mem::replace(&mut self.span, span);
        if let Some((ty, values)) = first {
            let outer = self.runtime_call("stone.text_begin", vec![], None);
            self.print_text(&format!("{ASSERTION_FAILED}: "));
            self.print_flat(ty, values, second.is_some());
            if let Some((op, ty, values)) = second {
                self.print_text(&format!(" {op} "));
                self.print_flat(ty, values, true);
            }
            let message = self.runtime_call("stone.text_end", vec![outer], None);
            self.push(Inst::Call {
                dsts: vec![],
                callee: Callee::Runtime("stone.fail"),
                args: vec![message],
            });
        }
        self.span = outer_span;
    }

    /// Ends a failed assertion's block at `span` with [`ASSERTION_FAILED`], which only runs if
    /// [`Lowerer::fail_assertion`] wrote no message, since its call stops the program first.
    fn stop_assertion(&mut self, span: Span) {
        let outer = std::mem::replace(&mut self.span, span);
        self.terminate(Terminator::Fail(ASSERTION_FAILED.to_string(), vec![]));
        self.span = outer;
    }

    /// Writes 1 into `result` if `lhs op rhs` holds for the values `lhs_values` and
    /// `rhs_values` of two values of type `ty`, and 0 if not, for a comparison `cond` other than
    /// `in`, borrowing both.
    fn compare_link(
        &mut self,
        cond: Cond,
        ty: &Type,
        lhs_values: &[Operand],
        rhs_values: &[Operand],
        result: VReg,
    ) {
        let (lhs, rhs) = (lhs_values[0], rhs_values[0]);
        match ty.clone() {
            // ordered by its `cmp`, whose ordering's tag says which comes first
            ty if !matches!(cond, Cond::Eq | Cond::Ne) && self.implements(&ty, ORD) => {
                let order = self.compare_call(&ty, "cmp", lhs_values, rhs_values);
                let ordering = Type::Enum {
                    name: ORDERING.to_string(),
                    args: vec![],
                };
                let flat = self.flat_layout(&ordering).is_some();
                let tag = self.tag_value(&ordering, &[Operand::Reg(order)]);
                // `less` is 0, `equal` 1, and `greater` 2
                let (cond, against) = match cond {
                    Cond::Lt => (Cond::Eq, 0),
                    Cond::Le => (Cond::Ne, 2),
                    Cond::Gt => (Cond::Eq, 2),
                    _ => (Cond::Ne, 0),
                };
                self.push(Inst::Compare {
                    cond,
                    float: false,
                    dst: result,
                    lhs: tag,
                    rhs: Operand::Imm(against),
                });
                if !flat {
                    self.push(Inst::Release {
                        src: Operand::Reg(order),
                        kind: RcKind::Enum,
                    });
                }
            }
            // compared value by value, which only == and != do
            ty if is_compound(&ty) => {
                let (yes, no, join) = (self.new_block(), self.new_block(), self.new_block());
                self.equal_branch(&ty, lhs_values, rhs_values, yes, no);
                let equal = i64::from(cond == Cond::Eq);
                self.start(yes);
                self.push(Inst::Copy {
                    dst: result,
                    src: Operand::Imm(equal),
                });
                self.jump(join);
                self.start(no);
                self.push(Inst::Copy {
                    dst: result,
                    src: Operand::Imm(1 - equal),
                });
                self.start(join);
            }
            // strings and bytes compare by contents
            ty @ (Type::Str | Type::Bytes) if cond == Cond::Ne => {
                let equal = self.fresh();
                self.push(Inst::Call {
                    dsts: vec![equal],
                    callee: Callee::Runtime(equality_routine(&ty)),
                    args: vec![lhs, rhs],
                });
                self.push(Inst::Not {
                    dst: result,
                    src: Operand::Reg(equal),
                });
            }
            ty @ (Type::Str | Type::Bytes) if cond == Cond::Eq => self.push(Inst::Call {
                dsts: vec![result],
                callee: Callee::Runtime(equality_routine(&ty)),
                args: vec![lhs, rhs],
            }),
            // ordered by a call that returns -1, 0, or 1
            ty @ (Type::Str | Type::Bytes) => {
                let order = self.runtime_call(order_routine(&ty), vec![lhs, rhs], None);
                self.push(Inst::Compare {
                    cond,
                    float: false,
                    dst: result,
                    lhs: order,
                    rhs: Operand::Imm(0),
                });
            }
            ty => self.push(Inst::Compare {
                cond,
                float: ty == Type::Float,
                dst: result,
                lhs,
                rhs,
            }),
        }
    }

    /// Lowers a comparison used as a value, which is 1 or 0. Each counted operand is released
    /// once the links that read it are done, including when a chain stops early.
    fn compare(
        &mut self,
        left: &Expr,
        ops: &[crate::ast::CompOp],
        comparators: &[Expr],
        into: Option<VReg>,
    ) -> Result<Operand, String> {
        if let ([op], [container]) = (ops, comparators)
            && op.is_membership()
        {
            return self.membership(left, op, container, into);
        }
        // a single link can write its destination directly, but a chain writes it more than once
        let result = if ops.len() == 1 {
            self.dst(into)
        } else {
            self.fresh()
        };
        let end = (ops.len() > 1).then(|| self.new_block());
        // a tuple or struct is several values, and each other value one
        let mut lhs_values = self.expr_flat(left)?;
        for (i, (op, comparator)) in ops.iter().zip(comparators).enumerate() {
            let rhs_values = self.expr_flat(comparator)?;
            let cond = Cond::of(op).ok_or("'in' is not a comparison of two values")?;
            let ty = self.type_of(comparator)?;
            self.compare_link(cond, &ty, &lhs_values, &rhs_values, result);
            for value in lhs_values {
                self.release_temp(value);
            }
            match end {
                Some(end) if i + 1 < ops.len() => {
                    // the next link reads rhs, so stopping here releases it on the way out
                    let owned = self.owned_values(&rhs_values);
                    let next = self.new_block();
                    let stop = if owned.is_empty() {
                        end
                    } else {
                        self.new_block()
                    };
                    self.terminate(Terminator::Branch {
                        cond: Operand::Reg(result),
                        then: next,
                        otherwise: stop,
                    });
                    if !owned.is_empty() {
                        self.start(stop);
                        for (src, kind) in owned {
                            self.push(Inst::Release { src, kind });
                        }
                        self.jump(end);
                    }
                    self.start(next);
                }
                _ => {
                    for &value in &rhs_values {
                        self.release_temp(value);
                    }
                }
            }
            lhs_values = rhs_values;
        }
        if let Some(end) = end {
            self.start(end);
        }
        Ok(self.finish(Operand::Reg(result), into))
    }

    /// Makes the ordering `lhs.cmp(rhs)` gives for two ints, floats, or strings, of type `ty`:
    /// `less`, `equal`, or `greater`, the static variants with tags 0, 1, and 2. Floats are in
    /// the order `sort` uses: nan after every other float, all nans equal, and `-0.0` before
    /// `0.0`, which compare equal, so their sign bits decide.
    fn ordering(
        &mut self,
        ty: &Type,
        lhs: Operand,
        rhs: Operand,
        into: Option<VReg>,
    ) -> Result<Operand, String> {
        let dst = self.dst(into);
        let blocks = [self.new_block(), self.new_block(), self.new_block()];
        let end = self.new_block();
        let [less, equal, greater] = blocks;
        let branch = |this: &mut Self, cond, float, lhs, rhs, then, otherwise| {
            this.terminate(Terminator::CmpBranch {
                cond,
                float,
                lhs,
                rhs,
                then,
                otherwise,
            });
        };
        match ty {
            Type::Int => {
                let not_less = self.new_block();
                branch(self, Cond::Lt, false, lhs, rhs, less, not_less);
                self.start(not_less);
                branch(self, Cond::Gt, false, lhs, rhs, greater, equal);
            }
            Type::Str | Type::Bytes => {
                let order = self.runtime_call(order_routine(ty), vec![lhs, rhs], None);
                let not_less = self.new_block();
                branch(
                    self,
                    Cond::Lt,
                    false,
                    order,
                    Operand::Imm(0),
                    less,
                    not_less,
                );
                self.start(not_less);
                branch(
                    self,
                    Cond::Gt,
                    false,
                    order,
                    Operand::Imm(0),
                    greater,
                    equal,
                );
            }
            Type::Float => {
                let names = [(); 6].map(|_| self.new_block());
                let [
                    lhs_nan,
                    lhs_number,
                    not_less,
                    same,
                    lhs_negative,
                    lhs_positive,
                ] = names;
                // nan is the only float unequal to itself
                branch(self, Cond::Ne, true, lhs, lhs, lhs_nan, lhs_number);
                self.start(lhs_nan);
                branch(self, Cond::Ne, true, rhs, rhs, equal, greater);
                self.start(lhs_number);
                let rhs_number = self.new_block();
                branch(self, Cond::Ne, true, rhs, rhs, less, rhs_number);
                self.start(rhs_number);
                branch(self, Cond::Lt, true, lhs, rhs, less, not_less);
                self.start(not_less);
                branch(self, Cond::Gt, true, lhs, rhs, greater, same);
                // equal numbers, which only zeros' sign bits tell apart, read as ints
                self.start(same);
                branch(
                    self,
                    Cond::Lt,
                    false,
                    lhs,
                    Operand::Imm(0),
                    lhs_negative,
                    lhs_positive,
                );
                self.start(lhs_negative);
                branch(self, Cond::Lt, false, rhs, Operand::Imm(0), equal, less);
                self.start(lhs_positive);
                branch(self, Cond::Lt, false, rhs, Operand::Imm(0), greater, equal);
            }
            other => return Err(format!("cannot order {other}")),
        }
        let ordering = Type::Enum {
            name: ORDERING.to_string(),
            args: vec![],
        };
        let dsts = match self.flat_layout(&ordering) {
            Some(_) => self.fresh_leaves(&ordering),
            None => vec![dst],
        };
        for (tag, block) in blocks.into_iter().enumerate() {
            self.start(block);
            self.variant_into(&ordering, tag, vec![], &dsts);
            self.jump(end);
        }
        self.start(end);
        if self.flat_layout(&ordering).is_some() {
            let values = self.own_leaves(&ordering, dsts);
            return Ok(self.flat_result(values));
        }
        Ok(Operand::Reg(dst))
    }

    /// Lowers the method call `receiver.name(args)`, evaluating the receiver before the arguments
    /// like the interpreter. Its result is counted as `kind`.
    ///
    /// For example, `xs.len()` on a list becomes `v1 = len v0`, and on a string it calls
    /// `stone.str_len`.
    fn method(
        &mut self,
        receiver: &Expr,
        name: &str,
        args: &[Expr],
        into: Option<VReg>,
        kind: Option<RcKind>,
    ) -> Result<Operand, String> {
        match name {
            // lowered as `math.abs` and `math.floor` of the receiver
            "abs" => self.math("math.abs", std::slice::from_ref(receiver), into),
            "floor" => self.math("math.floor", std::slice::from_ref(receiver), into),
            "trailing_zeros" | "leading_zeros" => {
                let src = self.expr(receiver)?;
                let dst = self.dst(into);
                self.push(Inst::BitCount {
                    dst,
                    src,
                    leading: name == "leading_zeros",
                });
                Ok(Operand::Reg(dst))
            }
            "cmp" => {
                let ty = self.type_of(receiver)?;
                let lhs = self.expr(receiver)?;
                let rhs = self.expr(&args[0])?;
                let order = self.ordering(&ty, lhs, rhs, into)?;
                self.release_temp(lhs);
                self.release_temp(rhs);
                let ordering = Type::Enum {
                    name: ORDERING.to_string(),
                    args: vec![],
                };
                if self.flat_layout(&ordering).is_none() {
                    self.own(order, Some(RcKind::Enum));
                }
                Ok(order)
            }
            // as `str` of the value writes it
            "display" => {
                let ty = self.type_of(receiver)?;
                match ty {
                    Type::Str => {
                        let value = self.expr(receiver)?;
                        Ok(self.finish(value, into))
                    }
                    _ => self.builtin_conversion((&Type::Str, &ty), receiver, into, kind),
                }
            }
            // a type that compares part by part compares as `==` does
            "eq" => {
                let ty = self.type_of(receiver)?;
                let lhs = self.expr_flat(receiver)?;
                let rhs = self.expr_flat(&args[0])?;
                let (yes, no, join) = (self.new_block(), self.new_block(), self.new_block());
                let result = self.dst(into);
                self.equal_branch(&ty, &lhs, &rhs, yes, no);
                self.start(yes);
                self.push(Inst::Copy {
                    dst: result,
                    src: Operand::Imm(1),
                });
                self.jump(join);
                self.start(no);
                self.push(Inst::Copy {
                    dst: result,
                    src: Operand::Imm(0),
                });
                self.start(join);
                for value in lhs.into_iter().chain(rhs) {
                    self.release_temp(value);
                }
                Ok(self.finish(Operand::Reg(result), into))
            }
            "is_some" | "is_none" | "is_ok" | "is_err" => {
                let tag_of = match name {
                    "is_some" => self.tag_of(OPTION, "some")?,
                    "is_none" => self.tag_of(OPTION, "none")?,
                    "is_ok" => self.tag_of(RESULT, "ok")?,
                    _ => self.tag_of(RESULT, "err")?,
                };
                let ty = self.type_of(receiver)?;
                let option = self.expr_flat(receiver)?;
                let tag = self.tag_value(&ty, &option);
                let dst = self.dst(into);
                self.push(Inst::Compare {
                    cond: Cond::Eq,
                    float: false,
                    dst,
                    lhs: tag,
                    rhs: Operand::Imm(tag_of as i64),
                });
                for value in option {
                    self.release_temp(value);
                }
                Ok(Operand::Reg(dst))
            }
            "unwrap" | "unwrap_or" | "unwrap_err" => {
                let values = self.option_value(receiver, name, args.first())?;
                Ok(self.finish(values[0], into))
            }
            "ok" | "err" => {
                let ty = self.type_of(receiver)?;
                let Type::Enum {
                    args: type_args, ..
                } = &ty
                else {
                    return Err("only a result has 'ok' and 'err'".to_string());
                };
                let position = usize::from(name == "err");
                let held = type_args.get(position).cloned().unwrap_or(Type::Int);
                let kinds: Vec<Option<RcKind>> =
                    self.leaves(&held).iter().map(RcKind::of).collect();
                let tag_of = self.tag_of(RESULT, name)?;
                let result = self.expr_flat(receiver)?;
                let tag = self.tag_value(&ty, &result);
                let option = self.option_if(
                    (Cond::Eq, tag, Operand::Imm(tag_of as i64)),
                    into,
                    |lowerer| {
                        let values = lowerer.variant_values(&ty, tag_of, &result);
                        // the option keeps a reference of its own
                        for (&value, kind) in values.iter().zip(&kinds) {
                            if kind.is_some() {
                                lowerer.push(Inst::Retain { src: value });
                            }
                        }
                        values.into_iter().zip(kinds).collect()
                    },
                );
                for value in result {
                    self.release_temp(value);
                }
                Ok(option)
            }
            "contains" => {
                let [needle] = args else {
                    return Err("contains() takes one value".to_string());
                };
                // the receiver, then the value it looks for
                let ty = self.type_of(receiver)?;
                let container = self.container(receiver, &ty, &[needle])?;
                let needle = self.expr_flat(needle)?;
                let found = self.contains_values(container, &ty, &needle, into)?;
                for value in needle {
                    self.release_temp(value);
                }
                self.release_temp(container);
                Ok(found)
            }
            "get" => {
                let key_ty = self.map_key(receiver).ok_or("only a map has 'get'")?;
                let kinds = self.element_kinds(receiver);
                let map = self.list_operand(receiver, &args.iter().collect::<Vec<_>>())?;
                let key = self.expr(&args[0])?;
                let first = self.map_find(map, key, &key_ty, None);
                self.release_temp(key);
                let option = self.option_if((Cond::Ge, first, Operand::Imm(0)), into, |this| {
                    // the key is slot 0 of an entry, and reading a value retains it
                    let values = this.load_slots(map, first, 1, 1..kinds.len(), &kinds);
                    values.into_iter().zip(kinds[1..].iter().copied()).collect()
                });
                self.release_temp(map);
                Ok(option)
            }
            "len" if self.holds_flat(receiver) || self.map_key(receiver).is_some() => {
                let width = self.element_layout(receiver).0;
                let list = self.list_operand(receiver, &[])?;
                let mut count = self.element_count(list, width);
                if self.map_key(receiver).is_some() && self.context.shrinks_maps {
                    // entries removed but not closed up yet still take their place
                    let holes = self.runtime_call("stone.map_holes", vec![list], None);
                    let live = self.fresh();
                    self.push(Inst::Binary {
                        op: BinOp::Sub,
                        dst: live,
                        lhs: count,
                        rhs: holes,
                    });
                    count = Operand::Reg(live);
                }
                self.release_temp(list);
                Ok(self.finish(count, into))
            }
            "len" if matches!(self.type_of(receiver)?, Type::List(_)) => {
                let list = self.list_operand(receiver, &[])?;
                let dst = self.dst(into);
                self.push(Inst::ListLen { dst, list });
                self.release_temp(list);
                Ok(Operand::Reg(dst))
            }
            "append" | "insert" if self.holds_flat(receiver) => {
                self.add_element(receiver, name, args)?;
                Ok(self.finish(Operand::Imm(0), into))
            }
            // a string's bytes are laid out as bytes are, so they share it
            "bytes" => {
                let text = self.expr(receiver)?;
                Ok(self.finish(text, into))
            }
            _ if let Some(width) = bytes_read_width(name) => {
                let index = &args[0];
                let bytes = self.list_operand(receiver, &[index])?;
                let index = self.expr(index)?;
                self.bytes_read(bytes, index, width, into)
            }
            "text" => {
                let bytes = self.expr(receiver)?;
                let result = self.runtime_call("stone.bytes_text", vec![bytes], into);
                self.release_temp(bytes);
                self.own(result, kind);
                Ok(result)
            }
            "len" => {
                let text = self.expr(receiver)?;
                let len = self.str_len(text, into);
                self.release_temp(text);
                Ok(len)
            }
            "append" => {
                // the receiver's indexes, then the arguments, then the change
                let elem = self.element_kind(receiver);
                let indexes = self.place_indexes(receiver)?;
                let mut values = Vec::new();
                for arg in args {
                    let value = self.expr(arg)?;
                    // the list keeps a reference to what it holds
                    let last_uses = std::mem::take(&mut self.statement_last_uses);
                    self.take_from(arg, value, elem, &last_uses);
                    self.statement_last_uses = last_uses;
                    values.push(value);
                }
                let list = self.unique_place(receiver, &indexes)?;
                values.insert(0, list);
                self.push(Inst::Call {
                    dsts: vec![],
                    callee: Callee::Runtime("stone.list_append"),
                    args: values,
                });
                // append returns none
                Ok(self.finish(Operand::Imm(0), into))
            }
            "add" => {
                // the receiver's indexes, then the element, then the change
                let key_ty = self.map_key(receiver).ok_or("only a set has 'add'")?;
                let indexes = self.place_indexes(receiver)?;
                let value = self.expr(&args[0])?;
                let set = self.unique_place(receiver, &indexes)?;
                self.map_put(set, value, &key_ty, &[], &[RcKind::of(&key_ty)]);
                self.release_temp(value);
                Ok(self.finish(Operand::Imm(0), into))
            }
            "remove" => self.set_remove(receiver, &args[0], into),
            "union" | "intersection" | "difference" | "is_subset" | "is_superset"
            | "is_disjoint" => self.set_operation(receiver, name, &args[0], into, kind),
            "pop" if args.is_empty() => self.pop_last(receiver, into),
            "pop" if self.map_key(receiver).is_some() => self.map_pop(receiver, &args[0], into),
            "keys" => self.map_column(receiver, 0..1, into),
            "values" => {
                let width = self.element_layout(receiver).0;
                self.map_column(receiver, 1..width, into)
            }
            "items" => {
                // a map's entries are laid out as a list of (key, value) tuples, with an index the
                // list never reads
                let map = self.expr(receiver)?;
                self.close_up(map);
                self.take(map, Some(RcKind::List));
                let list = self.fresh();
                self.push(Inst::Copy {
                    dst: list,
                    src: map,
                });
                self.own(Operand::Reg(list), Some(RcKind::List));
                Ok(self.finish(Operand::Reg(list), into))
            }
            "pop" => {
                // the receiver's indexes, then the index, then the change
                let indexes = self.place_indexes(receiver)?;
                let index = self.expr(&args[0])?;
                let list = self.unique_place(receiver, &indexes)?;
                let len = self.fresh();
                self.push(Inst::ListLen { dst: len, list });
                self.fail_unless(Cond::Ne, Operand::Reg(len), Operand::Imm(0), POP_EMPTY);
                let position = self.list_position(index, Operand::Reg(len), false, POP_RANGE);
                // the list's reference to the element moves to the result
                let result = self.runtime_call("stone.list_pop", vec![list, position], into);
                self.own(result, kind);
                Ok(result)
            }
            "insert" => {
                let elem = self.element_kind(receiver);
                let indexes = self.place_indexes(receiver)?;
                let [index, item] = args else {
                    return Err("insert() takes an index and a value".to_string());
                };
                let index = self.expr(index)?;
                let value = self.expr(item)?;
                // the list keeps a reference to what it holds
                let last_uses = std::mem::take(&mut self.statement_last_uses);
                self.take_from(item, value, elem, &last_uses);
                self.statement_last_uses = last_uses;
                let list = self.unique_place(receiver, &indexes)?;
                let len = self.fresh();
                self.push(Inst::ListLen { dst: len, list });
                let position = self.list_position(index, Operand::Reg(len), true, INDEX_RANGE);
                self.push(Inst::Call {
                    dsts: vec![],
                    callee: Callee::Runtime("stone.list_insert"),
                    args: vec![list, position, value],
                });
                Ok(self.finish(Operand::Imm(0), into))
            }
            "extend" => {
                let indexes = self.place_indexes(receiver)?;
                let [other] = args else {
                    return Err("extend() takes a list".to_string());
                };
                // the elements are retained, so the call only borrows the other list
                let other = self.expr(other)?;
                let list = self.unique_place(receiver, &indexes)?;
                self.push(Inst::Call {
                    dsts: vec![],
                    callee: Callee::Runtime("stone.list_extend"),
                    args: vec![list, other],
                });
                self.release_temp(other);
                Ok(self.finish(Operand::Imm(0), into))
            }
            "sort" => {
                // sorting only moves the elements, so their counts stay as they are
                let label = match self.span_type(receiver.span) {
                    Some(Type::List(elem)) => match *elem {
                        Type::Int => "stone.list_sort_int",
                        Type::Float => "stone.list_sort_float",
                        Type::Str => "stone.list_sort_str",
                        // others sort by their `cmp`, in the prelude's sort, which moves the
                        // list in and gives it back sorted, as a method changing `self` does
                        other => {
                            let label = self.request(Instance {
                                function: PRELUDE_SORT.to_string(),
                                args: vec![other],
                            });
                            self.dispatched = Some((receiver.span, label));
                            self.changing_call(
                                (PRELUDE_SORT, receiver.span),
                                receiver,
                                &[],
                                None,
                                &[],
                            )?;
                            return Ok(self.finish(Operand::Imm(0), into));
                        }
                    },
                    _ => return Err("sort() is called on a list".to_string()),
                };
                let indexes = self.place_indexes(receiver)?;
                let list = self.unique_place(receiver, &indexes)?;
                self.push(Inst::Call {
                    dsts: vec![],
                    callee: Callee::Runtime(label),
                    args: vec![list],
                });
                Ok(self.finish(Operand::Imm(0), into))
            }
            "strip" | "split" | "splitlines" | "lower" | "upper" => {
                let mut values = vec![self.expr(receiver)?];
                for arg in args {
                    values.push(self.expr(arg)?);
                }
                let label = match (name, values.len()) {
                    ("strip", _) => "stone.str_strip",
                    ("splitlines", _) => "stone.str_splitlines",
                    ("lower", _) => "stone.str_lower",
                    ("upper", _) => "stone.str_upper",
                    (_, 1) => "stone.str_split_ws",
                    _ => "stone.str_split",
                };
                let result = self.runtime_call(label, values.clone(), into);
                for value in values {
                    self.release_temp(value);
                }
                self.own(result, kind);
                Ok(result)
            }
            "find" | "rfind" => {
                let text = self.expr(receiver)?;
                let part = self.expr(&args[0])?;
                let label = match name {
                    "find" => "stone.str_position",
                    _ => "stone.str_rposition",
                };
                let position = self.runtime_call(label, vec![text, part], None);
                self.release_temp(text);
                self.release_temp(part);
                // the routine gives -1 when the text never appears
                Ok(
                    self.option_if((Cond::Ge, position, Operand::Imm(0)), into, |_| {
                        vec![(position, None)]
                    }),
                )
            }
            "join" | "count" | "replace" | "startswith" | "endswith" => {
                let mut values = vec![self.expr(receiver)?];
                for arg in args {
                    values.push(self.expr(arg)?);
                }
                if name == "replace" && args.len() == 2 {
                    // without a count, every match is replaced
                    values.push(Operand::Imm(-1));
                }
                let label = match name {
                    "join" => "stone.str_join",
                    "count" => "stone.str_count",
                    "replace" => "stone.str_replace",
                    "startswith" => "stone.str_starts",
                    _ => "stone.str_ends",
                };
                let result = self.runtime_call(label, values.clone(), into);
                for value in values {
                    self.release_temp(value);
                }
                self.own(result, kind);
                Ok(result)
            }
            "send" | "read_line" | "read" | "read_all" | "accept" | "port" | "close"
            | "set_timeout" | "send_bytes" | "read_bytes" | "read_exact" | "read_all_bytes" => {
                let mut values = vec![self.expr(receiver)?];
                for arg in args {
                    values.push(self.expr(arg)?);
                }
                let label = match name {
                    "send" => "stone.net_send",
                    "read_line" => "stone.net_read_line",
                    "read" => "stone.net_read",
                    "read_all" => "stone.net_read_all",
                    "accept" => "stone.net_accept",
                    "port" => "stone.net_port",
                    "set_timeout" => "stone.net_set_timeout",
                    // bytes are laid out as strings are, so they are sent the same way
                    "send_bytes" => "stone.net_send",
                    "read_bytes" => "stone.net_read_bytes",
                    "read_exact" => "stone.net_read_exact",
                    "read_all_bytes" => "stone.net_read_all_bytes",
                    _ => "stone.net_close",
                };
                let result = self.runtime_call(label, values.clone(), into);
                for value in values {
                    self.release_temp(value);
                }
                self.own(result, kind);
                Ok(result)
            }
            _ => Err(format!("there is no method '{name}'")),
        }
    }

    /// Lowers a call of `math.sin`, `math.cos`, `math.tan`, `math.asin`, `math.acos`,
    /// `math.atan`, or `math.atan2` to one [`Inst::Trig`] of floats, converting int arguments
    /// first, which `ir::trig` shares with other calls and expands.
    ///
    /// For example, `math.sin(x)` of a float variable in `v1` is `v4 = sin v1`, and `math.sin(2)`
    /// is `v3 = int_to_float 2` then `v4 = sin v3`.
    fn trig(
        &mut self,
        func: TrigFunc,
        args: &[Expr],
        into: Option<VReg>,
    ) -> Result<Operand, String> {
        let mut values = Vec::new();
        for arg in args {
            let value = self.expr(arg)?;
            let int = self.type_of(arg)? == Type::Int;
            let value = match value {
                // a variable's own vreg, so that calls of the same variable share their work
                Operand::Reg(_) if !int => value,
                // an immediate in a vreg of its own, so that no comparison is of two
                _ => {
                    let float = self.fresh();
                    self.push(match int {
                        true => Inst::IntToFloat {
                            dst: float,
                            src: value,
                        },
                        false => Inst::Copy {
                            dst: float,
                            src: value,
                        },
                    });
                    Operand::Reg(float)
                }
            };
            values.push(value);
        }
        let dst = self.fresh();
        self.push(Inst::Trig {
            func,
            dst,
            args: values,
        });
        Ok(self.finish(Operand::Reg(dst), into))
    }

    /// Lowers a call to a function of the `math` module, which never calls the runtime: each
    /// becomes compares and branches that do what `stdlib::math` does, in the same order.
    ///
    /// For example, `math.abs(x)` of an int fails if `x` is the smallest int, then negates it if
    /// it is negative, and `math.max(xs)` loops over the list, keeping an element only when it is
    /// greater than the one kept so far.
    fn math(&mut self, name: &str, args: &[Expr], into: Option<VReg>) -> Result<Operand, String> {
        if let Some(func) = TrigFunc::of(name) {
            return self.trig(func, args, into);
        }
        let float = match args {
            [arg] => match self.type_of(arg)? {
                Type::List(elem) => *elem == Type::Float,
                ty => ty == Type::Float,
            },
            [first, ..] => self.type_of(first)? == Type::Float,
            [] => return Err(format!("'{name}' takes an argument")),
        };
        match name {
            "math.abs" => {
                let x = self.expr(&args[0])?;
                // the result is written last, since `x` may be the variable it is assigned to
                let result = self.fresh();
                let (negate, keep, done) = (self.new_block(), self.new_block(), self.new_block());
                if float {
                    // `0.0 - x` rather than flipping the sign, so -0.0 becomes 0.0
                    self.terminate(Terminator::CmpBranch {
                        cond: Cond::Le,
                        float: true,
                        lhs: x,
                        rhs: Operand::Imm(0),
                        then: negate,
                        otherwise: keep,
                    });
                    self.start(negate);
                    self.push(Inst::FloatBinary {
                        op: BinOp::Sub,
                        dst: result,
                        lhs: Operand::Imm(0),
                        rhs: x,
                    });
                } else {
                    let (overflow, check) = (self.new_block(), self.new_block());
                    self.terminate(Terminator::CmpBranch {
                        cond: Cond::Eq,
                        float: false,
                        lhs: x,
                        rhs: Operand::Imm(i64::MIN),
                        then: overflow,
                        otherwise: check,
                    });
                    self.start(overflow);
                    self.terminate(Terminator::Fail(math::ABS_OVERFLOW.to_string(), Vec::new()));
                    self.start(check);
                    self.terminate(Terminator::CmpBranch {
                        cond: Cond::Lt,
                        float: false,
                        lhs: x,
                        rhs: Operand::Imm(0),
                        then: negate,
                        otherwise: keep,
                    });
                    self.start(negate);
                    self.push(Inst::Neg {
                        dst: result,
                        src: x,
                    });
                }
                self.jump(done);
                self.start(keep);
                self.push(Inst::Copy {
                    dst: result,
                    src: x,
                });
                self.start(done);
                Ok(self.finish(Operand::Reg(result), into))
            }
            "math.min" | "math.max" => {
                // a later value replaces the kept one only if it is strictly better, as in Python
                let better = if name == "math.max" {
                    Cond::Gt
                } else {
                    Cond::Lt
                };
                let result = self.fresh();
                if let [list] = args {
                    let empty = if name == "math.max" {
                        math::MAX_OF_EMPTY
                    } else {
                        math::MIN_OF_EMPTY
                    };
                    self.fold_list(list, better, float, empty, result)?;
                } else {
                    let mut values = Vec::new();
                    for arg in args {
                        values.push(self.expr(arg)?);
                    }
                    self.push(Inst::Copy {
                        dst: result,
                        src: values[0],
                    });
                    for &value in &values[1..] {
                        let (replace, next) = (self.new_block(), self.new_block());
                        self.terminate(Terminator::CmpBranch {
                            cond: better,
                            float,
                            lhs: value,
                            rhs: Operand::Reg(result),
                            then: replace,
                            otherwise: next,
                        });
                        self.start(replace);
                        self.push(Inst::Copy {
                            dst: result,
                            src: value,
                        });
                        self.start(next);
                    }
                }
                Ok(self.finish(Operand::Reg(result), into))
            }
            "math.sqrt" => {
                let mut x = self.expr(&args[0])?;
                if !float {
                    let converted = self.fresh();
                    self.push(Inst::IntToFloat {
                        dst: converted,
                        src: x,
                    });
                    x = Operand::Reg(converted);
                }
                let (negative, ok) = (self.new_block(), self.new_block());
                self.terminate(Terminator::CmpBranch {
                    cond: Cond::Lt,
                    float: true,
                    lhs: x,
                    rhs: Operand::Imm(0),
                    then: negative,
                    otherwise: ok,
                });
                self.start(negative);
                self.terminate(Terminator::Fail(math::DOMAIN_ERROR.to_string(), Vec::new()));
                self.start(ok);
                let dst = self.dst(into);
                self.push(Inst::FloatSqrt { dst, src: x });
                Ok(Operand::Reg(dst))
            }
            "math.floor" => {
                let x = self.expr(&args[0])?;
                if !float {
                    return Ok(self.finish(x, into));
                }
                // fails on nan or overflow, as the interpreter's floor does
                let dst = self.dst(into);
                self.push(Inst::FloatToInt {
                    dst,
                    src: x,
                    checked: true,
                    rounding: Rounding::Down,
                });
                Ok(Operand::Reg(dst))
            }
            _ => Err(format!("there is no function '{name}'")),
        }
    }

    /// Folds the numbers in the list `list` into `result` for `math.min` or `math.max`, keeping
    /// an element only when it compares `better` than the one kept so far, and failing with
    /// `empty` for an empty list.
    fn fold_list(
        &mut self,
        list: &Expr,
        better: Cond,
        float: bool,
        empty: &str,
        result: VReg,
    ) -> Result<(), String> {
        let list = self.list_operand(list, &[])?;
        let len = self.fresh();
        self.push(Inst::ListLen { dst: len, list });
        let (fail, first) = (self.new_block(), self.new_block());
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Eq,
            float: false,
            lhs: Operand::Reg(len),
            rhs: Operand::Imm(0),
            then: fail,
            otherwise: first,
        });
        self.start(fail);
        self.terminate(Terminator::Fail(empty.to_string(), Vec::new()));
        self.start(first);
        self.push(Inst::ListGet {
            dst: result,
            list,
            index: Operand::Imm(0),
            offset: 0,
        });
        let index = self.fresh();
        self.push(Inst::Copy {
            dst: index,
            src: Operand::Imm(1),
        });

        let header = self.new_block();
        let body = self.new_block();
        let replace = self.new_block();
        let next = self.new_block();
        let exit = self.new_block();
        self.loop_depth += 1;
        self.start(header);
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Lt,
            float: false,
            lhs: Operand::Reg(index),
            rhs: Operand::Reg(len),
            then: body,
            otherwise: exit,
        });
        self.start(body);
        let element = self.fresh();
        self.push(Inst::ListGet {
            dst: element,
            list,
            index: Operand::Reg(index),
            offset: 0,
        });
        self.terminate(Terminator::CmpBranch {
            cond: better,
            float,
            lhs: Operand::Reg(element),
            rhs: Operand::Reg(result),
            then: replace,
            otherwise: next,
        });
        self.start(replace);
        self.push(Inst::Copy {
            dst: result,
            src: Operand::Reg(element),
        });
        self.start(next);
        self.push(Inst::Binary {
            op: BinOp::Add,
            dst: index,
            lhs: Operand::Reg(index),
            rhs: Operand::Imm(1),
        });
        self.jump(header);
        self.loop_depth -= 1;
        self.start(exit);
        self.release_temp(list);
        Ok(())
    }

    /// Calls the runtime routine `label` with `args`, returning its result.
    /// Reads the length in bytes of the string or bytes value `text` from its header, as
    /// `v1 = str_len v0`.
    fn str_len(&mut self, text: Operand, into: Option<VReg>) -> Operand {
        let dst = self.dst(into);
        self.push(Inst::StrLen { dst, text });
        Operand::Reg(dst)
    }

    fn runtime_call(
        &mut self,
        label: &'static str,
        args: Vec<Operand>,
        into: Option<VReg>,
    ) -> Operand {
        let dst = self.dst(into);
        self.push(Inst::Call {
            dsts: vec![dst],
            callee: Callee::Runtime(label),
            args,
        });
        Operand::Reg(dst)
    }

    /// Lowers a call to a builtin or a stone function, whose result is counted as `kind`. The
    /// call borrows its arguments, and temporaries among them are released after it.
    fn call(
        &mut self,
        name: &str,
        call: Span,
        args: &[Expr],
        into: Option<VReg>,
        kind: Option<RcKind>,
    ) -> Result<Operand, String> {
        match name {
            "print" | "eprint" => {
                // every argument is evaluated before anything prints, like the interpreter
                let mut values = Vec::new();
                for arg in args {
                    values.push((self.expr_flat(arg)?, self.type_of(arg)?));
                }
                // the whole line is built first, so a print that fails writes nothing
                let outer = self.runtime_call("stone.text_begin", vec![], None);
                let count = values.len();
                for (i, (leaves, ty)) in values.iter().enumerate() {
                    self.print_flat(ty, leaves, false);
                    if i + 1 < count {
                        self.print_char(' ');
                    }
                }
                let write = match name {
                    "print" => "stone.text_print",
                    _ => "stone.text_eprint",
                };
                self.push(Inst::Call {
                    dsts: vec![],
                    callee: Callee::Runtime(write),
                    args: vec![outer],
                });
                for value in values.into_iter().flat_map(|(leaves, _)| leaves) {
                    self.release_temp(value);
                }
                // print returns none
                Ok(self.finish(Operand::Imm(0), into))
            }
            "input" => {
                // no prompt is a null pointer
                let prompt = match args {
                    [prompt] => self.expr(prompt)?,
                    _ => Operand::Imm(0),
                };
                // a null line is the end of the input
                let line = self.runtime_call("stone.input", vec![prompt], None);
                self.release_temp(prompt);
                let (ok, err) = (self.tag_of(RESULT, "ok")?, self.tag_of(RESULT, "err")?);
                let (flat, dsts) = self.enum_dsts(into);
                let (read, ended, end) = (self.new_block(), self.new_block(), self.new_block());
                self.terminate(Terminator::CmpBranch {
                    cond: Cond::Ne,
                    float: false,
                    lhs: line,
                    rhs: Operand::Imm(0),
                    then: read,
                    otherwise: ended,
                });
                self.start(read);
                // the new line's reference goes to the ok
                self.branch_variant(&flat, &dsts, ok, vec![line], &[Some(RcKind::Str)]);
                self.jump(end);
                self.start(ended);
                let message = self.fresh();
                self.push(Inst::StrAddr {
                    dst: message,
                    text: END_OF_INPUT.to_string(),
                });
                self.push(Inst::Retain {
                    src: Operand::Reg(message),
                });
                self.branch_variant(
                    &flat,
                    &dsts,
                    err,
                    vec![Operand::Reg(message)],
                    &[Some(RcKind::Str)],
                );
                self.jump(end);
                self.start(end);
                Ok(self.enum_done(flat, dsts))
            }
            "eof" => Ok(self.runtime_call("stone.eof", vec![], into)),
            "byte" => {
                let value = self.expr(&args[0])?;
                self.check_byte(value);
                // an entry of a table of immortal bytes, which releasing never frees
                let result = self.runtime_call("stone.byte_value", vec![value], into);
                self.own(result, kind);
                Ok(result)
            }
            "args" => {
                let result = self.runtime_call("stone.args", vec![], into);
                self.own(result, kind);
                Ok(result)
            }
            "os.exit" => {
                let code = self.expr(&args[0])?;
                // it never returns, but the call is a statement like any other
                self.push(Inst::Call {
                    dsts: vec![],
                    callee: Callee::Runtime("stone.os_exit"),
                    args: vec![code],
                });
                Ok(self.finish(Operand::Imm(0), into))
            }
            _ if name.starts_with("math.") => self.math(name, args, into),
            "random.randint" => {
                let low = self.expr(&args[0])?;
                let high = self.expr(&args[1])?;
                let (empty, ok) = (self.new_block(), self.new_block());
                self.terminate(Terminator::CmpBranch {
                    cond: Cond::Gt,
                    float: false,
                    lhs: low,
                    rhs: high,
                    then: empty,
                    otherwise: ok,
                });
                self.start(empty);
                self.terminate(Terminator::Fail(
                    random::EMPTY_RANGE.to_string(),
                    Vec::new(),
                ));
                self.start(ok);
                // wraps to 0, which the runtime takes as 2^64, for the whole range of ints
                let span = self.fresh();
                self.push(Inst::Binary {
                    op: BinOp::Sub,
                    dst: span,
                    lhs: high,
                    rhs: low,
                });
                self.push(Inst::Binary {
                    op: BinOp::Add,
                    dst: span,
                    lhs: Operand::Reg(span),
                    rhs: Operand::Imm(1),
                });
                let offset =
                    self.runtime_call("stone.random_below", vec![Operand::Reg(span)], None);
                let dst = self.dst(into);
                self.push(Inst::Binary {
                    op: BinOp::Add,
                    dst,
                    lhs: low,
                    rhs: offset,
                });
                Ok(Operand::Reg(dst))
            }
            "random.choice" => {
                let list = self.list_operand(&args[0], &[])?;
                let len = self.fresh();
                self.push(Inst::ListLen { dst: len, list });
                let (empty, ok) = (self.new_block(), self.new_block());
                self.terminate(Terminator::CmpBranch {
                    cond: Cond::Eq,
                    float: false,
                    lhs: Operand::Reg(len),
                    rhs: Operand::Imm(0),
                    then: empty,
                    otherwise: ok,
                });
                self.start(empty);
                self.terminate(Terminator::Fail(
                    random::EMPTY_CHOICE.to_string(),
                    Vec::new(),
                ));
                self.start(ok);
                let index = self.runtime_call("stone.random_below", vec![Operand::Reg(len)], None);
                let dst = self.dst(into);
                self.push(Inst::ListGet {
                    dst,
                    list,
                    index,
                    offset: 0,
                });
                // the element gets a reference of its own, as when a subscript reads it
                if kind.is_some() {
                    self.push(Inst::Retain {
                        src: Operand::Reg(dst),
                    });
                    self.own(Operand::Reg(dst), kind);
                }
                self.release_temp(list);
                Ok(Operand::Reg(dst))
            }
            "time.sleep" => {
                let mut seconds = self.expr(&args[0])?;
                if self.type_of(&args[0])? == Type::Int {
                    let converted = self.fresh();
                    self.push(Inst::IntToFloat {
                        dst: converted,
                        src: seconds,
                    });
                    seconds = Operand::Reg(converted);
                }
                self.push(Inst::Call {
                    dsts: vec![],
                    callee: Callee::Runtime("stone.time_sleep"),
                    args: vec![seconds],
                });
                // sleep returns none
                Ok(self.finish(Operand::Imm(0), into))
            }
            "os.env" => {
                let name = self.expr(&args[0])?;
                let value = self.runtime_call("stone.os_env", vec![name], None);
                self.release_temp(name);
                // the routine gives a new string, or 0 when the variable is not set
                Ok(
                    self.option_if((Cond::Ne, value, Operand::Imm(0)), into, |_| {
                        vec![(value, Some(RcKind::Str))]
                    }),
                )
            }
            "os.random_bytes" => {
                let count = self.expr(&args[0])?;
                self.fail_unless_with(
                    Cond::Ge,
                    count,
                    Operand::Imm(0),
                    crate::stdlib::os::RANDOM_COUNT,
                    vec![count],
                );
                let result = self.runtime_call("stone.os_random_bytes", vec![count], into);
                self.own(result, kind);
                Ok(result)
            }
            "gui_sys.on_windows" | "net_sys.on_windows" | "gpu_sys.on_windows" => {
                let windows = self.context.os == Os::Windows;
                Ok(self.finish(Operand::Imm(windows as i64), into))
            }
            "gpu_sys.simulated" => {
                let simulated = self.context.gpu_launch == Launch::Simulated;
                Ok(self.finish(Operand::Imm(simulated as i64), into))
            }
            "gui_sys.gpu" => {
                let gpu = self.gui_gpu();
                Ok(self.finish(Operand::Imm(gpu as i64), into))
            }
            "thread_sys.spawn" => self.task_spawn(&args[0], into),
            "thread_sys.join" => {
                let values = self.task_join(call, &args[0])?;
                Ok(match values[..] {
                    [] => self.finish(Operand::Imm(0), into),
                    [value] => self.finish(value, into),
                    _ => self.flat_result(values),
                })
            }
            "thread_sys.done" => {
                let task = self.expr(&args[0])?;
                let done = self.runtime_call("stone.task_done", vec![task], into);
                self.release_temp(task);
                Ok(done)
            }
            _ if let Some(label) = module_routine(name) => {
                let mut values = Vec::new();
                for arg in args {
                    values.push(self.expr(arg)?);
                }
                let result = self.runtime_call(label, values.clone(), into);
                for value in values {
                    self.release_temp(value);
                }
                self.own(result, kind);
                Ok(result)
            }
            _ => Ok(self.user_call(name, call, args, into, &[kind])?[0]),
        }
    }

    /// Calls a function of an `impl` block as `method` resolved `call`, returning one value for
    /// each value of the result: an associated function with `args`, or a method with `receiver`
    /// as `self` and then `args`. A method that does not change `self` borrows the receiver, and
    /// one that does changes it, as [`Lowerer::changing_call`] lowers.
    fn struct_call(
        &mut self,
        call: &Expr,
        method: &Method,
        receiver: &Expr,
        args: &[Expr],
        into: Option<VReg>,
    ) -> Result<Vec<Operand>, String> {
        let kinds = self.leaf_kinds(call)?;
        let function = match &method.implementations {
            // through a bound, the receiver's type in this copy picks the method
            Some(_) => {
                let ty = self
                    .span_type(receiver.span)
                    .ok_or("receiver has no type")?;
                // a trait value calls the method of the type of what it holds, through its table
                if let Type::Trait(trait_) = &ty {
                    return self.trait_value_call(method, trait_, receiver, args, into, &kinds);
                }
                let trait_args: Vec<Type> =
                    method.trait_args.iter().map(|a| self.fill(a)).collect();
                // a number, a string, or a type compared part by part has the builtin method
                if matches!(method.function.as_str(), "eq.eq" | "ord.cmp")
                    && method.resolve(&ty, &trait_args, &[]).is_none()
                {
                    let name = method.function.rsplit('.').next().unwrap_or_default();
                    let value = self.method(receiver, name, args, into, kinds[0])?;
                    return Ok(vec![value]);
                }
                if let Some(trait_) = builtin_operand(&method.function, &ty) {
                    let value = self.builtin_operator(trait_, &ty, receiver, args.first(), into)?;
                    return Ok(vec![value]);
                }
                self.bound_function(call.span, method, &ty, &trait_args)?
            }
            None => method.function.clone(),
        };
        let function = function.as_str();
        if !method.receiver {
            return self.user_call(function, call.span, args, into, &kinds);
        }
        if !method.changes {
            let mut all = Vec::with_capacity(args.len() + 1);
            all.push(receiver.clone());
            all.extend(args.iter().cloned());
            // the prelude's `clamp` gives first whether its bounds are in order
            if function == PRELUDE_CLAMP {
                let mut counted = vec![None];
                counted.extend(&kinds);
                let values = self.user_call(function, call.span, &all, None, &counted)?;
                self.fail_unless(Cond::Ne, values[0], Operand::Imm(0), CLAMP_RANGE);
                return Ok(values[1..].to_vec());
            }
            return self.user_call(function, call.span, &all, into, &kinds);
        }
        self.changing_call((function, call.span), receiver, args, into, &kinds)
    }

    /// Returns the function the call through a bound at `call` calls for a receiver of `ty`, the
    /// bound's type arguments being `trait_args` in this copy, requesting its copy and leaving
    /// its label in [`Lowerer::dispatched`] for the call.
    fn bound_function(
        &mut self,
        call: Span,
        method: &Method,
        ty: &Type,
        trait_args: &[Type],
    ) -> Result<String, String> {
        // the method's own type arguments come after `Self` and the bound's
        let own: Vec<Type> = self
            .context
            .instances
            .get(&call)
            .map(|instance| {
                let skip = (1 + trait_args.len()).min(instance.args.len());
                instance.args[skip..].iter().map(|a| self.fill(a)).collect()
            })
            .unwrap_or_default();
        let (function, args) = method.resolve(ty, trait_args, &own).ok_or_else(|| {
            format!(
                "'{ty}' does not implement the trait of '{}'",
                method.function
            )
        })?;
        let label = match args.is_empty() {
            true => function.clone(),
            false => self.request(Instance {
                function: function.clone(),
                args,
            }),
        };
        self.dispatched = Some((call, label));
        Ok(function)
    }

    /// Lowers the operator trait method `trait_` on `receiver`, a number or a string of type
    /// `ty`, and `arg`, if any, as the builtin operation, as in `x.add(y)` or `x + y` in the
    /// copy of `fn total[T: add[T]]` for `int`.
    fn builtin_operator(
        &mut self,
        trait_: &str,
        ty: &Type,
        receiver: &Expr,
        arg: Option<&Expr>,
        into: Option<VReg>,
    ) -> Result<Operand, String> {
        let lhs = self.expr(receiver)?;
        match (trait_operator(trait_), arg) {
            (Some(op), Some(arg)) => {
                let rhs = self.expr(arg)?;
                Ok(self.binary(op, ty, lhs, rhs, into))
            }
            (None, None) => {
                let dst = self.dst(into);
                self.push(match ty {
                    _ if trait_ == INVERT => Inst::Binary {
                        op: BinOp::Xor,
                        dst,
                        lhs,
                        rhs: Operand::Imm(-1),
                    },
                    Type::Float => Inst::FloatNeg { dst, src: lhs },
                    _ => Inst::Neg { dst, src: lhs },
                });
                Ok(Operand::Reg(dst))
            }
            _ => Err(format!("'{trait_}' takes the wrong operands")),
        }
    }

    /// Calls the impl that the augmented assignment at `span` resolved its operator to, with
    /// `this`, the borrowed values of the target's old value, of type `ty` and counted as
    /// `kinds`, as `self`, and `value` after them, returning the new value's values, each a
    /// temporary that owns its reference.
    ///
    /// For example, `vs[i] += w` reads the slots of `vs[i]`, then calls `V.add..V` with them and
    /// `w`'s values.
    fn operator_impl_call(
        &mut self,
        span: Span,
        method: &Method,
        ty: &Type,
        (this, kinds): (Vec<Operand>, &[Option<RcKind>]),
        value: &Expr,
    ) -> Result<Vec<Operand>, String> {
        let function = match &method.implementations {
            Some(_) => {
                let trait_args: Vec<Type> =
                    method.trait_args.iter().map(|a| self.fill(a)).collect();
                self.bound_function(span, method, ty, &trait_args)?
            }
            None => method.function.clone(),
        };
        let args = std::slice::from_ref(value);
        // taken first, so that no call in the value moves what it reads
        let movable = std::mem::take(&mut self.movable);
        let (label, bound) = self.specialized_label(&function, span, args, 1);
        let values = match bound.contains(&0) {
            true => self.bound_values(value)?,
            false => self.expr_flat(value)?,
        };
        let values = vec![values];
        let given = self.give_references(&function, args, &values, &movable, 1)?;
        // the old value stays where it is until the new one replaces it
        if self
            .context
            .owned_params
            .get(function.as_str())
            .is_some_and(|owned| owned.first() == Some(&true))
        {
            for (&value, kind) in this.iter().zip(kinds) {
                if kind.is_some() {
                    self.push(Inst::Retain { src: value });
                }
            }
        }
        let dsts: Vec<VReg> = kinds.iter().map(|_| self.fresh()).collect();
        self.push(Inst::Call {
            dsts: dsts.clone(),
            callee: Callee::User(label),
            args: [this, values.concat()].concat(),
        });
        for (value, given) in values
            .into_iter()
            .flatten()
            .zip(given.into_iter().flatten())
        {
            if !given {
                self.release_temp(value);
            }
        }
        let results: Vec<Operand> = dsts.into_iter().map(Operand::Reg).collect();
        for (&result, &kind) in results.iter().zip(kinds) {
            self.own(result, kind);
        }
        Ok(results)
    }

    /// Calls `function`, a method that changes `self`, on `receiver`, a variable or a place in
    /// one, returning one value for each of `kinds`, how the result's values are counted.
    ///
    /// As for `append`, the receiver's indexes are evaluated, then the arguments, then every list
    /// on the way to the receiver is made unique. The receiver's values then move into the call,
    /// which returns them changed after its result, and are stored back where they came from.
    /// A global the method may read keeps its values while it runs, so they are retained
    /// instead, and the old ones released once the new ones are stored.
    fn changing_call(
        &mut self,
        (function, call): (&str, Span),
        receiver: &Expr,
        args: &[Expr],
        into: Option<VReg>,
        kinds: &[Option<RcKind>],
    ) -> Result<Vec<Operand>, String> {
        let Some((root, _)) = place(receiver) else {
            return Err("only a value in a variable can be changed".to_string());
        };
        // the receiver moves in, so the function must own it, as one that assigns it does
        if self
            .context
            .owned_params
            .get(function)
            .is_some_and(|owned| owned.first() != Some(&true))
        {
            return Err(format!(
                "'{function}' changes its receiver, so it must own it"
            ));
        }
        // taken first, so that no call among the arguments moves what a later one reads, and
        // never the receiver, which moves into the call apart
        let mut movable = std::mem::take(&mut self.movable);
        movable.retain(|name| variable_of(name) != root);
        let (label, bound) = self.specialized_label(function, call, args, 1);
        let indexes = self.place_indexes(receiver)?;
        let mut values = Vec::new();
        for (i, arg) in args.iter().enumerate() {
            match bound.contains(&i) {
                true => values.push(self.bound_values(arg)?),
                false => values.push(self.expr_flat(arg)?),
            }
        }
        let given = self.give_references(function, args, &values, &movable, 1)?;
        let location = self.locate(receiver, &indexes)?;
        let this = self.location_values(&location);
        let this_kinds = self.leaf_kinds(receiver)?;
        let keep = self.name.is_none() && self.context.global_reads[function].contains(root);
        if keep {
            for (&value, kind) in this.iter().zip(&this_kinds) {
                if kind.is_some() {
                    self.push(Inst::Retain { src: value });
                }
            }
        }
        let mut dsts = vec![self.dst(into)];
        dsts.extend((1..kinds.len() + this.len()).map(|_| self.fresh()));
        let mut call_args = this.clone();
        call_args.extend(values.iter().flatten());
        self.push(Inst::Call {
            dsts: dsts.clone(),
            callee: Callee::User(label),
            args: call_args,
        });
        for (value, given) in values
            .into_iter()
            .flatten()
            .zip(given.into_iter().flatten())
        {
            if !given {
                self.release_temp(value);
            }
        }
        let (results, changed) = dsts.split_at(kinds.len());
        let changed: Vec<Operand> = changed.iter().map(|&reg| Operand::Reg(reg)).collect();
        // moved, the old values are the call's, so only kept ones are released
        let stored_kinds = match keep {
            true => this_kinds,
            false => vec![None; this.len()],
        };
        self.store_location(location, &changed, &stored_kinds);
        let results: Vec<Operand> = results.iter().map(|&reg| Operand::Reg(reg)).collect();
        for (&result, &kind) in results.iter().zip(kinds) {
            self.own(result, kind);
        }
        Ok(results)
    }

    /// Makes a function value of the stone function `name`, of the type at `span`, which calls
    /// its copy `copy`: the immortal value of the code [`Helper::FunctionValue`] describes,
    /// borrowed, as a literal is.
    ///
    /// For example, `double` is `v1 = fn_static stone.fn_value.double`.
    fn function_value(
        &mut self,
        name: &str,
        copy: &str,
        span: Span,
        into: Option<VReg>,
    ) -> Result<Operand, String> {
        let label = self.function_code(name, copy, span, vec![])?;
        let dst = self.dst(into);
        self.push(Inst::FunctionStatic { dst, label });
        Ok(Operand::Reg(dst))
    }

    /// Returns the values a call passes for `arg`, given to a parameter its callee's copy binds:
    /// none for a function, and the copies a closure holds, which the copy takes in its place,
    /// whether `arg` makes the closure or names a parameter this copy binds to one.
    fn bound_values(&mut self, arg: &Expr) -> Result<Vec<Operand>, String> {
        match &arg.kind {
            ExprKind::Closure { captures, .. } => {
                let mut values = Vec::new();
                for capture in captures {
                    values.extend(self.expr_flat(capture)?);
                }
                Ok(values)
            }
            ExprKind::Name { id, .. } => {
                Ok(self.bound_captures.get(id).cloned().unwrap_or_default())
            }
            _ => Ok(vec![]),
        }
    }

    /// Returns the label of the code of a function value of type at `span` that calls `copy`,
    /// the copy of the stone function `name`, holding copies of types `captures` (see
    /// [`Helper::FunctionValue`]).
    fn function_code(
        &mut self,
        name: &str,
        copy: &str,
        span: Span,
        captures: Vec<Type>,
    ) -> Result<String, String> {
        let Some(Type::Function { params, ret }) = self.span_type(span) else {
            return Err(format!("'{name}' has no function type here"));
        };
        let owned = self
            .context
            .owned_params
            .get(name)
            .cloned()
            .unwrap_or_default();
        Ok(self.helper(Helper::FunctionValue {
            function: copy.to_string(),
            captures,
            owned,
            params,
            ret: *ret,
        }))
    }

    /// Makes the closure at `span` of the lambda's function `function`, which holds copies of
    /// `captures`, read in turn: a new value with a count of 1, laid out as an enum value whose
    /// tag is the address of its code and whose slots are the copies.
    ///
    /// For example, `|x| x > limit` is `v2 = fn_addr stone.fn_value.lambda.2.12`,
    /// `v3 = call stone.enum_new(v2, 0, 1)`, and `field_init v3[0], v1`.
    fn closure(
        &mut self,
        function: &str,
        captures: &[Expr],
        span: Span,
        into: Option<VReg>,
    ) -> Result<Operand, String> {
        let mut types = vec![];
        for capture in captures {
            let ty = self
                .span_type(capture.span)
                .ok_or_else(|| "a captured value has no type".to_string())?;
            types.push(ty);
        }
        let copy = self.callee_label(function, span);
        let mut values = Vec::new();
        let mut given = Vec::new();
        for capture in captures {
            let flat = self.expr_flat(capture)?;
            // a variable read here for the last time gives the closure its own references
            let moves = matches!(&capture.kind, ExprKind::Name { id, .. }
                if self.closure_moves.contains(id));
            for (value, source) in flat.iter().zip(self.flat_sources(capture)) {
                let local = source.as_ref().and_then(|s| self.locals.get(s)).copied();
                given.push(match local {
                    Some(local)
                        if moves
                            && *value == Operand::Reg(local)
                            && self.counted_locals.iter().any(|(reg, _)| *reg == local) =>
                    {
                        self.moved_locals.insert(local)
                    }
                    _ => false,
                });
            }
            values.extend(flat);
        }
        self.closure_of((function, &copy), span, types, values, &given, into)
    }

    /// Makes the closure at `span` of the lambda's function `function`, whose copy is `copy`,
    /// holding `values`, the values of copies of types `types`, as [`Lowerer::closure`] does,
    /// retaining each counted one but those `given` says a moved variable gave it.
    fn closure_of(
        &mut self,
        (function, copy): (&str, &str),
        span: Span,
        types: Vec<Type>,
        values: Vec<Operand>,
        given: &[bool],
        into: Option<VReg>,
    ) -> Result<Operand, String> {
        let kinds: Vec<Option<RcKind>> = types
            .iter()
            .flat_map(|ty| self.leaves(ty))
            .map(|leaf| RcKind::of(&leaf))
            .collect();
        let label = self.function_code(function, copy, span, types)?;
        // the closure keeps a reference to what it holds, which a moved variable gave it
        for (i, (&value, &kind)) in values.iter().zip(&kinds).enumerate() {
            if !given.get(i).copied().unwrap_or(false) {
                self.take(value, kind);
            }
        }
        let code = self.fresh();
        self.push(Inst::FunctionAddress { dst: code, label });
        let dst = self.fresh();
        self.new_object(dst, Operand::Reg(code), values, &kinds);
        self.own(Operand::Reg(dst), Some(RcKind::Enum));
        Ok(self.finish(Operand::Reg(dst), into))
    }

    /// Lowers `expr`, whose value becomes a trait value as `coercion` says, to that trait value:
    /// a new one holding the value, owned, or the value itself if it is a trait value already,
    /// as a type parameter of this copy may be.
    ///
    /// For example, `Circle(r=1.0)` given to a parameter of type `Shape` is an object whose tag
    /// is `stone.table.Shape.Circle` and whose one slot holds `1.0`.
    fn coerce(&mut self, expr: &Expr, coercion: &Coercion) -> Result<Operand, String> {
        let source = self.fill(&coercion.source);
        let outer = self.uncoerced.replace((expr.span, source.clone()));
        let values = self.expr_flat(expr);
        self.uncoerced = outer;
        let values = values?;
        if let Type::Trait(_) = source {
            return values
                .first()
                .copied()
                .ok_or_else(|| "a trait value is one value".to_string());
        }
        self.trait_value(&coercion.trait_, &source, values)
    }

    /// Makes a trait value of `trait_` holding `values`, the values of a value of type `ty`, each
    /// of which it keeps a reference to: a temporary's own, else a new one.
    fn trait_value(
        &mut self,
        trait_: &str,
        ty: &Type,
        values: Vec<Operand>,
    ) -> Result<Operand, String> {
        let kinds: Vec<Option<RcKind>> = self.leaves(ty).iter().map(RcKind::of).collect();
        if kinds.len() != values.len() {
            return Err(format!(
                "a value of {ty} is {} values, not {}",
                kinds.len(),
                values.len()
            ));
        }
        let label = self.table(trait_, ty)?;
        for (&value, &kind) in values.iter().zip(&kinds) {
            self.take(value, kind);
        }
        let table = self.fresh();
        self.push(Inst::FunctionAddress { dst: table, label });
        let dst = self.fresh();
        self.new_object(dst, Operand::Reg(table), values, &kinds);
        self.own(Operand::Reg(dst), Some(RcKind::Enum));
        Ok(Operand::Reg(dst))
    }

    /// Returns the label of the table of the methods of `trait_` for values of type `ty`, which
    /// every trait value of `trait_` holding such a value has as its tag, asking for the table
    /// and its entries to be made: a jump to each, [`TABLE_ENTRY`] bytes apart, the printers
    /// first and then each method in the order of [`Analysis::trait_values`].
    ///
    /// For example, `Shape` for `Circle` is `stone.table.Shape.Circle`.
    fn table(&self, trait_: &str, ty: &Type) -> Result<String, String> {
        let label = format!("stone.table.{trait_}.{}", mangle(ty));
        if self
            .context
            .tables
            .borrow()
            .iter()
            .any(|(l, _)| *l == label)
        {
            return Ok(label);
        }
        let methods = self
            .context
            .trait_values
            .get(trait_)
            .ok_or_else(|| format!("'{trait_}' is no type of values"))?;
        let mut entries = vec![
            self.helper(Helper::TraitPrint {
                ty: ty.clone(),
                nested: false,
            }),
            self.helper(Helper::TraitPrint {
                ty: ty.clone(),
                nested: true,
            }),
        ];
        for index in 0..methods.len() {
            entries.push(self.helper(Helper::TraitMethod {
                trait_: trait_.to_string(),
                ty: ty.clone(),
                index,
            }));
        }
        self.context
            .tables
            .borrow_mut()
            .push((label.clone(), entries));
        Ok(label)
    }

    /// Returns a vreg holding the address of entry `entry` of the table of the trait value
    /// `value`, which its tag is the address of.
    fn table_entry(&mut self, value: Operand, entry: usize) -> VReg {
        let table = self.fresh();
        self.push(Inst::EnumTag { dst: table, value });
        if entry == 0 {
            return table;
        }
        let code = self.fresh();
        self.push(Inst::Binary {
            op: BinOp::Add,
            dst: code,
            lhs: Operand::Reg(table),
            rhs: Operand::Imm((entry * TABLE_ENTRY) as i64),
        });
        code
    }

    /// Lowers the call `call` of `method` of `trait_` on the trait value `receiver`, which calls
    /// the method of the type of the value it holds through its table, borrowing the receiver
    /// and every argument, unless the method changes `self`: then the receiver moves into the
    /// call, which gives back a new trait value for its place after its own result.
    fn trait_value_call(
        &mut self,
        method: &Method,
        trait_: &str,
        receiver: &Expr,
        args: &[Expr],
        into: Option<VReg>,
        kinds: &[Option<RcKind>],
    ) -> Result<Vec<Operand>, String> {
        let name = method.function.rsplit('.').next().unwrap_or_default();
        let methods = self
            .context
            .trait_values
            .get(trait_)
            .ok_or_else(|| format!("'{trait_}' is no type of values"))?;
        let index = methods
            .iter()
            .position(|m| m.name == name)
            .ok_or_else(|| format!("'{trait_}' has no method '{name}'"))?;
        let entry = TABLE_METHODS + index;
        // nothing moves into a call that borrows, nor into a call among the arguments
        self.movable.clear();
        if !methods[index].method.changes {
            let value = self.expr(receiver)?;
            let mut values = vec![vec![value]];
            for arg in args {
                values.push(self.expr_flat(arg)?);
            }
            let code = self.table_entry(value, entry);
            let mut dsts = vec![self.dst(into)];
            dsts.extend((1..kinds.len()).map(|_| self.fresh()));
            self.push(Inst::Call {
                dsts: dsts.clone(),
                callee: Callee::Value(Operand::Reg(code)),
                args: values.concat(),
            });
            for value in values.into_iter().flatten() {
                self.release_temp(value);
            }
            let results: Vec<Operand> = dsts.into_iter().map(Operand::Reg).collect();
            for (&result, &kind) in results.iter().zip(kinds) {
                self.own(result, kind);
            }
            return Ok(results);
        }
        let Some((root, _)) = place(receiver) else {
            return Err("only a value in a variable can be changed".to_string());
        };
        let indexes = self.place_indexes(receiver)?;
        let mut values = Vec::new();
        for arg in args {
            values.push(self.expr_flat(arg)?);
        }
        let location = self.locate(receiver, &indexes)?;
        let this = self.location_values(&location);
        let [value] = this.as_slice() else {
            return Err("a trait value is one value".to_string());
        };
        let value = *value;
        // a global that a method of any type may read keeps its own value while the call runs
        let reads = |function: &str| {
            self.context
                .global_reads
                .get(function)
                .is_some_and(|reads| reads.contains(root))
        };
        let keep = self.name.is_none()
            && (reads(&method.function)
                || methods[index]
                    .method
                    .implementations
                    .iter()
                    .flatten()
                    .any(|i| reads(&i.function)));
        if keep {
            self.push(Inst::Retain { src: value });
        }
        let code = self.table_entry(value, entry);
        let mut dsts = vec![self.dst(into)];
        dsts.extend((1..kinds.len() + 1).map(|_| self.fresh()));
        let mut call_args = vec![value];
        call_args.extend(values.iter().flatten());
        self.push(Inst::Call {
            dsts: dsts.clone(),
            callee: Callee::Value(Operand::Reg(code)),
            args: call_args,
        });
        for value in values.into_iter().flatten() {
            self.release_temp(value);
        }
        let (results, changed) = dsts.split_at(kinds.len());
        let changed: Vec<Operand> = changed.iter().map(|&reg| Operand::Reg(reg)).collect();
        // moved, the old value is the call's, so only a kept one is released
        let stored_kinds = match keep {
            true => vec![Some(RcKind::Enum)],
            false => vec![None],
        };
        self.store_location(location, &changed, &stored_kinds);
        let results: Vec<Operand> = results.iter().map(|&reg| Operand::Reg(reg)).collect();
        for (&result, &kind) in results.iter().zip(kinds) {
            self.own(result, kind);
        }
        Ok(results)
    }

    /// Makes the entry of a table that [`Helper::TraitPrint`] describes, which takes a trait
    /// value holding a value of type `ty` and the print depth, and prints the value, quoting
    /// strings if `nested`, as `print` does inside a list.
    fn trait_printer(mut self, ty: &Type, nested: bool) -> Result<Function, String> {
        let entry = self.new_block();
        self.start(entry);
        let value = self.fresh();
        let depth = self.fresh();
        // a trait value is no level of its own, as in the interpreter
        self.print_depth = Operand::Reg(depth);
        let leaves = self.held_values(Operand::Reg(value), ty);
        self.print_flat(ty, &leaves, nested);
        self.terminate(Terminator::Return(vec![]));
        Ok(Function {
            name: self.name.clone(),
            params: vec![value, depth],
            blocks: self.layout(),
            vreg_count: self.vreg_count,
            helper: true,
            inlined: Vec::new(),
            preconditions: Vec::new(),
        })
    }

    /// Reads the values a trait value `value` holds, those of a value of type `ty`, borrowed.
    fn held_values(&mut self, value: Operand, ty: &Type) -> Vec<Operand> {
        (0..self.leaves(ty).len())
            .map(|slot| {
                let dst = self.fresh();
                self.push(Inst::FieldGet { dst, value, slot });
                Operand::Reg(dst)
            })
            .collect()
    }

    /// Makes the entry of a table that [`Helper::TraitMethod`] describes, which takes a trait
    /// value holding a value of type `ty` and the method's arguments and calls the method of
    /// `ty`: the copy of its function, or of the trait's default, or, for `display` of a type
    /// without its own, the builtin. One that changes `self` takes the trait value, gives back
    /// what the method returns and then a new trait value holding the changed value.
    fn trait_method_thunk(
        mut self,
        trait_: &str,
        ty: &Type,
        index: usize,
    ) -> Result<Function, String> {
        let method = self
            .context
            .trait_values
            .get(trait_)
            .and_then(|methods| methods.get(index))
            .ok_or_else(|| format!("'{trait_}' has no method {index}"))?;
        let Some((function, copy)) = method.method.resolve(ty, &[], &[]) else {
            if method.name != DISPLAY {
                return Err(format!("{ty} does not implement '{trait_}'"));
            }
            // a type without its own `display` is written as `print` writes it
            let entry = self.new_block();
            self.start(entry);
            let value = self.fresh();
            let leaves = self.held_values(Operand::Reg(value), ty);
            let text = self.display_values(ty, &leaves)?;
            self.terminate(Terminator::Return(vec![text]));
            return Ok(Function {
                name: self.name.clone(),
                params: vec![value],
                blocks: self.layout(),
                vreg_count: self.vreg_count,
                helper: true,
                inlined: Vec::new(),
                preconditions: Vec::new(),
            });
        };
        let label = match copy.is_empty() {
            true => function.clone(),
            false => self.request(Instance {
                function: function.clone(),
                args: copy,
            }),
        };
        let owned = self
            .context
            .owned_params
            .get(&function)
            .cloned()
            .unwrap_or_default();
        if !method.method.changes {
            return self.function_value_thunk(
                &label,
                std::slice::from_ref(ty),
                &owned,
                &method.params,
                &method.ret,
            );
        }
        let entry = self.new_block();
        self.start(entry);
        let value = self.fresh();
        let mut taken = vec![value];
        let table = self.fresh();
        self.push(Inst::EnumTag {
            dst: table,
            value: Operand::Reg(value),
        });
        let kinds: Vec<Option<RcKind>> = self.leaves(ty).iter().map(RcKind::of).collect();
        let mut args = self.held_values(Operand::Reg(value), ty);
        // a trait value nothing else holds is changed in place: the method takes its values
        // moved out and its results go back into the same object
        let unique = self.runtime_call("stone.enum_unique", vec![Operand::Reg(value)], None);
        let (shared, moved, call) = (self.new_block(), self.new_block(), self.new_block());
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Eq,
            float: false,
            lhs: unique,
            rhs: Operand::Imm(0),
            then: shared,
            otherwise: moved,
        });
        // the method owns the value it changes, so it gets a reference to each of its values
        // before the trait value, which this owns, goes
        self.start(shared);
        for (&leaf, kind) in args.iter().zip(&kinds) {
            if kind.is_some() {
                self.push(Inst::Retain { src: leaf });
            }
        }
        self.push(Inst::Release {
            src: Operand::Reg(value),
            kind: RcKind::Enum,
        });
        self.terminate(Terminator::Jump(call));
        self.start(moved);
        self.terminate(Terminator::Jump(call));
        self.start(call);
        for (k, param) in method.params.iter().enumerate() {
            let owns = owned.get(1 + k).copied().unwrap_or(false);
            for leaf in self.leaves(param) {
                let reg = self.fresh();
                taken.push(reg);
                if owns && RcKind::of(&leaf).is_some() {
                    self.push(Inst::Retain {
                        src: Operand::Reg(reg),
                    });
                }
                args.push(Operand::Reg(reg));
            }
        }
        let results: Vec<VReg> = self
            .leaves(&method.ret)
            .iter()
            .map(|_| self.fresh())
            .collect();
        let changed: Vec<VReg> = kinds.iter().map(|_| self.fresh()).collect();
        self.push(Inst::Call {
            dsts: [results.clone(), changed.clone()].concat(),
            callee: Callee::User(label),
            args,
        });
        let changed: Vec<Operand> = changed.into_iter().map(Operand::Reg).collect();
        let results: Vec<Operand> = results.into_iter().map(Operand::Reg).collect();
        let (rebuilt, stored) = (self.new_block(), self.new_block());
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Eq,
            float: false,
            lhs: unique,
            rhs: Operand::Imm(0),
            then: rebuilt,
            otherwise: stored,
        });
        self.start(rebuilt);
        let dst = self.fresh();
        self.new_object(dst, Operand::Reg(table), changed.clone(), &kinds);
        self.terminate(Terminator::Return(
            [results.clone(), vec![Operand::Reg(dst)]].concat(),
        ));
        self.start(stored);
        for (slot, src) in changed.into_iter().enumerate() {
            self.push(Inst::FieldInit {
                value: Operand::Reg(value),
                slot,
                src,
            });
        }
        self.terminate(Terminator::Return(
            [results, vec![Operand::Reg(value)]].concat(),
        ));
        Ok(Function {
            name: self.name.clone(),
            params: taken,
            blocks: self.layout(),
            vreg_count: self.vreg_count,
            helper: true,
            inlined: Vec::new(),
            preconditions: Vec::new(),
        })
    }

    /// Makes the function [`Helper::FunctionValue`] describes, which takes the function value
    /// and then its own arguments, and calls `function` with the copies of types `captures` the
    /// value holds and then those arguments, retaining the counted values of each parameter
    /// `owned` says the function owns, and returns what it returns.
    /// Lowers `thread_sys.spawn(f)`: marks the globals tasks read as shared, then starts the
    /// task with the helper that calls `f` and keeps what it returns, giving the task, owned.
    fn task_spawn(&mut self, f: &Expr, into: Option<VReg>) -> Result<Operand, String> {
        let Type::Function { ret, .. } = self.type_of(f)? else {
            return Err("only a function value runs as a task".to_string());
        };
        for name in self.context.task_globals {
            let Some(ty) = self.context.variables.get(&(None, name.clone())).cloned() else {
                continue;
            };
            let kinds = self.leaf_kinds_of(&ty);
            for (leaf, kind) in self.leaf_names(name).into_iter().zip(kinds) {
                if kind.is_none() || self.context.constant_globals.contains_key(&leaf) {
                    continue;
                }
                let value = self.fresh();
                self.push(Inst::LoadGlobal {
                    dst: value,
                    name: leaf,
                    checked: false,
                });
                self.push(Inst::Call {
                    dsts: vec![],
                    callee: Callee::Runtime("stone.share"),
                    args: vec![Operand::Reg(value), Operand::Imm(RcKind::code(kind))],
                });
            }
        }
        let value = self.expr(f)?;
        let label = self.helper(Helper::TaskEntry(*ret));
        let entry = self.fresh();
        self.push(Inst::FunctionAddress { dst: entry, label });
        let task = self.runtime_call("stone.task_spawn", vec![value, Operand::Reg(entry)], into);
        self.release_temp(value);
        self.own(task, Some(RcKind::Enum));
        Ok(task)
    }

    /// Lowers `thread_sys.join(t)` at `call`: waits for the task, and gives what its function
    /// returned, each value retained from the object the task keeps.
    fn task_join(&mut self, call: Span, task: &Expr) -> Result<Vec<Operand>, String> {
        let ty = self.span_type(call).ok_or("a join has no type")?;
        let handle = self.expr(task)?;
        let kept = self.runtime_call("stone.task_join", vec![handle], None);
        self.release_temp(handle);
        let kinds = match ty {
            Type::Unit => Vec::new(),
            _ => self.leaf_kinds_of(&ty),
        };
        let mut values = Vec::new();
        for (slot, kind) in kinds.into_iter().enumerate() {
            let dst = self.fresh();
            self.push(Inst::FieldGet {
                dst,
                value: kept,
                slot,
            });
            if kind.is_some() {
                self.push(Inst::Retain {
                    src: Operand::Reg(dst),
                });
            }
            self.own(Operand::Reg(dst), kind);
            values.push(Operand::Reg(dst));
        }
        Ok(values)
    }

    /// Makes the helper that runs a task whose function returns a value of type `ret`
    /// ([`Helper::TaskEntry`]): it calls the function value it takes, then moves what that
    /// returned into a new object, which it returns.
    fn task_entry(mut self, ret: &Type) -> Result<Function, String> {
        let entry = self.new_block();
        self.start(entry);
        let function = self.fresh();
        let kinds = match ret {
            Type::Unit => Vec::new(),
            _ => self.leaf_kinds_of(ret),
        };
        if kinds.len() > crate::stdlib::MAX_ELEMENT_VALUES {
            return Err(format!(
                "a task gives back more than {} values",
                crate::stdlib::MAX_ELEMENT_VALUES
            ));
        }
        let dsts: Vec<VReg> = kinds.iter().map(|_| self.fresh()).collect();
        // a function value's tag is its code, which takes the value first
        let code = self.fresh();
        self.push(Inst::EnumTag {
            dst: code,
            value: Operand::Reg(function),
        });
        self.push(Inst::Call {
            dsts: dsts.clone(),
            callee: Callee::Value(Operand::Reg(code)),
            args: vec![Operand::Reg(function)],
        });
        let result = match ret {
            Type::Unit => Operand::Imm(0),
            _ => {
                let kept = self.fresh();
                let values = dsts.into_iter().map(Operand::Reg).collect();
                self.new_object(kept, Operand::Imm(0), values, &kinds);
                Operand::Reg(kept)
            }
        };
        self.terminate(Terminator::Return(vec![result]));
        Ok(Function {
            name: self.name.clone(),
            params: vec![function],
            blocks: self.layout(),
            vreg_count: self.vreg_count,
            helper: true,
            inlined: Vec::new(),
            preconditions: Vec::new(),
        })
    }

    fn function_value_thunk(
        mut self,
        function: &str,
        captures: &[Type],
        owned: &[bool],
        params: &[Type],
        ret: &Type,
    ) -> Result<Function, String> {
        let entry = self.new_block();
        self.start(entry);
        let value = self.fresh();
        let mut taken = vec![value];
        for param in params {
            for _ in self.leaves(param) {
                taken.push(self.fresh());
            }
        }
        let (mut args, mut slot, mut given) = (Vec::new(), 0, taken[1..].iter());
        for (k, param) in captures.iter().chain(params).enumerate() {
            let owns = owned.get(k).copied().unwrap_or(false);
            for leaf in self.leaves(param) {
                let reg = match k < captures.len() {
                    true => {
                        let reg = self.fresh();
                        self.push(Inst::FieldGet {
                            dst: reg,
                            value: Operand::Reg(value),
                            slot,
                        });
                        slot += 1;
                        reg
                    }
                    false => *given
                        .next()
                        .ok_or("a function value takes too few values")?,
                };
                if owns && RcKind::of(&leaf).is_some() {
                    self.push(Inst::Retain {
                        src: Operand::Reg(reg),
                    });
                }
                args.push(reg);
            }
        }
        let dsts: Vec<VReg> = self.leaves(ret).iter().map(|_| self.fresh()).collect();
        self.push(Inst::Call {
            dsts: dsts.clone(),
            callee: Callee::User(function.to_string()),
            args: args.iter().map(|&reg| Operand::Reg(reg)).collect(),
        });
        self.terminate(Terminator::Return(
            dsts.into_iter().map(Operand::Reg).collect(),
        ));
        Ok(Function {
            name: self.name.clone(),
            params: taken,
            blocks: self.layout(),
            vreg_count: self.vreg_count,
            helper: true,
            inlined: Vec::new(),
            preconditions: Vec::new(),
        })
    }

    /// Calls the function value `func` evaluates to with `args`, returning one value for each of
    /// `kinds` as [`Lowerer::user_call`] does. The value is evaluated first, then the arguments,
    /// which the call borrows, since which function it calls is known only while it runs.
    fn value_call(
        &mut self,
        func: &Expr,
        call: Span,
        args: &[Expr],
        into: Option<VReg>,
        kinds: &[Option<RcKind>],
    ) -> Result<Vec<Operand>, String> {
        // a parameter this copy binds is called directly
        if let ExprKind::Name { id, .. } = &func.kind
            && let Some(bound) = self.constants.get(id).cloned()
        {
            self.dispatched = Some((call, bound.label));
            let leading = self.bound_captures.get(id).cloned().unwrap_or_default();
            return self.user_call_after(&bound.base, call, leading, args, into, kinds);
        }
        // nothing moves into a call that borrows, nor into a call among the arguments
        self.movable.clear();
        let function = self.expr(func)?;
        let mut values = vec![vec![function]];
        for arg in args {
            values.push(self.expr_flat(arg)?);
        }
        // the code takes the value itself first, where a closure finds its copies
        let code = self.fresh();
        self.push(Inst::EnumTag {
            dst: code,
            value: function,
        });
        let mut dsts = vec![self.dst(into)];
        dsts.extend((1..kinds.len()).map(|_| self.fresh()));
        self.push(Inst::Call {
            dsts: dsts.clone(),
            callee: Callee::Value(Operand::Reg(code)),
            args: values.concat(),
        });
        for value in values.into_iter().flatten() {
            self.release_temp(value);
        }
        let results: Vec<Operand> = dsts.into_iter().map(Operand::Reg).collect();
        for (&result, &kind) in results.iter().zip(kinds) {
            self.own(result, kind);
        }
        Ok(results)
    }

    /// Calls the stone function `name`, which returns one value for each of `kinds`, how each is
    /// counted: several for a tuple, the first in `into` if given. The call borrows its arguments,
    /// each tuple as its values, and temporaries among them are released after it.
    /// Lowers the conversion `call`, of `arg`, to its values: a builtin conversion, or a call
    /// of the function of an impl of `from` or `try_from`, which this copy's types pick for a
    /// type parameter. `kind` says how a value a builtin conversion gives is counted.
    fn conversion(
        &mut self,
        call: &Expr,
        conversion: &Conversion,
        arg: &Expr,
        into: Option<VReg>,
        kind: Option<RcKind>,
    ) -> Result<Vec<Operand>, String> {
        let target = self.fill(&conversion.target);
        let source = self.fill(&conversion.source);
        let converter = conversion
            .resolve(&target, &source)
            .ok_or_else(|| format!("cannot convert {source} to {target}"))?;
        let Converter::Function(function, copy) = converter else {
            if target == source {
                // every type converts from itself, whatever its values
                return match self.context.layouts.is_flat(&target) {
                    true => self.expr_flat(arg),
                    false => Ok(vec![self.expr(arg).map(|value| self.finish(value, into))?]),
                };
            }
            let kind = kind.or(RcKind::of(&self.type_of(call)?));
            return Ok(vec![self.builtin_conversion(
                (&target, &source),
                arg,
                into,
                kind,
            )?]);
        };
        // through a bound, the copy's target type picks its impl's function
        if conversion.function.is_none() {
            let label = match copy.is_empty() {
                true => function.clone(),
                false => self.request(Instance {
                    function: function.clone(),
                    args: copy,
                }),
            };
            self.dispatched = Some((call.span, label));
        }
        let kinds = self.leaf_kinds(call)?;
        self.user_call(
            &function,
            call.span,
            std::slice::from_ref(arg),
            into,
            &kinds,
        )
    }

    /// Lowers a builtin conversion of `arg`, a `source`, to a `target`, other than of a type to
    /// itself, its value counted as `kind`: a `try_from` gives a result.
    fn builtin_conversion(
        &mut self,
        (target, source): (&Type, &Type),
        arg: &Expr,
        into: Option<VReg>,
        kind: Option<RcKind>,
    ) -> Result<Operand, String> {
        let runtime = match (target, source) {
            (Type::Str, Type::Int) => "stone.str_int",
            (Type::Str, Type::Float) => "stone.str_float",
            (Type::Str, Type::Bool) => "stone.str_bool",
            (Type::Str, _) => return self.display(arg, into, kind),
            (Type::Int, Type::Str) => return self.parse_result(arg, into, "stone.parse_int"),
            (Type::Float, Type::Str) => return self.parse_result(arg, into, "stone.parse_float"),
            (Type::Float, Type::Int) => {
                let src = self.expr(arg)?;
                let dst = self.dst(into);
                self.push(Inst::IntToFloat { dst, src });
                return Ok(Operand::Reg(dst));
            }
            (Type::Int, Type::Float) => return self.float_to_int_result(arg, into),
            (Type::Bytes, _) => return self.bytes_result(arg, into),
            (set @ Type::Map(key, _), Type::List(_)) if set.is_set() => {
                let list = self.expr(arg)?;
                let result = self.new_set(key);
                self.each_element(list, 1, |this, position| {
                    let values = this.load_slots(list, position, 1, 0..1, &[None]);
                    this.map_put(result, values[0], key, &[], &[RcKind::of(key)]);
                    Ok(())
                })?;
                self.release_temp(list);
                self.own(result, Some(RcKind::List));
                return Ok(self.finish(result, into));
            }
            // a set's entries are laid out as a list of its elements, with an index the list
            // never reads
            (Type::List(_), set) if set.is_set() => {
                let set = self.expr(arg)?;
                self.close_up(set);
                self.take(set, Some(RcKind::List));
                let list = self.fresh();
                self.push(Inst::Copy {
                    dst: list,
                    src: set,
                });
                self.own(Operand::Reg(list), Some(RcKind::List));
                return Ok(self.finish(Operand::Reg(list), into));
            }
            _ => return Err(format!("cannot convert {source} to {target}")),
        };
        let src = self.expr(arg)?;
        let result = self.runtime_call(runtime, vec![src], into);
        self.release_temp(src);
        self.own(result, kind);
        Ok(result)
    }

    /// Lowers `int(s)` or `float(s)` of a string `arg` through `routine`, which gives the number
    /// and 0, or a new message and 1: `ok` of the number or `err` of the message, made here so a
    /// flat result needs no object.
    fn parse_result(
        &mut self,
        arg: &Expr,
        into: Option<VReg>,
        routine: &'static str,
    ) -> Result<Operand, String> {
        let text = self.expr(arg)?;
        let (value, failed) = (self.fresh(), self.fresh());
        self.push(Inst::Call {
            dsts: vec![value, failed],
            callee: Callee::Runtime(routine),
            args: vec![text],
        });
        self.release_temp(text);
        let (ok, err) = (self.tag_of(RESULT, "ok")?, self.tag_of(RESULT, "err")?);
        let (flat, dsts) = self.enum_dsts(into);
        let (holds, fails, end) = (self.new_block(), self.new_block(), self.new_block());
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Eq,
            float: false,
            lhs: Operand::Reg(failed),
            rhs: Operand::Imm(0),
            then: holds,
            otherwise: fails,
        });
        self.start(holds);
        self.branch_variant(&flat, &dsts, ok, vec![Operand::Reg(value)], &[None]);
        self.jump(end);
        self.start(fails);
        let message = self.fresh();
        self.push(Inst::Copy {
            dst: message,
            src: Operand::Reg(value),
        });
        self.branch_variant(
            &flat,
            &dsts,
            err,
            vec![Operand::Reg(message)],
            &[Some(RcKind::Str)],
        );
        self.jump(end);
        self.start(end);
        Ok(self.enum_done(flat, dsts))
    }

    /// Lowers `int(x)` of a float `arg`: `ok` of the int toward zero, or `err` if it is nan or
    /// out of range, which fails both of the range's comparisons.
    fn float_to_int_result(&mut self, arg: &Expr, into: Option<VReg>) -> Result<Operand, String> {
        let x = self.expr(arg)?;
        let (ok, err) = (self.tag_of(RESULT, "ok")?, self.tag_of(RESULT, "err")?);
        let (flat, dsts) = self.enum_dsts(into);
        let (above, fits, fails, end) = (
            self.new_block(),
            self.new_block(),
            self.new_block(),
            self.new_block(),
        );
        // -2^63 fits in an int but 2^63 does not
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Ge,
            float: true,
            lhs: x,
            rhs: Operand::Imm((i64::MIN as f64).to_bits() as i64),
            then: above,
            otherwise: fails,
        });
        self.start(above);
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Lt,
            float: true,
            lhs: x,
            rhs: Operand::Imm((-(i64::MIN as f64)).to_bits() as i64),
            then: fits,
            otherwise: fails,
        });
        self.start(fits);
        let whole = self.fresh();
        // the comparisons above leave only floats that fit
        self.push(Inst::FloatToInt {
            dst: whole,
            src: x,
            checked: false,
            rounding: Rounding::Zero,
        });
        self.branch_variant(&flat, &dsts, ok, vec![Operand::Reg(whole)], &[None]);
        self.jump(end);
        self.start(fails);
        let message = self.literal(math::FLOAT_TO_INT);
        self.branch_variant(&flat, &dsts, err, vec![message], &[Some(RcKind::Str)]);
        self.jump(end);
        self.start(end);
        Ok(self.enum_done(flat, dsts))
    }

    /// Lowers `bytes(xs)` of a list `arg`: `ok` of the bytes, or `err` naming the first value
    /// that is not a byte, as `byte out of range (value 300)`.
    fn bytes_result(&mut self, arg: &Expr, into: Option<VReg>) -> Result<Operand, String> {
        let values = self.expr(arg)?;
        // the routine gives where the first value that is not a byte is, or -1
        let bad = self.runtime_call("stone.bytes_check", vec![values], None);
        let (ok, err) = (self.tag_of(RESULT, "ok")?, self.tag_of(RESULT, "err")?);
        let (flat, dsts) = self.enum_dsts(into);
        let (holds, fails, end) = (self.new_block(), self.new_block(), self.new_block());
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Lt,
            float: false,
            lhs: bad,
            rhs: Operand::Imm(0),
            then: holds,
            otherwise: fails,
        });
        self.start(holds);
        let bytes = self.runtime_call("stone.bytes_from_list", vec![values], None);
        self.branch_variant(&flat, &dsts, ok, vec![bytes], &[Some(RcKind::Str)]);
        self.jump(end);
        self.start(fails);
        let value = self.fresh();
        self.push(Inst::ListGet {
            dst: value,
            list: values,
            index: bad,
            offset: 0,
        });
        // the message's pieces around the value, as `stdlib::fill` writes it
        let (before, after) = BYTE_RANGE.split_once("{}").ok_or("a message with a hole")?;
        let number = self.runtime_call("stone.str_int", vec![Operand::Reg(value)], None);
        let start = self.literal_borrowed(before);
        let text = self.runtime_call("stone.str_concat", vec![start, number], None);
        self.push(Inst::Release {
            src: number,
            kind: RcKind::Str,
        });
        let end_text = self.literal_borrowed(after);
        let message = self.runtime_call("stone.str_concat", vec![text, end_text], None);
        self.push(Inst::Release {
            src: text,
            kind: RcKind::Str,
        });
        self.branch_variant(&flat, &dsts, err, vec![message], &[Some(RcKind::Str)]);
        self.jump(end);
        self.start(end);
        self.release_temp(values);
        Ok(self.enum_done(flat, dsts))
    }

    /// Returns the immortal string `text`, retained, so whatever stores it owns a reference.
    fn literal(&mut self, text: &str) -> Operand {
        let value = self.literal_borrowed(text);
        self.push(Inst::Retain { src: value });
        value
    }

    /// Returns the immortal string `text`, borrowed.
    fn literal_borrowed(&mut self, text: &str) -> Operand {
        let dst = self.fresh();
        self.push(Inst::StrAddr {
            dst,
            text: text.to_string(),
        });
        Operand::Reg(dst)
    }

    fn user_call(
        &mut self,
        name: &str,
        call: Span,
        args: &[Expr],
        into: Option<VReg>,
        kinds: &[Option<RcKind>],
    ) -> Result<Vec<Operand>, String> {
        self.user_call_after(name, call, vec![], args, into, kinds)
    }

    /// Calls the stone function `name` as [`Lowerer::user_call`] does, passing the borrowed
    /// values `leading` before `args`, as a closure's lambda takes its copies.
    fn user_call_after(
        &mut self,
        name: &str,
        call: Span,
        leading: Vec<Operand>,
        args: &[Expr],
        into: Option<VReg>,
        kinds: &[Option<RcKind>],
    ) -> Result<Vec<Operand>, String> {
        // taken first, so that no call among the arguments moves what a later one reads
        let movable = std::mem::take(&mut self.movable);
        let first = leading.len();
        let (label, bound) = self.specialized_label(name, call, args, first);
        let mut values = Vec::new();
        for (i, arg) in args.iter().enumerate() {
            // the copy holds a function it is given, so it is no argument, but a closure's copies
            match bound.contains(&i) {
                true => values.push(self.bound_values(arg)?),
                false => values.push(self.expr_flat(arg)?),
            }
        }
        let given = self.give_references(name, args, &values, &movable, first)?;
        let mut dsts = vec![self.dst(into)];
        dsts.extend((1..kinds.len()).map(|_| self.fresh()));
        self.push(Inst::Call {
            dsts: dsts.clone(),
            callee: Callee::User(label),
            args: [leading, values.concat()].concat(),
        });
        for (value, given) in values
            .into_iter()
            .flatten()
            .zip(given.into_iter().flatten())
        {
            if !given {
                self.release_temp(value);
            }
        }
        let results: Vec<Operand> = dsts.into_iter().map(Operand::Reg).collect();
        for (&result, &kind) in results.iter().zip(kinds) {
            self.own(result, kind);
        }
        Ok(results)
    }

    /// Gives a reference to each argument of the stone function `name` that it owns, once every
    /// argument is evaluated, and returns which arguments got one. The first argument is
    /// parameter `first`, which is 1 when the receiver of a method that changes it is given apart.
    ///
    /// A temporary gives its own. A variable in `movable` gives its own too, which moves its
    /// value into the call, unless it is a global the function may read, or it was already given
    /// to another parameter of the same call. Anything else is retained. For example, in
    /// `xs = add(xs, 1)` the list moves into `add`, which can then append to it in place, while
    /// `ys = add(xs, 1)` retains it, so `add` copies it before appending.
    fn give_references(
        &mut self,
        name: &str,
        args: &[Expr],
        values: &[Vec<Operand>],
        movable: &[String],
        first: usize,
    ) -> Result<Vec<Vec<bool>>, String> {
        let owned = self.context.owned_params.get(name);
        let mut given = Vec::new();
        for (i, (arg, leaves)) in args.iter().zip(values).enumerate() {
            let mut leaves_given = vec![false; leaves.len()];
            let owns = owned.is_some_and(|owned| owned.get(first + i) == Some(&true));
            let kinds = self.leaf_kinds(arg)?;
            let sources = self.flat_sources(arg);
            for (j, &value) in leaves.iter().enumerate() {
                if !owns || kinds[j].is_none() {
                    continue;
                }
                leaves_given[j] = true;
                if let Operand::Reg(reg) = value
                    && self.owned.remove(&reg).is_some()
                {
                    continue;
                }
                // a global the function may read must keep its own copy while it runs
                if let Some(id) = &sources[j]
                    && movable.contains(id)
                    && (self.locals.contains_key(id)
                        || !self.context.global_reads[name].contains(variable_of(id)))
                    && self.mark_moved(id)
                {
                    continue;
                }
                self.push(Inst::Retain { src: value });
            }
            given.push(leaves_given);
        }
        Ok(given)
    }

    /// Returns the counted variables this function owns, or the counted globals in `main`, that
    /// nothing reads after `stmt`, so that `stmt` may move them instead of copying them.
    ///
    /// For example, in `ys = add(xs, 1)` followed by `print(ys)`, this is `xs`.
    fn last_uses(&self, stmt: &Stmt) -> Vec<String> {
        let live = self.live_after.get(&stmt.span);
        let mut names: Vec<String> = match &self.name {
            Some(_) => self
                .locals
                .keys()
                .filter(|name| self.is_counted_variable(name))
                .cloned()
                .collect(),
            None => self
                .context
                .globals
                .iter()
                .filter(|name| self.global_kind(name).is_some())
                .cloned()
                .collect(),
        };
        // liveness knows the stone variables, of which a tuple's values are part
        names.retain(|name| live.is_none_or(|live| !live.contains(variable_of(name))));
        names.sort();
        names
    }

    /// Returns whether `name` is a variable this code owns a counted reference in: a counted
    /// local of this function, or a counted global in `main`.
    fn is_counted_variable(&self, name: &str) -> bool {
        match self.locals.get(name) {
            Some(reg) => self.counted_locals.iter().any(|(local, _)| local == reg),
            None => self.name.is_none() && self.global_kind(name).is_some(),
        }
    }

    /// Notes that the variable `name` gave its reference away, returning false if it already
    /// had.
    fn mark_moved(&mut self, name: &str) -> bool {
        match self.locals.get(name) {
            Some(&local) => self.moved_locals.insert(local),
            None => self.moved_globals.insert(name.to_string()),
        }
    }

    /// Like [`Lowerer::take`], but a variable in `last_uses` gives its own reference instead of
    /// being retained, so that `ys = xs` at the last use of `xs` leaves one reference, not two.
    fn take_from(
        &mut self,
        expr: &Expr,
        value: Operand,
        kind: Option<RcKind>,
        last_uses: &[String],
    ) {
        if kind.is_some()
            && self.coercion(expr).is_none()
            && let ExprKind::Name { id, .. } = &expr.kind
            && last_uses.contains(id)
            && self.mark_moved(id)
        {
            return;
        }
        self.take(value, kind);
    }

    /// Like [`Lowerer::take_from`] for one value of a tuple, which came from the variable
    /// `source`, if any, such as `t.0` or `xs` in `(xs, 1)`.
    fn take_leaf(
        &mut self,
        source: Option<&str>,
        value: Operand,
        kind: Option<RcKind>,
        last_uses: &[String],
    ) {
        if kind.is_some()
            && let Some(name) = source
            && last_uses.iter().any(|used| used == name)
            && self.mark_moved(name)
        {
            return;
        }
        self.take(value, kind);
    }

    /// Returns, for each value [`Lowerer::expr_flat`] gives for `expr`, the variable it is read
    /// from, if it is one.
    ///
    /// For example, `(xs, f(), t)` with `t` a pair gives `xs`, nothing, `t.0`, and `t.1`.
    fn flat_sources(&self, expr: &Expr) -> Vec<Option<String>> {
        let unknown = || vec![None; self.type_of(expr).map_or(1, |ty| self.leaves(&ty).len())];
        // a new trait value holds what it is made of
        if self.coercion(expr).is_some() {
            return vec![None];
        }
        match &expr.kind {
            // a constant's values are literals, which no variable holds
            ExprKind::Name { id, .. } if self.constant_read(id).is_some() => unknown(),
            ExprKind::Name { id, .. } => self.leaf_names(id).into_iter().map(Some).collect(),
            ExprKind::Tuple { elts, .. } => {
                elts.iter().flat_map(|elt| self.flat_sources(elt)).collect()
            }
            // a field of a variable, such as `p.items`, is some of the variable's values
            ExprKind::Attribute { value, attr, .. } => {
                let field = self
                    .type_of(value)
                    .ok()
                    .and_then(|ty| self.context.layouts.struct_field(&ty, attr));
                let sources = self.flat_sources(value);
                match field {
                    Some((range, _)) if range.end <= sources.len() => sources[range].to_vec(),
                    _ => unknown(),
                }
            }
            // a struct's values, in the order of its fields
            ExprKind::Call { func, keywords, .. } => match &func.kind {
                ExprKind::Name { id, .. }
                    if self.context.structs.contains_key(id) && may_name_struct(func) =>
                {
                    self.context.structs[id]
                        .fields
                        .iter()
                        .flat_map(|(field, _)| {
                            keywords
                                .iter()
                                .find(|k| k.arg == *field)
                                .map(|k| self.flat_sources(&k.value))
                                .unwrap_or_default()
                        })
                        .collect()
                }
                _ => unknown(),
            },
            _ => unknown(),
        }
    }

    /// Returns whether `expr` is a tuple, a struct, or a flat enum, which lowers to several
    /// values.
    fn is_flat(&self, expr: &Expr) -> bool {
        self.span_type(expr.span)
            .is_some_and(|ty| self.context.layouts.is_flat(&ty))
    }

    /// Lowers `expr` to its values: one for each value of a tuple, nested tuples flattened, or
    /// its one value. Each is borrowed, like a variable's, or a temporary that owns a reference,
    /// like a call's result.
    ///
    /// For example, `(x, ("a", f()))` gives `x`'s vreg, the string's address, and the call's
    /// result.
    fn expr_flat(&mut self, expr: &Expr) -> Result<Vec<Operand>, String> {
        if self.coercion(expr).is_some() || !self.is_flat(expr) {
            return Ok(vec![self.expr(expr)?]);
        }
        let outer = std::mem::replace(&mut self.span, expr.span);
        let result = self.tuple_values(expr);
        self.span = outer;
        if let Ok(values) = &result {
            let ty = self.type_of(expr)?;
            if values.len() != self.leaves(&ty).len() {
                return Err(format!(
                    "a value of {ty} is {} values, not {}",
                    self.leaves(&ty).len(),
                    values.len()
                ));
            }
        }
        result
    }

    /// Returns the value of the constant `name` reads, unless a local takes the name, as one of
    /// a library may where an entry file's constant is unseen.
    fn constant_read(&self, name: &str) -> Option<&'a ConstValue> {
        let constants: &'a HashMap<String, ConstValue> = self.context.constants;
        constants.get(name).filter(|_| {
            !self.locals.contains_key(name) && !self.locals.contains_key(&leaf_name(name, 0))
        })
    }

    /// Appends the values of the constant `value` to `out`, a tuple's in turn: each number and
    /// bool as an immediate, and each string and bytes as its literal, which is never freed and
    /// so is borrowed.
    ///
    /// For example, `(3, "kb")` gives `3` and the address of the literal `"kb"`.
    fn constant_leaves(&mut self, value: &ConstValue, out: &mut Vec<Operand>) {
        match value {
            ConstValue::Int(n) => out.push(Operand::Imm(*n)),
            ConstValue::Float(x) => out.push(Operand::Imm(x.to_bits() as i64)),
            ConstValue::Bool(b) => out.push(Operand::Imm(*b as i64)),
            ConstValue::Str(text) => {
                let dst = self.fresh();
                self.push(Inst::StrAddr {
                    dst,
                    text: text.clone(),
                });
                out.push(Operand::Reg(dst));
            }
            ConstValue::Bytes(bytes) => {
                let dst = self.fresh();
                self.push(Inst::BytesAddr {
                    dst,
                    bytes: bytes.clone(),
                });
                out.push(Operand::Reg(dst));
            }
            ConstValue::Tuple(values) => {
                for value in values {
                    self.constant_leaves(value, out);
                }
            }
        }
    }

    fn tuple_values(&mut self, expr: &Expr) -> Result<Vec<Operand>, String> {
        match &expr.kind {
            ExprKind::Try { value } => self.try_values(value),
            ExprKind::Tuple { elts, .. } => {
                let mut values = Vec::new();
                for elt in elts {
                    values.extend(self.expr_flat(elt)?);
                }
                Ok(values)
            }
            ExprKind::Name { id, .. } if let Some(value) = self.constant_read(id) => {
                let mut values = Vec::new();
                self.constant_leaves(value, &mut values);
                Ok(values)
            }
            ExprKind::Name { id, .. } => {
                let mut values = Vec::new();
                for (i, leaf) in self.leaf_names(id).iter().enumerate() {
                    if let Some(&local) = self.locals.get(leaf) {
                        values.push(Operand::Reg(local));
                        continue;
                    }
                    if let Some(&literal) = self.context.constant_globals.get(leaf) {
                        values.push(Operand::Imm(literal));
                        continue;
                    }
                    // the values are assigned together, so checking the first checks them all
                    let dst = self.fresh();
                    self.push(Inst::LoadGlobal {
                        dst,
                        name: leaf.clone(),
                        checked: self.name.is_some() && i == 0,
                    });
                    values.push(Operand::Reg(dst));
                }
                Ok(values)
            }
            // a variant of an enum laid out flat, as `Shape.Empty` or `none`
            ExprKind::Attribute { value, attr, .. }
                if let ExprKind::Name { id, .. } = &value.kind
                    && self.context.enums.contains_key(id)
                    && may_name_enum(value) =>
            {
                let ty = self.type_of(expr)?;
                let tag = self.tag_of(id, attr)?;
                Ok(self.make_variant(&ty, tag, vec![]))
            }
            ExprKind::Call {
                func,
                args,
                keywords,
            } if let ExprKind::Attribute { value, attr, .. } = &func.kind
                && let ExprKind::Name { id, .. } = &value.kind
                && self.context.enums.contains_key(id)
                && may_name_enum(value)
                && !self.context.methods.contains_key(&expr.span) =>
            {
                let ty = self.type_of(expr)?;
                let tag = self.tag_of(id, attr)?;
                let mut values = Vec::new();
                for arg in args {
                    values.extend(self.expr_flat(arg)?);
                }
                if !keywords.is_empty() {
                    values = self.named_values(&ty, tag, keywords)?;
                }
                // the value keeps a reference to what it holds
                let kinds = self.variant_kinds(&ty, tag);
                for (&value, &kind) in values.iter().zip(&kinds) {
                    self.take(value, kind);
                }
                Ok(self.make_variant(&ty, tag, values))
            }
            ExprKind::Subscript { value, slice, .. } if self.is_flat(value) => {
                self.tuple_field(value, slice)
            }
            ExprKind::Subscript { value, .. } if self.map_key(value).is_some() => {
                let width = self.element_layout(value).0;
                self.map_values(expr, 0..width - 1)
            }
            ExprKind::Subscript { value, slice, .. } => {
                let width = self.element_layout(value).0;
                self.element_values(value, slice, 0..width)
            }
            ExprKind::Attribute { value, attr, .. } => self.struct_field(value, attr),
            // a struct's operator calls the impl of its trait, the left operand as `self`
            ExprKind::BinOp { left, right, .. }
                if self.context.methods.contains_key(&expr.span) =>
            {
                let method = &self.context.methods[&expr.span];
                self.struct_call(expr, method, left, std::slice::from_ref(right), None)
            }
            ExprKind::UnaryOp { operand, .. } if self.context.methods.contains_key(&expr.span) => {
                let method = &self.context.methods[&expr.span];
                self.struct_call(expr, method, operand, &[], None)
            }
            ExprKind::Call {
                func,
                args,
                keywords,
            } => match &func.kind {
                _ if let Some(conversion) = self.context.conversions.get(&expr.span) => {
                    let ty = self.type_of(expr)?;
                    self.flat_out = None;
                    let values = self.conversion(expr, conversion, &args[0], None, None)?;
                    // a builtin's result comes back as one object, or handed over if it is flat
                    if self.flat_layout(&ty).is_some() && values.len() != self.leaves(&ty).len() {
                        return match self.flat_out.take() {
                            Some((span, flat)) if span == expr.span => Ok(flat),
                            _ => self.unbox_runtime(&ty, values[0]),
                        };
                    }
                    Ok(values)
                }
                _ if self.context.indirect_calls.contains(&expr.span) => {
                    let kinds = self.leaf_kinds(expr)?;
                    self.value_call(func, expr.span, args, None, &kinds)
                }
                ExprKind::Name { id, .. }
                    if self.context.structs.contains_key(id) && may_name_struct(func) =>
                {
                    self.construct(id, keywords)
                }
                ExprKind::Name { id, .. } if id == "random.choice" => self.choose_element(&args[0]),
                ExprKind::Name { id, .. } if id == "thread_sys.join" => {
                    self.task_join(expr.span, &args[0])
                }
                // a builtin that makes a flat enum hands it over or returns the runtime's object
                ExprKind::Name { id, .. }
                    if self.is_flat_enum(expr) && !self.context.owned_params.contains_key(id) =>
                {
                    self.flat_enum(expr)
                }
                ExprKind::Name { id, .. } => {
                    let kinds = self.leaf_kinds(expr)?;
                    self.user_call(id, expr.span, args, None, &kinds)
                }
                ExprKind::Attribute { value, .. }
                    if self.context.methods.contains_key(&expr.span) =>
                {
                    let method = &self.context.methods[&expr.span];
                    self.struct_call(expr, method, value, args, None)
                }
                // a list's `pop(i)` gives the element, and `pop()` an option, as a map's does
                ExprKind::Attribute { value, attr, .. }
                    if attr == "pop"
                        && !args.is_empty()
                        && matches!(self.span_type(value.span), Some(Type::List(_))) =>
                {
                    self.pop_element(value, args)
                }
                ExprKind::Attribute { value, attr, .. }
                    if matches!(attr.as_str(), "unwrap" | "unwrap_or" | "unwrap_err") =>
                {
                    self.option_value(value, attr, args.first())
                }
                _ if self.is_flat_enum(expr) => self.flat_enum(expr),
                _ => Err("this method does not return a tuple".to_string()),
            },
            _ if self.is_flat_enum(expr) => self.flat_enum(expr),
            _ => Err("this expression cannot be a tuple".to_string()),
        }
    }

    /// Lowers `value[slice]` for a tuple `value`, whose index the checker made sure is a constant
    /// in range, to the field's values, releasing the temporaries of the other fields.
    ///
    /// For example, `t[1]` of a `tuple[int, tuple[str, float]]` gives `t.1` and `t.2`.
    fn tuple_field(&mut self, value: &Expr, slice: &Expr) -> Result<Vec<Operand>, String> {
        let ty = self.type_of(value)?;
        let Type::Tuple(fields) = &ty else {
            return Err("only a tuple has fields".to_string());
        };
        let index = constant_int(slice).ok_or("a tuple index is a constant")?;
        let index = if index < 0 {
            index + fields.len() as i64
        } else {
            index
        };
        let leaves = self.context.layouts.field_leaves(&ty, index as usize);
        // a field of a list's element is read on its own, as in `pairs[i][0]`
        if let ExprKind::Subscript {
            value: list,
            slice: position,
            ..
        } = &value.kind
            && matches!(self.span_type(list.span), Some(Type::List(_)))
        {
            let outer = std::mem::replace(&mut self.span, value.span);
            let picked = self.element_values(list, position, leaves);
            self.span = outer;
            return picked;
        }
        let mut picked = Vec::new();
        for (i, leaf) in self.expr_flat(value)?.into_iter().enumerate() {
            if leaves.contains(&i) {
                picked.push(leaf);
            } else {
                self.release_temp(leaf);
            }
        }
        Ok(picked)
    }

    /// Lowers `Name(field=value, ...)`, a value of the struct `name`, to its values in the order of
    /// its fields, evaluating the values in the order they are written. Each is borrowed or a
    /// temporary, as a tuple's values are.
    ///
    /// For example, `Point(y=f(), x=1.0)` calls `f` and gives `1.0`, then the call's result.
    fn construct(&mut self, name: &str, keywords: &[Keyword]) -> Result<Vec<Operand>, String> {
        let fields = &self.context.structs[name].fields;
        let mut given: Vec<Option<Vec<Operand>>> = vec![None; fields.len()];
        for keyword in keywords {
            let values = self.expr_flat(&keyword.value)?;
            let position = self.context.structs[name]
                .fields
                .iter()
                .position(|(field, _)| *field == keyword.arg)
                .ok_or_else(|| format!("'{name}' has no field '{}'", keyword.arg))?;
            given[position] = Some(values);
        }
        let mut values = Vec::new();
        for (field, (name, _)) in given.into_iter().zip(&self.context.structs[name].fields) {
            values.extend(field.ok_or_else(|| format!("field '{name}' has no value"))?);
        }
        Ok(values)
    }

    /// Lowers `value.attr`, a field of the struct `value`, to the field's values, releasing the
    /// temporaries of the other fields.
    ///
    /// For example, `p.y` of a local `Point` is `p.1`'s vreg, and `ps[i].y` reads only that slot
    /// of the element.
    fn struct_field(&mut self, value: &Expr, attr: &str) -> Result<Vec<Operand>, String> {
        let ty = self.type_of(value)?;
        let (leaves, _) = self
            .context
            .layouts
            .struct_field(&ty, attr)
            .ok_or_else(|| format!("{ty} has no field '{attr}'"))?;
        // a field of a list's element is read on its own, as in `ps[i].y`
        if let ExprKind::Subscript {
            value: list,
            slice: position,
            ..
        } = &value.kind
            && self.holds_flat(list)
        {
            let outer = std::mem::replace(&mut self.span, value.span);
            let picked = self.element_values(list, position, leaves);
            self.span = outer;
            return picked;
        }
        let mut picked = Vec::new();
        for (i, leaf) in self.expr_flat(value)?.into_iter().enumerate() {
            if leaves.contains(&i) {
                picked.push(leaf);
            } else {
                self.release_temp(leaf);
            }
        }
        Ok(picked)
    }

    /// Lowers `receiver.append(value)` or `receiver.insert(index, value)` for a list of tuples,
    /// which adds the tuple's values one slot at a time: appended in order, or inserted at the
    /// slot where the element starts, last first.
    fn add_element(&mut self, receiver: &Expr, name: &str, args: &[Expr]) -> Result<(), String> {
        let width = self.element_layout(receiver).0;
        let kinds = self.element_kinds(receiver);
        // the receiver's indexes, then the arguments, then the change
        let indexes = self.place_indexes(receiver)?;
        let (index, item) = match args {
            [item] => (None, item),
            [index, item] => (Some(self.expr(index)?), item),
            _ => return Err(format!("{name}() takes a value")),
        };
        let sources = self.flat_sources(item);
        let values = self.expr_flat(item)?;
        // the list keeps a reference to what it holds
        let last_uses = std::mem::take(&mut self.statement_last_uses);
        for ((&value, &kind), source) in values.iter().zip(&kinds).zip(&sources) {
            self.take_leaf(source.as_deref(), value, kind, &last_uses);
        }
        self.statement_last_uses = last_uses;
        let list = self.unique_place(receiver, &indexes)?;
        let Some(index) = index else {
            for value in values {
                self.push(Inst::Call {
                    dsts: vec![],
                    callee: Callee::Runtime("stone.list_append"),
                    args: vec![list, value],
                });
            }
            return Ok(());
        };
        let count = self.element_count(list, width);
        let position = self.list_position(index, count, true, INDEX_RANGE);
        let first = self.first_slot(position, width);
        for value in values.into_iter().rev() {
            self.push(Inst::Call {
                dsts: vec![],
                callee: Callee::Runtime("stone.list_insert"),
                args: vec![list, first, value],
            });
        }
        Ok(())
    }

    /// Returns how many elements the list `list` holds, whose elements are `width` slots each.
    fn element_count(&mut self, list: Operand, width: usize) -> Operand {
        let slots = self.fresh();
        self.push(Inst::ListLen { dst: slots, list });
        if width == 1 {
            return Operand::Reg(slots);
        }
        let count = self.fresh();
        self.push(Inst::Binary {
            op: BinOp::Div,
            dst: count,
            lhs: Operand::Reg(slots),
            rhs: Operand::Imm(width as i64),
        });
        Operand::Reg(count)
    }

    /// Returns the slot where element `position` of a list starts, whose elements are `width`
    /// slots each.
    fn first_slot(&mut self, position: Operand, width: usize) -> Operand {
        if width == 1 {
            return position;
        }
        let slot = self.fresh();
        self.push(Inst::Binary {
            op: BinOp::Mul,
            dst: slot,
            lhs: position,
            rhs: Operand::Imm(width as i64),
        });
        Operand::Reg(slot)
    }

    /// Returns the slot where element `index` of `list` starts, whose elements are `width` slots
    /// each, counting a negative index from the end and stopping the program with
    /// `stdlib::INDEX_RANGE` unless that is an element, through one [`Inst::ElementSlot`], which
    /// the optimizer can tell is the same check as an earlier one.
    fn element_slot(&mut self, list: Operand, index: Operand, width: usize) -> Operand {
        let dst = self.fresh();
        self.push(Inst::ElementSlot {
            dst,
            list,
            index,
            width,
        });
        Operand::Reg(dst)
    }

    /// Returns slot `field` of the element starting at slot `first`.
    fn slot(&mut self, first: Operand, field: usize) -> Operand {
        if field == 0 {
            return first;
        }
        let slot = self.fresh();
        self.push(Inst::Binary {
            op: BinOp::Add,
            dst: slot,
            lhs: first,
            rhs: Operand::Imm(field as i64),
        });
        Operand::Reg(slot)
    }

    /// Reads `leaves`, the values of element `position` of `list` that are wanted, whose
    /// elements are `width` slots and whose values are counted as `kinds` say. Each counted value
    /// is retained, and the caller owns or stores it.
    fn load_slots(
        &mut self,
        list: Operand,
        position: Operand,
        width: usize,
        leaves: std::ops::Range<usize>,
        kinds: &[Option<RcKind>],
    ) -> Vec<Operand> {
        let first = self.first_slot(position, width);
        self.load_slots_from(list, first, leaves, kinds)
    }

    /// Reads `leaves`, the values wanted of the element of `list` that starts at slot `first`,
    /// retaining each counted value as [`Lowerer::load_slots`] does.
    fn load_slots_from(
        &mut self,
        list: Operand,
        first: Operand,
        leaves: std::ops::Range<usize>,
        kinds: &[Option<RcKind>],
    ) -> Vec<Operand> {
        let mut values = Vec::new();
        for field in leaves {
            let index = self.slot(first, field);
            let dst = self.fresh();
            self.push(Inst::ListGet {
                dst,
                list,
                index,
                offset: 0,
            });
            if kinds[field].is_some() {
                self.push(Inst::Retain {
                    src: Operand::Reg(dst),
                });
            }
            values.push(Operand::Reg(dst));
        }
        values
    }

    /// Lowers `list[index]` for a list of tuples to the values of the element in `leaves`, each
    /// a temporary that owns a reference, as when a subscript reads one value. The index is
    /// checked against the number of elements, failing as `xs[i]` does.
    fn element_values(
        &mut self,
        list_expr: &Expr,
        index: &Expr,
        leaves: std::ops::Range<usize>,
    ) -> Result<Vec<Operand>, String> {
        let width = self.element_layout(list_expr).0;
        let kinds = self.element_kinds(list_expr);
        let list = self.list_operand(list_expr, &[index])?;
        let index = self.expr(index)?;
        let first = self.element_slot(list, index, width);
        let values = self.load_slots_from(list, first, leaves.clone(), &kinds);
        for (&value, field) in values.iter().zip(leaves) {
            self.own(value, kinds[field]);
        }
        self.release_temp(list);
        Ok(values)
    }

    /// Lowers `random.choice(list)` for a list of tuples to the values of the element it picks,
    /// drawing as for any other list.
    fn choose_element(&mut self, list_expr: &Expr) -> Result<Vec<Operand>, String> {
        let width = self.element_layout(list_expr).0;
        let kinds = self.element_kinds(list_expr);
        let list = self.list_operand(list_expr, &[])?;
        let count = self.element_count(list, width);
        self.fail_unless(Cond::Ne, count, Operand::Imm(0), random::EMPTY_CHOICE);
        let position = self.runtime_call("stone.random_below", vec![count], None);
        let values = self.load_slots(list, position, width, 0..width, &kinds);
        for (&value, &kind) in values.iter().zip(&kinds) {
            self.own(value, kind);
        }
        self.release_temp(list);
        Ok(values)
    }

    /// Lowers `receiver.pop(index)` for a list of tuples, which removes an element's values one
    /// at a time from the slot where it starts, each with the list's reference to it.
    fn pop_element(&mut self, receiver: &Expr, args: &[Expr]) -> Result<Vec<Operand>, String> {
        let width = self.element_layout(receiver).0;
        let kinds = self.element_kinds(receiver);
        // the receiver's indexes, then the index, then the change
        let indexes = self.place_indexes(receiver)?;
        let [index] = args else {
            return Err("only pop(index) gives the values of an element".to_string());
        };
        let index = self.expr(index)?;
        let list = self.unique_place(receiver, &indexes)?;
        let count = self.element_count(list, width);
        self.fail_unless(Cond::Ne, count, Operand::Imm(0), POP_EMPTY);
        let position = self.list_position(index, count, false, POP_RANGE);
        let values = self.remove_element(list, position, width, &kinds);
        for (&value, &kind) in values.iter().zip(&kinds) {
            self.own(value, kind);
        }
        Ok(values)
    }

    /// Lowers `receiver.pop()`, which is `some` of the last element, holding the list's
    /// references to its values, or `none` if the list is empty, into `into` if given.
    fn pop_last(&mut self, receiver: &Expr, into: Option<VReg>) -> Result<Operand, String> {
        let width = self.element_layout(receiver).0;
        let kinds = self.element_kinds(receiver);
        let indexes = self.place_indexes(receiver)?;
        let list = self.unique_place(receiver, &indexes)?;
        let count = self.element_count(list, width);
        Ok(
            self.option_if((Cond::Ne, count, Operand::Imm(0)), into, |this| {
                let last = this.fresh();
                this.push(Inst::Binary {
                    op: BinOp::Sub,
                    dst: last,
                    lhs: count,
                    rhs: Operand::Imm(1),
                });
                let values = this.remove_element(list, Operand::Reg(last), width, &kinds);
                values.into_iter().zip(kinds.iter().copied()).collect()
            }),
        )
    }

    /// Removes element `position` of `list`, whose elements are `width` slots each, returning
    /// its values, each with the list's reference to it.
    fn remove_element(
        &mut self,
        list: Operand,
        position: Operand,
        width: usize,
        kinds: &[Option<RcKind>],
    ) -> Vec<Operand> {
        let first = self.first_slot(position, width);
        // each value removed moves the next one down to the same slot
        kinds
            .iter()
            .map(|_| self.runtime_call("stone.list_pop", vec![list, first], None))
            .collect()
    }

    /// Stores the values of a tuple, which already carry the references the list takes, in the
    /// element `target` of a list of tuples, evaluating its indexes first, then releasing the
    /// element's old values.
    fn store_values(
        &mut self,
        target: &Expr,
        values: &[Operand],
        kinds: &[Option<RcKind>],
    ) -> Result<(), String> {
        let ExprKind::Subscript {
            value: list_expr,
            slice,
            ..
        } = &target.kind
        else {
            return Err("only an element of a list can be changed".to_string());
        };
        let width = self.element_layout(list_expr).0;
        let indexes = self.place_indexes(list_expr)?;
        let index = self.expr(slice)?;
        let list = self.unique_place(list_expr, &indexes)?;
        let outer = std::mem::replace(&mut self.span, target.span);
        let count = self.element_count(list, width);
        let position = self.list_position(index, count, false, INDEX_RANGE);
        self.span = outer;
        let first = self.first_slot(position, width);
        let mut old = Vec::new();
        for (field, (&value, &kind)) in values.iter().zip(kinds).enumerate() {
            let index = self.slot(first, field);
            if let Some(kind) = kind {
                let dst = self.fresh();
                self.push(Inst::ListGet {
                    dst,
                    list,
                    index,
                    offset: 0,
                });
                old.push((dst, kind));
            }
            self.push(Inst::ListSet {
                list,
                index,
                value,
                offset: 0,
            });
        }
        for (src, kind) in old {
            self.push(Inst::Release {
                src: Operand::Reg(src),
                kind,
            });
        }
        Ok(())
    }

    /// Returns the first slot of the entry of `key`, of type `key_ty`, in `map`, or -1 if it has
    /// none, into `into` if given.
    fn map_find(
        &mut self,
        map: Operand,
        key: Operand,
        key_ty: &Type,
        into: Option<VReg>,
    ) -> Operand {
        let string = Operand::Imm((*key_ty == Type::Str) as i64);
        self.runtime_call("stone.map_find", vec![map, key, string], into)
    }

    /// Lowers `subscript`, `map[key]`, to the values in `leaves` of the value of `key`'s entry,
    /// each a temporary that owns a reference, as [`Lowerer::element_values`] does for a list.
    /// A missing key stops the program as the interpreter does, such as with
    /// `key not found: 'pear'`.
    fn map_values(
        &mut self,
        subscript: &Expr,
        leaves: std::ops::Range<usize>,
    ) -> Result<Vec<Operand>, String> {
        let ExprKind::Subscript {
            value: map_expr,
            slice,
            ..
        } = &subscript.kind
        else {
            return Err("only a subscript reads a map".to_string());
        };
        let key_ty = self.map_key(map_expr).ok_or("only a map has entries")?;
        let kinds = self.element_kinds(map_expr);
        let map = self.list_operand(map_expr, &[slice])?;
        let key = self.expr(slice)?;
        let outer = std::mem::replace(&mut self.span, subscript.span);
        let first = self.map_find(map, key, &key_ty, None);
        self.fail_missing_key(first, key, &key_ty);
        self.span = outer;
        self.release_temp(key);
        // the key is slot 0 of an entry
        let fields = leaves.start + 1..leaves.end + 1;
        let values = self.load_slots(map, first, 1, fields.clone(), &kinds);
        for (&value, field) in values.iter().zip(fields) {
            self.own(value, kinds[field]);
        }
        self.release_temp(map);
        Ok(values)
    }

    /// Stops the program unless `first`, from [`Lowerer::map_find`], is an entry's first slot,
    /// failing as the interpreter does for the missing `key` of type `key_ty`, such as with
    /// `key not found: 'pear'`, then goes on in a new block.
    fn fail_missing_key(&mut self, first: Operand, key: Operand, key_ty: &Type) {
        let (found, missing) = (self.new_block(), self.new_block());
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Ge,
            float: false,
            lhs: first,
            rhs: Operand::Imm(0),
            then: found,
            otherwise: missing,
        });
        self.start(missing);
        match key_ty {
            Type::Str => {
                self.push(Inst::Call {
                    dsts: vec![],
                    callee: Callee::Runtime("stone.map_missing_str"),
                    args: vec![key],
                });
                // the routine stops the program
                self.terminate(Terminator::Fail("key not found".to_string(), vec![]));
            }
            Type::Bool => {
                let (falsy, truthy) = (self.new_block(), self.new_block());
                self.terminate(Terminator::CmpBranch {
                    cond: Cond::Eq,
                    float: false,
                    lhs: key,
                    rhs: Operand::Imm(0),
                    then: falsy,
                    otherwise: truthy,
                });
                self.start(falsy);
                self.terminate(Terminator::Fail("key not found: false".to_string(), vec![]));
                self.start(truthy);
                self.terminate(Terminator::Fail("key not found: true".to_string(), vec![]));
            }
            _ => self.terminate(Terminator::Fail("key not found: {}".to_string(), vec![key])),
        }
        self.start(found);
    }

    /// Lowers `receiver.pop(key)` for a map, which is `some` of the value of `key`'s entry,
    /// holding the map's references to its values, or `none` if it has none, into `into` if
    /// given. The receiver's indexes and keys are evaluated, then the key, then the entry is
    /// removed: `stone.map_take` marks it removed where it is, the values move out, and its
    /// counted slots are zeroed, so nothing releases them again, before `stone.map_settle` closes
    /// up the map if removed entries are more than half of it.
    fn map_pop(
        &mut self,
        receiver: &Expr,
        key_expr: &Expr,
        into: Option<VReg>,
    ) -> Result<Operand, String> {
        let key_ty = self.map_key(receiver).ok_or("only a map has entries")?;
        let kinds = self.element_kinds(receiver);
        let indexes = self.place_indexes(receiver)?;
        let key = self.expr(key_expr)?;
        let map = self.unique_place(receiver, &indexes)?;
        let string = Operand::Imm((key_ty == Type::Str) as i64);
        let first = self.runtime_call("stone.map_take", vec![map, key, string], None);
        self.release_temp(key);
        Ok(
            self.option_if((Cond::Ge, first, Operand::Imm(0)), into, |this| {
                let mut removed = Vec::new();
                for (field, kind) in kinds.iter().enumerate() {
                    let index = this.slot(first, field);
                    let dst = this.fresh();
                    this.push(Inst::ListGet {
                        dst,
                        list: map,
                        index,
                        offset: 0,
                    });
                    if kind.is_some() {
                        this.push(Inst::ListSet {
                            list: map,
                            index,
                            value: Operand::Imm(0),
                            offset: 0,
                        });
                    }
                    removed.push(Operand::Reg(dst));
                }
                // the entry's key goes with it
                if let Some(kind) = kinds[0] {
                    this.push(Inst::Release {
                        src: removed[0],
                        kind,
                    });
                }
                this.push(Inst::Call {
                    dsts: vec![],
                    callee: Callee::Runtime("stone.map_settle"),
                    args: vec![map],
                });
                removed[1..]
                    .iter()
                    .copied()
                    .zip(kinds[1..].iter().copied())
                    .collect()
            }),
        )
    }

    /// Closes up the entries of `map` if the program removes any from maps, before code reads them
    /// as a list.
    fn close_up(&mut self, map: Operand) {
        if self.context.shrinks_maps {
            self.push(Inst::Call {
                dsts: vec![],
                callee: Callee::Runtime("stone.map_compact"),
                args: vec![map],
            });
        }
    }

    /// Makes a new empty set of elements of type `key_ty`, which owns its reference.
    fn new_set(&mut self, key_ty: &Type) -> Operand {
        let set = self.fresh();
        let codes = RcKind::codes(&[RcKind::of(key_ty)]);
        self.push(Inst::Call {
            dsts: vec![set],
            callee: Callee::Runtime("stone.list_new_wide"),
            args: vec![Operand::Imm(0), Operand::Imm(codes), Operand::Imm(1)],
        });
        Operand::Reg(set)
    }

    /// Lowers `body` once for each element of `list`, whose elements are `width` slots, in a loop
    /// this adds, giving it the element's position. A set or map must be closed up first.
    fn each_element(
        &mut self,
        list: Operand,
        width: usize,
        mut body: impl FnMut(&mut Self, Operand) -> Result<(), String>,
    ) -> Result<(), String> {
        let count = self.element_count(list, width);
        let next = self.fresh();
        self.push(Inst::Copy {
            dst: next,
            src: Operand::Imm(0),
        });
        let (header, inside, exit) = (self.new_block(), self.new_block(), self.new_block());
        self.loop_depth += 1;
        self.jump(header);
        self.start(header);
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Lt,
            float: false,
            lhs: Operand::Reg(next),
            rhs: count,
            then: inside,
            otherwise: exit,
        });
        self.start(inside);
        body(self, Operand::Reg(next))?;
        self.push(Inst::Binary {
            op: BinOp::Add,
            dst: next,
            lhs: Operand::Reg(next),
            rhs: Operand::Imm(1),
        });
        self.jump(header);
        self.loop_depth -= 1;
        self.start(exit);
        Ok(())
    }

    /// Lowers `receiver.remove(value)` for a set, which is whether the set had `value`, into
    /// `into` if given. The receiver's indexes are evaluated, then the value, then the entry is
    /// removed as [`Lowerer::map_pop`] removes one: `stone.map_take` marks it removed, its
    /// counted key is released and zeroed, and `stone.map_settle` closes up the set if removed
    /// entries are more than half of it.
    fn set_remove(
        &mut self,
        receiver: &Expr,
        value_expr: &Expr,
        into: Option<VReg>,
    ) -> Result<Operand, String> {
        let key_ty = self.map_key(receiver).ok_or("only a set has 'remove'")?;
        let indexes = self.place_indexes(receiver)?;
        let value = self.expr(value_expr)?;
        let set = self.unique_place(receiver, &indexes)?;
        let string = Operand::Imm((key_ty == Type::Str) as i64);
        let first = self.runtime_call("stone.map_take", vec![set, value, string], None);
        self.release_temp(value);
        let found = self.at_least_zero(first, into);
        let (taken, end) = (self.new_block(), self.new_block());
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Ne,
            float: false,
            lhs: found,
            rhs: Operand::Imm(0),
            then: taken,
            otherwise: end,
        });
        self.start(taken);
        if let Some(kind) = RcKind::of(&key_ty) {
            let old = self.fresh();
            self.push(Inst::ListGet {
                dst: old,
                list: set,
                index: first,
                offset: 0,
            });
            self.push(Inst::ListSet {
                list: set,
                index: first,
                value: Operand::Imm(0),
                offset: 0,
            });
            self.push(Inst::Release {
                src: Operand::Reg(old),
                kind,
            });
        }
        self.push(Inst::Call {
            dsts: vec![],
            callee: Callee::Runtime("stone.map_settle"),
            args: vec![set],
        });
        self.jump(end);
        self.start(end);
        Ok(found)
    }

    /// Lowers the set operation `name` of `receiver` with the set `other`, evaluating the
    /// receiver first, into `into` if given: `union`, `intersection`, and `difference` make a new
    /// set, the receiver's elements in order first, and the `is_` tests give 1 or 0.
    ///
    /// For example, `{1, 2}.union({2, 3})` adds 1 and 2, then 3, to a new set.
    fn set_operation(
        &mut self,
        receiver: &Expr,
        name: &str,
        other: &Expr,
        into: Option<VReg>,
        kind: Option<RcKind>,
    ) -> Result<Operand, String> {
        let key_ty = self
            .map_key(receiver)
            .ok_or("only a set has set operations")?;
        let kinds = [RcKind::of(&key_ty)];
        let left = self.list_operand(receiver, &[other])?;
        let right = self.expr(other)?;
        self.close_up(left);
        self.close_up(right);
        // `is_superset` is `is_subset` the other way around
        let (from, against) = match name {
            "is_superset" => (right, left),
            _ => (left, right),
        };
        let result = match name {
            "union" | "intersection" | "difference" => {
                let result = self.new_set(&key_ty);
                // the receiver's elements the other set has, or lacks, or all of them
                let keep = match name {
                    "intersection" => Some(Cond::Ge),
                    "difference" => Some(Cond::Lt),
                    _ => None,
                };
                self.each_element(from, 1, |this, position| {
                    let values = this.load_slots(from, position, 1, 0..1, &[None]);
                    let Some(cond) = keep else {
                        this.map_put(result, values[0], &key_ty, &[], &kinds);
                        return Ok(());
                    };
                    let found = this.map_find(against, values[0], &key_ty, None);
                    let (add, skip) = (this.new_block(), this.new_block());
                    this.terminate(Terminator::CmpBranch {
                        cond,
                        float: false,
                        lhs: found,
                        rhs: Operand::Imm(0),
                        then: add,
                        otherwise: skip,
                    });
                    this.start(add);
                    this.map_put(result, values[0], &key_ty, &[], &kinds);
                    this.jump(skip);
                    this.start(skip);
                    Ok(())
                })?;
                if name == "union" {
                    self.each_element(against, 1, |this, position| {
                        let values = this.load_slots(against, position, 1, 0..1, &[None]);
                        this.map_put(result, values[0], &key_ty, &[], &kinds);
                        Ok(())
                    })?;
                }
                self.own(result, kind);
                result
            }
            _ => {
                // a subset has no element the other lacks, and disjoint sets none it has
                let missing = match name {
                    "is_disjoint" => Cond::Ge,
                    _ => Cond::Lt,
                };
                let dst = self.dst(into);
                self.push(Inst::Copy {
                    dst,
                    src: Operand::Imm(1),
                });
                self.each_element(from, 1, |this, position| {
                    let values = this.load_slots(from, position, 1, 0..1, &[None]);
                    let found = this.map_find(against, values[0], &key_ty, None);
                    let (fails, next) = (this.new_block(), this.new_block());
                    this.terminate(Terminator::CmpBranch {
                        cond: missing,
                        float: false,
                        lhs: found,
                        rhs: Operand::Imm(0),
                        then: fails,
                        otherwise: next,
                    });
                    this.start(fails);
                    this.push(Inst::Copy {
                        dst,
                        src: Operand::Imm(0),
                    });
                    this.jump(next);
                    this.start(next);
                    Ok(())
                })?;
                Operand::Reg(dst)
            }
        };
        self.release_temp(left);
        self.release_temp(right);
        Ok(self.finish(result, into))
    }

    /// Lowers `receiver.keys()` or `receiver.values()` for a map to a new list holding, for each
    /// entry in order, the values in `leaves` of it, retained, into `into` if given: `0..1` is
    /// the key, and the rest are the value's.
    fn map_column(
        &mut self,
        receiver: &Expr,
        leaves: std::ops::Range<usize>,
        into: Option<VReg>,
    ) -> Result<Operand, String> {
        let kinds = self.element_kinds(receiver);
        let width = kinds.len();
        let taken = &kinds[leaves.clone()];
        let map = self.list_operand(receiver, &[])?;
        self.close_up(map);
        let count = self.element_count(map, width);
        let slots = self.first_slot(count, taken.len());
        let list = self.fresh();
        let codes = Operand::Imm(RcKind::codes(taken));
        let (label, args) = match taken.len() {
            1 => ("stone.list_new", vec![slots, codes]),
            n => (
                "stone.list_new_wide",
                vec![slots, codes, Operand::Imm(n as i64)],
            ),
        };
        self.push(Inst::Call {
            dsts: vec![list],
            callee: Callee::Runtime(label),
            args,
        });
        let next = self.fresh();
        self.push(Inst::Copy {
            dst: next,
            src: Operand::Imm(0),
        });
        let (header, body, exit) = (self.new_block(), self.new_block(), self.new_block());
        self.loop_depth += 1;
        self.jump(header);
        self.start(header);
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Lt,
            float: false,
            lhs: Operand::Reg(next),
            rhs: count,
            then: body,
            otherwise: exit,
        });
        self.start(body);
        // the new list takes a reference to each counted value
        let values = self.load_slots(map, Operand::Reg(next), width, leaves, &kinds);
        let first = self.first_slot(Operand::Reg(next), taken.len());
        for (field, value) in values.into_iter().enumerate() {
            let index = self.slot(first, field);
            self.push(Inst::ListSet {
                list: Operand::Reg(list),
                index,
                value,
                offset: 0,
            });
        }
        self.push(Inst::Binary {
            op: BinOp::Add,
            dst: next,
            lhs: Operand::Reg(next),
            rhs: Operand::Imm(1),
        });
        self.jump(header);
        self.loop_depth -= 1;
        self.start(exit);
        self.release_temp(map);
        self.own(Operand::Reg(list), Some(RcKind::List));
        Ok(self.finish(Operand::Reg(list), into))
    }

    /// Stores `values`, which already carry the references the map takes, as the value of the
    /// entry `target`, `map[key]`, evaluating the key first. An entry the map has keeps its place
    /// and releases its old values, and a new one goes at the end.
    fn map_store(&mut self, target: &Expr, values: &[Operand]) -> Result<(), String> {
        let ExprKind::Subscript {
            value: map_expr,
            slice,
            ..
        } = &target.kind
        else {
            return Err("only a subscript changes a map".to_string());
        };
        let key_ty = self.map_key(map_expr).ok_or("only a map has entries")?;
        let kinds = self.element_kinds(map_expr);
        // the value was evaluated first, then the indexes and keys on the way, then the key
        let indexes = self.place_indexes(map_expr)?;
        let key = self.expr(slice)?;
        let map = self.unique_place(map_expr, &indexes)?;
        self.map_put(map, key, &key_ty, values, &kinds);
        self.release_temp(key);
        Ok(())
    }

    /// Sets the value of `key`'s entry in `map`, which nothing else refers to, to `values`,
    /// which carry the references the map takes. The entries are counted as `kinds` say, the key
    /// first.
    fn map_put(
        &mut self,
        map: Operand,
        key: Operand,
        key_ty: &Type,
        values: &[Operand],
        kinds: &[Option<RcKind>],
    ) {
        // the key's first slot, or for a new entry, which the routine adds, its complement
        let string = Operand::Imm((*key_ty == Type::Str) as i64);
        let slot = self.runtime_call("stone.map_slot", vec![map, key, string], None);
        let first = self.fresh();
        let (found, added, store) = (self.new_block(), self.new_block(), self.new_block());
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Ge,
            float: false,
            lhs: slot,
            rhs: Operand::Imm(0),
            then: found,
            otherwise: added,
        });
        self.start(added);
        self.push(Inst::Binary {
            op: BinOp::Xor,
            dst: first,
            lhs: slot,
            rhs: Operand::Imm(-1),
        });
        self.jump(store);
        self.start(found);
        self.push(Inst::Copy {
            dst: first,
            src: slot,
        });
        for (field, kind) in kinds.iter().enumerate().skip(1) {
            if let Some(kind) = *kind {
                let index = self.slot(Operand::Reg(first), field);
                let old = self.fresh();
                self.push(Inst::ListGet {
                    dst: old,
                    list: map,
                    index,
                    offset: 0,
                });
                self.push(Inst::Release {
                    src: Operand::Reg(old),
                    kind,
                });
            }
        }
        self.jump(store);
        self.start(store);
        for (field, &value) in values.iter().enumerate() {
            let index = self.slot(Operand::Reg(first), field + 1);
            self.push(Inst::ListSet {
                list: map,
                index,
                value,
                offset: 0,
            });
        }
    }

    /// Prints a value of type `ty`, given as its values: a tuple as Python writes one, with its
    /// strings quoted, as strings `nested` in a list or tuple are.
    ///
    /// For example, `(1, "a")` prints `(1, 'a')`.
    fn print_flat(&mut self, ty: &Type, values: &[Operand], nested: bool) {
        match ty {
            Type::Tuple(fields) => {
                self.print_char('(');
                let mut start = 0;
                for (k, field) in fields.iter().enumerate() {
                    if k > 0 {
                        self.print_char(',');
                        self.print_char(' ');
                    }
                    let end = start + self.leaves(field).len();
                    self.print_flat(field, &values[start..end], true);
                    start = end;
                }
                self.print_char(')');
            }
            Type::List(elem) if holds_flat(elem) || holds_enum(elem) || holds_function(elem) => {
                self.print_elements(elem, values[0])
            }
            // a function value or a handle is written as its type, which this copy knows
            Type::Function { .. } | Type::Handle(_) => {
                let text = self.fresh();
                self.push(Inst::StrAddr {
                    dst: text,
                    text: type_text(ty),
                });
                self.push(Inst::Call {
                    dsts: vec![],
                    callee: Callee::Print(Type::Str),
                    args: vec![Operand::Reg(text)],
                });
            }
            Type::Map(key, value) => self.print_entries(Some(key), value, values[0]),
            // the table of the type of the value it holds writes it
            Type::Trait(_) => {
                let entry = match nested {
                    true => TABLE_PRINT_NESTED,
                    false => TABLE_PRINT,
                };
                let code = self.table_entry(values[0], entry);
                self.push(Inst::Call {
                    dsts: vec![],
                    callee: Callee::Value(Operand::Reg(code)),
                    args: vec![values[0], self.print_depth],
                });
            }
            // its own display says how it is written
            Type::Struct { .. } if self.implements(ty, DISPLAY) => {
                let text = Operand::Reg(self.compare_call(ty, DISPLAY, values, &[]));
                self.own(text, Some(RcKind::Str));
                self.push(Inst::Call {
                    dsts: vec![],
                    callee: Callee::Print(Type::Str),
                    args: vec![text],
                });
                self.release_temp(text);
            }
            Type::Struct { .. } | Type::Enum { .. } => {
                let label = self.helper(Helper::Print(ty.clone()));
                let mut args = values.to_vec();
                args.push(self.print_depth);
                self.push(Inst::Call {
                    dsts: vec![],
                    callee: Callee::Helper(label),
                    args,
                });
            }
            Type::Str if nested => self.push(Inst::Call {
                dsts: vec![],
                callee: Callee::Runtime("stone.print_str_quoted"),
                args: vec![values[0]],
            }),
            _ => self.push(Inst::Call {
                dsts: vec![],
                callee: Callee::Print(ty.clone()),
                args: vec![values[0]],
            }),
        }
    }

    /// Prints the list `list`, whose elements are of type `elem` and hold a tuple, as `[a, b]`,
    /// with a loop over its elements, since the runtime's list printers take one value each.
    fn print_elements(&mut self, elem: &Type, list: Operand) {
        self.print_entries(None, elem, list);
    }

    /// Prints the elements of `list` of type `elem` as [`Lowerer::print_elements`] does, or, with
    /// a `key` type, the entries of a map whose values are of type `elem`, as `{k: v, ...}`.
    fn print_entries(&mut self, key: Option<&Type>, elem: &Type, list: Operand) {
        let keyed = key.is_some() as usize;
        let width = keyed + self.leaves(elem).len();
        let (open, close) = match key {
            Some(_) => ('{', '}'),
            None => ('[', ']'),
        };
        let (header, body, separate, element, exit) = (
            self.new_block(),
            self.new_block(),
            self.new_block(),
            self.new_block(),
            self.new_block(),
        );
        if key.is_some() {
            self.close_up(list);
        }
        self.print_char(open);
        let count = self.element_count(list, width);
        let next = self.fresh();
        self.push(Inst::Copy {
            dst: next,
            src: Operand::Imm(0),
        });
        self.loop_depth += 1;
        self.start(header);
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Lt,
            float: false,
            lhs: Operand::Reg(next),
            rhs: count,
            then: body,
            otherwise: exit,
        });
        self.start(body);
        self.terminate(Terminator::CmpBranch {
            cond: Cond::Eq,
            float: false,
            lhs: Operand::Reg(next),
            rhs: Operand::Imm(0),
            then: element,
            otherwise: separate,
        });
        self.start(separate);
        self.print_char(',');
        self.print_char(' ');
        self.start(element);
        // printing changes nothing, so the list's values are borrowed
        let kinds = vec![None; width];
        let values = self.load_slots(list, Operand::Reg(next), width, 0..width, &kinds);
        if let Some(key) = key {
            self.print_flat(key, &values[..1], true);
        }
        // a set's entries hold no value
        if key.is_none() || width > 1 {
            if key.is_some() {
                self.print_char(':');
                self.print_char(' ');
            }
            self.print_flat(elem, &values[keyed..], true);
        }
        self.push(Inst::Binary {
            op: BinOp::Add,
            dst: next,
            lhs: Operand::Reg(next),
            rhs: Operand::Imm(1),
        });
        self.jump(header);
        self.loop_depth -= 1;
        self.start(exit);
        self.print_char(close);
    }

    /// Leaves null in each variable that gave its reference away and that its statement did not
    /// assign again, so releasing it later does nothing.
    fn clear_moved(&mut self) {
        let mut locals: Vec<VReg> = self.moved_locals.drain().collect();
        locals.sort_by_key(|reg| reg.0);
        for local in locals {
            self.push(Inst::Copy {
                dst: local,
                src: Operand::Imm(0),
            });
        }
        let mut globals: Vec<String> = self.moved_globals.drain().collect();
        globals.sort();
        for name in globals {
            self.push(Inst::StoreGlobal {
                name,
                src: Operand::Imm(0),
            });
        }
    }

    /// Returns whether `expr` is arithmetic on lists, which [`Lowerer::elementwise`] lowers.
    fn is_elementwise(&self, expr: &Expr) -> bool {
        matches!(
            expr.kind,
            ExprKind::BinOp { .. }
                | ExprKind::UnaryOp {
                    op: UnaryOp::UnaryAdd | UnaryOp::UnarySub | UnaryOp::Invert,
                    ..
                }
        ) && matches!(self.span_type(expr.span), Some(Type::List(_)))
    }

    /// Returns whether `expr` is a call to a stone function, rather than a builtin or a builtin
    /// method: a function, or a function of an `impl` block, possibly followed by `?`s.
    fn is_stone_call(&self, expr: &Expr) -> bool {
        let expr = expr.without_try();
        let ExprKind::Call { func, .. } = &expr.kind else {
            return false;
        };
        match &func.kind {
            ExprKind::Name { id, .. } => self.context.owned_params.contains_key(id),
            _ => self.context.methods.contains_key(&expr.span),
        }
    }

    /// Lowers `str(value)` of a value that is not a number, bool, or string, which writes it as
    /// `print` would into a new text and makes a string of that.
    ///
    /// For example, `str([1])` evaluates `[1]`, calls `stone.text_begin`, prints the list, and
    /// takes the string `"[1]"` from `stone.text_end`.
    fn display(
        &mut self,
        value: &Expr,
        into: Option<VReg>,
        kind: Option<RcKind>,
    ) -> Result<Operand, String> {
        let ty = self.type_of(value)?;
        let values = self.expr_flat(value)?;
        let outer = self.runtime_call("stone.text_begin", vec![], None);
        self.print_flat(&ty, &values, false);
        let text = self.runtime_call("stone.text_end", vec![outer], into);
        for value in values {
            self.release_temp(value);
        }
        self.own(text, kind);
        Ok(text)
    }

    /// Writes `values`, those of a value of type `ty`, into a new string as `print` writes them,
    /// as the builtin `display` does, and returns the string, which the caller owns.
    fn display_values(&mut self, ty: &Type, values: &[Operand]) -> Result<Operand, String> {
        let outer = self.runtime_call("stone.text_begin", vec![], None);
        self.print_flat(ty, values, false);
        Ok(self.runtime_call("stone.text_end", vec![outer], None))
    }

    /// Lowers a string with values in it, such as `"x is {x}"`, which evaluates every value
    /// first, left to right, then writes its text and its values in turn into a new text, as
    /// `print` would, and makes a string of that.
    ///
    /// For example, `"x is {x}"` calls `stone.text_begin`, prints `x is ` and then `x`, and takes
    /// the string from `stone.text_end`.
    fn joined(
        &mut self,
        pieces: &[Expr],
        into: Option<VReg>,
        kind: Option<RcKind>,
    ) -> Result<Operand, String> {
        let mut values = Vec::with_capacity(pieces.len());
        for piece in pieces {
            values.push(match &piece.kind {
                ExprKind::Constant { value, .. } if matches!(&**value, Constant::Str(_)) => None,
                ExprKind::FormattedValue { value, .. } => {
                    Some((self.expr_flat(value)?, self.type_of(value)?))
                }
                _ => Some((self.expr_flat(piece)?, self.type_of(piece)?)),
            });
        }
        let outer = self.runtime_call("stone.text_begin", vec![], None);
        for (piece, value) in pieces.iter().zip(&values) {
            match value {
                Some((leaves, ty)) => match &piece.kind {
                    ExprKind::FormattedValue { spec, .. } => self.print_formatted(ty, leaves, spec),
                    _ => self.print_flat(ty, leaves, false),
                },
                None => {
                    if let ExprKind::Constant { value, .. } = &piece.kind
                        && let Constant::Str(text) = &**value
                    {
                        self.print_text(text);
                    }
                }
            }
        }
        let text = self.runtime_call("stone.text_end", vec![outer], into);
        for value in values.into_iter().flatten().flat_map(|(leaves, _)| leaves) {
            self.release_temp(value);
        }
        self.own(text, kind);
        Ok(text)
    }

    /// Prints a value of a string as its format spec `spec` says, as the interpreter's
    /// `write_formatted` does: an int through the prelude's `spec_int`, a float (or an int with
    /// a float's type) from the digits `stone.print_float_fixed` or `stone.print_float_exp`
    /// writes through `spec_float`, and anything else as `print` writes it, cut by
    /// `spec_truncate` to a precision; then `spec_layout` groups and pads the text. The prelude's
    /// functions are called as helpers, which count no call, so a value formats at any depth, as
    /// in the interpreter.
    fn print_formatted(&mut self, ty: &Type, values: &[Operand], spec: &FormatSpec) {
        let numeric = matches!(ty, Type::Int | Type::Float);
        let float = spec.ty.is_some_and(Presentation::is_float);
        let sign = Operand::Imm(match spec.sign {
            Sign::Minus => 0,
            Sign::Plus => 1,
            Sign::Space => 2,
        });
        let flag = |value: bool| Operand::Imm(value as i64);
        let (radix, upper) = match spec.ty {
            Some(Presentation::Binary) => (2, false),
            Some(Presentation::Octal) => (8, false),
            Some(Presentation::Hex { upper }) => (16, upper),
            _ => (10, false),
        };
        let text = match ty {
            Type::Int if !float => {
                let prefix = match (spec.alternate, radix, upper) {
                    (false, _, _) | (_, 10, _) => "",
                    (_, 2, _) => "0b",
                    (_, 8, _) => "0o",
                    (_, _, false) => "0x",
                    (_, _, true) => "0X",
                };
                let prefix = self.literal_borrowed(prefix);
                let args = vec![values[0], Operand::Imm(radix), flag(upper), sign, prefix];
                self.prelude_call("spec_int", args)
            }
            Type::Int | Type::Float => {
                let mut x = values[0];
                if *ty == Type::Int {
                    let converted = self.fresh();
                    self.push(Inst::IntToFloat {
                        dst: converted,
                        src: x,
                    });
                    x = Operand::Reg(converted);
                }
                let precision = spec.precision.map_or(-1, |p| p as i64);
                // the general forms take scientific digits of one less than their precision
                let general = (spec.precision.unwrap_or(6).max(1) - 1) as i64;
                let fixed = spec.precision.unwrap_or(6) as i64;
                let (routine, places, kind, upper) = match spec.ty {
                    Some(Presentation::Fixed { upper }) => {
                        (Some("stone.print_float_fixed"), fixed, 0, upper)
                    }
                    Some(Presentation::Percent) => {
                        let scaled = self.fresh();
                        self.push(Inst::FloatBinary {
                            op: BinOp::Mul,
                            dst: scaled,
                            lhs: x,
                            rhs: Operand::Imm(100f64.to_bits() as i64),
                        });
                        x = Operand::Reg(scaled);
                        (Some("stone.print_float_fixed"), fixed, 0, false)
                    }
                    Some(Presentation::Exponent { upper }) => {
                        (Some("stone.print_float_exp"), fixed, 1, upper)
                    }
                    Some(Presentation::General { upper }) => {
                        (Some("stone.print_float_exp"), general, 2, upper)
                    }
                    _ if spec.precision.is_some() => {
                        (Some("stone.print_float_exp"), general, 3, false)
                    }
                    _ => (None, 0, 4, false),
                };
                let outer = self.runtime_call("stone.text_begin", vec![], None);
                match routine {
                    Some(routine) => {
                        self.push(Inst::Call {
                            dsts: vec![],
                            callee: Callee::Runtime(routine),
                            args: vec![x, Operand::Imm(places)],
                        });
                    }
                    None => self.push(Inst::Call {
                        dsts: vec![],
                        callee: Callee::Print(Type::Float),
                        args: vec![x],
                    }),
                }
                let body = self.runtime_call("stone.text_end", vec![outer], None);
                let percent = spec.ty == Some(Presentation::Percent);
                let args = vec![
                    body,
                    Operand::Imm(kind),
                    Operand::Imm(precision),
                    flag(spec.alternate),
                    flag(upper),
                    sign,
                    flag(percent),
                ];
                let text = self.prelude_call("spec_float", args);
                self.push(Inst::Release {
                    src: body,
                    kind: RcKind::Str,
                });
                text
            }
            _ => {
                let outer = self.runtime_call("stone.text_begin", vec![], None);
                self.print_flat(ty, values, false);
                let text = self.runtime_call("stone.text_end", vec![outer], None);
                match spec.precision {
                    Some(precision) => {
                        let args = vec![text, Operand::Imm(precision as i64)];
                        let cut = self.prelude_call("spec_truncate", args);
                        self.push(Inst::Release {
                            src: text,
                            kind: RcKind::Str,
                        });
                        cut
                    }
                    None => text,
                }
            }
        };
        let (fill, align) = spec.placement(numeric);
        let text = if spec.width > 0 || numeric && spec.grouping.is_some() {
            let fill = self.literal_borrowed(&fill.to_string());
            let grouping =
                self.literal_borrowed(&spec.grouping.map(String::from).unwrap_or_default());
            let align = match align {
                Align::Left => 0,
                Align::Right => 1,
                Align::Center => 2,
                Align::AfterSign => 3,
            };
            let args = vec![
                text,
                flag(numeric),
                flag(numeric && !float && radix != 10),
                flag(spec.alternate),
                fill,
                Operand::Imm(align),
                Operand::Imm(spec.width as i64),
                grouping,
            ];
            let laid = self.prelude_call("spec_layout", args);
            self.push(Inst::Release {
                src: text,
                kind: RcKind::Str,
            });
            laid
        } else {
            text
        };
        self.push(Inst::Call {
            dsts: vec![],
            callee: Callee::Print(Type::Str),
            args: vec![text],
        });
        self.push(Inst::Release {
            src: text,
            kind: RcKind::Str,
        });
    }

    /// Calls the prelude's function `name`, which borrows every one of `args` and returns a new
    /// string, as a helper, so the call counts toward no depth, as no call does when the
    /// interpreter formats a value.
    fn prelude_call(&mut self, name: &str, args: Vec<Operand>) -> Operand {
        let dst = self.fresh();
        self.push(Inst::Call {
            dsts: vec![dst],
            callee: Callee::Helper(function_label(&format!("{PRELUDE_MODULE}.{name}"))),
            args,
        });
        Operand::Reg(dst)
    }

    /// Prints `text` as it is, through the string printer.
    fn print_text(&mut self, text: &str) {
        let dst = self.fresh();
        self.push(Inst::StrAddr {
            dst,
            text: text.to_string(),
        });
        self.push(Inst::Call {
            dsts: vec![],
            callee: Callee::Print(Type::Str),
            args: vec![Operand::Reg(dst)],
        });
    }

    fn print_char(&mut self, c: char) {
        self.push(Inst::Call {
            dsts: vec![],
            callee: Callee::Runtime("stone.print_char"),
            args: vec![Operand::Imm(c as i64)],
        });
    }
}

/// Returns whether a value of type `ty` is or holds a tuple or struct, directly or in a list,
/// which lowering prints a value at a time rather than with a runtime printer.
///
/// For example, `tuple[int, str]` and `list[list[Point]]` do, and `list[int]` does not.
fn holds_flat(ty: &Type) -> bool {
    match ty {
        Type::Tuple(_) | Type::Struct { .. } | Type::Map(..) => true,
        Type::List(elem) => holds_flat(elem),
        _ => false,
    }
}

/// Returns the runtime routine that compares two strings, or two bytes, for equality: bytes may
/// hold a 0 byte, where `stone.str_eq` stops.
fn equality_routine(ty: &Type) -> &'static str {
    match ty {
        Type::Bytes => "stone.bytes_eq",
        _ => "stone.str_eq",
    }
}

/// Returns the runtime routine that orders two strings, or two bytes, giving -1, 0, or 1.
fn order_routine(ty: &Type) -> &'static str {
    match ty {
        Type::Bytes => "stone.bytes_cmp",
        _ => "stone.str_cmp",
    }
}

/// Returns whether a value of type `ty` is or holds a socket, listener, or window anywhere,
/// unless `seen` shows its struct or enum was already looked through, counting a function
/// value as one if `functions`, since a closure may have captured one.
///
/// For example, `list[socket]` holds one, and `fn(int) -> int` does if `functions`.
fn holds_handle(
    ty: &Type,
    types: (&Structs, &Enums),
    functions: bool,
    seen: &mut HashSet<String>,
) -> bool {
    let (structs, enums) = types;
    let mut holds = |ty: &Type| holds_handle(ty, types, functions, seen);
    match ty {
        Type::Handle(_) => true,
        Type::Function { .. } => functions,
        Type::List(elem) => holds(elem),
        Type::Map(_, value) => holds(value),
        Type::Tuple(fields) => fields.iter().any(holds),
        Type::Struct { .. } => {
            seen.insert(ty.to_string())
                && ty
                    .struct_fields(structs)
                    .iter()
                    .any(|(_, f)| holds_handle(f, types, functions, seen))
        }
        Type::Enum { .. } => {
            seen.insert(ty.to_string())
                && variants(enums, ty)
                    .iter()
                    .flat_map(|(_, fields)| fields)
                    .any(|f| holds_handle(f, types, functions, seen))
        }
        _ => false,
    }
}

/// Returns whether a value of type `ty` is a function value or a handle, or a list of them, at
/// any depth, which lowering prints as its type rather than with a runtime printer.
fn holds_function(ty: &Type) -> bool {
    match ty {
        Type::Function { .. } | Type::Handle(_) | Type::Trait(_) => true,
        Type::List(elem) => holds_function(elem),
        _ => false,
    }
}

/// Returns whether `pattern` tests the value it matches, rather than matching any value: a
/// variant, a literal, or either bound with `as`.
fn tests(pattern: &Pattern) -> bool {
    match &pattern.kind {
        PatternKind::Variant { .. } | PatternKind::Literal(_) => true,
        PatternKind::As { pattern, .. } => tests(pattern),
        _ => false,
    }
}

/// Returns whether `pattern` binds a name anywhere.
fn binds(pattern: &Pattern) -> bool {
    !matches!(
        pattern.kind,
        PatternKind::Wildcard | PatternKind::Literal(_)
    )
}

/// Returns whether `target` is a variable or values of variables an assignment replaces as a
/// whole: a name, names to unpack into, or a field of a variable, such as `p.items`, but not a
/// list element, whose indexes are read after a call.
fn is_variable_target(target: &Expr) -> bool {
    match &target.kind {
        ExprKind::Name { .. } => true,
        ExprKind::Tuple { elts, .. } => elts.iter().all(is_variable_target),
        ExprKind::Attribute { value, .. } => is_variable_target(value),
        _ => false,
    }
}

/// Returns whether the place `expr` is reached through a struct's field, as `ps[i].x` and
/// `p.items[0]` are.
fn has_field(expr: &Expr) -> bool {
    place(expr).is_some_and(|(_, steps)| steps.iter().any(|s| matches!(s, Step::Field(_))))
}

/// Where the value a change reaches lives, from [`Lowerer::locate`].
enum Location {
    /// Variables of lowering, locals or globals, one for each value, such as `p.1`.
    Leaves(Vec<String>),
    /// `count` slots of the unique list `list`, from slot `first`.
    Slots {
        list: Operand,
        first: Operand,
        count: usize,
    },
}

/// Returns whether `==` compares values of type `ty` part by part: a tuple, a struct, an enum
/// value, a list, or a map, rather than one number, bool, or string.
fn is_compound(ty: &Type) -> bool {
    matches!(
        ty,
        Type::Tuple(_) | Type::Struct { .. } | Type::Enum { .. } | Type::List(_) | Type::Map(..)
    )
}

/// Returns whether a value of type `ty` is or holds an enum value, in a list or tuple, which
/// lowering prints with a function it makes for the enum's type.
///
/// For example, `option[int]` and `list[tuple[int, Shape]]` do, and `list[int]` does not.
fn holds_enum(ty: &Type) -> bool {
    match ty {
        Type::Enum { .. } => true,
        Type::List(elem) => holds_enum(elem),
        Type::Map(_, value) => holds_enum(value),
        Type::Tuple(fields) => fields.iter().any(holds_enum),
        _ => false,
    }
}

/// Returns, for each function in `body`, whether it owns each of its parameters, which it does if
/// it assigns or changes the parameter.
///
/// For example, `fn add(xs: list[int], x: int) -> list[int]: xs.append(x): ret xs` owns `xs`
/// but not `x`.
fn owned_params(body: &[Stmt], methods: &Methods) -> HashMap<String, Vec<bool>> {
    let mut owned = HashMap::new();
    let mut add = |name: String, args: &crate::ast::Arguments, body: &[Stmt]| {
        let mut assigned = Vec::new();
        collect_assigned(body, &mut assigned);
        let mut changed = HashSet::new();
        collect_changed(body, &mut changed, methods);
        let mut sums = HashSet::new();
        sum_starts(body, &mut sums);
        let params = args
            .args
            .iter()
            .map(|arg| {
                changed.contains(&arg.arg)
                    || assigned.iter().any(|(name, _)| *name == arg.arg)
                    || (sums.contains(arg.arg.as_str())
                        && arg.annotation.as_ref().is_some_and(|ty| {
                            matches!(ty.kind, TypeExprKind::Str | TypeExprKind::Bytes)
                        }))
            })
            .collect();
        owned.insert(name, params);
    };
    for stmt in body {
        match &stmt.kind {
            StmtKind::FunctionDef {
                name, args, body, ..
            } => add(name.clone(), args, body),
            StmtKind::ImplDef {
                name: owner,
                methods: defs,
                ..
            }
            | StmtKind::TraitDef {
                name: owner,
                methods: defs,
                ..
            } => {
                for def in defs {
                    if let StmtKind::FunctionDef {
                        name, args, body, ..
                    } = &def.kind
                    {
                        add(format!("{owner}.{name}"), args, body);
                    }
                }
            }
            _ => {}
        }
    }
    owned
}

/// Adds to `names` every variable that starts a chain of `+` that is the whole value of a `ret`
/// or an assignment in `body`, such as `out` in `ret out + x`.
///
/// A `str` or `bytes` parameter that does is owned, so at its last use the sum takes the
/// caller's reference and appends in place rather than copying the caller's text.
fn sum_starts<'a>(body: &'a [Stmt], names: &mut HashSet<&'a str>) {
    for stmt in body {
        let value = match &stmt.kind {
            StmtKind::Return { value: Some(value) } => Some(&**value),
            StmtKind::Assign { value, .. } => Some(&**value),
            _ => None,
        };
        if let Some(mut first) = value
            && matches!(
                first.kind,
                ExprKind::BinOp {
                    op: Operator::Add,
                    ..
                }
            )
        {
            while let ExprKind::BinOp {
                op: Operator::Add,
                left,
                ..
            } = &first.kind
            {
                first = left;
            }
            if let ExprKind::Name { id, .. } = &first.kind {
                names.insert(id.as_str());
            }
        }
        for block in stmt.blocks() {
            sum_starts(block, names);
        }
    }
}

/// What `==` compares in turn, from [`Lowerer::compared`]: one value, or the values of a struct
/// that implements `eq`, which its `eq` compares, with how many there are.
enum Compared {
    Value(Type),
    Custom(Type, usize),
}

/// Arithmetic on lists with its operands evaluated, from [`Lowerer::fused`].
enum Fused {
    /// A number, the same for every element.
    Number(Operand),
    List(FusedList),
    /// An operation on ints, or on floats if `float`.
    Binary {
        op: BinOp,
        float: bool,
        lhs: Box<Fused>,
        rhs: Box<Fused>,
    },
    Neg {
        float: bool,
        operand: Box<Fused>,
    },
}

/// A list operand of arithmetic on lists, read one element at a time.
struct FusedList {
    value: Operand,
    /// Whether its elements are floats.
    float: bool,
    /// The variable it is, if any, which can give its list to the result.
    name: Option<String>,
}

/// The most nodes a [`Fused`] tree may have to be computed in pairs, so that its numbers, its
/// intermediate results, and the few registers a packed loop needs besides fit the 13 vector
/// registers x64 has free.
const MAX_PACKED_SIZE: usize = 10;

impl Fused {
    /// Returns whether every operation in the tree can be computed several elements at a time
    /// with packed instructions, on floats if `float` and ints otherwise: adding, subtracting,
    /// multiplying, and negating either, and dividing floats. Ints wrap, so a vector multiply
    /// gives what the interpreter does, though a backend without one packs no int multiply.
    fn packable(&self, float: bool) -> bool {
        match self {
            Fused::Number(_) => true,
            Fused::List(leaf) => leaf.float == float,
            Fused::Binary {
                op,
                float: node,
                lhs,
                rhs,
            } => {
                let packs = match op {
                    BinOp::Add | BinOp::Sub | BinOp::Mul => true,
                    BinOp::Div => float,
                    BinOp::And | BinOp::Or | BinOp::Xor => !float,
                    // a shift may fail partway through a group
                    BinOp::Rem | BinOp::Pow | BinOp::DivUnchecked | BinOp::Shl | BinOp::Shr => {
                        false
                    }
                };
                packs && *node == float && lhs.packable(float) && rhs.packable(float)
            }
            Fused::Neg {
                float: node,
                operand,
            } => *node == float && operand.packable(float),
        }
    }

    /// Returns how many nodes the tree has.
    fn size(&self) -> usize {
        match self {
            Fused::Number(_) | Fused::List(_) => 1,
            Fused::Binary { lhs, rhs, .. } => 1 + lhs.size() + rhs.size(),
            Fused::Neg { operand, .. } => 1 + operand.size(),
        }
    }

    /// Returns the tree as a kernel for [`Inst::Packed`], reading each list through its data
    /// pointer in `data`.
    fn kernel(&self, data: &HashMap<Operand, Operand>) -> Kernel {
        match self {
            Fused::Number(value) => Kernel::Number(*value),
            Fused::List(leaf) => Kernel::Element(data[&leaf.value]),
            Fused::Binary { op, lhs, rhs, .. } => {
                Kernel::Binary(*op, Box::new(lhs.kernel(data)), Box::new(rhs.kernel(data)))
            }
            Fused::Neg { operand, .. } => Kernel::Neg(Box::new(operand.kernel(data))),
        }
    }

    /// Adds every list in the tree to `out`, left to right.
    fn lists<'a>(&'a self, out: &mut Vec<&'a FusedList>) {
        match self {
            Fused::Number(_) => {}
            Fused::List(leaf) => out.push(leaf),
            Fused::Binary { lhs, rhs, .. } => {
                lhs.lists(out);
                rhs.lists(out);
            }
            Fused::Neg { operand, .. } => operand.lists(out),
        }
    }
}

/// Returns the IR operation for an arithmetic operator.
///
/// For example, `bin_op(Operator::Modulo)` is `BinOp::Rem`.
fn bin_op(op: Operator) -> BinOp {
    match op {
        Operator::Add => BinOp::Add,
        Operator::Subtract => BinOp::Sub,
        Operator::Multiply => BinOp::Mul,
        Operator::Divide => BinOp::Div,
        Operator::Modulo => BinOp::Rem,
        Operator::Power => BinOp::Pow,
        Operator::BitAnd => BinOp::And,
        Operator::BitOr => BinOp::Or,
        Operator::BitXor => BinOp::Xor,
        Operator::LShift => BinOp::Shl,
        Operator::RShift => BinOp::Shr,
    }
}

/// Returns whether `ty` is a number, a bool, or a string, whose operators are builtin whatever
/// trait a bound calls them through.
fn is_builtin_operand(ty: &Type) -> bool {
    matches!(
        ty,
        Type::Int | Type::Float | Type::Bool | Type::Str | Type::Bytes
    )
}

/// Returns the operator trait of `function`, such as `add` for `add.add`, if it is one and a
/// receiver of `ty` has it builtin.
fn builtin_operand<'a>(function: &'a str, ty: &Type) -> Option<&'a str> {
    let (trait_, _) = function.split_once('.')?;
    (OPERATOR_TRAITS.contains(&trait_) && is_builtin_operand(ty)).then_some(trait_)
}

/// Returns whether evaluating `expr` can call a function or method, which is the only way code
/// can change a list while an expression is being evaluated.
///
/// For example, `i + 1` and `a[i]` make no calls, but `f(i)` and `xs.len()` do.
fn has_call(expr: &Expr) -> bool {
    match &expr.kind {
        // making a closure changes no list
        ExprKind::Lambda { .. } | ExprKind::Closure { .. } => false,
        // a struct among a string's values may be written by its own `display`
        ExprKind::Call { .. } | ExprKind::JoinedStr { .. } | ExprKind::FormattedValue { .. } => {
            true
        }
        ExprKind::Constant { .. } | ExprKind::Name { .. } => false,
        ExprKind::BinOp { left, right, .. } => has_call(left) || has_call(right),
        ExprKind::UnaryOp { operand, .. } | ExprKind::Try { value: operand } => has_call(operand),
        ExprKind::BoolOp { values, .. }
        | ExprKind::List { elts: values, .. }
        | ExprKind::Set { elts: values }
        | ExprKind::Tuple { elts: values, .. } => values.iter().any(has_call),
        ExprKind::Dict { keys, values } => keys.iter().chain(values).any(has_call),
        ExprKind::Compare {
            left, comparators, ..
        } => has_call(left) || comparators.iter().any(has_call),
        ExprKind::Subscript { value, slice, .. } => has_call(value) || has_call(slice),
        ExprKind::Attribute { value, .. } => has_call(value),
        ExprKind::Slice { lower, upper, step } => [lower, upper, step]
            .into_iter()
            .flatten()
            .any(|b| has_call(b)),
    }
}
