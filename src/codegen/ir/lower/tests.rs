use super::*;
use crate::checker::TypeChecker;
use crate::driver::parse_program;
use crate::span::Pos;

/// Parses, checks, and lowers `source`, returning the IR dump of every function and `main`.
fn dump(source: &str) -> String {
    let program = lower_source(source);
    program
        .functions
        .iter()
        .map(ToString::to_string)
        .collect::<String>()
}

fn lower_source(source: &str) -> Program {
    let module = parse_program(source).unwrap();
    let analysis = TypeChecker::new().analyze(&module);
    assert!(
        analysis.diagnostics.is_empty(),
        "{:?}",
        analysis.diagnostics
    );
    lower(&module, &analysis).unwrap()
}

#[test]
fn assigning_an_expression_to_a_local_writes_it_directly() {
    assert_eq!(
        dump("fn f(x: int) -> int:\n    x = x + 1\n    ret x\n"),
        "fn f(v0):\nb0:\n  v0 = add v0, 1\n  ret v0\nfn main():\nb0:\n  ret 0\n"
    );
}

#[test]
fn an_augmented_local_writes_it_directly() {
    assert_eq!(
        dump("fn f(x: int) -> int:\n    x += 1\n    ret x\n"),
        dump("fn f(x: int) -> int:\n    x = x + 1\n    ret x\n")
    );
}

#[test]
fn an_augmented_element_reads_it_then_changes_it() {
    let source =
        "fn f(xs: list[int], i: int) -> list[int]:\n    xs[i] *= 3\n    ret xs\nprint(f([1], 0))\n";
    assert_eq!(
        dump(source).split("fn main").next().unwrap(),
        "fn f(v0, v1):\n\
         b0:\n  v2 = list_load v0, v1\n  v3 = mul v2, 3\n  v0 = list_unique v0\n  \
         list_store v0, v1, v3\n  ret v0\n"
    );
}

#[test]
fn an_augmented_element_evaluates_its_index_once() {
    let source = "fn pick() -> int:\n    ret 0\nfn f(xs: list[int]) -> list[int]:\n    xs[pick()] += 1\n    ret xs\nprint(f([1]))\n";
    let ir = dump(source);
    let f = ir
        .split("fn f(")
        .nth(1)
        .unwrap()
        .split("fn main")
        .next()
        .unwrap();
    assert_eq!(f.matches("pick").count(), 1, "{f}");
}

#[test]
fn an_augmented_list_is_changed_in_place() {
    let ir = first_function(
        "fn f(a: list[int], b: list[int]) -> list[int]:\n    a += b\n    ret a\nf([1], [2])\n",
    );
    assert!(ir.contains("call stone.list_reuse"), "{ir}");
    assert!(!ir.contains("stone.list_new"), "{ir}");
}

#[test]
fn an_augmented_row_is_replaced_by_a_new_one() {
    let ir = first_function(
        "fn f(rows: list[list[int]]) -> list[list[int]]:\n    rows[0] += 1\n    ret rows\nf([[1]])\n",
    );
    // one loop over the row, stored over the old row, which is released
    assert_eq!(ir.matches("list_set").count(), 1, "{ir}");
    assert!(ir.contains("call stone.list_new"), "{ir}");
    assert!(ir.contains("= list_store v0, 0, v"), "{ir}");
    assert!(ir.contains("release_list"), "{ir}");
}

#[test]
fn a_while_test_becomes_a_compare_and_branch() {
    let source =
        "fn f(n: int) -> int:\n    i = 0\n    while i < n:\n        i = i + 1\n    ret i\n";
    assert_eq!(
        dump(source).split("fn main").next().unwrap(),
        "fn f(v0):\n\
         b0:\n  v1 = copy 0\n  jmp b1\n\
         b1:\n  br_lt v1, v0 -> b2, b3\n\
         b2:\n  v1 = add v1, 1\n  jmp b1\n\
         b3:\n  ret v1\n"
    );
    let program = lower_source(source);
    let depths: Vec<u32> = program.functions[0]
        .blocks
        .iter()
        .map(|b| b.loop_depth)
        .collect();
    assert_eq!(depths, [0, 1, 1, 0]);
}

#[test]
fn chained_compares_and_boolean_operators_in_conditions_branch_directly() {
    let source = "fn f(a: int, b: int, c: int) -> int:\n    if a < b < c and not a == c:\n        ret 1\n    ret 0\n";
    assert_eq!(
        dump(source).split("fn main").next().unwrap(),
        "fn f(v0, v1, v2):\n\
         b0:\n  br_lt v0, v1 -> b1, b4\n\
         b1:\n  br_lt v1, v2 -> b2, b4\n\
         b2:\n  br_eq v0, v2 -> b4, b3\n\
         b3:\n  ret 1\n\
         b4:\n  ret 0\n"
    );
}

#[test]
fn a_range_loop_counts_with_hidden_vregs_and_copies_a_variable_bound() {
    let source = "fn f(n: int) -> int:\n    t = 0\n    for i in range(1, n):\n        t = t + i\n    ret t\n";
    assert_eq!(
        dump(source).split("fn main").next().unwrap(),
        "fn f(v0):\n\
         b0:\n  v1 = copy 0\n  v3 = copy 1\n  v4 = copy v0\n  jmp b1\n\
         b1:\n  br_lt v3, v4 -> b2, b3\n\
         b2:\n  v2 = copy v3\n  v3 = add v3, 1\n  v1 = add v1, v2\n  jmp b1\n\
         b3:\n  ret v1\n"
    );
}

#[test]
fn a_constant_range_bound_stays_an_immediate() {
    let dump = dump("fn f():\n    for i in range(10):\n        print(i)\n");
    assert!(dump.contains("br_lt v1, 10 -> "), "{dump}");
}

#[test]
fn top_level_list_loops_hold_their_list_and_main_releases_globals() {
    let source = "xs = [1, 2]\nfor x in xs:\n    if x > 1:\n        break\n    print(x)\nret 5\n";
    assert_eq!(
        dump(source),
        "fn main():\n\
         b0:\n  v0 = call stone.list_new(2, 0)\n  list_init v0[0], 1\n  list_init v0[1], 2\n  \
         v1 = load_global xs\n  store_global xs, v0\n  release_list v1\n  \
         v3 = load_global xs\n  retain v3\n  v2 = copy 0\n  jmp b1\n\
         b1:\n  v4 = len v3\n  br_lt v2, v4 -> b2, b5\n\
         b2:\n  v5 = list_get v3, v2\n  store_global x, v5\n  v2 = add v2, 1\n  \
         v6 = load_global x\n  br_gt v6, 1 -> b3, b4\n\
         b3:\n  jmp b5\n\
         b4:\n  v7 = load_global x\n  v8 = call stone.text_begin()\n  call print[int](v7)\n  \
         call stone.text_print(v8)\n  jmp b1\n\
         b5:\n  release_list v3\n  v9 = load_global xs\n  release_list v9\n  ret 0\n"
    );
}

#[test]
fn and_as_a_value_short_circuits_through_a_result_vreg() {
    assert_eq!(
        dump("fn f(a: bool, b: bool) -> bool:\n    ret a and b\nprint(f(true, false))\n")
            .split("fn main")
            .next()
            .unwrap(),
        "fn f(v0, v1):\n\
         b0:\n  v2 = copy v0\n  br v2 -> b1, b2\n\
         b1:\n  v2 = copy v1\n  jmp b2\n\
         b2:\n  ret v2\n"
    );
}

#[test]
fn a_list_literal_is_built_before_its_variable_lets_go_of_the_old_list() {
    assert_eq!(
        dump("fn f(x: list[int]) -> list[int]:\n    x = [x[0]]\n    ret x\nprint(f([1]))\n")
            .split("fn main")
            .next()
            .unwrap(),
        "fn f(v0):\n\
         b0:\n  v1 = list_load v0, 0\n  v2 = call stone.list_new(1, 0)\n  \
         list_init v2[0], v1\n  release_list v0\n  v0 = copy v2\n  ret v0\n"
    );
}

#[test]
fn assigning_a_string_releases_the_old_value_after_computing_the_new_one() {
    assert_eq!(
        dump("fn f(s: str) -> str:\n    s = s + \"x\"\n    ret s\nprint(f(\"a\"))\n"),
        "fn f(v0):\n\
         b0:\n  v1 = str \"x\"\n  v2 = call stone.str_append(v0, v1)\n  \
         v0 = copy v2\n  ret v0\n\
         fn main():\n\
         b0:\n  v0 = str \"a\"\n  retain v0\n  v1 = call f(v0)\n  v2 = call stone.text_begin()\n  \
         call print[str](v1)\n  call stone.text_print(v2)\n  release_str v1\n  ret 0\n"
    );
}

#[test]
fn str_of_a_list_writes_it_into_a_new_text() {
    assert_eq!(
        dump("xs = [1]\ns = str(xs)\n")
            .split("b0:\n")
            .nth(1)
            .unwrap(),
        "  v0 = call stone.list_new(1, 0)\n  list_init v0[0], 1\n  v1 = load_global xs\n  \
         store_global xs, v0\n  release_list v1\n  v2 = load_global xs\n  \
         v3 = call stone.text_begin()\n  call print[list[int]](v2)\n  \
         v4 = call stone.text_end(v3)\n  v5 = load_global s\n  store_global s, v4\n  \
         release_str v5\n  v6 = load_global xs\n  release_list v6\n  v7 = load_global s\n  \
         release_str v7\n  ret 0\n"
    );
}

#[test]
fn a_struct_that_implements_display_is_written_by_its_display() {
    let dump = dump(
        "struct P:\n    x: int\nimpl display for P:\n    fn display(self) -> str:\n        \
         ret \"p\"\nprint(P(x=1))\n",
    );
    let main = dump.split("fn main():\n").nth(1).unwrap();
    assert!(main.contains("call P.display(1)\n"), "{main}");
    assert!(!dump.contains("print_struct"), "{dump}");
}

#[test]
fn parameters_are_borrowed_unless_changed_and_temporaries_are_released_once_used() {
    let source = "fn f(xs: list[str], i: int):\n    xs[i] = xs[0]\n    g(xs[1] + \"!\")\n\
                  fn g(s: str) -> str:\n    ret s\nf([\"a\"], 0)\n";
    assert_eq!(
        dump(source).split("fn main").next().unwrap(),
        "fn f(v0, v1):\n\
         b0:\n  v2 = list_load v0, 0\n  retain v2\n  v0 = list_unique v0\n  \
         v3 = list_store v0, v1, v2\n  release_str v3\n  v4 = list_load v0, 1\n  retain v4\n  \
         v5 = str \"!\"\n  v6 = call stone.str_append(v4, v5)\n  \
         v7 = call g(v6)\n  release_str v6\n  release_str v7\n  release_list v0\n  ret 0\n\
         fn g(v0):\n\
         b0:\n  retain v0\n  ret v0\n"
    );
}

#[test]
fn a_chain_of_string_compares_releases_its_operand_when_it_stops_early() {
    assert_eq!(
        dump("fn f(a: str, b: str, c: str) -> bool:\n    ret a == b + \"\" == c\nprint(f(\"a\", \"b\", \"c\"))\n")
            .split("fn main")
            .next()
            .unwrap(),
        "fn f(v0, v1, v2):\n\
         b0:\n  v4 = str \"\"\n  v5 = call stone.str_concat(v1, v4)\n  \
         v3 = call stone.str_eq(v0, v5)\n  br v3 -> b2, b1\n\
         b1:\n  release_str v5\n  jmp b3\n\
         b2:\n  v3 = call stone.str_eq(v5, v2)\n  release_str v5\n  jmp b3\n\
         b3:\n  ret v3\n"
    );
}

#[test]
fn returning_from_a_list_loop_releases_the_list_and_gives_up_the_local() {
    let source = "fn f(xs: list[str]) -> str:\n    for x in xs:\n        if x == \"a\":\n            ret x\n    \
                  ret \"\"\nprint(f([\"a\"]))\n";
    assert_eq!(
        dump(source).split("fn main").next().unwrap(),
        "fn f(v0):\n\
         b0:\n  v1 = copy 0\n  v3 = copy v0\n  retain v3\n  v2 = copy 0\n  jmp b1\n\
         b1:\n  v4 = len v3\n  br_lt v2, v4 -> b2, b5\n\
         b2:\n  v5 = list_get v3, v2\n  retain v5\n  release_str v1\n  v1 = copy v5\n  \
         v2 = add v2, 1\n  v7 = str \"a\"\n  v6 = call stone.str_eq(v1, v7)\n  br v6 -> b3, b4\n\
         b3:\n  release_list v3\n  ret v1\n\
         b4:\n  jmp b1\n\
         b5:\n  release_list v3\n  v8 = str \"\"\n  retain v8\n  release_str v1\n  ret v8\n"
    );
}

#[test]
fn functions_read_globals_with_a_check_and_main_without() {
    let dump = dump("g = int(\"1\").unwrap()\nfn f() -> int:\n    ret g\nprint(g + f())\n");
    assert!(dump.contains("v0 = load_global_checked g"), "{dump}");
    assert!(dump.contains("= load_global g"), "{dump}");
}

#[test]
fn a_global_assigned_one_literal_reads_as_an_immediate() {
    let source = "m = 7\nhalf = -0.5\nfn f(x: int) -> int:\n    ret x % m\n\
                  fn g(x: float) -> float:\n    ret x * half\nprint(f(9))\nprint(g(1.0) + half)\n";
    let dump = dump(source);
    assert!(dump.contains("rem v0, 7"), "{dump}");
    let half = (-0.5f64).to_bits() as i64;
    assert!(dump.contains(&format!("fmul v0, {half}")), "{dump}");
    assert!(!dump.contains("load_global"), "{dump}");
}

#[test]
fn a_global_assigned_more_than_once_is_read_from_memory() {
    for source in [
        "m = 7\nfn f(x: int) -> int:\n    ret x % m\nm = 8\nprint(f(9))\n",
        "m = 7\nfn f(x: int) -> int:\n    ret x % m\nif f(1) > 0:\n    m += 1\nprint(f(9))\n",
        "m = 7\nfn f(x: int) -> int:\n    ret x % m\nfor m in range(2, 4):\n    print(f(9))\n",
        "trait Bump:\n    fn step(self) -> Self\n    fn bump(self):\n        self = self.step()\n\
         impl Bump for int:\n    fn step(self) -> int:\n        ret self + 1\n\
         m = 7\nfn f(x: int) -> int:\n    ret x % m\nm.bump()\nprint(f(9))\n",
    ] {
        let dump = dump(source);
        assert!(dump.contains("load_global_checked m"), "{dump}");
    }
}

#[test]
fn a_global_a_function_may_read_before_its_assignment_is_read_from_memory() {
    let direct =
        dump("fn f() -> int:\n    ret m\nfn g() -> int:\n    ret f()\nprint(g())\nm = 7\n");
    assert!(direct.contains("load_global_checked m"), "{direct}");
    let value = dump(
        "fn f() -> int:\n    ret m\nfn call(h: fn() -> int) -> int:\n    ret h()\nk = 1\n\
         print(call(f))\nm = 7\n",
    );
    assert!(value.contains("load_global_checked m"), "{value}");
    // a function called only after the assignment sees the literal
    let after = dump("fn f() -> int:\n    ret m\nprint(1)\nm = 7\nprint(f())\n");
    assert!(!after.contains("load_global_checked m"), "{after}");
}

#[test]
fn negative_literals_fold_to_immediates() {
    let ints = dump("fn f(x: int) -> int:\n    ret x / -4\nprint(f(8))\n");
    assert!(ints.contains("div v0, -4"), "{ints}");
    let floats = dump("fn f(x: float) -> float:\n    ret x * -1.5\nprint(f(2.0))\n");
    let bits = (-1.5f64).to_bits() as i64;
    assert!(floats.contains(&format!("fmul v0, {bits}")), "{floats}");
}

#[test]
fn methods_lower_to_list_and_string_operations() {
    let source = "fn f(xs: list[int], s: str) -> int:\n    xs.append(s.len())\n    ret xs.len()\nf([], \"a\")\n";
    assert_eq!(
        dump(source).split("fn main").next().unwrap(),
        "fn f(v0, v1):\n\
         b0:\n  v2 = str_len v1\n  v0 = list_unique v0\n  \
         call stone.list_append(v0, v2)\n  v3 = len v0\n  release_list v0\n  ret v3\n"
    );
}

#[test]
fn a_changed_parameter_is_owned_and_made_unique_before_each_change() {
    let source = "fn f(xs: list[int], i: int) -> list[int]:\n    xs[i] = 0\n    xs.append(i)\n    ret xs\nprint(f([1], 0))\n";
    assert_eq!(
        dump(source).split("fn main").next().unwrap(),
        "fn f(v0, v1):\n\
         b0:\n  v0 = list_unique v0\n  list_store v0, v1, 0\n  \
         v0 = list_unique v0\n  call stone.list_append(v0, v1)\n  ret v0\n"
    );
}

#[test]
fn sort_makes_the_list_unique_then_calls_the_routine_for_its_elements() {
    let source = "fn f(xs: list[int], ys: list[float], zs: list[str]):\n    \
                  xs.sort()\n    ys.sort()\n    zs.sort()\n    print(xs, ys, zs)\n\
                  f([1], [1.0], [\"a\"])\n";
    let dump = dump(source);
    let sorts = "b0:\n  v0 = list_unique v0\n  call stone.list_sort_int(v0)\n  \
                 v1 = list_unique v1\n  call stone.list_sort_float(v1)\n  \
                 v2 = list_unique v2\n  call stone.list_sort_str(v2)\n";
    assert!(dump.contains(sorts), "{dump}");
}

#[test]
fn a_nested_change_makes_every_list_on_the_way_unique() {
    let dump = dump("grid = [[1]]\ngrid[0][0] = 2\n");
    let change = "v3 = load_global grid\n  v4 = list_unique v3\n  store_global grid, v4\n  \
                  v5 = list_load v4, 0\n  v5 = list_unique v5\n  list_store v4, 0, v5\n  \
                  list_store v5, 0, 2\n";
    assert!(dump.contains(change), "{dump}");
}

/// A function that appends to its parameter and returns it, for the tests of moves below.
const ADD: &str = "fn add(xs: list[int], x: int) -> list[int]:\n    xs.append(x)\n    ret xs\n";

#[test]
fn the_caller_gives_an_owned_parameter_its_reference() {
    // a borrowed variable is retained for the call, and a temporary is given up
    let source = format!(
        "{ADD}fn f(ys: list[int]) -> list[list[int]]:\n    ret [add(ys, 1), add([2], 3)]\nprint(f([0]))\n"
    );
    let dump = dump(&source);
    assert!(
        dump.contains(
            "retain v0\n  v1 = call add(v0, 1)\n  v2 = call stone.list_new(1, 0)\n  \
             list_init v2[0], 2\n  v3 = call add(v2, 3)\n  v4 = call stone.list_new(2, 2)\n"
        ),
        "{dump}"
    );
}

#[test]
fn a_local_assigned_the_result_of_a_call_is_moved_into_it() {
    let source = format!(
        "{ADD}fn f(xs: list[int]) -> list[int]:\n    xs = add(xs, 1)\n    ret xs\nprint(f([0]))\n"
    );
    let dump = dump(&source);
    assert!(
        dump.contains("fn f(v0):\nb0:\n  v1 = call add(v0, 1)\n  v0 = copy v1\n  ret v0\n"),
        "{dump}"
    );
}

#[test]
fn only_one_of_two_copies_of_an_argument_moves() {
    let source = "fn two(xs: list[int], ys: list[int]) -> list[int]:\n    ys.append(2)\n    xs.append(ys.len())\n    ret xs\n\
                  fn f(xs: list[int]) -> list[int]:\n    xs = two(xs, xs)\n    ret xs\nprint(f([0]))\n";
    let dump = dump(source);
    assert!(
        dump.contains("fn f(v0):\nb0:\n  retain v0\n  v1 = call two(v0, v0)\n  v0 = copy v1\n"),
        "{dump}"
    );
}

#[test]
fn a_global_moves_only_into_a_function_that_never_reads_it() {
    let moved = dump(&format!("{ADD}xs = [0]\nxs = add(xs, 1)\n"));
    assert!(
        moved.contains("v2 = load_global xs\n  v3 = call add(v2, 1)\n  store_global xs, v3\n"),
        "{moved}"
    );
    // `peek` reads xs, so the call needs a copy
    let source = "fn peek(ys: list[int]) -> list[int]:\n    ys.append(xs[0])\n    ret ys\n\
                  fn add(ys: list[int]) -> list[int]:\n    ys.append(1)\n    ret peek(ys)\nxs = [0]\nxs = add(xs)\n";
    let kept = dump(source);
    assert!(
        kept.contains("v2 = load_global xs\n  retain v2\n  v3 = call add(v2)\n"),
        "{kept}"
    );
}

#[test]
fn a_variable_moves_into_a_call_at_its_last_use_and_is_left_null() {
    let source = format!(
        "{ADD}fn f(n: int) -> list[int]:\n    xs = [n]\n    ys = add(xs, 1)\n    ret ys\nprint(f(0))\n"
    );
    let dump = dump(&source);
    assert!(
        dump.contains("v4 = call add(v1, 1)\n  release_list v2\n  v2 = copy v4\n  v1 = copy 0\n"),
        "{dump}"
    );
    // a later read keeps the variable's own copy
    let source = format!(
        "{ADD}fn f(n: int) -> list[int]:\n    xs = [n]\n    ys = add(xs, 1)\n    print(xs)\n    ret ys\n\
         print(f(0))\n"
    );
    let dump = super::tests::dump(&source);
    assert!(
        dump.contains("retain v1\n  v4 = call add(v1, 1)\n"),
        "{dump}"
    );
}

#[test]
fn a_variable_moves_into_another_variable_or_a_list_at_its_last_use() {
    let dump =
        dump("fn f(n: int) -> list[int]:\n    xs = [n]\n    ys = xs\n    ret ys\nprint(f(0))\n");
    assert!(
        dump.contains(
            "release_list v2\n  v2 = copy v1\n  v1 = copy 0\n  release_list v1\n  ret v2\n"
        ),
        "{dump}"
    );
    let source = "fn f(n: int) -> list[list[int]]:\n    rows = []\n    row = [n]\n    rows.append(row)\n    \
                  ret rows\nprint(f(0))\n";
    let dump = super::tests::dump(source);
    assert!(
        dump.contains("v1 = list_unique v1\n  call stone.list_append(v1, v2)\n  v2 = copy 0\n"),
        "{dump}"
    );
}

#[test]
fn a_global_moves_at_its_last_use_in_main() {
    let dump = dump(&format!("{ADD}xs = [1]\nys = add(xs, 2)\nprint(ys)\n"));
    assert!(
        dump.contains("v2 = load_global xs\n  v3 = call add(v2, 2)\n"),
        "{dump}"
    );
    assert!(dump.contains("store_global xs, 0\n"), "{dump}");
}

#[test]
fn returning_a_call_moves_the_locals_it_is_given() {
    let source = "fn fill(xs: list[int], n: int) -> list[int]:\n    if n == 0:\n        ret xs\n    xs.append(n)\n    \
                  ret fill(xs, n - 1)\nprint(fill([], 3))\n";
    let dump = dump(source);
    assert!(
        dump.contains("v2 = sub v1, 1\n  v3 = call fill(v0, v2)\n  ret v3\n"),
        "{dump}"
    );
}

#[test]
fn modulo_and_power_lower_to_arithmetic() {
    assert_eq!(
        dump("fn f(x: int, n: int) -> int:\n    ret x % n ** 2\nprint(f(7, 2))\n")
            .split("fn main")
            .next()
            .unwrap(),
        "fn f(v0, v1):\nb0:\n  v2 = pow v1, 2\n  v3 = rem v0, v2\n  ret v3\n"
    );
    // a float power's exponent stays an int, not float bits
    let floats = dump(
        "fn f(x: float, n: int) -> float:\n    ret x % 1.5 ** n + x ** -2\nprint(f(2.0, 3))\n",
    );
    let bits = 1.5f64.to_bits() as i64;
    assert!(floats.contains(&format!("fpow {bits}, v1")), "{floats}");
    assert!(floats.contains("frem v0, "), "{floats}");
    assert!(floats.contains("fpow v0, -2"), "{floats}");
}

#[test]
fn parsing_a_number_makes_its_result_without_an_object() {
    let source = "fn g(s: str) -> float:\n    match float(s):\n        case ok(x):\n            \
                  ret x\n        case err(e):\n            print(e)\n            ret float(int(s).unwrap())\n\
                  print(g(\"1.5\"))\n";
    let text = dump(source);
    for call in [
        "v3, v4 = call stone.parse_float(v0)",
        "call stone.parse_int(v0)",
    ] {
        assert!(text.contains(call), "{call} in\n{text}");
    }
    assert!(!text.contains("enum_new"), "{text}");
    assert!(!text.contains("field_get"), "{text}");
}

#[test]
fn io_and_string_builtins_call_the_runtime() {
    let source = "fn f(s: str, n: int, x: float, b: bool) -> list[str]:\n    \
                  ret [input().unwrap(), input(s).unwrap(), str(n), str(x), str(b), str(s), s.strip()]\n\
                  fn g(s: str) -> int:\n    \
                  ret int(s).unwrap() + int(float(s).unwrap()).unwrap() + args().len() + s.split().len() + s.split(s).len()\n\
                  f(\"a\", 1, 1.5, true)\ng(\"1\")\nprint(eof())\n";
    let text = dump(source);
    for call in [
        "call stone.input(0)",
        "call stone.input(v0)",
        "call stone.str_int(v1)",
        "call stone.str_float(v2)",
        "call stone.str_bool(v3)",
        "call stone.str_strip(v0)",
        "call stone.parse_int(v0)",
        "call stone.parse_float(v0)",
        "call stone.args()",
        "call stone.str_split_ws(v0)",
        "call stone.str_split(v0, v0)",
        "call stone.eof()",
    ] {
        assert!(text.contains(call), "{call} in\n{text}");
    }
}

#[test]
fn string_indexes_check_the_length_then_call_the_runtime() {
    let source = "fn f(s: str, i: int) -> str:\n    ret s[i]\nprint(f(\"a\", 0))\n";
    let text = dump(source);
    let f = text.split("fn main").next().unwrap();
    for line in [
        "v2 = str_len v0",
        "br_lt v3, 0",
        "v3 = add v3, v2",
        // the error reports the index as written and the length
        "fail \"string index out of range (index {}, length {})\", v1, v2",
        "call stone.str_at(v0, v3)",
    ] {
        assert!(f.contains(line), "{line} in\n{f}");
    }
}

#[test]
fn string_slices_and_methods_call_the_runtime() {
    let source = "fn f(s: str, xs: list[str]) -> list[str]:\n    \
                  ret [s[1:], s[::-1], s.join(xs), str(s.find(s).unwrap_or(-1)), str(s.startswith(s))]\n\
                  print(f(\"a\", []))\n";
    let text = dump(source);
    for call in [
        "call stone.str_slice_of(v0, 1, 0, 0, 6)",
        "call stone.str_slice_of(v0, 0, 0, -1, 3)",
        "call stone.str_join(v0, v1)",
        "call stone.str_position(v0, v0)",
        "call stone.str_starts(v0, v0)",
    ] {
        assert!(text.contains(call), "{call} in\n{text}");
    }
    assert!(!text.contains("list_slice"), "{text}");
}

#[test]
fn a_for_loop_over_a_string_steps_by_each_character() {
    let source = "fn f(s: str) -> int:\n    n = 0\n    for c in s:\n        n = n + 1\n    ret n\n\
                  print(f(\"a\"))\n";
    let text = dump(source);
    let f = text.split("fn main").next().unwrap();
    // the length once, then a character and its length each time around
    assert_eq!(f.matches("str_len").count(), 2, "{f}");
    for line in ["call stone.str_char(", "release_str"] {
        assert!(f.contains(line), "{line} in\n{f}");
    }
}

#[test]
fn replace_case_lines_rfind_and_count_call_the_runtime() {
    let source = "fn f(s: str) -> list[str]:\n    \
                  ret [s.replace(s, s), s.replace(s, s, 2), s.lower(), s.upper(), \
                  str(s.rfind(s)), str(s.count(s))]\n\
                  fn g(s: str) -> list[str]:\n    ret s.splitlines()\n\
                  print(f(\"a\"), g(\"a\"))\n";
    let text = dump(source);
    for call in [
        // without a count, every match is replaced
        "call stone.str_replace(v0, v0, v0, -1)",
        "call stone.str_replace(v0, v0, v0, 2)",
        "call stone.str_lower(v0)",
        "call stone.str_upper(v0)",
        "call stone.str_rposition(v0, v0)",
        "call stone.str_count(v0, v0)",
        "call stone.str_splitlines(v0)",
    ] {
        assert!(text.contains(call), "{call} in\n{text}");
    }
}

#[test]
fn endswith_calls_the_runtime() {
    let text = dump("fn f(s: str) -> bool:\n    ret s.endswith(s)\nprint(f(\"a\"))\n");
    assert!(text.contains("call stone.str_ends(v0, v0)"), "{text}");
}

#[test]
fn string_order_compares_the_runtime_result_with_zero() {
    let source = "fn f(a: str, b: str) -> bool:\n    ret a <= b\n\
                  fn g(a: str, b: str) -> int:\n    if a > b:\n        ret 1\n    ret 0\n\
                  print(f(\"a\", \"b\"), g(\"a\", \"b\"))\n";
    let text = dump(source);
    assert!(
        text.contains("v3 = call stone.str_cmp(v0, v1)\n  v2 = le v3, 0"),
        "{text}"
    );
    assert!(
        text.contains("v3 = call stone.str_cmp(v0, v1)\n  v2 = gt v3, 0"),
        "{text}"
    );
}

#[test]
fn a_row_read_for_indexing_is_borrowed_unless_a_call_could_replace_it() {
    let source = "fn f(a: list[list[int]], i: int, k: int) -> int:\n    ret a[i][k] + a[i][g(k)]\nfn g(k: int) -> int:\n    ret k\n\
                  print(f([[1]], 0, 0))\n";
    assert_eq!(
        dump(source).split("fn g").next().unwrap(),
        "fn f(v0, v1, v2):\n\
         b0:\n  v3 = list_load v0, v1\n  v4 = list_load v3, v2\n  \
         v5 = list_load v0, v1\n  retain v5\n  v6 = call g(v2)\n  v7 = list_load v5, v6\n  \
         release_list v5\n  v8 = add v4, v7\n  ret v8\n"
    );
}

/// Links, checks, and lowers `source` like [`dump`], so that it can `use os`.
fn dump_linked(source: &str) -> String {
    dump_linked_with(source, &[])
}

/// Links, checks, and lowers `source` as `main.stn` beside the library files `files`, each a
/// path and its source.
fn dump_linked_with(source: &str, files: &[(&str, &str)]) -> String {
    let mut sources = crate::project::MapSources::default();
    for (path, text) in files {
        sources.insert(*path, *text);
    }
    let (_, module) = crate::driver::load(std::path::Path::new("main.stn"), source, &sources);
    let module = module.unwrap().module;
    let analysis = TypeChecker::new().analyze(&module);
    let program = lower(&module, &analysis).unwrap();
    program.functions.iter().map(ToString::to_string).collect()
}

#[test]
fn library_functions_are_lowered_only_when_reached() {
    let geo = "pub struct Point:\n    x: int\n\n\
               impl display for Point:\n    fn display(self) -> str:\n        ret \"P\"\n\n\
               fn helper(x: int) -> int:\n    ret x + 1\n\n\
               pub fn called(x: int) -> int:\n    ret helper(x)\n\n\
               pub fn as_value(x: int) -> int:\n    ret x * 2\n\n\
               pub fn unused(x: int) -> int:\n    ret x - 1\n";
    let source = "use geo\n\
                  fn apply(f: fn(int) -> int, x: int) -> int:\n    ret f(x)\n\n\
                  fn idle() -> int:\n    ret 0\n\n\
                  f = geo.as_value\n\
                  print(geo.called(1), apply(f, 2), geo.Point(x=1))\n";
    let text = dump_linked_with(source, &[("geo.stn", geo)]);
    for reached in [
        "fn geo.called(",
        "fn geo.helper(",
        "fn geo.as_value(",
        "fn geo.Point.display(",
        "fn idle(",
    ] {
        assert!(text.contains(reached), "{reached} in\n{text}");
    }
    assert!(!text.contains("fn geo.unused("), "{text}");
    // the prelude's functions are left out unless a call needs them
    assert!(!text.contains("fn prelude."), "{text}");
}

#[test]
fn os_functions_call_the_runtime() {
    let source = "use os\nx = os.env(\"A\").unwrap_or(\"\")\n\
                  print(os.has_env(x), os.platform(), os.arch(), os.hostname(), os.cpu_count())\n\
                  print(os.pid(), os.cwd())\nos.exit(1)\n";
    let text = dump_linked(source);
    for call in [
        "call stone.os_env(",
        "call stone.os_has_env(",
        "call stone.os_platform()",
        "call stone.os_arch()",
        "call stone.os_hostname()",
        "call stone.os_cpu_count()",
        "call stone.os_pid()",
        "call stone.os_cwd()",
        "call stone.os_exit(1)",
    ] {
        assert!(text.contains(call), "{call} in\n{text}");
    }
}

#[test]
fn fs_functions_call_the_runtime_and_own_their_results() {
    let source = "use fs\nprint(fs.read(\"a\"), fs.read_lines(\"a\"), fs.list_dir(\"a\"))\n\
                  print(fs.write(\"a\", \"b\"), fs.append(\"a\", \"b\"), fs.exists(\"a\"))\n\
                  print(fs.remove(\"a\"), fs.make_dir(\"a\"))\n";
    let text = dump_linked(source);
    for call in [
        "call stone.fs_read(",
        "call stone.fs_read_lines(",
        "call stone.fs_list_dir(",
        "call stone.fs_write(",
        "call stone.fs_append(",
        "call stone.fs_exists(",
        "call stone.fs_remove(",
        "call stone.fs_make_dir(",
    ] {
        assert!(text.contains(call), "{call} in\n{text}");
    }
    // a printed result is a temporary, released after the print
    let text = dump_linked("use fs\nprint(fs.read(\"a\"))\n");
    assert!(
        text.contains("v1 = call stone.fs_read(v0)") && text.contains("release_enum v1"),
        "{text}"
    );
}

#[test]
fn os_run_calls_the_runtime_and_owns_its_result() {
    let text = dump_linked("use os\nprint(os.run(\"ls\", [\"-l\"]))\n");
    assert!(text.contains("call stone.os_run(v0, v"), "{text}");
    assert!(text.contains("release_enum"), "{text}");
}

#[test]
fn os_strings_are_owned_by_whoever_uses_them() {
    // a printed result is a temporary, released after the print
    let text = dump_linked("use os\nprint(os.cwd())\n");
    assert!(
        text.contains("v0 = call stone.os_cwd()") && text.contains("release_str v0"),
        "{text}"
    );
}

/// Returns the IR of the first function of `source`, linked first so it can use `math`.
fn first_function(source: &str) -> String {
    dump_linked(source)
        .split("fn main")
        .next()
        .unwrap()
        .to_string()
}

#[test]
fn math_abs_branches_instead_of_calling() {
    let ints = "use math\nfn f(x: int) -> int:\n    ret math.abs(x)\nprint(f(1))\n";
    assert_eq!(
        first_function(ints),
        "fn f(v0):\n\
         b0:\n  br_eq v0, -9223372036854775808 -> b1, b2\n\
         b1:\n  fail \"integer overflow in abs\"\n\
         b2:\n  br_lt v0, 0 -> b3, b4\n\
         b3:\n  v1 = neg v0\n  jmp b5\n\
         b4:\n  v1 = copy v0\n  jmp b5\n\
         b5:\n  ret v1\n"
    );
    let floats = "use math\nfn f(x: float) -> float:\n    ret math.abs(x)\nprint(f(1.5))\n";
    // 0.0 - x rather than a sign flip, so -0.0 becomes 0.0
    assert_eq!(
        first_function(floats),
        "fn f(v0):\n\
         b0:\n  fbr_le v0, 0 -> b1, b2\n\
         b1:\n  v1 = fsub 0, v0\n  jmp b3\n\
         b2:\n  v1 = copy v0\n  jmp b3\n\
         b3:\n  ret v1\n"
    );
}

#[test]
fn math_min_and_max_fold_from_the_left() {
    let several = "use math\nfn f(a: int, b: int, c: int) -> int:\n    ret math.max(a, b, c)\nprint(f(1, 2, 3))\n";
    assert_eq!(
        first_function(several),
        "fn f(v0, v1, v2):\n\
         b0:\n  v3 = copy v0\n  br_gt v1, v3 -> b1, b2\n\
         b1:\n  v3 = copy v1\n  jmp b2\n\
         b2:\n  br_gt v2, v3 -> b3, b4\n\
         b3:\n  v3 = copy v2\n  jmp b4\n\
         b4:\n  ret v3\n"
    );
    let list = "use math\nfn f(xs: list[float]) -> float:\n    ret math.min(xs)\nprint(f([1.5]))\n";
    assert_eq!(
        first_function(list),
        "fn f(v0):\n\
         b0:\n  v2 = len v0\n  br_eq v2, 0 -> b1, b2\n\
         b1:\n  fail \"min of an empty list\"\n\
         b2:\n  v1 = list_get v0, 0\n  v3 = copy 1\n  jmp b3\n\
         b3:\n  br_lt v3, v2 -> b4, b7\n\
         b4:\n  v4 = list_get v0, v3\n  fbr_lt v4, v1 -> b5, b6\n\
         b5:\n  v1 = copy v4\n  jmp b6\n\
         b6:\n  v3 = add v3, 1\n  jmp b3\n\
         b7:\n  ret v1\n"
    );
}

#[test]
fn math_sqrt_and_floor_check_their_argument_first() {
    let sqrt = "use math\nfn f(x: int) -> float:\n    ret math.sqrt(x)\nprint(f(2))\n";
    assert_eq!(
        first_function(sqrt),
        "fn f(v0):\n\
         b0:\n  v1 = int_to_float v0\n  fbr_lt v1, 0 -> b1, b2\n\
         b1:\n  fail \"math domain error\"\n\
         b2:\n  v2 = fsqrt v1\n  ret v2\n"
    );
    // one checked conversion that rounds down, which each backend emits as the processor allows
    let floor = "use math\nfn f(x: float) -> int:\n    ret math.floor(x)\nprint(f(2.5))\n";
    assert_eq!(
        first_function(floor),
        "fn f(v0):\nb0:\n  v1 = float_floor_to_int v0\n  ret v1\n"
    );
}

#[test]
fn time_functions_call_the_runtime() {
    let text = dump_linked("use time\nprint(time.now(), time.clock())\ntime.sleep(0.5)\n");
    for call in [
        "call stone.time_now()",
        "call stone.time_clock()",
        "call stone.time_sleep(4602678819172646912)",
    ] {
        assert!(text.contains(call), "{call} in\n{text}");
    }
    // an int length becomes a float first
    let text = dump_linked("use time\ntime.sleep(2)\n");
    assert!(
        text.contains("v0 = int_to_float 2\n  call stone.time_sleep(v0)"),
        "{text}"
    );
}

#[test]
fn randint_checks_its_range_then_draws_below_the_span() {
    assert_eq!(
        first_function(
            "use random\nfn f(a: int, b: int) -> int:\n    ret random.randint(a, b)\nprint(f(1, 6))\n"
        ),
        "fn f(v0, v1):\n\
         b0:\n  br_gt v0, v1 -> b1, b2\n\
         b1:\n  fail \"empty range for randint\"\n\
         b2:\n  v2 = sub v1, v0\n  v2 = add v2, 1\n  v3 = call stone.random_below(v2)\n  \
         v4 = add v0, v3\n  ret v4\n"
    );
}

#[test]
fn choice_retains_a_counted_element() {
    let text = first_function(
        "use random\nfn f(xs: list[str]) -> str:\n    ret random.choice(xs)\nprint(f([\"a\"]))\n",
    );
    assert_eq!(
        text,
        "fn f(v0):\n\
         b0:\n  v1 = len v0\n  br_eq v1, 0 -> b1, b2\n\
         b1:\n  fail \"cannot choose from an empty list\"\n\
         b2:\n  v2 = call stone.random_below(v1)\n  v3 = list_get v0, v2\n  retain v3\n  \
         ret v3\n"
    );
}

#[test]
fn elementwise_arithmetic_is_one_loop_with_no_temporary_lists() {
    let ir = first_function(
        "fn f(a: list[int], b: list[int]) -> list[int]:\n    ret a * 2 + b * b\nf([1], [2])\n",
    );
    // the lengths are checked once, then each element is read, computed, and stored
    assert_eq!(ir.matches("= len ").count(), 2, "{ir}");
    // `b` is read once for both of its uses
    assert_eq!(ir.matches("list_get").count(), 2, "{ir}");
    assert_eq!(ir.matches("list_set").count(), 1, "{ir}");
    assert_eq!(ir.matches("call stone.list_new").count(), 1, "{ir}");
    assert_eq!(ir.matches("call ").count(), 1, "{ir}");
    assert!(
        ir.contains("fail \"lists have different lengths ({} and {})\", v2, v3"),
        "{ir}"
    );
    assert!(!ir.contains("list_load"), "{ir}");
}

#[test]
fn elementwise_float_arithmetic_uses_float_instructions() {
    let ir = first_function(
        "fn f(a: list[float], k: float) -> list[float]:\n    ret -(a * k) + 1.5\nf([1.0], 2.0)\n",
    );
    assert!(ir.contains("fmul"), "{ir}");
    assert!(ir.contains("fneg"), "{ir}");
    assert!(ir.contains("fadd"), "{ir}");
}

#[test]
fn elementwise_arithmetic_reuses_a_list_at_its_last_use() {
    // `a` is assigned, so its old list can hold the result
    let ir = first_function(
        "fn f(a: list[int], b: list[int]) -> list[int]:\n    a = a * 2 + b\n    ret a\nf([1], [2])\n",
    );
    assert!(ir.contains("call stone.list_reuse"), "{ir}");
    assert!(!ir.contains("stone.list_new"), "{ir}");
    // `b` is not read afterward, so it can too, though `a`, read afterward, cannot
    let ir = first_function(
        "fn f(x: list[int]) -> list[list[int]]:\n    a = x * 1\n    b = a * 2\n    c = b + a\n    ret [a, c]\nf([1])\n",
    );
    assert_eq!(ir.matches("call stone.list_reuse").count(), 1, "{ir}");
    assert_eq!(ir.matches("call stone.list_new(v").count(), 2, "{ir}");
    // and a borrowed parameter belongs to the caller
    let ir = first_function("fn f(a: list[int]) -> list[int]:\n    c = a + 1\n    ret c\nf([1])\n");
    assert!(!ir.contains("stone.list_reuse"), "{ir}");
    assert!(ir.contains("call stone.list_new"), "{ir}");
}

#[test]
fn elementwise_arithmetic_packs_pairs_when_it_can() {
    let ir = first_function(
        "fn f(a: list[float], b: list[float]) -> list[float]:\n    ret -(a * 2.5) / b\nf([1.0], [2.0])\n",
    );
    assert!(
        ir.contains("= packed v") && ir.contains("fdiv(fneg(fmul([v"),
        "{ir}"
    );
    assert_eq!(ir.matches("= list_data ").count(), 3, "{ir}");
    // the loop over single elements starts where the packed one stopped
    let done = ir
        .split(" = packed")
        .next()
        .unwrap()
        .rsplit('\n')
        .next()
        .unwrap();
    assert!(ir.contains(&format!("= copy {}", done.trim())), "{ir}");
    // ints add and subtract in pairs
    let ir = first_function("fn f(a: list[int]) -> list[int]:\n    ret a - 1 + a\nf([1])\n");
    assert!(ir.contains("add(sub([v"), "{ir}");
    // and multiply, which wraps, so a backend with a vector multiply packs it too
    let ir = first_function("fn f(a: list[int]) -> list[int]:\n    ret a * 3 + a\nf([1])\n");
    assert!(ir.contains("add(mul([v"), "{ir}");
    // but nothing else on ints packs, so the single loop does all of it
    let ir = first_function("fn f(a: list[int]) -> list[int]:\n    ret a % 3\nf([1])\n");
    assert!(!ir.contains("packed"), "{ir}");
    let ir = first_function("fn f(a: list[float]) -> list[float]:\n    ret a ** 2\nf([1.5])\n");
    assert!(!ir.contains("packed"), "{ir}");
}

/// Lowers `source` and returns the span of each instruction of its first function that matches
/// `pick`.
fn spans_of(source: &str, pick: impl Fn(&Inst) -> bool) -> Vec<Span> {
    let program = lower_source(source);
    program.functions[0]
        .blocks
        .iter()
        .flat_map(|block| block.insts.iter().zip(&block.spans))
        .filter(|(inst, _)| pick(inst))
        .map(|(_, origin)| origin.span)
        .collect()
}

#[test]
fn each_instruction_records_the_innermost_expression_it_came_from() {
    let source = "fn f(a: int, b: int) -> int:\n    ret 1 + a / b\n";
    let division = spans_of(source, |inst| {
        matches!(inst, Inst::Binary { op: BinOp::Div, .. })
    });
    assert_eq!(division, [Span::new(Pos::new(2, 13), Pos::new(2, 18))]);
    let addition = spans_of(source, |inst| {
        matches!(inst, Inst::Binary { op: BinOp::Add, .. })
    });
    assert_eq!(addition, [Span::new(Pos::new(2, 9), Pos::new(2, 18))]);
}

#[test]
fn a_change_records_the_subscript_whose_index_it_checks() {
    let source =
        "fn f(grid: list[list[int]]) -> list[list[int]]:\n    grid[1][2] = 3\n    ret grid\n";
    // the row comes from grid[1], and the store goes to grid[1][2]
    let load = spans_of(source, |inst| matches!(inst, Inst::ListLoad { .. }));
    assert_eq!(load, [Span::new(Pos::new(2, 5), Pos::new(2, 12))]);
    let store = spans_of(source, |inst| {
        matches!(
            inst,
            Inst::ListStore {
                value: Operand::Imm(3),
                ..
            }
        )
    });
    assert_eq!(store, [Span::new(Pos::new(2, 5), Pos::new(2, 15))]);
}

#[test]
fn a_tuple_is_returned_and_received_as_its_values() {
    let source = "fn swap(a: int, b: int) -> tuple[int, int]:\n    a, b = (b, a)\n    ret (a, b)\n\
                  fn f() -> int:\n    x, y = swap(1, 2)\n    ret x - y\nprint(f())\n";
    let ir = dump(source);
    // the swap copies both values before assigning either
    assert_eq!(
        ir.split("fn main").next().unwrap(),
        "fn swap(v0, v1):\nb0:\n  v2 = copy v1\n  v3 = copy v0\n  v0 = copy v2\n  v1 = copy v3\n  \
         ret v0, v1\n\
         fn f():\nb0:\n  v2, v3 = call swap(1, 2)\n  v0 = copy v2\n  v1 = copy v3\n  \
         v4 = sub v0, v1\n  ret v4\n"
    );
}

#[test]
fn a_tuple_parameter_is_passed_as_its_values() {
    let source = "fn first(t: tuple[int, tuple[str, float]]) -> str:\n    ret t[1][0]\n\
                  print(first((1, (\"a\", 2.5))))\n";
    assert_eq!(
        dump(source).split("fn main").next().unwrap(),
        "fn first(v0, v1, v2):\nb0:\n  retain v1\n  ret v1\n"
    );
}

#[test]
fn a_local_returned_twice_gives_one_reference_and_retains_the_other() {
    let source = "fn twice(s: str) -> tuple[str, str]:\n    t = \"!\" + s\n    ret (t, t)\n\
                  print(twice(\"a\"))\n";
    let ir = dump(source);
    let twice = ir.split("fn main").next().unwrap();
    assert_eq!(twice.matches("retain").count(), 1, "{twice}");
    assert!(twice.ends_with("  retain v1\n  ret v1, v1\n"), "{twice}");
}

#[test]
fn a_field_of_a_list_element_reads_only_its_slot() {
    let source = "fn first(pairs: list[tuple[str, int]], i: int) -> int:\n    ret pairs[i][1]\n\
                  print(first([(\"a\", 1)], 0))\n";
    let ir = dump(source);
    let first = ir.split("fn main").next().unwrap();
    // the element's slots start at twice its position, and only the int's is read
    assert_eq!(first.matches("list_get").count(), 1, "{first}");
    assert!(first.contains("element_slot v0, v1, 2"), "{first}");
    assert!(!first.contains("retain"), "{first}");
}

#[test]
fn a_list_of_tuples_records_its_width_and_kinds() {
    let ir = dump("xs = [(1, \"a\", [2])]\nprint(xs)\n");
    // three slots of one element: an int (0), a string (1 << 2), and a list (2 << 4)
    assert!(ir.contains("call stone.list_new_wide(3, 36, 3)"), "{ir}");
}

#[test]
fn a_variant_with_values_is_a_new_value_and_one_without_is_static() {
    // a shape that holds shapes is an object, not values side by side
    let source = "enum Shape:\n    Circle(float)\n    Named(str, int)\n    Empty\n    \
                  Pair(Shape, Shape)\n\
                  fn f(s: str) -> Shape:\n    ret Shape.Named(s, 2)\n\
                  fn g() -> Shape:\n    ret Shape.Empty\n";
    let ir = dump(source);
    let f = ir.split("fn g").next().unwrap();
    // the string is counted, as the kinds 0b00_01 say, so the value keeps its own reference
    assert_eq!(
        f,
        "fn f(v0):\nb0:\n  retain v0\n  v1 = call stone.enum_new(1, 1, 2)\n  \
         field_init v1[0], v0\n  field_init v1[1], 2\n  ret v1\n"
    );
    let g = ir
        .split("fn g")
        .nth(1)
        .unwrap()
        .split("fn main")
        .next()
        .unwrap();
    assert_eq!(g, "():\nb0:\n  v0 = variant 2\n  retain v0\n  ret v0\n");
}

#[test]
fn a_flat_variant_is_its_tag_then_slots_grouped_by_how_they_are_counted() {
    let source = "enum Shape:\n    Circle(float)\n    Named(str, int)\n    Empty\n\
                  fn f(s: str) -> Shape:\n    ret Shape.Named(s, 2)\n\
                  fn g() -> Shape:\n    ret Shape.Empty\n";
    let ir = dump(source);
    let f = ir.split("fn g").next().unwrap();
    // the float and the int share the slot of values that are not counted, before the string
    assert_eq!(
        f,
        "fn f(v0):\nb0:\n  retain v0\n  v1 = copy 1\n  v2 = copy 2\n  v3 = copy v0\n  \
         ret v1, v2, v3\n"
    );
    let g = ir.split("fn g").nth(1).unwrap();
    assert!(
        g.starts_with("():\nb0:\n  v0 = copy 2\n  v1 = copy 0\n  v2 = copy 0\n  ret v0, v1, v2\n"),
        "{g}"
    );
    assert!(!ir.contains("enum_new"), "{ir}");
}

#[test]
fn an_option_of_an_int_is_two_values_and_allocates_nothing() {
    let ir = dump(
        "fn half(x: int) -> option[int]:\n    if x % 2 == 0:\n        ret some(x / 2)\n    \
         ret none\nprint(half(4).unwrap_or(0))\n",
    );
    let half = ir.split("fn main").next().unwrap();
    assert_eq!(
        half,
        "fn half(v0):\nb0:\n  v1 = rem v0, 2\n  br_eq v1, 0 -> b1, b2\nb1:\n  v2 = div v0, 2\n  \
         v3 = copy 1\n  v4 = copy v2\n  ret v3, v4\nb2:\n  v5 = copy 0\n  v6 = copy 0\n  \
         ret v5, v6\n"
    );
    assert!(!ir.contains("enum_new") && !ir.contains("variant"), "{ir}");
}

#[test]
fn an_option_of_a_struct_that_holds_one_of_itself_is_an_object() {
    let ir = dump(
        "struct Node:\n    value: int\n    next: option[Node]\n\
         fn last(n: Node) -> int:\n    match n.next:\n        case some(rest):\n            \
         ret last(rest)\n        case none:\n            ret n.value\n\
         print(last(Node(value=1, next=none)))\n",
    );
    assert!(ir.contains("fn last(v0, v1):"), "{ir}");
    assert!(ir.contains("enum_tag v"), "{ir}");
    assert!(ir.contains("variant 0"), "{ir}");
}

#[test]
fn an_enum_too_wide_for_a_list_element_is_an_object() {
    // 32 values fit an element, and each option of a tuple of three would add four
    let fields = ["option[tuple[int, int, int]]"; 9].join(", ");
    let ir = dump(&format!(
        "fn f(xs: list[tuple[{fields}]]) -> int:\n    ret xs.len()\nprint(f([]))\n"
    ));
    assert!(ir.contains("fn f(v0):"), "{ir}");
    let flat = dump(
        "fn f(x: tuple[option[tuple[int, int, int]], int]) -> int:\n    ret x[1]\n\
         print(f((none, 1)))\n",
    );
    // on its own it is four values, then the int
    assert!(flat.contains("fn f(v0, v1, v2, v3, v4):"), "{flat}");
}

#[test]
fn a_match_checks_tags_then_binds_retained_values() {
    let source = "enum Chain:\n    End\n    Link(str, Chain)\n\
                  fn f(x: Chain) -> str:\n    match x:\n        case Chain.Link(s, _):\n            \
                  ret s\n        case Chain.End:\n            ret \"\"\n";
    let ir = dump(source);
    let f = ir.split("fn main").next().unwrap();
    // the subject is read through a copy, since a case may assign the variable it came from
    assert!(
        f.contains("v2 = copy v0\n  v3 = enum_tag v2\n  br_eq v3, 1 -> b1, b2"),
        "{f}"
    );
    assert!(
        f.contains(
            "b1:\n  v4 = field_get v2, 0\n  v5 = field_get v2, 1\n  retain v4\n  \
                    release_str v1\n  v1 = copy v4"
        ),
        "{f}"
    );
}

#[test]
fn a_match_on_a_flat_option_reads_its_tag_and_slots() {
    let source = "fn f(x: option[str]) -> str:\n    match x:\n        case some(s):\n            \
                  ret s\n        case none:\n            ret \"\"\n";
    let ir = dump(source);
    let f = ir.split("fn main").next().unwrap();
    assert!(
        f.starts_with(
            "fn f(v0, v1):\nb0:\n  v2 = copy 0\n  v3 = copy v0\n  v4 = copy v1\n  \
             br_eq v3, 1 -> b1, b2\nb1:\n  retain v4\n  release_str v2\n  v2 = copy v4\n"
        ),
        "{f}"
    );
}

#[test]
fn pop_without_an_index_is_some_of_the_last_element_or_none() {
    let ir = first_function(
        "fn f(xs: list[str]) -> option[str]:\n    o = xs.pop()\n    ret o\nprint(f([]))\n",
    );
    // the list's reference to the element moves into the option's string slot
    assert_eq!(
        ir,
        "fn f(v0):\nb0:\n  v2 = copy 0\n  v0 = list_unique v0\n  v3 = len v0\n  \
         br_ne v3, 0 -> b1, b2\nb1:\n  v6 = sub v3, 1\n  v7 = call stone.list_pop(v0, v6)\n  \
         v4 = copy 1\n  v5 = copy v7\n  jmp b3\nb2:\n  v4 = copy 0\n  v5 = copy 0\n  jmp b3\n\
         b3:\n  v1 = copy v4\n  release_str v2\n  v2 = copy v5\n  release_list v0\n  \
         ret v1, v2\n"
    );
}

#[test]
fn find_get_and_os_env_are_some_of_a_value_or_none() {
    let ir = first_function(
        "fn f(s: str, m: map[int, str]) -> tuple[option[int], option[str]]:\n    \
         ret (s.find(\"a\"), m.get(1))\nprint(f(\"a\", {}))\n",
    );
    // each option is its tag and its value, 0 for none
    assert_eq!(
        ir,
        "fn f(v0, v1):\nb0:\n  v2 = str \"a\"\n  v3 = call stone.str_position(v0, v2)\n  \
         br_ge v3, 0 -> b1, b2\nb1:\n  v4 = copy 1\n  v5 = copy v3\n  jmp b3\nb2:\n  \
         v4 = copy 0\n  v5 = copy 0\n  jmp b3\nb3:\n  v6 = call stone.map_find(v1, 1, 0)\n  \
         br_ge v6, 0 -> b4, b5\nb4:\n  v9 = add v6, 1\n  v10 = list_get v1, v9\n  \
         retain v10\n  v7 = copy 1\n  v8 = copy v10\n  jmp b6\nb5:\n  v7 = copy 0\n  \
         v8 = copy 0\n  jmp b6\nb6:\n  ret v4, v5, v7, v8\n"
    );
    let ir = dump_linked("use os\nprint(os.env(\"A\"))\n");
    assert!(
        ir.contains(
            "call stone.os_env(v0)\n  br_ne v1, 0 -> b1, b2\nb1:\n  v2 = copy 1\n  v3 = copy v1"
        ),
        "{ir}"
    );
}

#[test]
fn unwrap_of_none_stops_the_program() {
    let ir =
        first_function("fn f(x: option[int]) -> int:\n    ret x.unwrap()\nprint(f(some(1)))\n");
    assert!(ir.contains("fail \"cannot unwrap none\""), "{ir}");
}

#[test]
fn printing_an_enum_calls_a_function_made_for_its_type() {
    let ir = dump("print(some([1]), [none, some([2])])\n");
    assert!(
        ir.contains("call stone.print_enum.option.list_int(v"),
        "{ir}"
    );
    // a flat option is printed from its tag and its list
    assert!(
        ir.contains("fn stone.print_enum.option.list_int(v0, v1, v2):"),
        "{ir}"
    );
    assert!(!ir.contains("enum_new"), "{ir}");
    assert!(
        ir.contains("fail \"value is nested too deeply to print (more than 10000 levels)\""),
        "{ir}"
    );
}

const POINT: &str = "struct Point:\n    x: int\n    y: int\n";

#[test]
fn a_struct_field_is_a_variable_of_its_own() {
    assert_eq!(
        dump(&format!(
            "{POINT}fn f(p: Point) -> Point:\n    p.y = 7\n    p.x += p.y\n    ret p\n"
        ))
        .split("fn main")
        .next()
        .unwrap(),
        "fn f(v0, v1):\nb0:\n  v1 = copy 7\n  v2 = add v0, v1\n  v0 = copy v2\n  ret v0, v1\n"
    );
}

#[test]
fn a_field_of_a_list_element_is_one_slot_of_it() {
    assert_eq!(
        dump(&format!(
            "{POINT}fn f(ps: list[Point], i: int) -> list[Point]:\n    ps[i].y = 7\n    ret ps\n"
        ))
        .split("fn main")
        .next()
        .unwrap(),
        "fn f(v0, v1):\nb0:\n  v0 = list_unique v0\n  v2 = element_slot v0, v1, 2\n  \
         v3 = add v2, 1\n  list_set v0, v3, 7\n  ret v0\n"
    );
}

#[test]
fn a_field_assigned_the_result_of_a_call_moves_into_it() {
    let bag = "struct Bag:\n    items: list[int]\n    n: int\n";
    let add = "fn add(xs: list[int], x: int) -> list[int]:\n    xs.append(x)\n    ret xs\n";
    let source =
        format!("{bag}{add}fn f(b: Bag) -> Bag:\n    b.items = add(b.items, 1)\n    ret b\n");
    let dumped = dump(&source);
    let f = dumped
        .split("fn f")
        .nth(1)
        .unwrap()
        .split("fn main")
        .next()
        .unwrap();
    assert_eq!(
        f,
        "(v0, v1):\nb0:\n  v2 = call add(v0, 1)\n  v0 = copy v2\n  ret v0, v1\n"
    );
}

#[test]
fn a_method_that_changes_self_returns_it_for_its_caller_to_store() {
    let source = "struct Bag:\n    items: list[int]\n    n: int\nimpl Bag:\n    \
                  fn size(self) -> int:\n        ret self.items.len()\n    \
                  fn add(self, x: int):\n        self.items.append(x)\n    \
                  fn items_of(self) -> list[int]:\n        self.n += 1\n        ret self.items\n\
                  fn f(b: Bag) -> int:\n    b.add(1)\n    ret b.size()\n";
    let dumped = dump(source);
    let function = |name: &str| {
        dumped
            .split(&format!("fn {name}("))
            .nth(1)
            .unwrap()
            .split("\nfn ")
            .next()
            .unwrap()
            .to_string()
    };
    // a method that does not change `self` borrows it
    assert_eq!(
        function("Bag.size"),
        "v0, v1):\nb0:\n  v2 = len v0\n  ret v2"
    );
    assert_eq!(
        function("Bag.add"),
        "v0, v1, v2):\nb0:\n  v0 = list_unique v0\n  call stone.list_append(v0, v2)\n  \
         ret 0, v0, v1"
    );
    // returning a value of `self` retains it, since `self` gives its own reference back
    assert_eq!(
        function("Bag.items_of"),
        "v0, v1):\nb0:\n  v2 = add v1, 1\n  v1 = copy v2\n  retain v0\n  ret v0, v0, v1"
    );
    // the receiver moves into the call and its new values replace it, unreleased
    assert_eq!(
        function("f"),
        "v0, v1):\nb0:\n  v2, v3, v4 = call Bag.add(v0, v1, 1)\n  v0 = copy v3\n  \
         v1 = copy v4\n  v5 = call Bag.size(v0, v1)\n  release_list v0\n  ret v5"
    );
}

#[test]
fn comparing_structs_in_a_condition_branches_on_each_value() {
    let ir = dump(&format!(
        "{POINT}fn f(a: Point, b: Point) -> int:\n    if a == b:\n        ret 1\n    ret 0\n"
    ));
    let f = ir.split("fn main").next().unwrap();
    assert!(f.contains("br_eq v0, v2 -> b"), "{f}");
    assert!(f.contains("br_eq v1, v3 -> b"), "{f}");
    assert!(!f.contains("call"), "{f}");
}

#[test]
fn comparing_tuples_as_a_value_writes_one_or_zero() {
    let ir = dump(
        "fn f(a: tuple[str, float], b: tuple[str, float]) -> bool:\n    ret a != b\n\
         print(f((\"a\", 1.0), (\"a\", 1.0)))\n",
    );
    let f = ir.split("fn main").next().unwrap();
    assert!(f.contains("call stone.str_eq(v0, v2)"), "{f}");
    assert!(f.contains("fbr_eq v1, v3 -> b"), "{f}");
}

#[test]
fn comparing_enums_calls_a_function_made_for_their_type() {
    let ir = dump(
        "enum Chain:\n    End\n    Link(int, Chain)\n\
         fn f(a: Chain, b: Chain) -> bool:\n    ret a == b\nprint(f(Chain.End, Chain.End))\n",
    );
    assert!(ir.contains("call stone.eq_enum.Chain(v0, v1, 0)"), "{ir}");
    let helper = ir.split("fn stone.eq_enum.Chain(v0, v1, v2):").nth(1);
    let helper = helper.unwrap_or_else(|| panic!("{ir}"));
    for line in [
        "fail \"value is nested too deeply to compare (more than 10000 levels)\"",
        "= enum_tag v0",
        "= enum_tag v1",
        "= field_get v0, 0",
        "= field_get v1, 0",
        "call stone.eq_enum.Chain(v7, v9, v3)",
        "ret 1",
        "ret 0",
    ] {
        assert!(helper.contains(line), "{line} in {helper}");
    }
    // a flat option's comparer takes both values of each side, and compares tags first
    let ir = dump(
        "fn f(a: option[int], b: option[int]) -> bool:\n    ret a == b\nprint(f(none, none))\n",
    );
    assert!(
        ir.contains("call stone.eq_enum.option.int(v0, v1, v2, v3, 0)"),
        "{ir}"
    );
    let helper = ir
        .split("fn stone.eq_enum.option.int(v0, v1, v2, v3, v4):")
        .nth(1);
    let helper = helper.unwrap_or_else(|| panic!("{ir}"));
    assert!(helper.contains("br_eq v0, v2 -> b3, b7"), "{helper}");
    assert!(helper.contains("br_eq v1, v3 -> b6, b7"), "{helper}");
    assert!(!helper.contains("enum_tag"), "{helper}");
}

/// Returns whether every division in `function` either stops the program, computing the length
/// a failure message prints, or counts a negative index from the end, so an index that is in
/// range never divides.
fn divides_only_off_the_in_range_path(function: &Function) -> bool {
    function.blocks.iter().all(|block| {
        block.insts.iter().all(|inst| {
            let Inst::Binary {
                op: BinOp::Div,
                dst,
                ..
            } = inst
            else {
                return true;
            };
            let adjusts = block.insts.iter().any(|other| {
                matches!(other, Inst::Binary { op: BinOp::Add, rhs, .. } if *rhs == Operand::Reg(*dst))
            });
            adjusts || matches!(block.term, Terminator::Fail(..))
        })
    })
}

#[test]
fn an_index_into_a_list_of_wide_elements_divides_only_when_negative_or_failing() {
    let read = "fn f(ps: list[tuple[int, int, int]], i: int) -> int:\n    ret ps[i][1]\n";
    let change = "struct P:\n    x: float\n    y: float\n    z: float\n\n\
                  fn g(ps: list[P], i: int) -> list[P]:\n    ps[i].y += 1.0\n    ret ps\n";
    for source in [read, change] {
        let program = lower_source(source);
        let function = &program.functions[0];
        assert!(divides_only_off_the_in_range_path(function), "{function}");
    }
}

#[test]
fn a_generic_function_is_lowered_once_for_each_set_of_types() {
    let source = "fn id[T](x: T) -> T:\n    ret x\nfn pair[A, B](a: A, b: B) -> tuple[A, B]:\n    \
                  ret (id(a), b)\nprint(id(1), id(\"s\"), id(2))\nprint(pair(\"s\", (1, 2.5)))\n";
    let program = lower_source(source);
    let mut names: Vec<String> = program
        .functions
        .iter()
        .filter_map(|f| f.name.clone())
        .collect();
    names.sort();
    // never lowered as itself, only as the copies the program calls
    assert_eq!(
        names,
        ["id..int", "id..str", "pair..str..tuple2_int_float",]
    );
    let ir = dump(source);
    // a string is counted, so the copy for it takes and gives references, unlike the int copy
    assert!(ir.contains("fn id..int(v0):\nb0:\n  ret v0\n"), "{ir}");
    assert!(ir.contains("call id..str("), "{ir}");
    // a tuple is passed as its values
    assert!(
        ir.contains("fn pair..str..tuple2_int_float(v0, v1, v2):"),
        "{ir}"
    );
}

#[test]
fn a_copy_of_a_generic_function_moves_its_owned_list() {
    let main = |source: &str| {
        let ir = dump(source);
        let main = ir.split("fn main").nth(1).unwrap();
        main.split("fn push").next().unwrap().to_string()
    };
    let generic = main(
        "fn push[T](xs: list[T], x: T) -> list[T]:\n    xs.append(x)\n    ret xs\n\
         ys = [\"a\"]\nys = push(ys, \"b\")\nprint(ys)\n",
    );
    let plain = main(
        "fn push(xs: list[str], x: str) -> list[str]:\n    xs.append(x)\n    ret xs\n\
         ys = [\"a\"]\nys = push(ys, \"b\")\nprint(ys)\n",
    );
    // ys moves into the copy as it would into a function written for strings
    assert_eq!(generic.replace("push..str", "push"), plain);
}

#[test]
fn a_generic_structs_methods_are_lowered_for_each_set_of_types() {
    let source = "struct Box[T]:\n    x: T\nimpl Box:\n    fn get(self) -> T:\n        ret self.x\n    \
                  fn put(self, x: T):\n        self.x = x\nb = Box(x=1)\nb.put(2)\nc = Box(x=(\"s\", 1.5))\n\
                  print(b.get(), c.get())\n";
    let program = lower_source(source);
    let mut names: Vec<String> = program
        .functions
        .iter()
        .filter_map(|f| f.name.clone())
        .filter(|name| !name.starts_with("stone."))
        .collect();
    names.sort();
    assert_eq!(
        names,
        ["Box.get..int", "Box.get..tuple2_str_float", "Box.put..int"]
    );
    let ir = dump(source);
    // a struct of a tuple is passed as its values
    assert!(ir.contains("fn Box.get..tuple2_str_float(v0, v1):"), "{ir}");
}

#[test]
fn a_call_through_a_bound_calls_each_types_own_method() {
    let source = "trait Sized:\n    fn size(self) -> int\n    fn twice(self) -> int:\n        \
                  ret self.size() * 2\nstruct Bag:\n    n: int\nimpl Sized for Bag:\n    \
                  fn size(self) -> int:\n        ret self.n\nimpl Sized for str:\n    \
                  fn size(self) -> int:\n        ret self.len()\nfn total[T: Sized](x: T) -> int:\n    \
                  ret x.twice()\nprint(total(Bag(n=1)), total(\"ab\"))\n";
    let program = lower_source(source);
    let mut names: Vec<String> = program
        .functions
        .iter()
        .filter_map(|f| f.name.clone())
        .collect();
    names.sort();
    // the default method is a copy per type, and the trait's own method is never lowered
    assert_eq!(
        names,
        [
            "Bag.size",
            "Sized.twice..Bag",
            "Sized.twice..str",
            "str.size",
            "total..Bag",
            "total..str",
        ]
    );
    let ir = dump(source);
    assert!(ir.contains("call Sized.twice..Bag("), "{ir}");
    assert!(ir.contains("call Bag.size("), "{ir}");
    assert!(ir.contains("call str.size("), "{ir}");
}

#[test]
fn an_augmented_map_entry_finds_its_key_once() {
    let ir = dump(
        "fn f(m: map[str, int], k: str) -> map[str, int]:\n    m[k] += 1\n    ret m\nprint(f({}, \"a\"))\n",
    );
    let f = ir.split("fn main").next().unwrap();
    assert_eq!(f.matches("stone.map_find").count(), 1, "{f}");
    assert!(!f.contains("stone.map_slot"), "{f}");
}

#[test]
fn storing_a_map_entry_finds_or_adds_its_key_once() {
    let ir = dump(
        "fn f(m: map[str, int], k: str) -> map[str, int]:\n    m[k] = 1\n    ret m\nprint(f({}, \"a\"))\n",
    );
    let f = ir.split("fn main").next().unwrap();
    assert_eq!(f.matches("call stone.map_slot").count(), 1, "{f}");
    assert!(!f.contains("stone.map_find"), "{f}");
}

#[test]
fn a_maps_items_share_its_entries() {
    let ir = dump("fn f(m: map[int, float]) -> list[tuple[int, float]]:\n    ret m.items()\n");
    let f = ir.split("fn main").next().unwrap();
    assert!(f.contains("retain v0"), "{f}");
    assert!(!f.contains("call"), "{f}");
}

#[test]
fn a_question_mark_returns_the_err_it_found_and_moves_like_a_call() {
    let source = "fn grow(xs: list[int]) -> result[list[int], str]:\n    xs.append(1)\n    ret ok(xs)\n\
                  fn f(xs: list[int], s: str) -> result[list[int], str]:\n    xs = grow(xs)?\n    \
                  ret ok(xs)\nprint(f([0], \"a\"))\n";
    let first = dump(source);
    let f = first
        .split("fn f")
        .nth(1)
        .unwrap()
        .split("fn main")
        .next()
        .unwrap();
    // xs moves into grow, so the err goes back as it is, with nothing left to release
    assert!(
        f.starts_with(
            "(v0, v1):\nb0:\n  v2, v3, v4 = call grow(v0)\n  br_eq v2, 1 -> b1, b2\n\
             b1:\n  ret v2, v3, v4\nb2:\n  v5 = copy v4\n  retain v5\n  release_str v3\n  \
             release_list v4\n  v0 = copy v5\n"
        ),
        "{f}"
    );
    // a temporary the statement made before the ? is released on the way out
    let source = "fn word(n: int) -> result[str, str]:\n    ret ok(str(n))\n\
                  fn pair(a: str, b: str) -> str:\n    ret a\n\
                  fn f(s: str) -> result[str, str]:\n    ret ok(pair(s + \"!\", word(1)?))\n\
                  print(f(\"a\"))\n";
    let second = dump(source);
    let f = second.split("fn f").nth(1).unwrap();
    assert!(f.contains("b1:\n  release_str v2\n  ret v3, v4\n"), "{f}");
}

#[test]
fn a_question_mark_makes_the_err_or_none_of_its_functions_own_type() {
    let source = "fn f(x: option[str]) -> option[int]:\n    s = x?\n    ret some(s.len())\n\
                  print(f(some(\"a\")))\n\
                  fn g(x: result[int, str]) -> result[str, str]:\n    n = x?\n    \
                  ret ok(str(n))\nprint(g(ok(1)))\n";
    let ir = dump(source);
    let f = ir.split("fn g").next().unwrap();
    // an option[str]'s none becomes an option[int]'s, holding nothing
    assert!(
        f.contains("br_eq v0, 0 -> b1, b2\nb1:\n  v3 = copy 0\n  v4 = copy 0\n  release_str v2\n  ret v3, v4\n"),
        "{f}"
    );
    // a result[int, str]'s err gives its string to a result[str, str]'s
    let g = ir.split("fn g").nth(1).unwrap();
    assert!(
        g.contains(
            "b1:\n  v4 = copy v2\n  retain v4\n  v5 = copy 1\n  v6 = copy v4\n  ret v5, v6\n"
        ),
        "{g}"
    );
}

#[test]
fn in_loops_over_a_list_borrowing_each_element_until_one_is_equal() {
    let source = "fn f(xs: list[int], x: int) -> bool:\n    ret x not in xs\n";
    assert_eq!(
        dump(source).split("fn main").next().unwrap(),
        "fn f(v0, v1):\n\
         b0:\n  v2 = len v0\n  v4 = copy 0\n  jmp b1\n\
         b1:\n  br_lt v4, v2 -> b2, b5\n\
         b2:\n  v5 = list_get v0, v4\n  br_eq v1, v5 -> b4, b3\n\
         b3:\n  v4 = add v4, 1\n  jmp b1\n\
         b4:\n  v3 = copy 1\n  jmp b6\n\
         b5:\n  v3 = copy 0\n  jmp b6\n\
         b6:\n  v6 = not v3\n  ret v6\n"
    );
}

#[test]
fn a_string_with_values_writes_its_text_and_values_into_a_new_text() {
    assert_eq!(
        dump("fn f(n: int) -> str:\n    ret \"n = {n}!\"\n")
            .split("fn main")
            .next()
            .unwrap(),
        "fn f(v0):\n\
         b0:\n  v1 = call stone.text_begin()\n  v2 = str \"n = \"\n  call print[str](v2)\n  \
         call print[int](v0)\n  v3 = str \"!\"\n  call print[str](v3)\n  \
         v4 = call stone.text_end(v1)\n  ret v4\n"
    );
}

#[test]
fn a_function_value_passed_to_a_function_is_called_directly_in_its_copy() {
    let source = "fn double(x: int) -> int:\n    ret x * 2\n\
                  fn apply(f: fn(int) -> int, x: int) -> int:\n    ret f(x)\n\
                  fn twice(f: fn(int) -> int, x: int) -> int:\n    ret apply(f, apply(f, x))\n\
                  print([1, 2].map(double), twice(double, 1))\n";
    let program = lower_source(source);
    let copy = |label: &str| {
        program
            .functions
            .iter()
            .find(|f| f.name.as_deref() == Some(label))
            .unwrap_or_else(|| panic!("no copy {label}"))
            .to_string()
    };
    // the copy of `map` calls `double` itself, and takes no function value
    let map = copy("prelude.map..int..int..fn1.double");
    assert!(
        map.starts_with("fn prelude.map..int..int..fn1.double(v0):"),
        "{map}"
    );
    assert!(map.contains("call double("), "{map}");
    assert!(!map.contains("call value"), "{map}");
    // and so do copies made for a bound parameter passed on
    let twice = copy("twice..fn0.double");
    assert!(twice.contains("call apply..fn0.double("), "{twice}");
    let apply = copy("apply..fn0.double");
    assert!(apply.contains("call double("), "{apply}");
    // a call through a value that nothing binds stays one
    let ir = dump("fn double(x: int) -> int:\n    ret x * 2\nfs = [double]\nprint(fs[0](1))\n");
    assert!(ir.contains("fn_static stone.fn_value.double"), "{ir}");
    assert!(ir.contains("call value "), "{ir}");
}

#[test]
fn a_closure_holds_its_copies_and_its_code_finds_them() {
    let source = "fn above(limit: int) -> fn(int) -> bool:\n    ret |x: int| x > limit\n\
                  f = above(2)\nprint(f(3))\n";
    let ir = dump(source);
    // the closure is laid out as an enum value whose tag is its code
    assert!(ir.contains("= fn_addr stone.fn_value.lambda.2.9\n"), "{ir}");
    assert!(ir.contains("call stone.enum_new(v"), "{ir}");
    assert!(ir.contains("field_init "), "{ir}");
    // its code takes the closure first and reads its copy from it
    assert!(ir.contains("fn stone.fn_value.lambda.2.9(v0, v1):"), "{ir}");
    assert!(ir.contains("field_get v0, 0"), "{ir}");
    // a call through a value calls its tag, passing the value first
    assert!(ir.contains("= enum_tag "), "{ir}");
    assert!(ir.contains("call value "), "{ir}");
}

#[test]
fn a_closure_takes_a_variable_at_its_last_use() {
    let source = "fn prefixed(p: str) -> fn(str) -> str:\n    q = \"-\" + p\n    \
                  ret |s: str| q + s\nf = prefixed(\"a\")\nprint(f(\"b\"))\n";
    let program = lower_source(source);
    let prefixed = program
        .functions
        .iter()
        .find(|f| f.name.as_deref() == Some("prefixed"))
        .unwrap()
        .to_string();
    // `q` gives its own reference to the closure, so it is neither retained nor released
    assert!(prefixed.contains("field_init "), "{prefixed}");
    assert!(!prefixed.contains("retain"), "{prefixed}");
    assert_eq!(prefixed.matches("release_str").count(), 1, "{prefixed}");
}

#[test]
fn a_closure_copies_a_variable_its_statement_reads_again() {
    let source = "fn twice(p: str) -> list[fn(str) -> str]:\n    q = p + \"-\"\n    \
                  ret [|s: str| q + s, |s: str| s + q]\nprint(twice(\"a\")[1](\"b\"))\n";
    let program = lower_source(source);
    let twice = program
        .functions
        .iter()
        .find(|f| f.name.as_deref() == Some("twice"))
        .unwrap()
        .to_string();
    // each closure keeps a reference of its own
    assert_eq!(twice.matches("retain").count(), 2, "{twice}");
}

#[test]
fn a_closure_passed_to_a_function_is_called_directly_with_its_copies() {
    let source = "fn above(xs: list[int], limit: int) -> list[int]:\n    \
                  ret xs.filter(|x| x > limit)\nprint(above([1, 5], 2))\n";
    let program = lower_source(source);
    let function = |label: &str| {
        program
            .functions
            .iter()
            .find(|f| f.name.as_deref() == Some(label))
            .unwrap_or_else(|| panic!("no function {label}"))
            .to_string()
    };
    // no closure is made: the copy of `filter` takes `limit` in the closure's place
    let above = function("above");
    assert!(!above.contains("enum_new"), "{above}");
    assert!(
        above.contains("call prelude.filter..int..fn1.lambda.2.19(v0, v1)"),
        "{above}"
    );
    let filter = function("prelude.filter..int..fn1.lambda.2.19");
    assert!(
        filter.starts_with("fn prelude.filter..int..fn1.lambda.2.19(v0, v"),
        "{filter}"
    );
    assert!(filter.contains("call lambda.2.19(v"), "{filter}");
    assert!(!filter.contains("call value"), "{filter}");
}

#[test]
fn a_string_length_is_read_from_its_header() {
    let f = dump("fn f(s: str, b: bytes) -> int:\n    ret s.len() + b.len()\n");
    assert!(f.contains("= str_len v0"), "{f}");
    assert!(f.contains("= str_len v1"), "{f}");
    assert!(!f.contains("call stone.str_len"), "{f}");
}

#[test]
fn characters_compared_in_a_condition_are_compared_as_bytes() {
    let f = dump(
        "fn f(w: str) -> int:\n    if w[0] == w[-1]:\n        ret 1\n    if w[1] != \"x\":\n        \
         ret 2\n    ret 0\n",
    );
    assert_eq!(f.matches("= str_byte v0, ").count(), 3, "{f}");
    // a byte past ascii is part of a longer character, which a one-byte string cannot hold
    assert_eq!(
        f.matches("fail \"cannot cut a string inside a character\"")
            .count(),
        3,
        "{f}"
    );
    assert!(f.contains(", 120 -> "), "{f}");
    for call in ["stone.str_at", "stone.str_eq", "release_str"] {
        assert!(!f.contains(call), "{call} in\n{f}");
    }
}

#[test]
fn a_map_get_unwrapped_at_once_makes_no_option() {
    for method in ["unwrap_or(0)", "unwrap()"] {
        let f = dump(&format!(
            "fn f(m: map[str, int], k: str) -> int:\n    ret m.get(k).{method}\n"
        ));
        let f = f.split("fn main").next().unwrap();
        assert!(f.contains("call stone.map_find"), "{f}");
        for absent in ["stone.enum_new", "enum_tag", "variant 0", "release_enum"] {
            assert!(!f.contains(absent), "{absent} in\n{f}");
        }
    }
}

#[test]
fn trig_calls_lower_to_one_instruction_each() {
    // a float variable is read in place, and an int is converted first
    let source = "use math\nfn f(x: float, n: int) -> float:\n    ret math.sin(x) + math.atan2(n, x)\nprint(f(1.0, 2))\n";
    assert_eq!(
        first_function(source),
        "fn f(v0, v1):\n\
         b0:\n  v2 = sin v0\n  v3 = int_to_float v1\n  v4 = atan2 v3, v0\n  \
         v5 = fadd v2, v4\n  ret v5\n"
    );
}

#[test]
fn math_constants_are_immediates() {
    let source =
        "use math\nfn f(x: float) -> float:\n    ret math.pi * x - math.tau\nprint(f(1.0))\n";
    assert_eq!(
        first_function(source),
        format!(
            "fn f(v0):\n\
             b0:\n  v1 = fmul {}, v0\n  v2 = fsub v1, {}\n  ret v2\n",
            std::f64::consts::PI.to_bits(),
            std::f64::consts::TAU.to_bits()
        )
    );
}

/// Links, checks, and lowers the program `source` for `os`, returning the IR dump.
fn dump_for(source: &str, os: crate::codegen::Os) -> String {
    let sources = crate::project::MapSources::default();
    let (_, module) = crate::driver::load(std::path::Path::new("main.stn"), source, &sources);
    let module = module.unwrap().module;
    let analysis = TypeChecker::new().analyze(&module);
    let program = lower_for(&module, &analysis, os).unwrap();
    program.functions.iter().map(ToString::to_string).collect()
}

#[test]
fn a_gui_program_lowers_only_the_windows_of_its_system() {
    use crate::codegen::Os;
    let source = "use gui\n\
                  match gui.open(\"t\", 10, 10):\n    case ok(w):\n        \
                  w.show(gui.blank(10, 10, 0))\n        print(w.next_frame())\n        \
                  w.close()\n    case err(e):\n        print(e)\n";
    let windows = dump_for(source, Os::Windows);
    assert!(windows.contains("stone.win_open"), "{windows}");
    for absent in ["stone.net_", "gui_x11.", "gui_wayland."] {
        assert!(!windows.contains(absent), "{absent} in {windows}");
    }
    let linux = dump_for(source, Os::Linux);
    assert!(
        linux.contains("gui_x11.") && linux.contains("stone.net_"),
        "{linux}"
    );
    for absent in ["stone.win_", "gui_win32."] {
        assert!(!linux.contains(absent), "{absent} in {linux}");
    }
}

/// Returns the kernels a GPU would run for `source`, as `gpu::kernels` makes them from what
/// lowering recorded.
fn device_kernels(source: &str) -> (Program, Vec<crate::codegen::gpu::ir::Kernel>) {
    let program = lower_source(source);
    let kernels = crate::codegen::gpu::kernels(&program.device_kernels).unwrap();
    (program, kernels)
}

#[test]
fn arithmetic_on_lists_records_a_kernel_for_a_gpu() {
    use crate::codegen::gpu::ir::Ty;
    let (program, kernels) = device_kernels(
        "a = [1.0, 2.0]\nb = [3.0, 4.0]\nc = a * 2.0 + b\nprint(c)\nd = [1, 2] - [3, 4] * 3\nprint(d)\n",
    );
    let floats: Vec<bool> = program.device_kernels.iter().map(|k| k.float).collect();
    assert_eq!(floats, [true, false]);
    let params: Vec<&[Ty]> = kernels.iter().map(|k| k.params.as_slice()).collect();
    assert_eq!(
        params,
        [
            &[Ty::Ptr, Ty::I64, Ty::Ptr, Ty::Ptr][..],
            &[Ty::Ptr, Ty::I64, Ty::Ptr, Ty::Ptr][..]
        ]
    );
    let sites: Vec<(usize, usize)> = kernels
        .iter()
        .map(|k| (k.sites[0].start.line, k.sites[0].start.col))
        .collect();
    assert_eq!(sites, [(3, 5), (5, 5)]);
}

#[test]
fn arithmetic_too_big_to_pack_in_registers_still_records_a_kernel() {
    let (program, _) =
        device_kernels("a = [1, 2]\nc = a * a + a * a + a * a + a * a + a\nprint(c)\n");
    assert_eq!(program.device_kernels.len(), 1);
    let dump: String = program.functions.iter().map(ToString::to_string).collect();
    assert!(!dump.contains("packed"), "{dump}");
}

#[test]
fn arithmetic_a_gpu_cannot_compute_records_no_kernel() {
    let (program, _) = device_kernels("a = [7, 8]\nb = [2, 3]\nc = a % b\nprint(c)\n");
    assert_eq!(program.device_kernels, []);
}

#[test]
fn copies_of_a_generic_function_share_one_kernel() {
    let (program, kernels) = device_kernels(
        "fn twice[T](xs: list[float], tag: T) -> list[float]:\n    print(tag)\n    ret xs * 2.0\n\
         print(twice([1.0], 1))\nprint(twice([2.0], \"a\"))\n",
    );
    assert_eq!(program.device_kernels.len(), 2);
    assert_eq!(kernels.len(), 1);
    assert_eq!(kernels[0].sites.len(), 1);
}

#[test]
fn a_variable_read_twice_is_one_list_of_its_kernel() {
    use crate::codegen::gpu::ir::Ty;
    let (_, kernels) = device_kernels(
        "a = [1.0, 2.0]\nb = [3.0, 4.0]\nprint(a * 3.0 - b * b + a / b)\n\
         fn f(xs: list[int]) -> list[int]:\n    ret xs * xs + xs\nprint(f([1]))\n",
    );
    let params: Vec<&[Ty]> = kernels.iter().map(|k| k.params.as_slice()).collect();
    assert_eq!(
        params,
        // functions lower before the top level
        [
            &[Ty::Ptr, Ty::I64, Ty::Ptr][..],
            &[Ty::Ptr, Ty::I64, Ty::Ptr, Ty::Ptr, Ty::Ptr][..]
        ]
    );
}

/// Links, checks, and lowers the program `source` for Linux, with or without launches of its
/// kernels on a GPU, returning the IR dump.
fn dump_launching(source: &str, gpu_launch: bool) -> String {
    dump_launching_for(source, gpu_launch, crate::codegen::Os::Linux, &[])
}

/// Links, checks, and lowers the program `source` for `os` as [`dump_launching`] does, linking
/// the modules written in stone named in `required` too, as a build with GPU code links the
/// planner.
fn dump_launching_for(
    source: &str,
    gpu_launch: bool,
    os: crate::codegen::Os,
    required: &[&str],
) -> String {
    let gpu_launch = match gpu_launch {
        true => crate::codegen::gpu::Launch::Device,
        false => crate::codegen::gpu::Launch::Never,
    };
    let sources = crate::project::MapSources::default();
    let (_, module) =
        crate::driver::load_with(std::path::Path::new("main.stn"), source, &sources, required);
    let module = module.unwrap().module;
    let analysis = TypeChecker::new().analyze(&module);
    let program = lower_with(&module, &analysis, os, gpu_launch, None).unwrap();
    program.functions.iter().map(ToString::to_string).collect()
}

#[test]
fn a_windows_program_for_a_gpu_goes_through_the_planner_as_a_linux_one_does() {
    use crate::codegen::Os;
    let source = "a = [1.0, 2.0]\nb = [3.0, 4.0]\nprint(a * 2.0 + b)\n";
    let windows = dump_launching_for(source, true, Os::Windows, &[]);
    assert_eq!(
        windows.matches("fn.gpu_plan.launch(0, ").count(),
        1,
        "{windows}"
    );
    assert_eq!(windows.matches("= gpu_min_len 0\n").count(), 1, "{windows}");
    assert!(!windows.contains("stone.gpu_launch"), "{windows}");
    // a refusal names what Windows lacks: nvcuda.dll, or the CUDA error
    assert!(windows.contains("nvcuda.dll is missing"), "{windows}");
    assert!(windows.contains("CUDA error"), "{windows}");
    assert!(!windows.contains("libcuda.so.1"), "{windows}");
    // Linux names libcuda.so.1, and its driver's errors are CUDA's too
    let linux = dump_launching_for(source, true, Os::Linux, &[]);
    assert!(
        linux.contains("libcuda.so.1 could not be loaded"),
        "{linux}"
    );
    assert!(linux.contains("CUDA error"), "{linux}");
    assert!(!linux.contains("nvcuda.dll"), "{linux}");
}

#[test]
fn a_windows_chain_of_arithmetic_keeps_its_lists_on_the_gpu() {
    let source = "fn f(x: list[float]) -> list[float]:\n    t = x * 2.0\n    u = t + 1.0\n    \
                  ret u\nprint(f([1.0]))\n";
    let with = dump_launching_for(source, true, crate::codegen::Os::Windows, &[]);
    assert_eq!(
        with.matches("call fn.gpu_plan.begin(0, 2, ").count(),
        1,
        "{with}"
    );
    assert_eq!(with.matches("call fn.gpu_plan.end(").count(), 1, "{with}");
}

#[test]
fn each_system_lowers_only_its_own_gpu_driver() {
    use crate::codegen::Os;
    use crate::stdlib::gpu::PLAN_MODULE;
    let source = "a = [1.0, 2.0]\nprint(a * 2.0)\n";
    let windows = dump_launching_for(source, true, Os::Windows, &[PLAN_MODULE]);
    assert!(windows.contains("fn gpu_cuda.launch_placed("), "{windows}");
    // Windows loads nvcuda.dll itself, and Linux loads libcuda.so.1 through gpu_load
    assert!(!windows.contains("gpu_load."), "gpu_load in {windows}");
    let linux = dump_launching_for(source, true, Os::Linux, &[PLAN_MODULE]);
    assert!(linux.contains("fn gpu_cuda.launch_placed("), "{linux}");
    assert!(linux.contains("fn gpu_load.load("), "{linux}");
    assert!(!linux.contains("nvcuda"), "nvcuda in {linux}");
}

#[test]
fn a_program_for_a_gpu_tries_each_kernel_before_the_loop() {
    let source = "a = [1.0, 2.0]\nb = [3.0, 4.0]\nprint(a * 2.0 + b)\nprint([1, 2] * 3)\n";
    let without = dump_launching(source, false);
    assert!(!without.contains("gpu_plan.launch"), "{without}");
    let with = dump_launching(source, true);
    // one launch per recorded kernel through the stone planner, by its number, each given the
    // result, length, and arguments in the order the kernel takes them
    assert_eq!(with.matches("fn.gpu_plan.launch(0, ").count(), 1, "{with}");
    assert_eq!(with.matches("fn.gpu_plan.launch(1, ").count(), 1, "{with}");
    // a list shorter than the shortest worth a launch never calls in
    assert_eq!(with.matches("= gpu_min_len 0\n").count(), 1, "{with}");
    assert_eq!(with.matches("= gpu_min_len 1\n").count(), 1, "{with}");
    // a refusal under `STONE_GPU=require` fails at the arithmetic
    assert_eq!(with.matches("CUDA error").count(), 2);
    assert_eq!(
        with.matches("the GPU failed its test at startup").count(),
        2
    );
    // the loop that computes the same on the processor is still there for a launch that fails
    assert_eq!(
        with.matches("list_set").count(),
        without.matches("list_set").count() + 7
    );
}

#[test]
fn a_program_for_a_gpu_readies_the_planner_before_its_first_statement() {
    use crate::codegen::Os;
    use crate::stdlib::gpu::PLAN_MODULE;
    // the arithmetic is in a function, not main
    let source =
        "fn f(a: list[float]) -> list[float]:\n    ret a * 2.0\nprint(1)\nprint(f([1.0]))\n";
    for os in [Os::Linux, Os::Windows] {
        let with = dump_launching_for(source, true, os, &[PLAN_MODULE]);
        assert_eq!(
            with.matches("call fn.gpu_plan.prepare()").count(),
            1,
            "{with}"
        );
        // before anything else main does, and lowered itself
        let main = with.split("fn main").nth(1).expect("main is dumped");
        let first = main.lines().find(|line| line.starts_with("  ")).unwrap();
        assert!(first.contains("call fn.gpu_plan.prepare()"), "{main}");
        assert!(with.contains("fn gpu_plan.prepare("), "{with}");
    }
    // nothing to launch, nothing to ready
    let without = dump_launching_for("print(1)\n", true, Os::Linux, &[PLAN_MODULE]);
    assert!(!without.contains("gpu_plan.prepare"), "{without}");
    let never = dump_launching_for(source, false, Os::Linux, &[PLAN_MODULE]);
    assert!(!never.contains("gpu_plan.prepare"), "{never}");
}

#[test]
fn arithmetic_a_gpu_cannot_compute_is_never_launched() {
    let with = dump_launching("a = [7, 8]\nb = [2, 3]\nprint(a % b)\n", true);
    assert!(!with.contains("gpu_plan.launch"), "{with}");
    assert!(!with.contains("gpu_min_len"), "{with}");
}

#[test]
fn a_test_block_and_its_lambdas_are_never_lowered_for_run_or_build() {
    let source = "fn double(x: int) -> int:\n    ret x * 2\n\
                  used = |x: int| x - 1\n\
                  print(double(used(3)))\n\
                  test \"doubles\":\n    assert [1].map(|x| x * 3) == [3]\n    assert double(2) == 4\n";
    let program = lower_source(source);
    let mut names: Vec<String> = program
        .functions
        .iter()
        .filter_map(|f| f.name.clone())
        .collect();
    names.sort();
    assert_eq!(names, ["double", "lambda.3.8", "stone.fn_value.lambda.3.8"]);
}

#[test]
fn a_test_build_runs_the_test_its_environment_names_and_no_top_level_code() {
    let source = "\
print(\"top-level code\")
fn double(x: int) -> int:
    ret x * 2
test \"doubles\":
    assert double(2) == 4
test \"prints\":
    print(1)
";
    let sources = crate::project::MapSources::default();
    let (_, checked) = crate::driver::load(std::path::Path::new("main.stn"), source, &sources);
    let checked = checked.unwrap();
    let tests: Vec<String> = checked.tests.iter().map(|t| t.function.clone()).collect();
    assert_eq!(tests, ["test.4.1", "test.6.1"]);
    let program = lower_with(
        &checked.module,
        &checked.analysis,
        crate::codegen::Os::Linux,
        crate::codegen::gpu::Launch::Never,
        Some(&tests),
    )
    .unwrap();
    let main = program
        .functions
        .iter()
        .find(|f| f.name.is_none())
        .unwrap()
        .to_string();
    assert!(main.contains("stone.os_env"), "{main}");
    assert!(main.contains("call test.4.1()"), "{main}");
    assert!(main.contains("call test.6.1()"), "{main}");
    assert!(main.contains("STONE_TEST names no test"), "{main}");
    assert!(!main.contains("top-level code"), "{main}");
    let mut names: Vec<String> = program
        .functions
        .iter()
        .filter_map(|f| f.name.clone())
        .collect();
    names.sort();
    assert_eq!(names, ["double", "test.4.1", "test.6.1"]);
}

#[test]
fn a_byte_of_bytes_is_read_inline() {
    let text = dump("fn f(b: bytes, i: int) -> int:\n    ret b[i]\n");
    assert!(text.contains("str_byte v0,"), "{text}");
    assert!(!text.contains("stone.bytes_at"), "{text}");
    let text =
        dump("fn f(b: bytes) -> int:\n    t = 0\n    for x in b:\n        t += x\n    ret t\n");
    assert!(text.contains("str_byte"), "{text}");
    assert!(!text.contains("call"), "{text}");
}

#[test]
fn a_little_endian_read_is_one_load_after_one_range_check() {
    let text = dump("fn f(b: bytes, i: int) -> int:\n    ret b.u32_le(i)\n");
    assert!(text.contains("bytes_load4 v0, v1"), "{text}");
    assert!(text.contains("sub"), "{text}");
    assert!(!text.contains("call"), "{text}");
    let text = dump("fn f(b: bytes) -> int:\n    ret b.u64_le(0) + b.u16_le(8)\n");
    assert!(text.contains("bytes_load8 v0, 0"), "{text}");
    assert!(text.contains("bytes_load2 v0, 8"), "{text}");
}

#[test]
fn a_bit_count_is_one_instruction() {
    let text = dump("fn f(n: int) -> int:\n    ret n.trailing_zeros() + n.leading_zeros()\n");
    assert!(text.contains("trailing_zeros v0"), "{text}");
    assert!(text.contains("leading_zeros v0"), "{text}");
    assert!(!text.contains("call"), "{text}");
}

#[test]
fn appending_to_a_string_variable_moves_it_into_the_append() {
    // the variable, the target of its own append, gives its reference to `stone.str_append`
    let text = dump(
        "fn f(n: int) -> str:\n    s = \"\"\n    for _i in range(n):\n        s += \"ab\"\n    ret s\n",
    );
    assert!(text.contains("call stone.str_append("), "{text}");
    assert!(!text.contains("stone.str_concat"), "{text}");
    // so does a temporary, through a chain of `+`
    let text = dump("fn f(a: str, b: str) -> str:\n    ret a + b + \"!\" + b\n");
    assert_eq!(text.matches("call stone.str_append(").count(), 3, "{text}");
    assert!(!text.contains("stone.str_concat"), "{text}");
    // but a variable read again later is only borrowed
    let text = dump("fn f(s: str) -> str:\n    t = s + \"!\"\n    u = t + s\n    ret u + t\n");
    assert_eq!(text.matches("call stone.str_concat(").count(), 2, "{text}");
}

#[test]
fn appending_to_a_field_moves_it_into_the_append() {
    // `self.data += more` overwrites the field, so the field gives its reference to the append,
    // and reading a whole body record by record copies each record once
    let source = "struct buf:\n    data: bytes\n    n: int\n\
                  impl buf:\n    fn add(self, more: bytes):\n        self.data += more\n        \
                  self.n += 1\n\
                  fn f(k: int) -> buf:\n    b = buf(data=b\"\", n=0)\n    for _i in range(k):\n        \
                  b.data += b\"ab\"\n        b.add(b\"cd\")\n    ret b\n";
    let text = dump(source);
    assert_eq!(text.matches("call stone.str_append(").count(), 2, "{text}");
    assert!(!text.contains("stone.str_concat"), "{text}");
    // a field appended to itself still reads its value before giving it away
    let text =
        dump("struct t:\n    s: str\nfn f(x: t) -> t:\n    y = x\n    y.s += y.s\n    ret y\n");
    assert!(text.contains("call stone.str_append("), "{text}");
}

#[test]
fn a_parameter_a_sum_starts_from_at_its_last_use_is_owned() {
    // `ret out + x` takes the caller's buffer, so building one through calls copies nothing
    let source = "fn add(out: bytes, x: bytes) -> bytes:\n    ret out + x\n\
                  fn g(n: int) -> bytes:\n    out = b\"\"\n    for _i in range(n):\n        \
                  out = add(out, b\"ab\")\n    ret out\n";
    let text = dump(source);
    assert!(text.contains("call stone.str_append("), "{text}");
    assert!(!text.contains("stone.str_concat"), "{text}");
    // so is one assigned the sum
    let text = dump("fn f(s: str) -> str:\n    t = s + \"!\"\n    ret t\n");
    assert!(!text.contains("stone.str_concat"), "{text}");
}

#[test]
fn appending_a_slice_of_bytes_copies_it_onto_the_sum_without_making_it() {
    let source = "fn f(out: bytes, src: bytes, i: int) -> bytes:\n    out += src[i:i + 4]\n    \
                  out += src[:2]\n    ret out\n";
    let text = dump(source);
    assert_eq!(
        text.matches("call stone.bytes_append_slice(").count(),
        2,
        "{text}"
    );
    assert!(!text.contains("stone.bytes_slice_of"), "{text}");
    // a sum something else still reads is retained, so the routine copies it
    let text =
        dump("fn f(out: bytes, src: bytes) -> bytes:\n    t = out + src[1:2]\n    ret out + t\n");
    assert!(
        text.contains("retain v0\n  v3 = call stone.bytes_append_slice(v0, v1, 1, 2, 4)"),
        "{text}"
    );
    // a step and a slice among other pieces keep the slice
    for source in [
        "fn f(out: bytes, src: bytes) -> bytes:\n    out += src[::2]\n    ret out\n",
        "fn f(out: bytes, src: bytes) -> bytes:\n    out = out + src[1:2] + src\n    ret out\n",
    ] {
        let text = dump(source);
        assert!(!text.contains("stone.bytes_append_slice"), "{text}");
    }
}

#[test]
fn a_call_on_a_trait_value_goes_through_its_types_table() {
    let source = "trait Shape:\n    fn area(self) -> float\nstruct Circle:\n    r: float\n\
                  impl Shape for Circle:\n    fn area(self) -> float:\n        ret 3.0 * self.r\n\
                  fn total(xs: list[Shape]) -> float:\n    t = 0.0\n    for x in xs:\n        \
                  t += x.area()\n    ret t\nprint(total([Circle(r=1.0)]))\n";
    let program = lower_source(source);
    let ir: String = program.functions.iter().map(ToString::to_string).collect();
    // boxing writes the table's address as the tag and the value's leaves as its slots
    assert!(ir.contains("= fn_addr stone.table.Shape.Circle\n"), "{ir}");
    assert!(ir.contains("call stone.enum_new(v"), "{ir}");
    // a call reads the tag, steps to the method's entry past the two printing ones, and
    // calls it with the value first
    let total = program
        .functions
        .iter()
        .find(|f| f.name.as_deref() == Some("total"))
        .unwrap()
        .to_string();
    assert!(total.contains("= enum_tag "), "{total}");
    assert!(total.contains(", 16\n"), "{total}");
    assert!(total.contains("call value "), "{total}");
    // the table's entries are the printing helpers and then the method's thunk
    let table = &program.tables[0];
    assert_eq!(table.0, "stone.table.Shape.Circle");
    assert_eq!(table.1.len(), 3);
    assert!(
        table.1[2].starts_with("stone.dyn.Shape.Circle."),
        "{:?}",
        table.1
    );
}

#[test]
fn a_shift_checks_its_count_unless_it_is_a_constant_in_range() {
    let constant = dump("fn f(x: int) -> int:\n    ret x >> 3\n");
    assert!(
        constant.contains("  v1 = shr v0, 3\n  ret v1\n"),
        "{constant}"
    );
    assert!(!constant.contains("fail"), "{constant}");
    let counted = dump("fn f(x: int, n: int) -> int:\n    ret x >> n\n");
    assert_eq!(
        counted
            .matches("fail \"shift count out of range (count {})\", v1")
            .count(),
        2,
        "{counted}"
    );
    let out_of_range = dump("fn f(x: int) -> int:\n    ret x >> 64\n");
    assert!(out_of_range.contains("(count {})\", 64"), "{out_of_range}");
}

#[test]
fn a_left_shift_checks_that_shifting_back_gives_its_value() {
    let ir = dump("fn f(x: int) -> int:\n    ret x << 4\n");
    for wanted in [
        "  v2 = shl v0, 4\n  v3 = shr v2, 4\n  br_eq v3, v0 -> ",
        "  fail \"integer overflow in shift\"\n",
        "  v1 = copy v2\n  ret v1\n",
    ] {
        assert!(ir.contains(wanted), "{wanted:?} in {ir}");
    }
}

#[test]
fn invert_is_an_exclusive_or_with_every_bit() {
    let ir = dump("fn f(x: int) -> int:\n    ret ~x & 0xff | x ^ 1\n");
    for wanted in ["xor v0, -1", "and v1, 255", "xor v0, 1", "or v2, v3"] {
        assert!(ir.contains(wanted), "{wanted:?} in {ir}");
    }
}

#[test]
fn a_chain_of_arithmetic_keeps_its_lists_on_the_gpu() {
    let source = "fn f(x: list[float]) -> list[float]:\n    t = x * 2.0\n    u = t + 1.0\n    \
                  w = u * x\n    ret w\nprint(f([1.0]))\n";
    let with = dump_launching(source, true);
    // one region of three kernels whose slots are x, t, u, w in the order first named
    assert_eq!(
        with.matches("call fn.gpu_plan.begin(0, 3, ").count(),
        1,
        "{with}"
    );
    // `t = x * 2.0` keeps t in slot 1 (its byte is 2) and reads x from slot 0 (byte 1)
    assert!(
        with.contains("fn.gpu_plan.launch(0, v") && with.contains(", 258)"),
        "{with}"
    );
    // `u = t + 1.0` is the last to read t, so it drops it (64 + 2)
    assert!(with.contains(&format!(", {})", 3 | (66 << 8))), "{with}");
    // only w, slot 3, is read after the region
    assert_eq!(with.matches("call fn.gpu_plan.end(8)").count(), 1, "{with}");
    // inside a region every launch asks the runtime, which knows what the device holds
    assert_eq!(with.matches("gpu_min_len").count(), 0, "{with}");
    let without = dump_launching(source, false);
    assert!(!without.contains("gpu_plan"), "{without}");
}

#[test]
fn a_list_read_between_statements_ends_the_chain() {
    let source = "fn f(x: list[float]) -> list[float]:\n    t = x * 2.0\n    print(t[0])\n    \
                  u = t + 1.0\n    ret u\nprint(f([1.0]))\n";
    let with = dump_launching(source, true);
    assert!(!with.contains("gpu_plan.begin"), "{with}");
    // so each launch is an ordinary one, tried only for lists long enough
    assert_eq!(with.matches("gpu_min_len").count(), 2, "{with}");
}

#[test]
fn a_loop_that_only_computes_on_lists_keeps_them_on_the_gpu_for_every_turn() {
    let source = "fn decay(x: list[float], v: list[float], k: int) -> list[float]:\n    \
                  for _ in range(k):\n        x = x * 0.5 + v\n    ret x\n\
                  print(decay([1.0], [2.0], 3))\n";
    let with = dump_launching(source, true);
    // one region of one kernel, k turns, x in slot 0 and v in slot 1
    assert_eq!(
        with.matches("call fn.gpu_plan.begin(0, 1, 2, 1, ").count(),
        1,
        "{with}"
    );
    assert!(
        with.contains(&format!(", {})", 1 | (1 << 8) | (2 << 16))),
        "{with}"
    );
    assert_eq!(with.matches("call fn.gpu_plan.end(1)").count(), 1, "{with}");
    // a loop whose body reads a list on the processor keeps nothing
    let read = "fn decay(x: list[float], k: int) -> list[float]:\n    for _ in range(k):\n        \
                x = x * 0.5\n        print(x[0])\n    ret x\nprint(decay([1.0], 3))\n";
    assert!(!dump_launching(read, true).contains("gpu_plan.begin"));
}

#[test]
fn top_level_code_that_calls_keeps_no_global_on_the_gpu() {
    let source = "fn first() -> float:\n    ret xs[0]\nxs = [1.0]\nfor _ in range(3):\n    \
                  s = first()\n    xs = xs * 2.0\nprint(xs)\n";
    assert!(!dump_launching(source, true).contains("gpu_plan.begin"));
}

#[test]
fn a_copy_counts_each_value_of_a_struct_whose_type_parameter_is_a_tuple_by_its_own_type() {
    // the generic body sees two values in a Node[T], T and the option, and the copy for a tuple
    // of an int and a string sees three, so the string's value must not take the option's kind
    let source = "\
struct Node[T]:
    value: T
    next: option[Node[T]]

fn length[T](n: Node[T]) -> int:
    match n.next:
        case some(rest):
            ret 1 + length(rest)
        case none:
            ret 1

n = Node(value=(1, \"x\"), next=some(Node(value=(2, \"y\"), next=none)))
print(length(n))
";
    let copy = |program: &Program| {
        program
            .functions
            .iter()
            .find(|f| f.name.as_deref() == Some("length..tuple2_int_str"))
            .unwrap()
            .to_string()
    };
    let first = copy(&lower_source(source));
    // each lowering hashes the variables afresh, so a choice made by their order would differ
    for _ in 0..16 {
        assert_eq!(copy(&lower_source(source)), first);
    }
    assert!(first.contains("release_str"), "{first}");
}

#[test]
fn lists_of_numbers_compare_their_slots_in_one_call() {
    for (element, routine) in [
        ("int", Some("stone.slots_eq")),
        ("bool", Some("stone.slots_eq")),
        ("tuple[int, bool]", Some("stone.slots_eq")),
        ("float", Some("stone.floats_eq")),
        // a mix compares each value as its type does, and a string by its bytes
        ("tuple[int, float]", None),
        ("str", None),
    ] {
        let text = dump(&format!(
            "fn same(a: list[{element}], b: list[{element}]) -> bool:\n    ret a == b\n"
        ));
        for name in ["stone.slots_eq", "stone.floats_eq"] {
            assert_eq!(
                text.contains(&format!("{name}(")),
                routine == Some(name),
                "{element}: {text}"
            );
        }
    }
}
