//! Shared pieces of the stone fuzz targets: interpreter limits, a grammar-aware program
//! generator, and the differential check that compares `stone run` with `stone build`.
//!
//! For example, [`generate`] turns fuzzer bytes into a program such as
//! `fn f0(p0: int) -> int:\n    ret p0 + 1\nprint(f0(2))\n`, and [`differential`] runs it through both backends.

use arbitrary::{Result, Unstructured};
use compound::{GenericRet, Signature, Ty, TypeDef, Var};
use std::fs::File;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::time::{Duration, Instant};
use stone::codegen::{Architecture, Target};
use stone::interpreter::Limits;

mod compound;

/// Format specs the generator writes after an int in a string, from each part of the
/// mini-language, including a float's types, which convert the int.
const INT_SPECS: [&str; 12] = [
    "5", "08", "+,", "#x", "_b", "#o", ">6", "^7d", ".2f", "e", "X", "*<+10_",
];

/// Format specs the generator writes after a float in a string.
const FLOAT_SPECS: [&str; 12] = [
    ".2f", ">10.3e", "+g", "08.1f", ",.2f", "^12", ".3", "%", "#.0f", "E", "_.4G", "*<9.1%",
];

/// Limits for fuzzing the interpreter, small enough that every input finishes quickly.
///
/// For example, `while true:` runs out of fuel after 10,000 iterations instead of hanging.
pub const LIMITS: Limits = Limits {
    fuel: 10_000,
    max_depth: 200,
    max_calls: stone::stdlib::MAX_CALL_DEPTH,
};

/// Moves the fuzzing process, once, into a new empty directory under the system's temporary
/// directory, so a program the `interpret` target runs, such as `use fs` then
/// `fs.write("a", "b")`, writes its files there rather than beside the fuzzer.
///
/// For example, the first call in process 42 moves into `<temp>/stone-fuzz-42`, and later calls
/// do nothing.
pub fn sandbox() {
    static ONCE: std::sync::Once = std::sync::Once::new();
    ONCE.call_once(|| {
        let dir = std::env::temp_dir().join(format!("stone-fuzz-{}", std::process::id()));
        std::fs::create_dir_all(&dir).expect("the temporary directory should be writable");
        std::env::set_current_dir(&dir).expect("the new directory should exist");
    });
}

/// How long a compiled program may run before the differential check reports a hang.
const RUN_TIMEOUT: Duration = Duration::from_secs(5);

/// Most statements in one block, keeping generated programs small enough to run quickly.
const MAX_BLOCK_LEN: usize = 4;

/// Deepest nesting of blocks and expressions the generator produces.
const MAX_NESTING: usize = 4;

/// Most parameters a generated function takes, past the six the compiler passes in registers.
const MAX_PARAMS: usize = 8;

/// Generates a stone program from fuzzer bytes, staying inside the subset that both backends
/// implement the same way.
///
/// Every program passes the checker. Variables hold ints or floats, except top-level lists of
/// ints that always have at least two elements, so indexes from -2 to 1 are always in range, and
/// strings. Strings outside ASCII are only compared, searched, split, joined, and looped over,
/// while words, ASCII strings of at least two bytes, are also indexed from -2 to 1 and sliced,
/// so no string operation fails. Booleans appear in `print` and in conditions. Programs may also
/// declare structs with `impl` blocks and enums, and hold them, options, maps, and lists of them
/// in variables, fields, parameters, and results, which they change in place, `match`, and compare
/// with `==` (see the `compound` module for the rules that keep those valid). Functions never read
/// globals, which may not be assigned yet when they run, and every loop is bounded: `while` loops
/// by a counter, `for` loops by a small `range` or by a list that nothing appends to while it is
/// iterated.
///
/// For example, some input bytes produce:
///
/// ```text
/// fn f0(p0: int, p1: int) -> int:
///     l0 = p0 * p1
///     ret l0 - 3
/// g0 = f0(4, 2)
/// print(g0)
/// ```
pub fn generate(u: &mut Unstructured) -> Result<String> {
    let mut generator = Generator::default();

    if u.arbitrary()? {
        generator.declarations(u)?;
    }
    // before the int functions, whose nested calls can use up the input
    generator.impls(u)?;
    for index in 0..u.int_in_range(0..=2)? {
        generator.generic_function(u, index)?;
    }
    for index in 0..u.int_in_range(0..=2)? {
        generator.typed_function(u, index)?;
    }
    for index in 0..u.int_in_range(0..=3)? {
        generator.function(u, index)?;
    }

    let mut scope = Scope::default();
    // a list from the start gives later statements one to change, slice, and compute with
    if u.arbitrary()? {
        generator.list_statement(u, &mut scope, 0)?;
    }
    for _ in 0..u.int_in_range(0..=MAX_BLOCK_LEN)? {
        generator.statement(u, &mut scope, 0, 0)?;
    }
    // always print something, so a program cannot pass by printing nothing in both backends
    let value = generator.expression(u, &scope, 0)?;
    generator.line(0, &format!("print({value})"));

    let mut header = String::new();
    if generator.uses_math {
        header.push_str("use math\n");
    }
    if generator.uses_os {
        header.push_str("use os\n");
    }
    Ok(header + &generator.source)
}

/// Names visible at one point in a generated program.
#[derive(Clone, Default)]
struct Scope {
    /// Int variables that can be read and assigned.
    variables: Vec<String>,
    /// Float variables that can be read and assigned.
    floats: Vec<String>,
    /// Lists of ints with at least two elements, which only top-level code uses.
    lists: Vec<String>,
    /// Loop counters, which can be read but never assigned so every loop terminates.
    counters: Vec<String>,
    /// String variables, which may hold characters outside ASCII.
    strings: Vec<String>,
    /// String variables that always hold at least two ASCII bytes, so they can be indexed from -2
    /// to 1 and sliced without cutting a character.
    words: Vec<String>,
    /// Whether this scope is a function body, so names are local and `ret` is allowed.
    in_function: bool,
    /// Whether this point is inside a `while` loop, so `break` and `cont` are allowed.
    in_loop: bool,
    /// Variables holding compound values or bools, such as a struct or a map.
    values: Vec<Var>,
    /// The type a function's `ret` gives, or `None` in a function that returns no value.
    returns: Option<Ty>,
}

impl Scope {
    fn readable(&self) -> Vec<&String> {
        self.variables.iter().chain(&self.counters).collect()
    }
}

/// Emits source text for [`generate`].
///
/// Once the fuzzer's bytes run out, `Unstructured` returns the low end of every range and `false`
/// for every choice, so each choice here is arranged for those defaults to end the recursion.
#[derive(Default)]
struct Generator {
    source: String,
    /// Functions defined so far, as `(name, parameter count)`.
    functions: Vec<(String, usize)>,
    /// Counter for fresh variable names, so names never collide across scopes.
    next_name: usize,
    /// Whether the program calls the `math` module, so it needs `use math` first.
    uses_math: bool,
    /// How many one-argument `math` calls [`Generator::float_math`] has written, which picks the
    /// next function without drawing from the input, so programs from earlier inputs stay as
    /// they were.
    math_calls: usize,
    /// Whether the program calls the `os` module, so it needs `use os` first.
    uses_os: bool,
    /// Structs and enums declared so far, as `S<n>` or `E<n>` for the `n`th.
    types: Vec<TypeDef>,
    /// Functions with typed parameters defined so far, as `t<n>` for the `n`th.
    typed_functions: Vec<Signature>,
    /// Generic functions defined so far, as `u<n>` for the `n`th, by what each returns.
    generics: Vec<GenericRet>,
    /// Whether the program declares [`GENERIC_TYPES`], so values may be `G[T]` and `H[T]`.
    generic_types: bool,
    /// Variables the function being generated has changed in place, so it can read any changed
    /// parameter before returning.
    changed: Vec<String>,
}

impl Generator {
    fn line(&mut self, indent: usize, text: &str) {
        self.source.push_str(&"    ".repeat(indent));
        self.source.push_str(text);
        self.source.push('\n');
    }

    fn fresh(&mut self, prefix: &str) -> String {
        let name = format!("{prefix}{}", self.next_name);
        self.next_name += 1;
        name
    }

    /// Emits a top-level function that only reads its parameters and its own locals.
    fn function(&mut self, u: &mut Unstructured, index: usize) -> Result<()> {
        let name = format!("f{index}");
        let params: Vec<String> = (0..u.int_in_range(0..=MAX_PARAMS)?)
            .map(|_| self.fresh("p"))
            .collect();
        // parameters hold ints, and the final `ret` is an int expression
        let typed: Vec<String> = params.iter().map(|p| format!("{p}: int")).collect();
        self.line(0, &format!("fn {name}({}) -> int:", typed.join(", ")));

        // registering before the body allows recursion, which fuel keeps bounded
        self.functions.push((name, params.len()));

        let mut scope = Scope {
            variables: params,
            in_function: true,
            returns: Some(Ty::Int),
            ..Scope::default()
        };
        for _ in 0..u.int_in_range(0..=MAX_BLOCK_LEN)? {
            self.statement(u, &mut scope, 1, 1)?;
        }
        // an explicit final ret, since a missing one returns none in the interpreter but leaves
        // whatever is in rax in compiled code
        let value = self.expression(u, &scope, 0)?;
        self.line(1, &format!("ret {value}"));
        Ok(())
    }

    /// Emits one statement at `indent`, adding any variable it assigns to `scope`.
    fn statement(
        &mut self,
        u: &mut Unstructured,
        scope: &mut Scope,
        indent: usize,
        nesting: usize,
    ) -> Result<()> {
        let nested = nesting < MAX_NESTING;
        match u.int_in_range(0..=21)? {
            0 | 1 => {
                let value = self.expression(u, scope, 0)?;
                if !scope.variables.is_empty() && u.arbitrary()? {
                    // an existing variable is assigned or updated, as in `g0 += 1`
                    let target = u.choose(&scope.variables)?.clone();
                    let op = *u.choose(&["", "+", "-", "*", "/", "%", "&", "|", "^"])?;
                    self.line(indent, &format!("{target} {op}= {value}"));
                } else {
                    let prefix = if scope.in_function { "l" } else { "g" };
                    let name = self.fresh(prefix);
                    scope.variables.push(name.clone());
                    self.line(indent, &format!("{name} = {value}"));
                }
            }
            2 => self.float_statement(u, scope, indent)?,
            3 | 4 => {
                let value = self.expression(u, scope, 0)?;
                if u.arbitrary()? {
                    let test = self.comparison(u, scope)?;
                    let label = self.fresh("s");
                    self.line(indent, &format!("print(\"{label}\", {value}, {test})"));
                } else if u.ratio(1, 3)? {
                    let spec = u.choose(&INT_SPECS)?;
                    self.line(indent, &format!("print(\"{{{value}:{spec}}}\")"));
                } else {
                    self.line(indent, &format!("print({value})"));
                }
            }
            5 if nested => self.if_statement(u, scope, indent, nesting)?,
            6 if nested => {
                if u.arbitrary()? {
                    self.while_statement(u, scope, indent, nesting)?
                } else {
                    self.for_statement(u, scope, indent, nesting)?
                }
            }
            7 if scope.in_loop => {
                let keyword = if u.arbitrary()? { "break" } else { "cont" };
                self.line(indent, keyword);
            }
            8 if scope.in_function => match scope.returns.clone() {
                Some(Ty::Int) => {
                    let value = self.expression(u, scope, 0)?;
                    self.line(indent, &format!("ret {value}"));
                }
                Some(ty) => {
                    let value = self.value(u, scope, &ty, 0, true)?;
                    self.line(indent, &format!("ret {value}"));
                }
                None => self.line(indent, "ret"),
            },
            9 if !self.functions.is_empty() => {
                let call = self.call(u, scope, 0)?;
                self.line(indent, &call);
            }
            10..=13 if !scope.in_function => self.list_statement(u, scope, indent)?,
            14 | 15 => self.string_statement(u, scope, indent, nesting)?,
            16..=21 => self.compound_statement(u, scope, indent, nesting)?,
            _ => {
                let value = self.expression(u, scope, 0)?;
                self.line(indent, &format!("print({value})"));
            }
        }
        Ok(())
    }

    /// Emits a statement that makes, changes, or prints a list, or a `print` of several values.
    fn list_statement(
        &mut self,
        u: &mut Unstructured,
        scope: &mut Scope,
        indent: usize,
    ) -> Result<()> {
        if scope.lists.is_empty() || u.int_in_range(0..=4)? == 0 {
            let name = self.fresh("list");
            let mut items = vec![];
            for _ in 0..u.int_in_range(2..=4)? {
                items.push(self.expression(u, scope, 0)?);
            }
            self.line(indent, &format!("{name} = [{}]", items.join(", ")));
            if u.arbitrary()? {
                let value = self.expression(u, scope, 0)?;
                self.line(indent, &format!("{name}.append({value})"));
            }
            scope.lists.push(name);
            return Ok(());
        }
        let list = u.choose(&scope.lists)?.clone();
        match u.int_in_range(0..=9)? {
            5 => {
                // a list has at least two elements, so any of these indexes is in range
                let index = u.int_in_range(-2..=2)?;
                let value = self.expression(u, scope, 0)?;
                self.line(indent, &format!("{list}.insert({index}, {value})"));
            }
            6 => {
                let other = u.choose(&scope.lists)?.clone();
                self.line(indent, &format!("{list}.extend({other})"));
            }
            7 => {
                // appending first keeps at least two elements after the pop
                let value = self.expression(u, scope, 0)?;
                self.line(indent, &format!("{list}.append({value})"));
                let target = self.fresh("g");
                if u.arbitrary()? {
                    let index = u.int_in_range(-2..=1)?;
                    self.line(indent, &format!("{target} = {list}.pop({index})"));
                } else {
                    // without an index pop gives an option, which holds a value here
                    let option = self.fresh("g");
                    self.line(indent, &format!("{option} = {list}.pop()"));
                    self.line(indent, &format!("{target} = {option}.unwrap()"));
                }
                scope.variables.push(target);
            }
            8 => {
                let bound = |u: &mut Unstructured| -> Result<String> {
                    Ok(match u.arbitrary()? {
                        true => u.int_in_range(-3..=3)?.to_string(),
                        false => String::new(),
                    })
                };
                let (lower, upper) = (bound(u)?, bound(u)?);
                let step = *u.choose(&["", "1", "2", "3", "-1", "-2"])?;
                self.line(indent, &format!("print({list}[{lower}:{upper}:{step}])"));
            }
            9 => {
                // arithmetic on a list and itself, so the lengths always match
                let name = self.fresh("list");
                let value = self.expression(u, scope, 0)?;
                let op = *u.choose(&["+", "-", "*", "&", "|", "^"])?;
                let sign = *u.choose(&["", "-", "~"])?;
                self.line(
                    indent,
                    &format!("{name} = ({list}) {op} {sign}({value}) * {list}"),
                );
                scope.lists.push(name);
            }
            0 | 4 => {
                let value = self.expression(u, scope, 0)?;
                self.line(indent, &format!("{list}.append({value})"));
            }
            1 => {
                let index = u.int_in_range(-2..=1)?;
                let value = self.expression(u, scope, 0)?;
                let op = *u.choose(&["", "+", "-", "*", "%"])?;
                self.line(indent, &format!("{list}[{index}] {op}= {value}"));
            }
            2 => {
                // half the lists, by name, sort first, which draws nothing more
                if list.ends_with(['0', '2', '4', '6', '8']) {
                    self.line(indent, &format!("{list}.sort()"));
                }
                self.line(indent, &format!("print({list}, {list}.len())"));
            }
            _ => {
                let value = self.expression(u, scope, 0)?;
                let test = self.comparison(u, scope)?;
                self.line(indent, &format!("print(\"{list}\", {value}, {test})"));
            }
        }
        Ok(())
    }

    /// Emits a statement that makes, prints, or loops over a string, such as `word2 = "ab" + word1`,
    /// `print(word1[-1], s3.find("a"))`, or `for ch4 in s3:` and a block.
    fn string_statement(
        &mut self,
        u: &mut Unstructured,
        scope: &mut Scope,
        indent: usize,
        nesting: usize,
    ) -> Result<()> {
        match u.int_in_range(0..=5)? {
            1 if nesting < MAX_NESTING => {
                let text = self.text(u, scope, 0)?;
                let variable = self.fresh("ch");
                self.line(indent, &format!("for {variable} in {text}:"));
                let mut inner = scope.clone();
                inner.strings.push(variable);
                inner.in_loop = true;
                self.block(u, &inner, indent + 1, nesting + 1)?;
            }
            2 if !scope.words.is_empty() => {
                let word = u.choose(&scope.words)?.clone();
                let index = u.int_in_range(-2..=1)?;
                let bound = |u: &mut Unstructured| -> Result<String> {
                    Ok(match u.arbitrary()? {
                        true => u.int_in_range(-4..=4)?.to_string(),
                        false => String::new(),
                    })
                };
                let (lower, upper) = (bound(u)?, bound(u)?);
                let step = *u.choose(&["", "1", "2", "-1", "-2"])?;
                self.line(
                    indent,
                    &format!("print({word}[{index}], {word}[{lower}:{upper}:{step}])"),
                );
            }
            3 => {
                let (a, b) = (self.text(u, scope, 0)?, self.text(u, scope, 0)?);
                let op = *u.choose(&["==", "!=", "<", "<=", ">", ">="])?;
                self.line(
                    indent,
                    &format!(
                        "print({a}, ({a}).len(), {a} {op} {b}, ({a}).find({b}), \
                         ({a}).startswith({b}), ({a}).endswith({b}), ({a}).rfind({b}), \
                         ({a}).count({b}), ({a}).replace({b}, {a}), ({a}).replace({b}, \"-\", 2), \
                         ({a}).lower(), ({a}).upper(), ({a}).splitlines())"
                    ),
                );
            }
            4 => {
                // a list of strings prints each one quoted and escaped
                let (a, b) = (self.text(u, scope, 0)?, self.text(u, scope, 0)?);
                let separator = *u.choose(&["\",\"", "\" \"", "\"\\n\"", "\"ab\""])?;
                self.line(
                    indent,
                    &format!("print([{a}, {b}], ({a}).split({separator}), ({b}).split())"),
                );
            }
            _ => {
                // a word can always take a word, and any string any string
                if u.arbitrary()? {
                    let value = self.word(u, scope, 0)?;
                    let target = match !scope.words.is_empty() && u.arbitrary()? {
                        true => u.choose(&scope.words)?.clone(),
                        false => {
                            let name = self.fresh("word");
                            scope.words.push(name.clone());
                            name
                        }
                    };
                    self.line(indent, &format!("{target} = {value}"));
                } else {
                    let value = self.text(u, scope, 0)?;
                    let target = match !scope.strings.is_empty() && u.arbitrary()? {
                        true => u.choose(&scope.strings)?.clone(),
                        false => {
                            let name = self.fresh("s");
                            scope.strings.push(name.clone());
                            name
                        }
                    };
                    self.line(indent, &format!("{target} = {value}"));
                }
            }
        }
        Ok(())
    }

    /// Generates a string of at least two ASCII bytes, such as `"stone"`, `word3`, or
    /// `str(g1) + "ab"`.
    fn word(&mut self, u: &mut Unstructured, scope: &Scope, nesting: usize) -> Result<String> {
        match u.int_in_range(0..=4)? {
            1 if !scope.words.is_empty() => Ok(u.choose(&scope.words)?.clone()),
            2 if nesting < MAX_NESTING => {
                // only the left side nests, so a chain of `+` stays short
                let a = self.word(u, scope, nesting + 1)?;
                let b = self.word(u, scope, MAX_NESTING)?;
                Ok(format!("{a} + {b}"))
            }
            3 if nesting < MAX_NESTING => {
                let value = self.expression(u, scope, nesting + 1)?;
                Ok(format!("str({value}) + \"ab\""))
            }
            _ => Ok(u
                .choose(&[
                    "\"ab\"",
                    "\"stone\"",
                    "\"a\\tb\"",
                    "\"x,y,,z\"",
                    "\"say \\\"hi\\\"\"",
                    "\"  pad  \"",
                    "\"it's\"",
                    "\"a\\nb\\\\c\"",
                ])?
                .to_string()),
        }
    }

    /// Generates any string, which may be empty or hold characters outside ASCII, such as
    /// `"caf\u{e9}"`, `s2.strip()`, or `word1[1:]`.
    fn text(&mut self, u: &mut Unstructured, scope: &Scope, nesting: usize) -> Result<String> {
        let nested = nesting < MAX_NESTING;
        match u.int_in_range(0..=9)? {
            0 => self.word(u, scope, nesting),
            1 if !scope.strings.is_empty() => Ok(u.choose(&scope.strings)?.clone()),
            2 if nested => {
                // only the left side nests, so a chain of `+` stays short
                let a = self.text(u, scope, nesting + 1)?;
                let b = self.word(u, scope, MAX_NESTING)?;
                Ok(format!("{a} + {b}"))
            }
            3 if nested && !scope.words.is_empty() => {
                let word = u.choose(&scope.words)?;
                let index = u.int_in_range(-2..=1)?;
                Ok(format!("{word}[{index}]"))
            }
            4 if nested && !scope.words.is_empty() => {
                let word = u.choose(&scope.words)?;
                let lower = u.int_in_range(-3..=3)?;
                Ok(format!("{word}[{lower}:]"))
            }
            5 if nested => {
                let inner = self.text(u, scope, nesting + 1)?;
                Ok(format!("({inner}).strip()"))
            }
            6 if nested => {
                let inner = self.text(u, scope, nesting + 1)?;
                let separator = *u.choose(&["\"-\"", "\"\"", "\", \""])?;
                Ok(format!("{separator}.join(({inner}).split())"))
            }
            7 if nested => {
                let value = self.expression(u, scope, nesting + 1)?;
                Ok(format!("str({value})"))
            }
            _ => {
                if let Some(text) = self.read_values(u, scope, &Ty::Str, nesting)? {
                    return Ok(text);
                }
                Ok(u.choose(&[
                    "\"\"",
                    "\"caf\u{e9}\"",
                    "\"na\u{ef}ve \u{20ac}5\"",
                    "\"a\"",
                    "\"\u{e9}\"",
                ])?
                .to_string())
            }
        }
    }

    /// Emits a statement that assigns a float variable or prints floats, such as `g0 = 2.5 * g1`
    /// or `print("s1", g0, g0 < 1e300)`.
    fn float_statement(
        &mut self,
        u: &mut Unstructured,
        scope: &mut Scope,
        indent: usize,
    ) -> Result<()> {
        let value = self.float_expression(u, scope, 0)?;
        if u.arbitrary()? {
            if !scope.floats.is_empty() && u.arbitrary()? {
                let target = u.choose(&scope.floats)?.clone();
                let op = *u.choose(&["", "+", "-", "*", "/"])?;
                self.line(indent, &format!("{target} {op}= {value}"));
            } else {
                let prefix = if scope.in_function { "l" } else { "g" };
                let name = self.fresh(prefix);
                scope.floats.push(name.clone());
                self.line(indent, &format!("{name} = {value}"));
            }
        } else {
            let op = *u.choose(&["==", "!=", "<", "<=", ">", ">="])?;
            let operand = self.float_expression(u, scope, 0)?;
            let label = self.fresh("s");
            if u.ratio(1, 3)? {
                let spec = u.choose(&FLOAT_SPECS)?;
                self.line(indent, &format!("print(\"{label} {{{value}:{spec}}}\")"));
            } else {
                self.line(
                    indent,
                    &format!("print(\"{label}\", {value}, {value} {op} {operand})"),
                );
            }
        }
        Ok(())
    }

    /// Emits a block of one or more statements whose new variables stay inside the block, since
    /// they may be unassigned when the block does not run.
    fn block(
        &mut self,
        u: &mut Unstructured,
        scope: &Scope,
        indent: usize,
        nesting: usize,
    ) -> Result<()> {
        let mut inner = scope.clone();
        for _ in 0..u.int_in_range(1..=MAX_BLOCK_LEN)? {
            self.statement(u, &mut inner, indent, nesting)?;
        }
        Ok(())
    }

    fn if_statement(
        &mut self,
        u: &mut Unstructured,
        scope: &Scope,
        indent: usize,
        nesting: usize,
    ) -> Result<()> {
        let test = self.condition(u, scope)?;
        self.line(indent, &format!("if {test}:"));
        self.block(u, scope, indent + 1, nesting + 1)?;

        for _ in 0..u.int_in_range(0..=2)? {
            let test = self.condition(u, scope)?;
            self.line(indent, &format!("elif {test}:"));
            self.block(u, scope, indent + 1, nesting + 1)?;
        }

        if u.arbitrary()? {
            self.line(indent, "else:");
            self.block(u, scope, indent + 1, nesting + 1)?;
        }
        Ok(())
    }

    /// Emits a loop that runs a fixed number of times, such as
    /// `c0 = 0` then `while c0 < 3:` with `c0 = c0 + 1` as the first statement of its body.
    fn while_statement(
        &mut self,
        u: &mut Unstructured,
        scope: &Scope,
        indent: usize,
        nesting: usize,
    ) -> Result<()> {
        let counter = self.fresh("c");
        let bound = u.int_in_range(0..=5)?;
        self.line(indent, &format!("{counter} = 0"));
        self.line(indent, &format!("while {counter} < {bound}:"));
        // incrementing first means `cont` cannot skip it
        self.line(indent + 1, &format!("{counter} = {counter} + 1"));

        let mut inner = scope.clone();
        inner.counters.push(counter);
        inner.in_loop = true;
        self.block(u, &inner, indent + 1, nesting + 1)
    }

    /// Emits a `for` loop over a small range, or at the top level, over a list whose body never
    /// appends to it.
    fn for_statement(
        &mut self,
        u: &mut Unstructured,
        scope: &Scope,
        indent: usize,
        nesting: usize,
    ) -> Result<()> {
        let variable = self.fresh("c");
        let mut inner = scope.clone();
        if !scope.lists.is_empty() && u.arbitrary()? {
            let list = u.choose(&scope.lists)?.clone();
            self.line(indent, &format!("for {variable} in {list}:"));
            inner.lists.retain(|l| *l != list);
        } else {
            let start = u.int_in_range(-2..=2)?;
            let end = u.int_in_range(0..=5)?;
            self.line(indent, &format!("for {variable} in range({start}, {end}):"));
        }
        // the variable is read-only in the body, like a `while` counter
        inner.counters.push(variable);
        inner.in_loop = true;
        self.block(u, &inner, indent + 1, nesting + 1)
    }

    /// Generates an `if` or `elif` test: comparisons, sometimes joined by `and` or `or`, or a
    /// negation of them, such as `not (a < b or c == 1)`, or a test of a list, such as
    /// `a + 1 not in list0`.
    fn condition(&mut self, u: &mut Unstructured, scope: &Scope) -> Result<String> {
        let mut test = match !scope.values.is_empty() && u.int_in_range(0..=3)? == 3 {
            true => {
                let (a, b) = self.equality(u, scope, 1)?;
                let op = *u.choose(&["==", "!="])?;
                format!("{a} {op} {b}")
            }
            false if !scope.lists.is_empty() && u.int_in_range(0..=5)? == 5 => {
                let value = self.sum(u, scope, 0)?;
                let op = *u.choose(&["in", "not in"])?;
                let list = u.choose(&scope.lists)?;
                format!("{value} {op} {list}")
            }
            false => self.comparison(u, scope)?,
        };
        if u.int_in_range(0..=3)? == 3 {
            let op = if u.arbitrary()? { "and" } else { "or" };
            for _ in 0..u.int_in_range(1..=2)? {
                let operand = self.comparison(u, scope)?;
                test = format!("{test} {op} {operand}");
            }
        }
        // parenthesized, since `not` binds tighter than `and` and `or`
        Ok(if u.arbitrary()? {
            format!("not ({test})")
        } else {
            test
        })
    }

    /// Generates a comparison, possibly chained, such as `a < b <= c`.
    fn comparison(&mut self, u: &mut Unstructured, scope: &Scope) -> Result<String> {
        let mut text = self.sum(u, scope, 0)?;
        for _ in 0..u.int_in_range(1..=2)? {
            let op = *u.choose(&["==", "!=", "<", "<=", ">", ">="])?;
            let operand = self.sum(u, scope, 0)?;
            text = format!("{text} {op} {operand}");
        }
        Ok(text)
    }

    /// Generates an integer-valued expression following the grammar's precedence levels.
    ///
    /// ```text
    /// expression: sum
    /// sum:        term (('+' | '-') term)*
    /// term:       factor (('*' | '/' | '%') factor)*
    /// factor:     '-' factor | '~' factor | '(' factor bitwise ')' | primary ['**' exponent]
    /// ```
    fn expression(
        &mut self,
        u: &mut Unstructured,
        scope: &Scope,
        nesting: usize,
    ) -> Result<String> {
        self.sum(u, scope, nesting)
    }

    fn sum(&mut self, u: &mut Unstructured, scope: &Scope, nesting: usize) -> Result<String> {
        let mut text = self.term(u, scope, nesting)?;
        for _ in 0..u.int_in_range(0..=2)? {
            let op = if u.arbitrary()? { "+" } else { "-" };
            let operand = self.term(u, scope, nesting)?;
            text = format!("{text} {op} {operand}");
        }
        Ok(text)
    }

    fn term(&mut self, u: &mut Unstructured, scope: &Scope, nesting: usize) -> Result<String> {
        let mut text = self.factor(u, scope, nesting)?;
        for _ in 0..u.int_in_range(0..=1)? {
            let op = u.choose(&["*", "/", "%"])?;
            let operand = self.factor(u, scope, nesting)?;
            text = format!("{text} {op} {operand}");
        }
        Ok(text)
    }

    fn factor(&mut self, u: &mut Unstructured, scope: &Scope, nesting: usize) -> Result<String> {
        // one draw, as a plain factor always took, so the rest of a program draws as before. A
        // shift is kept from failing nearly always: `>>` takes a count masked to 0 to 63, and
        // `<<` shifts a value masked to 16 bits by at most 40, but now and then a shift takes
        // any count, which both backends must reject alike.
        let choice = u.int_in_range(0..=31)?;
        if nesting < MAX_NESTING && choice >= 22 {
            let operand = self.factor(u, scope, nesting + 1)?;
            return Ok(match choice {
                28.. => format!("-{operand}"),
                27 => format!("~{operand}"),
                26 => format!("({operand} & {})", self.factor(u, scope, nesting + 1)?),
                25 => format!("({operand} | {})", self.factor(u, scope, nesting + 1)?),
                24 => format!("({operand} ^ {})", self.factor(u, scope, nesting + 1)?),
                23 => format!(
                    "({operand} >> ({} & 63))",
                    self.factor(u, scope, nesting + 1)?
                ),
                _ if u.ratio(1, 8)? => {
                    format!("({operand} << {})", self.factor(u, scope, nesting + 1)?)
                }
                _ => format!("(({operand} & 0xffff) << {})", u.int_in_range(0..=40)?),
            });
        }
        let base = self.primary(u, scope, nesting)?;
        if nesting < MAX_NESTING && u.int_in_range(0..=7)? == 7 {
            let exponent = self.exponent(u, scope, nesting + 1)?;
            return Ok(format!("{base} ** {exponent}"));
        }
        Ok(base)
    }

    /// Generates the int exponent of a `**`, usually a small literal, but sometimes an
    /// expression, which can be huge or negative.
    fn exponent(&mut self, u: &mut Unstructured, scope: &Scope, nesting: usize) -> Result<String> {
        if u.int_in_range(0..=3)? == 3 {
            return self.factor(u, scope, nesting);
        }
        Ok(u.int_in_range(0..=4)?.to_string())
    }

    fn primary(&mut self, u: &mut Unstructured, scope: &Scope, nesting: usize) -> Result<String> {
        let readable = scope.readable();
        match u.int_in_range(0..=8)? {
            8 if nesting < MAX_NESTING => self.int_math(u, scope, nesting + 1),
            6 if !scope.lists.is_empty() => {
                let list = u.choose(&scope.lists)?;
                Ok(format!("{list}[{}]", u.int_in_range(-2..=1)?))
            }
            7 if !scope.lists.is_empty() => Ok(format!("{}.len()", u.choose(&scope.lists)?)),
            4 if nesting < MAX_NESTING => {
                let inner = self.expression(u, scope, nesting + 1)?;
                Ok(format!("({inner})"))
            }
            0 | 1 if !readable.is_empty() => Ok(u.choose(&readable)?.to_string()),
            2 if nesting < MAX_NESTING && !self.functions.is_empty() => {
                self.call(u, scope, nesting + 1)
            }
            3 => {
                // the number's own low bits pick how it is written, drawing nothing more
                let n = u.int_in_range(0..=i64::MAX)?;
                Ok(match n % 4 {
                    0 => format!("{n:#x}"),
                    1 => format!("{n:#b}"),
                    _ => n.to_string(),
                })
            }
            5 if nesting < MAX_NESTING && !scope.floats.is_empty() && u.arbitrary()? => {
                // fails for nan and huge floats, which the differential check skips
                let inner = self.float_expression(u, scope, nesting + 1)?;
                Ok(format!("int({inner}).unwrap()"))
            }
            _ => {
                if let Some(text) = self.read_values(u, scope, &Ty::Int, nesting)? {
                    return Ok(text);
                }
                Ok(u.int_in_range(0..=12)?.to_string())
            }
        }
    }

    /// Generates a float-valued expression, with the same precedence levels as [`expression`]
    /// but no `and` or `or`, since floats are not conditions.
    ///
    /// [`expression`]: Generator::expression
    fn float_expression(
        &mut self,
        u: &mut Unstructured,
        scope: &Scope,
        nesting: usize,
    ) -> Result<String> {
        let mut text = self.float_term(u, scope, nesting)?;
        for _ in 0..u.int_in_range(0..=2)? {
            let op = if u.arbitrary()? { "+" } else { "-" };
            let operand = self.float_term(u, scope, nesting)?;
            text = format!("{text} {op} {operand}");
        }
        Ok(text)
    }

    fn float_term(
        &mut self,
        u: &mut Unstructured,
        scope: &Scope,
        nesting: usize,
    ) -> Result<String> {
        let mut text = self.float_factor(u, scope, nesting)?;
        for _ in 0..u.int_in_range(0..=1)? {
            let op = u.choose(&["*", "/", "%"])?;
            let operand = self.float_factor(u, scope, nesting)?;
            text = format!("{text} {op} {operand}");
        }
        Ok(text)
    }

    fn float_factor(
        &mut self,
        u: &mut Unstructured,
        scope: &Scope,
        nesting: usize,
    ) -> Result<String> {
        if nesting < MAX_NESTING && u.int_in_range(0..=7)? == 7 {
            let operand = self.float_factor(u, scope, nesting + 1)?;
            return Ok(format!("-{operand}"));
        }
        let base = self.float_primary(u, scope, nesting)?;
        if nesting < MAX_NESTING && u.int_in_range(0..=7)? == 7 {
            let exponent = self.exponent(u, scope, nesting + 1)?;
            return Ok(format!("{base} ** {exponent}"));
        }
        Ok(base)
    }

    fn float_primary(
        &mut self,
        u: &mut Unstructured,
        scope: &Scope,
        nesting: usize,
    ) -> Result<String> {
        match u.int_in_range(0..=6)? {
            6 if nesting < MAX_NESTING => self.float_math(u, scope, nesting + 1),
            0 | 1 if !scope.floats.is_empty() => Ok(u.choose(&scope.floats)?.clone()),
            2 if nesting < MAX_NESTING => {
                let inner = self.float_expression(u, scope, nesting + 1)?;
                Ok(format!("({inner})"))
            }
            3 if nesting < MAX_NESTING => {
                let inner = self.sum(u, scope, nesting + 1)?;
                Ok(format!("float({inner})"))
            }
            // values that print in e notation, round awkwardly, or overflow to inf when combined
            4 => Ok(u
                .choose(&[
                    "0.1", "1e16", "1e300", "1e-300", "5e-324", "1e-05", "0.3", "2.5e-7",
                ])?
                .to_string()),
            _ => {
                if let Some(text) = self.read_values(u, scope, &Ty::Float, nesting)? {
                    return Ok(text);
                }
                Ok(format!(
                    "{}.{}",
                    u.int_in_range(0..=99)?,
                    u.int_in_range(0..=99)?
                ))
            }
        }
    }

    /// Generates an int-valued call to the `math` module, such as `math.max(g0, 3, l1)` or
    /// `math.floor(g1)`, or of an ordered value's method, such as `(g0).min(l1)` or
    /// `(l2).clamp(-3, 5)`. Its arguments are primaries, so a call uses little of the input.
    fn int_math(&mut self, u: &mut Unstructured, scope: &Scope, nesting: usize) -> Result<String> {
        let choice = u.int_in_range(0..=4)?;
        if choice == 4 {
            let value = self.primary(u, scope, nesting)?;
            return self.ord_method(u, value, false);
        }
        self.uses_math = true;
        let name = if u.arbitrary()? {
            "math.min"
        } else {
            "math.max"
        };
        match choice {
            0 => Ok(format!("math.abs({})", self.primary(u, scope, nesting)?)),
            1 if !scope.lists.is_empty() => Ok(format!("{name}({})", u.choose(&scope.lists)?)),
            // fails for nan and huge floats, which the differential check skips
            2 => Ok(format!(
                "math.floor({})",
                self.float_primary(u, scope, nesting)?
            )),
            _ => {
                let first = self.primary(u, scope, nesting)?;
                let second = self.primary(u, scope, nesting)?;
                Ok(format!("{name}({first}, {second})"))
            }
        }
    }

    /// Generates a float-valued call to the `math` module, such as `math.sqrt(g1)`, or of an
    /// ordered value's method, such as `(g1).max(0.5)`.
    fn float_math(
        &mut self,
        u: &mut Unstructured,
        scope: &Scope,
        nesting: usize,
    ) -> Result<String> {
        let inner = self.float_primary(u, scope, nesting)?;
        let choice = u.int_in_range(0..=3)?;
        if choice == 3 {
            return self.ord_method(u, inner, true);
        }
        self.uses_math = true;
        match choice {
            // fails for a negative number, which the differential check skips
            0 => Ok(format!("math.sqrt({inner})")),
            1 => {
                // sin, cos, and tan fail on infinities, which the differential check skips too,
                // and asin and acos get an argument in their domain
                self.math_calls += 1;
                Ok(match self.math_calls % 8 {
                    0 => format!("math.abs({inner})"),
                    1 => format!("math.sin({inner})"),
                    2 => format!("math.cos({inner})"),
                    3 => format!("math.atan({inner})"),
                    4 => format!("math.asin(({inner}).clamp(-1.0, 1.0))"),
                    5 => format!("math.acos(({inner}).clamp(-1.0, 1.0))"),
                    6 => format!("math.tan({inner})"),
                    _ => format!("math.atan2({inner}, -0.5)"),
                })
            }
            _ => {
                let name = if u.arbitrary()? {
                    "math.min"
                } else {
                    "math.max"
                };
                let other = self.float_primary(u, scope, nesting)?;
                Ok(format!("{name}({inner}, {other})"))
            }
        }
    }

    /// Generates `(value).min(other)`, `(value).max(other)`, or `(value).clamp(lo, hi)`, the
    /// methods of every ordered value, with literal arguments of the value's type, ints from -20
    /// to 20 or, for a `float` value, tenths such as `-2.5`. The bounds of `clamp` are in order,
    /// so it never fails.
    fn ord_method(&mut self, u: &mut Unstructured, value: String, float: bool) -> Result<String> {
        let write = |n: i64| match float {
            true => format!("{:.1}", n as f64 / 10.0),
            false => n.to_string(),
        };
        let range = if float { -200..=200 } else { -20..=20 };
        let first = u.int_in_range(range.clone())?;
        match u.int_in_range(0..=2)? {
            0 => Ok(format!("({value}).min({})", write(first))),
            1 => Ok(format!("({value}).max({})", write(first))),
            _ => {
                let second = u.int_in_range(range)?;
                let (lo, hi) = (first.min(second), first.max(second));
                Ok(format!("({value}).clamp({}, {})", write(lo), write(hi)))
            }
        }
    }

    /// Sometimes reads a leaf value out of the scope's compound variables, such as `v1.x0`,
    /// `v2.unwrap_or(3)`, or `v0.len()`, using no input when there are none.
    fn read_values(
        &mut self,
        u: &mut Unstructured,
        scope: &Scope,
        ty: &Ty,
        nesting: usize,
    ) -> Result<Option<String>> {
        if nesting >= MAX_NESTING || scope.values.is_empty() || !u.arbitrary()? {
            return Ok(None);
        }
        self.derived(u, scope, ty, nesting + 1)
    }

    /// Generates a call to a function defined earlier, with the right number of arguments.
    fn call(&mut self, u: &mut Unstructured, scope: &Scope, nesting: usize) -> Result<String> {
        let (name, arity) = u.choose(&self.functions)?.clone();
        let mut args = Vec::with_capacity(arity);
        for _ in 0..arity {
            args.push(self.expression(u, scope, nesting)?);
        }
        Ok(format!("{name}({})", args.join(", ")))
    }
}

/// Interprets `source` under [`LIMITS`], returning its output or `None` if it failed.
///
/// For example, `interpret("print(1)\n")` returns `Some("1\n")`, and a program that divides by
/// zero returns `None`.
/// Loads `source` as a whole program, linking any modules it uses and checking it as `stone build`
/// does, then generates, assembles, and links it in memory for every target, returning the first
/// failure.
///
/// For example, `build_every_target("use math\nprint(math.abs(0))\n")` succeeds, while
/// `build_every_target("print(\"a\" + 1)\n")` fails with the checker's error.
pub fn build_every_target(source: &str) -> std::result::Result<(), String> {
    let sources = stone::project::MapSources::default();
    let (_, loaded) = stone::driver::load(Path::new("main.stn"), source, &sources);
    let checked = loaded.map_err(|errors| {
        errors
            .0
            .iter()
            .map(|d| d.render("main.stn", source))
            .collect::<String>()
    })?;
    for target in Target::ALL {
        let text = target
            .generator()
            .assemble(&checked.module)
            .map_err(|e| format!("failed to compile for {target} ({e})"))?;
        stone::codegen::executable(&text, target, "out")
            .map_err(|e| format!("failed to assemble for {target} ({e})"))?;
    }
    Ok(())
}

pub fn interpret(source: &str) -> Option<String> {
    let mut out = Vec::new();
    stone::driver::interpret_with(source, &mut out, LIMITS).ok()?;
    String::from_utf8(out).ok()
}

/// Returns the target to compile for: the one `STONE_FUZZ_TARGET` names, such as `aarch64`, or
/// the host.
fn target() -> Target {
    std::env::var("STONE_FUZZ_TARGET")
        .ok()
        .and_then(|name| name.parse().ok())
        .unwrap_or_else(|| Target::host().unwrap())
}

/// Returns the command that runs the binary `exe` built for `target`: the binary itself on the
/// host, and qemu-user for another Linux processor, which needs nothing else, since Linux
/// programs are static and use no libc.
fn runner(exe: &Path, target: Target) -> Command {
    if Target::host().is_ok_and(|host| (host.arch, host.os) == (target.arch, target.os)) {
        return Command::new(exe);
    }
    let qemu = match target.arch {
        Architecture::X64 => "qemu-x86_64",
        Architecture::Arm64 => "qemu-aarch64",
    };
    let mut command = Command::new(qemu);
    command.arg(exe);
    command
}

/// How many bytes the optimizer's cache that [`run_compiled`] builds through may hold.
const CACHE_CAP: u64 = 16 << 20;

/// Compiles `source` with `stone build`, runs the binary, and returns its stdout.
///
/// Every check an optimizer pass removed on a proof is kept, failing with `compiler bug` if the
/// proof was wrong (see `stone::codegen::ir::opt::Options::verify`). The program is built twice
/// through an optimizer cache of this process's, so the binary runs the functions the cache kept
/// from the first build, and each is compared with the function optimized again.
///
/// For example, `run_compiled("print(1)\n")` returns `Ok("1\n")`. A compile error, crash, hang,
/// or string or list the program never freed is returned as `Err` with a description. Setting
/// `STONE_FUZZ_TARGET=aarch64` on an x86-64 machine (or `x86_64` on an arm64 one) builds for
/// that architecture instead and runs the binary under qemu-user.
pub fn run_compiled(source: &str) -> std::result::Result<String, String> {
    static NEXT: AtomicUsize = AtomicUsize::new(0);
    let dir = std::env::temp_dir().join("stone-fuzz");
    std::fs::create_dir_all(&dir).map_err(|e| e.to_string())?;
    let stem = format!(
        "{}-{}",
        std::process::id(),
        NEXT.fetch_add(1, Ordering::Relaxed)
    );
    let exe: PathBuf = dir.join(&stem);
    let stdout_path = dir.join(format!("{stem}.stdout"));

    let result = (|| {
        let target = target();
        // every check a pass removed on a proof still runs, so a wrong proof fails the program
        let options = stone::codegen::ir::opt::Options { verify: true };
        // the first build fills a cache of this process's, and the second takes every function
        // from it, optimizing each again to compare, and runs the code the cache gave
        let cache_dir = dir.join(format!("{}-cache", std::process::id()));
        for _ in 0..2 {
            let cache = stone::codegen::cache::Cache::open(&cache_dir, CACHE_CAP, true);
            stone::driver::compile_for_cached(source, &exe, target, options, Some(cache))
                .map_err(|e| format!("compile failed: {e}"))?;
        }

        // stdout goes to a file, so a chatty program cannot block on a full pipe
        let stdout = File::create(&stdout_path).map_err(|e| e.to_string())?;
        // empty stdin, like the input `interpret` gives the interpreter
        let mut child = runner(&exe, target)
            .env("STONE_LEAK_CHECK", "1")
            .stdin(Stdio::null())
            .stdout(Stdio::from(stdout))
            .stderr(Stdio::null())
            .spawn()
            .map_err(|e| format!("failed to run binary: {e}"))?;

        let deadline = Instant::now() + RUN_TIMEOUT;
        let status = loop {
            if let Some(status) = child.try_wait().map_err(|e| e.to_string())? {
                break status;
            }
            if Instant::now() > deadline {
                let _ = child.kill();
                let _ = child.wait();
                return Err(format!("binary ran longer than {RUN_TIMEOUT:?}"));
            }
            std::thread::sleep(Duration::from_millis(2));
        };
        if !status.success() {
            return Err(format!("binary exited with {status}"));
        }
        std::fs::read_to_string(&stdout_path).map_err(|e| e.to_string())
    })();

    for path in [exe.clone(), exe.with_extension("s"), stdout_path] {
        let _ = std::fs::remove_file(path);
    }
    result
}

/// Runs `source` through both backends and panics if the compiled program's output differs from
/// the interpreter's.
///
/// Programs the interpreter rejects, such as ones that run out of fuel or divide by zero, are
/// skipped.
pub fn differential(source: &str) {
    let Some(expected) = interpret(source) else {
        return;
    };

    match run_compiled(source) {
        Ok(actual) => assert_eq!(
            actual, expected,
            "compiled output differs from the interpreter for:\n{source}"
        ),
        Err(e) => panic!("{e} for a program the interpreter ran:\n{source}"),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Produces deterministic pseudo-random bytes, so the tests below need no extra crates.
    ///
    /// For example, `bytes(1, 4)` always returns the same four bytes.
    fn bytes(seed: u64, len: usize) -> Vec<u8> {
        // xorshift64
        let mut state = seed.wrapping_mul(0x9E37_79B9_7F4A_7C15) | 1;
        (0..len)
            .map(|_| {
                state ^= state << 13;
                state ^= state >> 7;
                state ^= state << 17;
                state as u8
            })
            .collect()
    }

    /// Returns the errors `stone check` reports about `source`, and the warnings of the lints
    /// the checker itself reports, which the generator's rules keep programs from setting off
    /// (`[x] * n`, a change that is lost, an unreachable `case`).
    ///
    /// The other lints are about style, and random code sets them off as a matter of course:
    /// statements after a `ret`, `p == p`, `x = x`, a map literal giving a key twice, or a
    /// division by a zero worked out from literals, which fails at run time as both backends
    /// must alike. Those programs are still worth running.
    fn problems(source: &str) -> Vec<stone::diagnostic::Diagnostic> {
        use stone::explain::Lint;
        let checked = [
            Lint::ListRepetition.id(),
            Lint::LostChange.id(),
            Lint::UnreachableCase.id(),
        ];
        stone::driver::check(source)
            .into_iter()
            .filter(|d| {
                d.severity != stone::diagnostic::Severity::Warning
                    || d.code().is_none_or(|code| checked.contains(&code))
            })
            .collect()
    }

    #[test]
    fn generated_programs_parse() {
        for seed in 0..2_000 {
            let data = bytes(seed, 512);
            let source = generate(&mut Unstructured::new(&data)).unwrap();
            if let Err(e) = stone::driver::parse(&source) {
                panic!("generated program failed to parse ({e}):\n{source}");
            }
        }
    }

    #[test]
    fn generated_programs_format_stably() {
        for seed in 0..2_000 {
            let data = bytes(seed, 512);
            let source = generate(&mut Unstructured::new(&data)).unwrap();
            let formatted = stone::format::format(&source)
                .unwrap_or_else(|e| panic!("generated program failed to format ({e}):\n{source}"));
            assert_eq!(
                stone::format::format(&formatted).as_ref(),
                Ok(&formatted),
                "formatting again changed:\n{formatted}"
            );
        }
    }

    #[test]
    fn generated_programs_type_check() {
        for seed in 0..2_000 {
            let data = bytes(seed, 512);
            let source = generate(&mut Unstructured::new(&data)).unwrap();
            let diagnostics = problems(&source);
            if let Some(first) = diagnostics.first() {
                panic!("generated program failed to check ({first}):\n{source}");
            }
        }
    }

    #[test]
    fn generated_programs_assemble_for_every_target() {
        // only assembles and links in memory, so it can cover many more programs than run
        for seed in 0..2_000 {
            let data = bytes(seed, 512);
            let source = generate(&mut Unstructured::new(&data)).unwrap();
            if let Err(e) = build_every_target(&source) {
                panic!("a generated program {e}:\n{source}");
            }
        }
    }

    /// The `structured` target once compiled a program without linking it, so `use math` reached
    /// code generation and failed (fuzz/artifacts/structured/crash-0f28244165d2aa3c6817437698463464b8c41fcc).
    #[test]
    fn a_program_using_a_builtin_module_builds_for_every_target() {
        build_every_target("use math\nprint(math.abs(0))\n").unwrap();
    }

    #[test]
    fn generated_programs_agree_across_backends() {
        // builds and runs each program, so keep the count small enough for every test run
        for seed in 0..150 {
            let data = bytes(seed, 512);
            let source = generate(&mut Unstructured::new(&data)).unwrap();
            differential(&source);
        }
    }

    /// Returns whether `source` has an augmented assignment, such as `g0 += 1`, whose target ends
    /// with `end`: `"]"` for an element, as in `list1[0] *= 2`, or `""` for any target.
    fn uses_augmented(source: &str, end: &str) -> bool {
        ["+=", "-=", "*=", "/=", "%=", "&=", "|=", "^="]
            .iter()
            .any(|op| source.contains(&format!("{end} {op} ")))
    }

    #[test]
    fn generated_programs_cover_the_language() {
        let sources: Vec<String> = (0..500)
            .map(|seed| generate(&mut Unstructured::new(&bytes(seed, 512))).unwrap())
            .collect();
        for feature in [
            "for ",
            " in range(",
            ".append(",
            ".len()",
            "[",
            " < ",
            "not (",
            "print(\"",
            "fn ",
            ".",
            "float(",
            "int(",
            " % ",
            " ** ",
            "math.",
            " & ",
            " ^ ",
            " >> (",
        ] {
            let count = sources.iter().filter(|s| s.contains(feature)).count();
            assert!(count >= 25, "only {count} of 500 programs use {feature:?}");
        }
        let count = sources.iter().filter(|s| uses_augmented(s, "")).count();
        assert!(
            count >= 25,
            "only {count} of 500 programs use an augmented assignment"
        );
        for method in [").min(", ").max(", ").clamp("] {
            let count = sources.iter().filter(|s| s.contains(method)).count();
            assert!(count >= 25, "only {count} of 500 programs use {method:?}");
        }
    }

    /// Changing a list, slicing it, and arithmetic on it need a list to exist first, which short
    /// inputs rarely get to, so this looks at longer ones.
    #[test]
    fn generated_programs_change_slice_and_compute_with_lists() {
        let sources: Vec<String> = (0..500)
            .map(|seed| generate(&mut Unstructured::new(&bytes(seed, 4096))).unwrap())
            .collect();
        // a colon only appears in a slice
        for feature in [".pop(", ".insert(", ".extend(", ".sort()", ":", "= (list"] {
            let count = sources.iter().filter(|s| s.contains(feature)).count();
            assert!(count >= 5, "only {count} of 500 programs use {feature:?}");
        }
        let count = sources.iter().filter(|s| uses_augmented(s, "]")).count();
        assert!(count >= 5, "only {count} of 500 programs update an element");
    }

    /// Strings index, slice, compare, and loop like lists, and have methods of their own.
    #[test]
    fn generated_programs_work_with_strings() {
        let sources: Vec<String> = (0..500)
            .map(|seed| generate(&mut Unstructured::new(&bytes(seed, 4096))).unwrap())
            .collect();
        for feature in [
            "for ch",
            ".find(",
            ".startswith(",
            ".endswith(",
            ".rfind(",
            ".count(",
            ".replace(",
            ".lower()",
            ".upper()",
            ".splitlines()",
            ".join(",
            ".split(",
            ".strip()",
            "\\",
            "\u{e9}",
            "str(",
        ] {
            let count = sources.iter().filter(|s| s.contains(feature)).count();
            assert!(count >= 5, "only {count} of 500 programs use {feature:?}");
        }
        // a word, such as word3, is indexed or sliced
        let indexed = |source: &&String| {
            source.split("word").skip(1).any(|rest| {
                let rest = rest.trim_start_matches(|c: char| c.is_ascii_digit());
                rest.starts_with('[')
            })
        };
        let count = sources.iter().filter(indexed).count();
        assert!(count >= 5, "only {count} of 500 programs index a string");
    }

    /// Programs from longer inputs, which declare types and reach compound values more often.
    fn compound_sources(count: u64) -> Vec<String> {
        (0..count)
            .map(|seed| generate(&mut Unstructured::new(&bytes(seed, 4096))).unwrap())
            .collect()
    }

    /// Enums, structs and their methods, maps, options, and `==` on them all appear.
    #[test]
    fn generated_programs_use_compound_types() {
        // rare forms sit near the threshold, so any change to what the generator draws can tip
        // one under it with fewer programs
        let sources = compound_sources(1000);
        for feature in [
            "enum ",
            "struct ",
            "impl ",
            "fn make(",
            "(self",
            "self.",
            "match ",
            "case _",
            "case some(",
            "case none",
            "{",
            "[\"",
            ".get(",
            ".contains(",
            "some(",
            "none",
            ".unwrap_or(",
            "=S",
            "print(\"eq",
            " == E",
            " == S",
            " == some(",
            "fn t",
            ".sort()",
            ".items()",
            "for k",
            "print(\"p",
            "] += ",
            "print(str(",
            "print(\"text",
            // named variant values, literal patterns, and alternatives
            "w0: ",
            "w0=",
            "case 0",
            "case \"",
            "case true",
            " | ",
        ] {
            let count = sources.iter().filter(|s| s.contains(feature)).count();
            assert!(count >= 5, "only {count} of 1000 programs use {feature:?}");
        }
        // a method is called on a value, such as `v3.m1(2)`
        let called = |source: &&String| {
            source.split(".m").skip(1).any(|rest| {
                let rest = rest.trim_start_matches(|c: char| c.is_ascii_digit());
                rest.starts_with('(')
            })
        };
        let count = sources.iter().filter(called).count();
        assert!(count >= 5, "only {count} of 1000 programs call a method");
    }

    /// Generic functions are defined, call each other, and are called at several types.
    #[test]
    fn generated_programs_use_generic_functions() {
        let sources = compound_sources(500);
        for feature in ["[T](p: T, q: list[T])", "-> option[T]", "    l"] {
            let count = sources.iter().filter(|s| s.contains(feature)).count();
            assert!(count >= 5, "only {count} of 500 programs use {feature:?}");
        }
        // a generic function is called outside one, such as `u0(1, [2, 3])`
        let calls = |line: &str| {
            line.match_indices('u').any(|(i, _)| {
                let rest = &line[i + 1..];
                let digits =
                    rest.len() - rest.trim_start_matches(|c: char| c.is_ascii_digit()).len();
                let word_start = i == 0 || !line.as_bytes()[i - 1].is_ascii_alphanumeric();
                word_start && digits > 0 && rest[digits..].starts_with('(')
            })
        };
        let called = |inside: bool| {
            move |source: &&String| {
                source.lines().any(|line| {
                    line.starts_with("    ") == inside && !line.starts_with("fn ") && calls(line)
                })
            }
        };
        let count = sources.iter().filter(called(false)).count();
        assert!(
            count >= 5,
            "only {count} of 500 programs call a generic function"
        );
        let count = sources
            .iter()
            .filter(|s| {
                s.lines()
                    .any(|l| l.starts_with("    ") && l.contains("= u0("))
            })
            .count();
        assert!(
            count >= 5,
            "only {count} of 500 generic functions call another"
        );
    }

    /// Generic structs and enums are made, read, changed through their methods, matched, and
    /// compared, at several types.
    #[test]
    fn generated_programs_use_generic_types() {
        // enough programs that the rarest uses, such as `==` on an `H`, come up several times
        let sources = compound_sources(1000);
        // past the declarations, which every such program starts with
        let uses = |feature: &str| {
            sources
                .iter()
                .filter(|s| {
                    s.split("    Both(T, T)\n")
                        .nth(1)
                        .is_some_and(|rest| rest.contains(feature))
                })
                .count()
        };
        for feature in [
            "G.wrap(", "G(v=", ".add(", ".get()", "H.Just(", "H.Both(", "case H.", ": G[", "H[",
            " == H.",
        ] {
            let count = uses(feature);
            assert!(count >= 5, "only {count} of 1000 programs use {feature:?}");
        }
    }

    #[test]
    fn generated_programs_use_traits() {
        let sources = compound_sources(500);
        // past the declarations, which end with the bounded function
        let end = "    ret [0].map(|z| x.twice() + z)[0] + x.key()\n";
        let uses = |feature: &str| {
            sources
                .iter()
                .filter(|s| {
                    s.split(end)
                        .nth(1)
                        .is_some_and(|rest| rest.contains(feature))
                })
                .count()
        };
        for feature in [".key()", ".twice()", "keyed(", " < ", " >= "] {
            let count = uses(feature);
            assert!(count >= 5, "only {count} of 500 programs use {feature:?}");
        }
    }

    #[test]
    fn generated_programs_use_function_values() {
        let sources = compound_sources(500);
        // past the declarations, which end with the last function value's function
        let end = "    ret f(f(xs))\n";
        let uses = |feature: &str| {
            sources
                .iter()
                .filter(|s| {
                    s.split(end)
                        .nth(1)
                        .is_some_and(|rest| rest.contains(feature))
                })
                .count()
        };
        for feature in [
            "through(plus_one, ",
            "F(f=plus_one).f(",
            "each_grown(grown, ",
            "through(|x| x + ",
        ] {
            let count = uses(feature);
            assert!(count >= 5, "only {count} of 500 programs use {feature:?}");
        }
    }

    #[test]
    fn compound_programs_type_check() {
        for source in compound_sources(1_000) {
            let diagnostics = problems(&source);
            if let Some(first) = diagnostics.first() {
                panic!("generated program failed to check ({first}):\n{source}");
            }
        }
    }

    #[test]
    fn compound_programs_assemble_for_every_target() {
        for source in compound_sources(500) {
            if let Err(e) = build_every_target(&source) {
                panic!("a generated program {e}:\n{source}");
            }
        }
    }

    #[test]
    fn compound_programs_agree_across_backends() {
        // builds and runs each program, so keep the count small enough for every test run
        for source in compound_sources(60) {
            differential(&source);
        }
    }

    /// Longer inputs divide by zero and nest calls past the interpreter's limit more often, so
    /// fewer pass: before compound values, 128 of these 300 did.
    #[test]
    fn compound_programs_are_often_comparable() {
        let comparable = compound_sources(300)
            .iter()
            .filter(|source| interpret(source).is_some())
            .count();
        assert!(
            comparable > 120,
            "only {comparable} of 300 generated programs can be compared"
        );
    }

    #[test]
    fn generated_programs_are_mostly_comparable() {
        let comparable = (0..500)
            .filter(|&seed| {
                let data = bytes(seed, 512);
                let source = generate(&mut Unstructured::new(&data)).unwrap();
                interpret(&source).is_some()
            })
            .count();
        // the differential target skips the rest, so a low count means wasted fuzzing time
        assert!(
            comparable > 250,
            "only {comparable} of 500 generated programs can be compared"
        );
    }
}
