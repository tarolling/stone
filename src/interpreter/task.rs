//! The interpreter's tasks, which the builtin `thread` module starts through `thread_sys`.
//!
//! A task runs on a worker thread of the run's [`Pool`], in an interpreter of the worker's own,
//! which defines the whole program once and then calls one task's function after another,
//! without running any top-level statement. The interpreter's values share their parts through
//! `Rc`, which cannot cross to another thread, so what a task takes (its closure's copies and the
//! globals it may read) and what it gives back are packed into a [`Packed`] value, an arena of
//! plain parts that keeps the sharing among them, and unpacked on the other side.
//!
//! What a task prints is kept as [`Chunk`]s, in order, and written when the task is joined,
//! where an error the task stopped with is raised too. A task that is dropped before anything
//! joins it goes on a list of tasks to join, which the interpreter joins after the statement
//! that dropped it, as compiled code joins one where it releases it.

use super::{
    EnumValue, EvalResult, Exit, FunctionRef, Interpreter, Limits, MapKey, MapValue, StructValue,
    TraitValue, Value,
};
use crate::ast::Mod;
use crate::checker::{Calls, FunctionValue, Type};
use crate::diagnostic::Diagnostic;
use crate::stdlib::random::Rng;
use std::cell::RefCell;
use std::collections::{HashMap, VecDeque};
use std::io::Write;
use std::rc::Rc;
use std::sync::mpsc::{Receiver, Sender, TryRecvError};
use std::sync::{Arc, Condvar, Mutex, MutexGuard};

/// What every task's interpreter needs: the whole program and what its check resolved, and the
/// pool of threads that runs its tasks, shared by every task of a run.
pub(super) struct Program {
    pub module: Mod,
    pub calls: Calls,
    pub pool: Pool,
}

/// The worker threads that run a run's tasks, one per processor. A spawn queues its task and
/// wakes a parked worker for it, or starts a new one while fewer than one per processor are busy;
/// a worker that finishes a task takes the next queued one, or parks, or ends if more than one
/// per processor are busy. A worker waiting to join a task, or for the system
/// ([`Pool::wait_while`]), is not busy, so the tasks it waits for always get a thread.
pub(super) struct Pool {
    state: Mutex<PoolState>,
    work: Condvar,
    limit: usize,
}

impl Default for Pool {
    fn default() -> Self {
        Pool {
            state: Mutex::default(),
            work: Condvar::new(),
            limit: std::thread::available_parallelism().map_or(1, |n| n.get()),
        }
    }
}

/// The tasks no worker has taken, how many workers there are, how many are parked or waiting
/// to join a task, and whether the run has ended.
#[derive(Default)]
struct PoolState {
    queue: VecDeque<Job>,
    workers: usize,
    idle: usize,
    waiting: usize,
    closed: bool,
}

/// A task for a worker: how it starts, and where its end goes.
struct Job {
    start: Start,
    done: Sender<Finished>,
}

impl Pool {
    fn lock(&self) -> MutexGuard<'_, PoolState> {
        self.state
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
    }

    /// Queues `job` for a worker of `program`'s pool.
    fn submit(program: &Arc<Program>, job: Job) -> Result<(), String> {
        let mut state = program.pool.lock();
        state.queue.push_back(job);
        Pool::dispatch(program, state)
    }

    /// Finds a worker for the queued tasks: a parked one for each, else a new one while fewer
    /// than one per processor are busy.
    fn dispatch(
        program: &Arc<Program>,
        mut state: MutexGuard<'_, PoolState>,
    ) -> Result<(), String> {
        if state.queue.is_empty() || state.closed {
            return Ok(());
        }
        if state.queue.len() <= state.idle {
            program.pool.work.notify_one();
            return Ok(());
        }
        if state.workers - state.idle - state.waiting >= program.pool.limit {
            return Ok(());
        }
        state.workers += 1;
        drop(state);
        let program = program.clone();
        let started = std::thread::Builder::new()
            .stack_size(Limits::STACK_SIZE)
            .spawn(move || work(program.clone()));
        started
            .map(|_| ())
            .map_err(|e| format!("could not start a thread: {e}"))
    }

    /// Runs `wait`, which waits for something other than a processor, on a worker of
    /// `program`'s pool, which stops counting as busy meanwhile: another worker may start for
    /// the queued tasks, so a task that waits for another task, or for what one does, never
    /// waits for a thread that it holds itself. If the system cannot start another thread, the
    /// tasks wait for a busy one as before.
    pub(super) fn wait_while<T>(program: &Arc<Program>, wait: impl FnOnce() -> T) -> T {
        let mut state = program.pool.lock();
        state.waiting += 1;
        let _ = Pool::dispatch(program, state);
        let done = wait();
        program.pool.lock().waiting -= 1;
        done
    }

    /// Waits for a queued task and takes it, or returns `None` once the run has ended, or when
    /// nothing is queued and more workers are busy or parked than there are processors, as when
    /// tasks that waited go on, so that the pool shrinks back to a worker per processor.
    fn take(&self) -> Option<Job> {
        let mut state = self.lock();
        loop {
            if state.closed {
                state.workers -= 1;
                return None;
            }
            if let Some(job) = state.queue.pop_front() {
                return Some(job);
            }
            // a worker leaves only with nothing queued, so a task it was woken for still runs
            if state.workers - state.waiting > self.limit {
                state.workers -= 1;
                return None;
            }
            state.idle += 1;
            state = self
                .work
                .wait(state)
                .unwrap_or_else(|poisoned| poisoned.into_inner());
            state.idle -= 1;
        }
    }
}

/// Ends a run's pool when the interpreter that started the run is dropped: parked workers end,
/// and busy ones end after their task.
pub(super) struct PoolGuard(pub Arc<Program>);

impl Drop for PoolGuard {
    fn drop(&mut self) {
        let mut state = self.0.pool.lock();
        state.closed = true;
        state.queue.clear();
        self.0.pool.work.notify_all();
    }
}

/// The tasks dropped before anything joined them, in the order they were dropped, which the
/// interpreter joins after the statement that dropped them.
pub(super) type Pending = Rc<RefCell<Vec<Waiting>>>;

/// A task, which `Value::Task` holds and copies share.
pub struct Task {
    state: RefCell<State>,
    pending: Pending,
}

/// Where a task is: not joined yet, or joined, with a copy of what its function returned.
enum State {
    Waiting(Waiting),
    Joined(Value),
}

/// A task not joined yet: running, or seen to have finished.
pub(super) enum Waiting {
    Running(Receiver<Finished>),
    Finished(Finished),
}

impl Waiting {
    /// Waits for the task to finish. A worker of `pool` that has to wait stops counting as busy
    /// meanwhile, so another worker may start.
    fn finish(self, pool: Option<&Arc<Program>>) -> EvalResult<Finished> {
        let receiver = match self {
            Waiting::Finished(finished) => return Ok(finished),
            Waiting::Running(receiver) => receiver,
        };
        const STOPPED: &str = "a task's thread stopped";
        let program = match (receiver.try_recv(), pool) {
            (Ok(finished), _) => return Ok(finished),
            (Err(TryRecvError::Disconnected), _) => return Err(STOPPED.into()),
            (Err(TryRecvError::Empty), None) => {
                return Ok(receiver.recv().map_err(|_| STOPPED)?);
            }
            (Err(TryRecvError::Empty), Some(program)) => program,
        };
        let finished = Pool::wait_while(program, || receiver.recv().map_err(|_| STOPPED));
        Ok(finished?)
    }
}

impl std::fmt::Debug for Task {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("task")
    }
}

impl Drop for Task {
    /// Leaves a task nothing joined on the list of tasks to join, so its output and its error
    /// are not lost.
    fn drop(&mut self) {
        let state = std::mem::replace(self.state.get_mut(), State::Joined(Value::Unit));
        if let State::Waiting(waiting) = state {
            self.pending.borrow_mut().push(waiting);
        }
    }
}

/// A piece of what a task printed: to stdout (1) or stderr (2), and the bytes.
pub(super) type Chunk = (u8, Vec<u8>);

/// How a task's thread ended: what it printed, and what its function returned or the error it
/// stopped with.
pub(super) struct Finished {
    output: Vec<Chunk>,
    outcome: Outcome,
}

/// What a task's function returned, or why it stopped.
enum Outcome {
    Value(Packed),
    /// A runtime error at a position in the program.
    Located(Diagnostic),
    /// Any other error, by its message, such as running out of fuel.
    Error(String),
    /// `os.exit` with its status.
    Exit(u8),
}

/// A writer that keeps what it is given as chunks of one stream, for a task's `print` (`fd` 1)
/// and `eprint` (2).
struct Chunks {
    fd: u8,
    sink: Rc<RefCell<Vec<Chunk>>>,
}

impl Write for Chunks {
    fn write(&mut self, bytes: &[u8]) -> std::io::Result<usize> {
        let mut sink = self.sink.borrow_mut();
        match sink.last_mut() {
            Some((fd, text)) if *fd == self.fd => text.extend_from_slice(bytes),
            _ => sink.push((self.fd, bytes.to_vec())),
        }
        Ok(bytes.len())
    }

    fn flush(&mut self) -> std::io::Result<()> {
        Ok(())
    }
}

/// Values packed so they can cross to another thread: parts in an arena, each holding the
/// positions of the parts it holds, which come before it, so a part two values share is packed
/// once and unpacked once.
pub(super) struct Packed {
    parts: Vec<Part>,
    roots: Vec<usize>,
}

/// One part of a [`Packed`] value, as [`Value`] has them, with the positions of its parts.
enum Part {
    Int(i64),
    Float(f64),
    Bool(bool),
    Str(String),
    Bytes(Vec<u8>),
    Unit,
    List(Vec<usize>),
    Tuple(Vec<usize>),
    Enum {
        name: String,
        tag: usize,
        fields: Vec<usize>,
        names: Option<Vec<String>>,
    },
    Struct {
        linked: String,
        fields: Vec<usize>,
    },
    Map(Vec<(Key, usize)>),
    Function {
        value: Arc<FunctionValue>,
        types: Option<HashMap<String, Type>>,
        captures: Vec<usize>,
    },
    Trait {
        value: usize,
        ty: Type,
    },
}

/// A map key packed as a [`Part`] holds it.
enum Key {
    Int(i64),
    Str(String),
    Bool(bool),
}

/// Returns the address of what a value shares, which tells whether two values share it.
fn shared(value: &Value) -> Option<*const ()> {
    Some(match value {
        Value::Str(s) => Rc::as_ptr(s).cast(),
        Value::Bytes(b) => Rc::as_ptr(b).cast(),
        Value::List(items) => Rc::as_ptr(items).cast(),
        Value::Tuple(fields) => Rc::as_ptr(fields).cast(),
        Value::Enum(value) => Rc::as_ptr(value).cast(),
        Value::Struct(value) => Rc::as_ptr(value).cast(),
        Value::Map(map) => Rc::as_ptr(map).cast(),
        Value::Trait(value) => Rc::as_ptr(value).cast(),
        _ => return None,
    })
}

/// Returns the values a value holds, which are packed before it.
fn parts_of(value: &Value) -> Vec<&Value> {
    match value {
        Value::List(items) => items.iter().collect(),
        Value::Tuple(fields) => fields.iter().collect(),
        Value::Enum(value) => value.fields.iter().collect(),
        Value::Struct(value) => value.fields.iter().collect(),
        Value::Map(map) => map.iter().map(|(_, value)| value).collect(),
        Value::Function(function) => function.captures.iter().collect(),
        Value::Trait(held) => vec![&held.value],
        _ => vec![],
    }
}

impl Packed {
    /// Packs `values`, failing for a handle, which no task may take or give.
    ///
    /// It walks the values with a stack of its own rather than recursion, so a list nested a
    /// million deep packs as well as a flat one.
    fn new(values: &[Value]) -> Result<Packed, String> {
        enum Step<'a> {
            Visit(&'a Value),
            Pack(&'a Value),
        }
        let mut parts = Vec::new();
        let mut seen: HashMap<*const (), usize> = HashMap::new();
        let mut roots = Vec::with_capacity(values.len());
        for root in values {
            let mut steps = vec![Step::Visit(root)];
            let mut done: Vec<usize> = Vec::new();
            while let Some(step) = steps.pop() {
                match step {
                    Step::Visit(value) => {
                        if let Some(&part) = shared(value).and_then(|key| seen.get(&key)) {
                            done.push(part);
                            continue;
                        }
                        steps.push(Step::Pack(value));
                        steps.extend(parts_of(value).into_iter().rev().map(Step::Visit));
                    }
                    Step::Pack(value) => {
                        let held = done.split_off(done.len() - parts_of(value).len());
                        let part = match value {
                            Value::Int(i) => Part::Int(*i),
                            Value::Float(x) => Part::Float(*x),
                            Value::Bool(b) => Part::Bool(*b),
                            Value::Str(s) => Part::Str(s.to_string()),
                            Value::Bytes(b) => Part::Bytes(b.to_vec()),
                            Value::Unit => Part::Unit,
                            Value::List(_) => Part::List(held),
                            Value::Tuple(_) => Part::Tuple(held),
                            Value::Enum(value) => Part::Enum {
                                name: value.name.to_string(),
                                tag: value.tag,
                                fields: held,
                                names: value.names.as_ref().map(|names| names.to_vec()),
                            },
                            Value::Struct(value) => Part::Struct {
                                linked: value.def.linked.to_string(),
                                fields: held,
                            },
                            Value::Map(map) => Part::Map(
                                map.iter()
                                    .map(|(key, _)| match key {
                                        MapKey::Int(i) => Key::Int(*i),
                                        MapKey::Str(s) => Key::Str(s.to_string()),
                                        MapKey::Bool(b) => Key::Bool(*b),
                                    })
                                    .zip(held)
                                    .collect(),
                            ),
                            Value::Function(function) => Part::Function {
                                value: function.value.clone(),
                                types: function.types.as_ref().map(|types| (**types).clone()),
                                captures: held,
                            },
                            Value::Trait(value) => Part::Trait {
                                value: held[0],
                                ty: value.ty.clone(),
                            },
                            Value::Socket(_)
                            | Value::Listener(_)
                            | Value::Window(_)
                            | Value::Task(_) => {
                                return Err("a task cannot take or give a handle".to_string());
                            }
                        };
                        parts.push(part);
                        let part = parts.len() - 1;
                        if let Some(key) = shared(value) {
                            seen.insert(key, part);
                        }
                        done.push(part);
                    }
                }
            }
            roots.push(done.pop().unwrap_or_default());
        }
        Ok(Packed { parts, roots })
    }
}

/// Turns how a task's function ended into its [`Outcome`].
fn outcome(result: EvalResult<Value>) -> Outcome {
    let error = match result {
        Ok(value) => {
            return match Packed::new(std::slice::from_ref(&value)) {
                Ok(packed) => Outcome::Value(packed),
                Err(message) => Outcome::Error(message),
            };
        }
        Err(error) => error,
    };
    let error = match error.downcast::<Exit>() {
        Ok(exit) => return Outcome::Exit(exit.0),
        Err(error) => error,
    };
    match error.downcast::<Diagnostic>() {
        Ok(diagnostic) => Outcome::Located(*diagnostic),
        Err(error) => Outcome::Error(error.to_string()),
    }
}

/// What a task starts with.
struct Start {
    function: String,
    types: Option<HashMap<String, Type>>,
    /// The closure's copies, then the values of `globals`.
    values: Packed,
    captures: usize,
    globals: Vec<String>,
    seed: Option<i64>,
    limits: Limits,
}

/// What a worker thread of `program`'s pool runs: queued tasks, one after another, in an
/// interpreter of its own that it keeps from one task to the next, unless one stops with an
/// error, which may leave it anywhere.
fn work(program: Arc<Program>) {
    let sink = Rc::new(RefCell::new(Vec::new()));
    let mut kept: Option<Interpreter<'static>> = None;
    while let Some(job) = program.pool.take() {
        let interpreter = kept.get_or_insert_with(|| {
            let out = Chunks {
                fd: 1,
                sink: sink.clone(),
            };
            let errors = Chunks {
                fd: 2,
                sink: sink.clone(),
            };
            let mut interpreter = Interpreter::with_output(out, job.start.limits)
                .with_errors(errors)
                .with_calls(program.calls.clone());
            interpreter.program = Some(program.clone());
            interpreter.in_pool = true;
            interpreter.define_module(&program.module);
            interpreter
        });
        let outcome = interpreter.run_task(job.start);
        if !matches!(outcome, Outcome::Value(_)) {
            kept = None;
        }
        let output = std::mem::take(&mut *sink.borrow_mut());
        // a joiner that has gone, as the run has ended, needs nothing
        let _ = job.done.send(Finished { output, outcome });
    }
}

impl Interpreter<'_> {
    /// Calls a task's function as a fresh interpreter would, and returns how it ended.
    fn run_task(&mut self, start: Start) -> Outcome {
        self.limits = start.limits;
        self.fuel_used = 0;
        self.depth = 0;
        self.calls = 0;
        self.frames.clear();
        self.globals.iter_mut().for_each(|global| *global = None);
        let mut values = self.unpack(start.values);
        let globals = values.split_off(start.captures);
        for (name, value) in start.globals.iter().zip(globals) {
            let id = self.global_id(name);
            self.globals[id] = Some(value);
        }
        self.rng = start.seed.map(Rng::seeded);
        self.next_types = start.types.map(Rc::new);
        let result = self
            .invoke(&start.function, values, false)
            .and_then(|(value, _)| {
                // the tasks the task dropped as it returned
                self.join_pending()?;
                Ok(value)
            });
        let flushed = self.out.flush().and_then(|()| self.errors.flush());
        match flushed {
            Ok(()) => outcome(result),
            Err(error) => Outcome::Error(error.to_string()),
        }
    }

    /// Returns the program whose pool this interpreter is a worker of, if it is one.
    pub(super) fn pool_program(&self) -> Option<&Arc<Program>> {
        self.program.as_ref().filter(|_| self.in_pool)
    }

    /// Unpacks `packed` into values of this interpreter, its roots in order.
    fn unpack(&mut self, packed: Packed) -> Vec<Value> {
        let mut values: Vec<Value> = Vec::with_capacity(packed.parts.len());
        for part in packed.parts {
            let held = |positions: &[usize]| -> Vec<Value> {
                positions.iter().map(|&i| values[i].clone()).collect()
            };
            let value = match part {
                Part::Int(i) => Value::Int(i),
                Part::Float(x) => Value::Float(x),
                Part::Bool(b) => Value::Bool(b),
                Part::Str(s) => Value::Str(Rc::new(s)),
                Part::Bytes(b) => Value::Bytes(b.into()),
                Part::Unit => Value::Unit,
                Part::List(items) => Value::List(Rc::new(held(&items))),
                Part::Tuple(fields) => Value::Tuple(held(&fields).into()),
                Part::Enum {
                    name,
                    tag,
                    fields,
                    names,
                } => Value::Enum(Rc::new(EnumValue {
                    name: name.into(),
                    tag,
                    fields: held(&fields),
                    names: names.map(Into::into),
                })),
                Part::Struct { linked, fields } => {
                    let fields = held(&fields);
                    match self.struct_ids.get(&linked) {
                        Some(&id) => Value::Struct(Rc::new(StructValue {
                            def: self.structs[id].clone(),
                            fields,
                        })),
                        // every struct a value can have is defined in every interpreter
                        None => Value::Unit,
                    }
                }
                Part::Map(entries) => {
                    let mut map = MapValue::default();
                    for (key, value) in entries {
                        let key = match key {
                            Key::Int(i) => MapKey::Int(i),
                            Key::Str(s) => MapKey::Str(Rc::new(s)),
                            Key::Bool(b) => MapKey::Bool(b),
                        };
                        map.insert(key, values[value].clone());
                    }
                    Value::Map(Rc::new(map))
                }
                Part::Function {
                    value,
                    types,
                    captures,
                } => {
                    let captures = held(&captures);
                    Value::Function(FunctionRef {
                        id: self.function_id(&value.function),
                        value,
                        types: types.map(Rc::new),
                        captures: captures.into(),
                    })
                }
                Part::Trait { value, ty } => Value::Trait(Rc::new(TraitValue {
                    value: values[value].clone(),
                    ty,
                })),
            };
            values.push(value);
        }
        packed.roots.iter().map(|&i| values[i].clone()).collect()
    }

    /// Starts calling the function value `f` on a thread of its own, with copies of the globals
    /// it may read, and returns its task.
    ///
    /// If this interpreter's random generator has started, the task's starts from one number it
    /// draws, so a program that seeds it draws the same numbers in every task each run.
    pub(super) fn spawn_task(&mut self, f: &Value) -> EvalResult<Value> {
        let Value::Function(function) = f else {
            return Err("only a function can run as a task".into());
        };
        let Some(program) = self.program.clone() else {
            return Err("this program cannot start tasks".into());
        };
        let mut values = function.captures.to_vec();
        let captures = values.len();
        let mut globals = Vec::new();
        if let Some(reads) = self.global_reads.get(&function.value.function) {
            let mut reads: Vec<&String> = reads.iter().collect();
            reads.sort();
            for name in reads {
                let value = self
                    .global_names
                    .get(name)
                    .and_then(|id| self.globals.get(id))
                    .and_then(Option::as_ref);
                if let Some(value) = value {
                    globals.push(name.clone());
                    values.push(value.clone());
                }
            }
        }
        let start = Start {
            function: function.value.function.clone(),
            types: function.types.as_ref().map(|types| (**types).clone()),
            values: Packed::new(&values)?,
            captures,
            globals,
            seed: self.rng.as_mut().map(|rng| rng.next_u64() as i64),
            limits: self.limits,
        };
        let (done, receiver) = std::sync::mpsc::channel();
        Pool::submit(&program, Job { start, done })?;
        Ok(Value::Task(Rc::new(Task {
            state: RefCell::new(State::Waiting(Waiting::Running(receiver))),
            pending: self.pending.clone(),
        })))
    }

    /// Waits for `task` and returns a copy of what its function returned. The first join
    /// writes what the task printed and raises the error it stopped with, if any.
    pub(super) fn join_task(&mut self, task: &Task) -> EvalResult<Value> {
        let state = std::mem::replace(&mut *task.state.borrow_mut(), State::Joined(Value::Unit));
        let value = match state {
            State::Joined(value) => value,
            State::Waiting(waiting) => {
                let finished = waiting.finish(self.pool_program())?;
                match self.finish(finished)? {
                    Some(packed) => self.unpack(packed).pop().unwrap_or(Value::Unit),
                    None => Value::Unit,
                }
            }
        };
        *task.state.borrow_mut() = State::Joined(value.clone());
        Ok(value)
    }

    /// Returns whether `task` has finished, without waiting for it.
    pub(super) fn task_done(task: &Task) -> bool {
        let mut state = task.state.borrow_mut();
        let State::Waiting(Waiting::Running(receiver)) = &*state else {
            return true;
        };
        match receiver.try_recv() {
            Ok(finished) => {
                *state = State::Waiting(Waiting::Finished(finished));
                true
            }
            Err(TryRecvError::Empty) => false,
            Err(TryRecvError::Disconnected) => true,
        }
    }

    /// Writes what a finished task printed and returns what its function returned, or the
    /// error it stopped with.
    fn finish(&mut self, finished: Finished) -> EvalResult<Option<Packed>> {
        for (fd, bytes) in &finished.output {
            if *fd == 1 {
                self.out.write_all(bytes)?;
            } else {
                // what was printed before shows first, as `eprint` keeps it
                self.out.flush()?;
                self.errors.write_all(bytes)?;
            }
        }
        match finished.outcome {
            Outcome::Value(packed) => Ok(Some(packed)),
            Outcome::Located(diagnostic) => Err(Box::new(diagnostic)),
            Outcome::Error(message) => Err(message.into()),
            Outcome::Exit(status) => Err(Box::new(Exit(status))),
        }
    }

    /// Joins every task dropped before anything joined it, in the order they were dropped,
    /// writing what each printed and raising the first error one stopped with.
    pub(super) fn join_pending(&mut self) -> EvalResult<()> {
        loop {
            let waiting = {
                let mut pending = self.pending.borrow_mut();
                if pending.is_empty() {
                    return Ok(());
                }
                pending.remove(0)
            };
            let finished = waiting.finish(self.pool_program())?;
            self.finish(finished)?;
        }
    }
}
