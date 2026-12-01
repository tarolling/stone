# Threads

The builtin `thread` module runs functions on several processors at once. `thread.spawn(f)` starts
calling `f`, a function value that takes nothing, on another thread and gives a `thread.task[T]` at
once, where `T` is what `f` returns. `t.join()` waits for the task and gives what it returned, and
`t.is_done()` tells whether it has finished. `thread.map(xs, f)` is `xs.map(f)` spread over every
processor, in runs of consecutive elements.

No two threads ever share a value that can change. Since stone has value semantics, a task
holds copies of what its closure captured, and changes on either side are never seen by the
other. The checker rules out the rest, so a program with tasks has no data races, no locks to
take, and no keyword to write.

```{literalinclude} ../examples/threads.stn
:language: stone
```

prints

```{literalinclude} ../examples/threads.out
:language: text
```

## Spawning and joining

The two `count_primes` tasks run at once, each on its own processor, while the main program
goes on to the `print`, where the first `join` waits for its task. A task joined again gives
its result again. A task that nobody joins is joined right after the last statement that uses
it, so no task outlives the program and its output and errors always come out.

Tasks are cheap. Threads are kept in a pool, one per processor, and reused, and a `join` of a
task that no thread has started yet runs it right there, so a task may spawn tasks of its own
and join them without waiting for a free thread. A task that waits for something other than a
processor, such as `time.sleep`, `os.run`, or a network connection, lets the pool start another
thread meanwhile, so tasks that wait never hold up the rest, and the pool shrinks back once they
are done.

## Output

What a task prints is held until it is joined, and then written, in join order, before `join`
gives its result. That is why `the task's list has 3 numbers` comes after
`main's list has 4 numbers` above: the task may well have run first, but its line waits for
the join. So a program prints the same thing on every run and under both `stone run` and
`stone build`, however its threads are scheduled.

## Errors

A runtime error in a task stops the program at the `join`, after the task's output, with the
task's own calls and then the `spawn` and the `join` that led there:

```text
fail.stn:4:9: error: list index out of range (index 7, length 3)
  |
4 |     ret xs[i]
  |         ^^^^^
fail.stn:6:21: called from here
  |
6 | t = thread.spawn(|| pick([1, 2, 3], 7))
  |                     ^^^^^^^^^^^^^^^^^^
fail.stn:8:7: called from here
  |
8 | print(t.join())
  |       ^^^^^^^^
```

`os.exit` in a task exits the program at its join the same way.

## Globals

A task may read a global only if it is settled: one top-level statement assigns it before any
task starts, and nothing changes it after, like `names` in the example. Otherwise the main
program could change it while the task reads it, which the checker reports where the task is
spawned, even when the read happens deep in the calls it makes:

```text
unsettled.stn:8:18: error[E0051]: this task may read the global 'total' (through 'add'), which may change while it runs
  |
8 | t = thread.spawn(|| add(1))
  |                  ^^^^^^^^^
  |
  = note: a task may read only globals that one top-level statement assigns before any task starts, and that nothing changes after
  = help: pass the value in: a closure such as `|| f(total)` takes a copy
```

Passing the value in, as the help says, gives the task a copy of `total` as it is when the task
starts. Two more rules keep tasks apart: a task cannot capture or return a handle (a socket, a
listener, a window, or another task), since copies of one share the connection or thread behind
it (error E0052), and a task cannot read standard input, which belongs to the main program
(error E0053).

That is the whole tutorial. The {doc}`../reference/syntax` and {doc}`../reference/builtins`
pages cover the details, including every method of a [socket](../reference/builtins.md#send),
of a [canvas and a window](../reference/builtins.md#the-gui-module), and of a
[task](../reference/builtins.md#the-thread-module).
