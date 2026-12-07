# Running code on the GPU

`stone build` makes a program that runs its arithmetic on whole lists on the machine's NVIDIA
GPU, with the same results it gives on the processor. Nothing in the program changes, and no
flag asks for it: each piece of arithmetic such as `xs * 2.0 + ys` becomes a kernel.

## What you need

- To run: an NVIDIA GPU from the Maxwell generation (`sm_50`) on, and its driver. Windows
  executables load `nvcuda.dll`; Linux executables load `libcuda.so.1`, including WSL's, through
  the system's glibc, which they start inside themselves the first time they reach the GPU
  (they still need no library to start, and a machine without glibc, such as a musl one,
  computes on the processor). Nothing else needs installing where the program runs.
- To build: nothing. Optionally, NVIDIA's `ptxas`, which compiles the kernels to machine code
  for the common GPUs, so they start without the driver compiling the kernels first. It needs
  no GPU and comes in a Python wheel:

  ```sh
  python3 -m venv ~/.local/share/stone-gpu/venv
  ~/.local/share/stone-gpu/venv/bin/pip install nvidia-cuda-nvcc-cu12
  export STONE_PTXAS=$(echo ~/.local/share/stone-gpu/venv/lib/python3.*/site-packages/nvidia/cuda_nvcc/bin/ptxas)
  ```

  A `ptxas` on `PATH` works too, so `STONE_PTXAS` is only needed when it is elsewhere.

## Building

Take a program that works on a million numbers:

```stone
n = 1000000
xs = []
ys = []
for i in range(n):
    xs.append(float(i))
    ys.append(float(n - i))
zs = xs * 2.0 + ys
print(zs[0], zs[1], zs[n - 1])
total = 0.0
for z in zs:
    total += z
print(total)
```

Build it as any program:

```console
$ stone build saxpy.stn
Compiled build/saxpy
```

The executable carries the kernels for NVIDIA GPUs, whatever machine built it: as PTX for
`sm_50`, which the driver of any newer GPU compiles when the program runs, and, when `ptxas`
runs, as machine code for `sm_75`, `sm_80`, `sm_86`, `sm_89`, `sm_90`, and `sm_120`. So the
same executable runs on any machine, using the GPU where there is one.

`stone build --no-gpu` writes no GPU code. The `STONE_GPU_DEVICES` environment variable names
the GPUs to write code for instead (`STONE_GPU_DEVICES=sm_86,sm_89`), and then the build also
writes each one's kernels beside the executable, as text and, with `ptxas`, as machine code:

```console
$ STONE_GPU_DEVICES=sm_89 stone build saxpy.stn
Compiled build/saxpy
$ ls build
saxpy  saxpy.s  saxpy.sm_89.cubin  saxpy.sm_89.ptx
```

## Running

```console
$ ./build/saxpy
1000000.0 1000001.0 1999999.0
1499999500000.0
```

When the program cannot use a GPU (no driver, no GPU, no code the GPU runs), it computes on
the processor instead and prints the same thing. The `STONE_GPU`
environment variable changes this:

- `STONE_GPU=off` always computes on the processor.
- `STONE_GPU=always` launches every kernel on the GPU, however short its lists.
- `STONE_GPU=require` launches every kernel as `always` does, and stops with an error at the
  arithmetic when no GPU ran it, such as
  `no GPU ran this program's kernels: libcuda.so.1 could not be loaded`. Use it to
  check that the GPU really runs your program:

  ```console
  $ STONE_GPU=require ./build/saxpy
  1000000.0 1000001.0 1999999.0
  1499999500000.0
  ```

On Windows, in PowerShell:

```console
PS> $env:STONE_GPU = "require"; .\build\saxpy.exe
1000000.0 1000001.0 1999999.0
1499999500000.0
```

On Linux, `LD_DEBUG` shows the system's loader loading the driver's library inside the program,
which itself needs none:

```console
$ LD_DEBUG=libs STONE_GPU=require ./build/saxpy 2>&1 | grep 'calling init'
      4242:	calling init: /lib64/ld-linux-x86-64.so.2
      4242:	calling init: /lib/x86_64-linux-gnu/libc.so.6
...
      4242:	calling init: /lib/x86_64-linux-gnu/libcuda.so.1
...
```

A zero divisor in a float division is still reported at the element and position `stone run`
reports, since the processor computes again any arithmetic in which the GPU found one.

## When the GPU computes

A GPU computes arithmetic on lists far faster than a processor, but reaching it costs time: a
launch takes microseconds to start and finish, and a list must cross to the GPU and back. For
one piece of arithmetic such as `xs * 2.0 + ys`, those copies alone take about as long as the
processor takes to compute it, so stone decides where each piece runs:

- `stone build` records, for each kernel, how many bytes an element moves each way and how long
  an element takes on the processor (counting how many its vector instructions compute at a
  time at the target's level) and on the GPU.
- The first time a program reaches a GPU, it measures it: the time a launch that does nothing
  takes, and how fast lists move. A GPU that cannot finish that test in time, or moves lists
  too slowly, counts as one the program cannot use. It keeps what it found in `gpu/measured`
  under stone's home directory (`STONE_HOME`, else `~/.stone`, or `%LOCALAPPDATA%\stone` on
  Windows), for that GPU and driver version.
- Every program reads that file when it starts and works out for each kernel the shortest list
  worth a launch. Before each launch it compares the list's length with it, so a short list
  costs one compare and never a call, and a program whose lists are all short never starts the
  GPU's driver. A program that starts another GPU or driver than the file's measures again and
  rewrites it.
- `STONE_GPU_CACHE_DIR` keeps the file elsewhere, `STONE_GPU_CACHE=off` keeps none (so each run
  measures for itself), and `stone clean --cache` removes it.

Under `STONE_GPU` unset, a kernel whose element is cheaper on the processor than the time it
takes to move it never runs on the GPU, however long its lists. `STONE_GPU=always` and
`STONE_GPU=require` launch every kernel anyway.

## Lists that stay on the GPU

What makes a GPU pay is computing on lists that are already there. stone keeps a list on the
GPU while the code only computes on it:

- through a run of statements of arithmetic on lists, such as `a = xs * 2.0 + ys` then
  `b = a * a`, where `a` never comes back to the processor;
- through every turn of a loop whose body only computes on those lists, such as
  `for _ in range(k): x = x * 0.99 + v`, where `x` and `v` cross once.

Each list comes back once, where the program reads it next, and a list no later statement reads
does not come back at all. Anything else that names one of those lists, such as `print(x[0])`
or `x.append(1.0)`, ends the stretch before it, and so, in top-level code, does any call, since
a function may read a global. The program decides once, when it reaches the stretch, whether
keeping its lists on the GPU is worth it. If the GPU stops computing partway, for a zero divisor
or anything else, the program brings every list back and computes the rest on the processor.

The lists kept on the GPU live in its own memory.

Starting NVIDIA's driver takes a fifth of a second or so, which a program pays once per run,
the first time it launches a kernel; on Linux that includes starting glibc. With a measurement
kept, that only happens for arithmetic on lists long enough to be worth the GPU, and the first
run on a machine, which has no measurement yet, pays it at its first arithmetic on lists.
`STONE_GPU=off` skips it.

To test all of this on a machine without a GPU, build with `STONE_GPU_SIMULATE=1`: the program
then computes each kernel on the processor, as the GPU would, and runs everything around it as
it does with a GPU. Run it with `STONE_GPU=require` to send every kernel there.

## Limits

- Only arithmetic on whole lists of ints or floats (`+`, `-`, `*`, float `/`, and negation)
  runs on the GPU; everything else runs on the processor.

- `stone run` never uses a GPU, and macOS executables carry no GPU code.
- On Linux, only the program's first thread reaches the GPU, and a program that starts tasks
  with the `thread` module computes everything on the processor.
