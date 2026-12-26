# Memory management of native programs

2026-12-26. `fsz build --native app.fs -o app` makes a native program that manages its own memory: reference counting that the compiler places, on a heap of our own. No .NET, no Wasm engine, no C source: the program
is LLVM IR, ours included ([runtime.ll](../src/Zero/Native/runtime.ll)), and `clang` compiles and links it. The WebAssembly output is unchanged and keeps the engine's collector.

## The model

- **Every slot owns what it holds** (local, temporary, field, element, global). Reading it for someone else takes a reference; **the last use takes over** the one that is there ([Ownership.fs](../src/Zero/Native/Ownership.fs)).
  A read that only looks into an object (a field, an element, a type test) counts nothing.
- **A function drops what it still holds** when it returns, calls on in its place, or lets an exception through. What was taken is null and costs nothing.
- **Exceptions** are a flag that is looked at after each call that can raise one (which calls can is derived from the call graph). Leaving on an exception drops the frame like any other way out, so nothing is lost.
- **The heap**: cells in classes of 16 bytes up to 512, cut from 256 KiB chunks, a freed cell handed out again first; larger objects from `malloc`. 8 bytes of header: count and type. Freeing is a loop, so a long list
  does not overflow the stack.
- **Checks** that WebAssembly makes (bounds, casts, division by zero, a float with no integer) stop the program here too.

## Verified

`ENGINES=native tests/zero/wasm/run.sh tests/zero/wasm/cases/*` compares each program with .NET and counts what is left at its end; with `FSZ_RC_CHECK=1` every cell comes from `malloc` and the program runs under
valgrind, so that a use after a free fails the case. `FSZ_RC_STATS=1 ./app` prints what a program allocated, freed and left.

2026-12-26: 50 of 52 cases give what .NET gives, natively and under valgrind, without a memory error; each of them that ends normally leaves **0** objects. The other two need files.
The first run found one real cycle: `Lazy` kept its factory after computing its value (.NET releases it); fixed in the base library, for every target.

Best of three, 4 cores, wall time and largest resident set (Wasmtime 51, Node 22.24, .NET 10 JIT; start-up included):

| | native, own memory manager | Wasmtime, precompiled | Node, WasmGC | .NET 10 |
| --- | --- | --- | --- | --- |
| binary trees, depth 18 | 0.53 s, 18 MB | 1.07 s, 80 MB | 0.40 s, 86 MB | 0.87 s, 289 MB |
| short-lived lists, 8 million cells | 0.08 s, 13 MB | 0.29 s, 16 MB | 0.07 s, 60 MB | 0.17 s, 274 MB |

Two small programs, not a benchmark suite. Nothing of the list below is done yet.

## Limits

- **Cycles are not collected.** A mutable record, array or closure that reaches itself is never freed. A program without such a structure frees everything.
- **The host**: standard input and output, arguments and the environment are there. Files are not: `fsz build --native` names what is missing.
- **One thread**; the counts are not atomic.
- Recursion that is not in tail position is bounded by the native stack.
- Every reference passed on is counted as owned: no borrowed parameters, no reuse in place, records and tuples are objects.

## Next, in the order of what is expected to pay

1. **Borrowed parameters, inferred**: a function that only reads an argument neither counts it up nor down.
2. **Reuse**: a match that frees a cell and builds one of the same size writes into it when it was the only holder, so that pure code updates in place.
3. **Proofs instead of counts and checks**: where a value is known to be unshared, no counting; an index proven by a [contract](lean.md) needs no bounds check.
4. **Regions, inferred**: what does not outlive a call goes on the stack or into an arena that is freed at once.
5. **Cycles, by type**: only types that can be part of one (through something mutable) are candidates of a trial deletion; the others never pay. In [`.fsz`](language.md) immutable data cannot form one.
6. **Threads**: counts stay plain until a value is shared between threads.
7. **Layout of data**: arrays of records as columns where the program reads by field.

## Where the ideas are from

Perceus (Reinking, Xie, de Moura, Leijen, 2021; Koka) and *Counting Immutable Beans* (Ullrich, de Moura, 2019; Lean 4) for precise counting and reuse; Bacon and Rajan (2001) for trial deletion; Nim's ORC for leaving out
acyclic types; MLKit for inferred regions. None of this is claimed as new; what may be our own is using the prover of the language for steps 3 and 4.
