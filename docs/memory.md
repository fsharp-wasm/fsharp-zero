# Memory management of native programs

2026-12-26. `fsz build --native app.fs -o app` makes a native program that manages its own memory: reference counting that the compiler places, on a heap of our own. No .NET, no Wasm engine, no C source: the program
is LLVM IR, ours included ([runtime.ll](../src/Zero/Native/runtime.ll)), and `clang` compiles and links it. The WebAssembly output is unchanged and keeps the engine's collector.

## The model

- **Every slot owns what it holds** (local, temporary, field, element, global). Reading it for someone else takes a reference; **the last use takes over** the one that is there ([Ownership.fs](../src/Zero/Native/Ownership.fs)).
  A read that only looks into an object (a field, an element, a type test) counts nothing. `x <- f x` gives `x` to `f` (not under a `try`, whose handler could read it).
- **Borrowing, inferred** ([Borrow.fs](../src/Zero/Native/Borrow.fs)): a function that only reads a parameter is lent it, and neither counts it up nor down; so is every local that holds what is read out of it through
  immutable fields (list tails too: the compiler says that they are written only while a list is built). A function takes a parameter over when it gives it on, returns it, builds where it was, is called through a pointer,
  or makes a tail call that would otherwise leave something to drop.
- **Reuse**: a match that takes apart a cell that nothing else holds moves the fields out instead of counting them, and keeps the cell for what it builds next of that size. Code written without mutation then writes in
  place; when the data is shared, it is copied, with the same result. The library's `List.map`, `mapi`, `filter`, `choose`, `rev` and `append` walk their list by recursion and make each cell in the same function,
  so a list that nothing else holds is mapped or filtered in its own cells.
- **A function drops what it still holds** when it returns, calls on in its place, or lets an exception through. What was taken is null and costs nothing.
- **Exceptions** are a flag that is looked at after each call that can raise one (which calls can is derived from the call graph). Leaving on an exception drops the frame like any other way out, so nothing is lost.
- **The heap**: cells in classes of 16 bytes up to 512, cut from 256 KiB chunks, a freed cell handed out again first; larger objects from `malloc`. 8 bytes of header: count and type. Freeing is a loop, so a long list
  does not overflow the stack.
- **Checks** that WebAssembly makes (bounds, casts, division by zero, a float with no integer) stop the program here too.

## Cycles

Counting alone never frees what reaches itself. A collector does, and **only for the types that can** ([Cycles.fs](../src/Zero/Native/Cycles.fs)): a cycle is closed by writing into a value that exists, so a type is a
candidate if it lies on a cycle of the graph of types with an edge that is written (a field something sets, an element of an array). Records without `mutable`, unions, tuples, lists, maps and sets are not: a list's
tail is written only while the list is built.

- **A program without candidates has no collector**: no call, no test, no flag. In one that has some, only the drops of a value whose static type can be a candidate do more than count.
- **Trial deletion** (Bacon and Rajan, synchronous): a candidate whose count goes down but not to zero is noted. A collection takes the counts of everything behind the noted ones away, gives them back to what is
  still held from outside, and frees the rest. It needs no roots, no stack maps and no knowledge of the registers, since a count is who holds a value. It walks candidates only; what else a garbage object holds is
  dropped as usual. The walk has stacks of its own, so a long chain does not overflow.
- **When:** where an object is asked for, once enough are noted, and at the end of the program. Enough is 10 000, or a quarter of the objects the last collection walked and found alive: however large the live graph, a
  noted object costs a bounded walk. Measured 2026-12-31, a ring of 1 000 000 nodes held while 1 000 000 small rings die with an edge into it (7 000 072 objects): **2.53 s** and 105 MB when the number
  depended on the garbage found, **0.26 s** and 131 MB with this rule.
- **The flags are in the word of the count** (colour, noted). The reference reuse asks for a count of exactly 1, so what the collector has noted is never built over.
- **What the trial looks at is decided by what a value is**, not by what a field says: an `obj` or a base class may hold either kind, and what cannot form a cycle is counted as ever.
- **`fsz build --native --explain` says why a program pays**, one way round per group of types that reach each other:

```
cycle collector: watches what can reach itself, one way round each:
  Node.Next -> Option.Some(0) -> Node
  array[] -> Box.Items -> array
  Actor.Handle -> closure.c1 -> Actor
```

- `cases/cycles.fs`: 825 762 objects, rings, back links, a rewired graph, an array, a closure and an `obj` field that reach themselves; **0** left, under valgrind without an error (2026-12-31).

## A guarantee: `[<InPlace>]`

Reuse is an optimisation, and an optimisation can stop happening without anyone noticing. `[<InPlace>]` turns it into something the build checks: **every cell the function builds is paid for by a cell of that size that it takes
apart, on every path, and it calls only what allocates nothing.** Otherwise the build fails, for every target ([InPlace.fs](../src/Zero/Native/InPlace.fs)).

```fsharp
namespace FSharp.Zero

type InPlaceAttribute() =                  // declared by the program, as the other attributes are
    inherit System.Attribute()
```

```fsharp
[<InPlace>]
let rec inc list =
    match list with
    | [] -> []
    | x :: rest -> x + 1 :: inc rest       // one taken apart, one built

[<InPlace>]
let rec twice list =
    match list with
    | [] -> []
    | x :: rest -> x :: x :: twice rest    // error: two built, one paid for
```

- **What it promises:** called with data that nothing else holds, the function allocates nothing. With shared data it copies, with the same result: whether a cell is shared is known only as the program runs.
- **Also refused:** closures, arrays, strings, calls through a value, a cell that the function goes on using after taking it apart, and the mark on anything but a function or member called by name. What a path that raises builds
  is its exception and needs no cell. A marked function is checked whether the program calls it or not.
- It is valid F#: any other compiler ignores the attribute. Koka's `fip` and `fbip` are the closest relatives.
- It says nothing about the stack: `inc` is as deep as its list.

## Proofs instead of checks: `--trust-proofs`

`fsz build --trust-proofs` leaves out what was proven when the program was built:

- natively, the bounds check of an array or string access whose index is [proven](lean.md) inside on every way that leads to it: `for i in 0 .. items.Length - 1 do items[i]`, or after `requires (0 <= i && i < items.Length)`.
  A WebAssembly engine checks its arrays itself, so nothing changes there;
- for every target, `requires` and `ensures` written as calls (in `.fsz` conditions in signatures never run). Their conditions are then not evaluated at all.

It is off by default: if the prover is wrong, a checked program stops, and an unchecked one corrupts its memory. The prover has no independent check yet. Not covered: `s.[i]` on a string through `get_Chars`, casts, division.

## What the build says: `--explain`

`fsz build --native --explain` names every place of the program that makes a cell: where it is in the source, the function, the type and its size, the [rung of the ladder](zero-gc.md#the-ladder) and what keeps it
from a better one. Places in the base library that the program reaches come after its own. `--explain=json` is the same for tools.

```
cases/explain.fs:17:20  bump  List.Cons, 24 bytes  rung 5 in place
    built in the cell of a value taken apart before, when nothing else holds that one; a new cell otherwise
    not freed without a test: whether it is shared is only known as the program runs
cases/explain.fs:33:23  main  Option.Some, 16 bytes  rung 6 counted
    not in place: what is taken apart here has 24 bytes, this has 16
    not on the stack: stored in `Cache.Last`
```

- **The cells are the ones the back end emitted**, and the reasons come from the borrowing and reuse it placed them with. The build is the same with and without: each allocating expression is wrapped in a marker
  that every pass sees through, and the gate compares the LLVM IR of both.
- **"Does not outlive the function"** follows a value through locals, join points and the parameters a callee is only lent. It is not a proof about what a callee does with a value it takes over: that counts as
  leaving.
- **Rung 5 is a promise of the build only under `[<InPlace>]`**: without it, the cell offered may be shared when the program runs, and then the place allocates.
- Cells without a place in the source (equality, printing and other functions the compiler writes) are shown as `(generated)`; constants made once at the start are counted, not listed.

## Verified

`ENGINES=native tests/zero/wasm/run.sh tests/zero/wasm/cases/*` compares each program with .NET and counts what is left at its end; with `FSZ_RC_CHECK=1` every cell comes from `malloc` and the program runs under
valgrind, so that a use after a free fails the case. `FSZ_RC_STATS=1 ./app` prints what a program allocated, freed and left.

2026-12-31: 77 of 79 cases give what .NET gives, natively and under valgrind, without a memory error; each of them that ends normally leaves **0** objects, which the gate now requires. The other two need files.
A case that begins with `// native: reuses` also fails when no cell was reused ([reuse.fs](../tests/zero/wasm/cases/reuse.fs)).
`// native: checked f` and `unchecked g` say whether a function still tests its indices ([proofs.fs](../tests/zero/wasm/cases/proofs.fs)). Of the `[<InPlace>]` promise: a loop through marked functions allocated 1 193 cells
in 10 rounds and 1 193 in 10 000.

Best of three, 4 cores, wall time and largest resident set (Node 22.24, .NET 10 JIT; start-up included). "Counting only" is the same backend without borrowing and reuse:

| | native | native, counting only | Node, WasmGC | .NET 10 |
| --- | --- | --- | --- | --- |
| binary trees, depth 18 | **0.37 s**, 18 MB | 0.54 s | 0.41 s, 86 MB | 0.87 s, 289 MB |
| a list of 1000 mapped 30000 times by recursion | **0.10 s**, 13 MB | 0.23 s | 0.18 s, 59 MB | 0.42 s, 273 MB |
| persistent search tree, 1 million inserts | **0.95 s**, 47 MB | 1.3 s | 1.51 s, 182 MB | 2.10 s, 307 MB |
| a list of 1000 through the library's `List.map` and `filter`, 30000 times | **0.32 s**, 13 MB | 0.54 s | 0.32 s, 76 MB | 0.59 s, 274 MB |
| short-lived lists through `List.map`, `filter`, `fold` | **0.05 s**, 13 MB | 0.08 s | 0.10 s, 60 MB | 0.17 s, 274 MB |

The list mapped by recursion, the tree and the list through the library allocate 10 070, 1 000 067 and 121 068 cells where they allocated 30, 26 and 60 million: the rest is reused. Five small programs, not a benchmark suite.

In the WebAssembly module a function that calls itself in tail position is a loop ([Loops.fs](../src/Zero/Loops.fs)): the engines run it faster than the tail call (the library row in Node: 0.37 s with `return_call`, 0.32 s as a loop).

## Limits

- **A collection stops the program** for as long as it takes to walk what is behind the noted objects. Request latencies are measured for one load without cycles ([zero-gc.md](zero-gc.md)); a collection's
  length is not.
- **The host**: standard input and output, arguments and the environment are there. Files are not: `fsz build --native` names what is missing.
- **One thread**; the counts are not atomic.
- Recursion that is not in tail position is bounded by the native stack.
- **Reuse needs the match and the construction in one function.** The list functions named above are written so; the others (`collect`, `map2`, `partition`, ...) and those of `Seq`, `Map` and `Set` allocate anew.
  A record updated with `{ r with ... }` is not reused either. Records and tuples are objects.
- Recursion that builds behind the call (`x + 1 :: inc rest`) is as deep as the list; in Node and Wasmtime, not natively, ten thousand elements exhaust the stack.

## Next

The target design and the order of the steps: [zero-gc.md](zero-gc.md).

## Where the ideas are from

Perceus (Reinking, Xie, de Moura, Leijen, 2021; Koka) and *Counting Immutable Beans* (Ullrich, de Moura, 2019; Lean 4) for precise counting and reuse; Bacon and Rajan (2001) for trial deletion; Nim's ORC for leaving out
acyclic types; MLKit for inferred regions. None of this is claimed as new; what may be our own is using the prover of the language for steps 3 and 4.
