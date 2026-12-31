# Zero-GC: the memory concept of fsharp-zero

2026-12-31. The target design, from the maintainer's notes on memory management and what has been built and measured since. **What exists is in [memory.md](memory.md)**; everything here that is marked *open* does
not exist yet. None of the single techniques is new ([sources](#sources)); what is meant to be better is that they are one system, that it says what it does, and that a program can require it.

## What "Zero-GC" means

No tracing collector: no heap scan, no roots, no stack maps, no write barriers, no collector thread, no runtime to ship beside the program. Instead:

1. **Every allocation gets the cheapest discipline the compiler can prove**, decided at build time.
2. What it cannot prove, it **counts**.
3. What counting cannot free is walked **only where the types say a cycle can exist**.
4. The build **says** which of these applies where and why, and fails if a program's demand is not met.

F# stays F#: a valid program gets the automatic part unchanged; every demand is opt-in.

## The ladder

Each value sits on the highest rung that can be proven. A rung is never chosen on a guess: if a proof fails, the value moves down and stays correct.

| # | discipline | holds when | cost at run time | demand it with | state |
| --- | --- | --- | --- | --- | --- |
| 0 | **none**: registers, unboxed, no cell | scalars, cases without fields, small immutable records, tuples and options that do not escape into a field | nothing | `[<NoAlloc>]` | cases without fields: done; the rest open |
| 1 | **static**: built by the compiler, never freed | immutable values known at build time (`[<Comptime>]` computes them) | nothing | | open |
| 2 | **stack** | does not outlive its function | frame | `[<NoAlloc>]` | open |
| 3 | **region**: freed at once | does not outlive a scope the compiler can name | a bump, one free | `[<Region>]` | open |
| 4 | **unique**: freed at its last use | exactly one owner, known statically | a free, no test | | open |
| 5 | **in place**: built where another was taken apart | unshared as the program runs | one test | `[<InPlace>]` | done within a function; across calls open |
| 6 | **counted**, one thread | shared, lifetime not known | count up, count down | | done, with inferred borrowing |
| 7 | **counted, atomic** | handed to another thread | atomic operations, only from then on | | open (there are no threads yet) |
| 8 | **cycle candidate** | the type graph has a written edge back | noting, and a walk of candidates | `[<Acyclic>]` refuses it | done; in slices: open |

The attributes are declared by the program, as `[<InPlace>]` is, so the source stays valid F#. `.fsz` may give them shorter words later; it adds no meaning of its own.

## What makes it more than a sum of its parts

- **Explain.** `fsz build --native --explain` prints today why a program has a cycle collector. The target is the same for every allocation site: its rung, and **what stops it from being one higher** ("`Some x`
  escapes into `Cache.Last`"). As text for people and as JSON for tools: a CI job or an AI agent can act on it. A regression from rung 5 to rung 6 becomes a visible diff.
- **Demands.** `[<InPlace>]` shows the pattern: an optimisation becomes a promise the build checks, for every target. `[<NoAlloc>]`, `[<Region>]` and `[<Acyclic>]` follow it.
- **Proven bounds.** The prover that checks [contracts](lean.md) does linear arithmetic over lengths and indices. The same facts can state how much a function allocates (*at most `2 * items.Length + 1` cells*) and have it
  checked, which gives a worst case for embedded and real-time programs. *Open; resource analysis of this kind is known from research (RAML), we know of no general-purpose compiler that offers it.*
- **Proofs remove work.** An index proven by a contract loses its bounds check (done, `--trust-proofs`). The same way: a value proven unshared loses its count, a length proven fixed fits a region or the stack.
- **Bounded pauses by construction.** Counting frees at once, but freeing a large structure and walking cycles take as long as the structure is large. Both get a budget: at most *N* cells per allocation, the rest
  queued. *Open; lazy freeing goes back to Weizenbaum (1963). Pause times are not measured today.*
- **Data layout.** An array of records that is read by field is stored as one array per field; small records travel in registers. *Open.*
- **One discipline, every target.** Native through LLVM today. Through the same LLVM IR later: linear-memory WebAssembly, which brings this memory manager to the browser. WebAssembly GC keeps the engine's collector,
  and rungs 0 to 2 and 5 still take work off it.

## The object and the runtime

- **Header: 8 bytes**, a 32-bit count with its flags and a 32-bit type number. One flag bit is free for "shared between threads", one count value can mark static cells.
- **No reflection, no metadata at run time.** The compiler writes, per program, the functions that say what a type holds and how large it is.
- **The allocator is behind the linker**: allocate, free and trap are the whole interface. Default: our pools. Replaceable by another allocator, a fixed buffer on a device without one, or the allocate-only profile.
- **Profiles**: `counted` (default) and `arena` (*open*): allocate, never free, no counts, for short and bounded runs (a command line tool, one request). It is not a general answer: the `trees` program below would
  need 9.6 GB, which is why rung 3 is about scopes and not only about the whole program.
- **Small core, the platform at the edge.** The base library is F# compiled with the program; the host is a handful of imports (WASI). No C or C++ source of ours, no .NET in the program.

## Where we stand

2026-12-31, 4 cores (Xeon), linux-x64, .NET 10.0.303, Node 22.24.0, Wasmtime 51.0.0, clang 18.1.3; `tests/zero/bench/run.py`, best of 5:

| program | run as | wall | peak memory |
| --- | --- | ---: | ---: |
| `lists`: 100 000 elements mapped, filtered, reversed 300 times | .NET 10 (JIT) | 1.76 s | 286 MB |
| | **fsz native** | **0.42 s** | **14 MB** |
| | fsz WasmGC, Node | 2.89 s | 156 MB |
| | fsz WasmGC, Wasmtime | 5.16 s | 33 MB |
| `trees`: binary trees of depth 21, 301 million cells | .NET 10 (JIT) | 5.54 s | 373 MB |
| | **fsz native** | **3.46 s** | **99 MB** |
| | fsz WasmGC, Node | 4.29 s | 535 MB |
| | fsz WasmGC, Wasmtime | 13.86 s | 273 MB |

Two programs are not a proof. `lists` favours reuse (101 273 cells allocated, 90 million built in place); .NET runs with its default settings and includes its start; the Wasm rows include the start of `fsz run`.

## The goal, and how it is judged

"Beats what there was" is a claim that only measurements can make. The comparison to build: the same programs in **Rust, Go, Koka, Lean 4, OCaml** and .NET AOT, beside the two above and more (a map under churn, a
graph with cycles, strings, an array kernel, a server-like loop with pauses recorded). Targets:

- **Throughput**: within 1.2 × of Rust on allocation-heavy programs; ahead of the tracing runtimes.
- **Memory**: peak within 1.5 × of the live data.
- **Pauses**: no single step frees or walks more than a fixed number of cells.
- **Size and start**: a static binary of a hello world under 100 KB, no runtime to install. Today: 43 KB (39 KB stripped), with `libc` and `libm` linked at run time; static is not measured.
- **Trust**: every gate under valgrind with 0 cells left (required today).

## Order

Each step ends with a measurement or a gate, not with a feature list.

| step | what | done when |
| --- | --- | --- |
| 1 | The benchmark set, with the other languages; regressions fail a gate | table above extended, numbers in the tree |
| 2 | `--explain` for every allocation site, text and JSON | each cell of the two programs has a rung and a reason |
| 3 | Rungs 0 and 1: unboxed records, tuples, options; static values | allocations of the cases fall; same output |
| 4 | Reuse across calls (reuse tokens), `{ r with }`, the other list, `Seq` and `Map` functions | `[<InPlace>]` holds through a call |
| 5 | Escape analysis: stack, then regions; the `arena` profile | `trees` without a free per node |
| 6 | Budgeted freeing, cycle collection in slices | longest pause measured and bounded |
| 7 | Allocation bounds through the prover | a bound that is wrong fails the build |
| 8 | Threads: the shared flag, atomic counts from then on | no atomic operation in a single-threaded program |
| 9 | Data layout | array kernel measured before and after |
| 10 | Linear-memory WebAssembly through LLVM | the native gates run in a Wasm engine |

## What the notes proposed and this concept does differently

| proposal | here | why |
| --- | --- | --- |
| .NET Native AOT with a standalone "ZeroGC" as the path | our LLVM path; the *idea* stays as the `arena` profile | no .NET (the maintainer, 2026-12-22). Also: replacing the collector adds no counts to the code; standalone collectors under Native AOT are [experimental and switched off by default](https://minidump.net/2025-28-01-writing-a-net-gc-in-c-part-1/); `UnmanagedCallersOnly` exports a function and does not redirect allocations |
| `System.Object` with the count, written in F# under `--nostdlib` | our own layout in our own back end | F# compiles against a core library, it is not a language to write one in; FSharp.Core needs a large surface of it. fsz needs no `System.Object` in memory |
| The count in the SyncBlock | the 8-byte header | the slot belongs to locks and hash codes, and there is no .NET object here |
| Linking the runtime of Lean 4 | its algorithms, our code | it is C++ with its own object layout |
| `use`, or a source generator, inserting releases | the compiler places them | a scope is not an owner: aliases and returns break it; F# has no source generators |
| Count on every binding, atomically | moves and borrows, atomic only once shared | most counts cancel out and need not exist |

Taken as proposed, and built: reuse when unshared (Perceus), a destroy function per type instead of reflection, a core apart from the host, traps as the only failure of the runtime, a native entry with the
arguments of the process.

## Sources

Counting with reuse: Reinking, Xie, de Moura, Leijen, *Perceus* (2021); Ullrich, de Moura, *Counting Immutable Beans* (2019). Guaranteed in-place programs: Lorenzen, Leijen, Swierstra, *FP²* (2023). Cycles: Bacon,
Rajan (2001); Nim's ORC. Regions: Tofte, Talpin (1997), MLKit. Lazy freeing: Weizenbaum (1963). Resource bounds: Hofmann, Jost; Hoffmann et al., RAML.
