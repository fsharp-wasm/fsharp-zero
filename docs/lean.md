# Lean features

Dated 2026-12-23. All of them are opt-in: a program that does not ask for them means what it means in F#.

## Terminating functions (implemented)

A type that depends on a value has to compute while the compiler checks it, so what it computes must end. The first step is therefore a proof of termination.

```fsharp
namespace FSharp.Zero

[<System.AttributeUsage(System.AttributeTargets.Method ||| System.AttributeTargets.Property ||| System.AttributeTargets.Field)>]
type TerminatingAttribute() =
    inherit System.Attribute()
```

```fsharp
open FSharp.Zero

[<Terminating>]
let rec ackermann m n =
    match m, n with
    | Z, _ -> S n
    | S m', Z -> ackermann m' (S Z)
    | S m', S n' -> ackermann m' (ackermann m n')
```

The attribute is an ordinary one for any other F# compiler. This compiler rejects the function (errors FS3891, FS3892) unless it can prove that it ends.
The check is the size-change principle (Lee, Jones, Ben-Amram, POPL 2001): through every way a recursion can repeat, one argument gets structurally smaller. That covers mutual recursion,
swapped arguments and lexicographic orders. A value is smaller when a pattern, an immutable field or a `for` over a list took it out of a parameter.

**Proven:** the function, and what it calls in its own file, has no endless recursion and no `while` loop.

**Not proven, or rejected although it ends:**

- calls into other files are trusted;
- values made cyclic with `let rec` are not finite, and the proof does not hold for them;
- counting down an `int` is rejected (from a negative number `n - 1` never reaches 0); a measure over integers is not there yet;
- `for` over a sequence or a stepped range is rejected;
- a local function cannot carry the mark (F# allows no attributes there); it is checked as part of the function around it.

Tests: `tests/zero/run.sh` (16 functions that must be rejected, 13 that must pass; the SDK's compiler accepts the same file).

## Guards: proofs by evaluation (implemented, 2026-12-22)

```fsharp
type GuardAttribute() =          // in the namespace FSharp.Zero, as above
    inherit System.Attribute()

[<Guard>]
let sortsTheSample () = sort [ 3; 1; 2 ] = [ 1; 2; 3 ]

[<Guard>]
let fourPressesComeBack (switch: Switch) =
    switch |> press |> press |> press |> press = switch
```

`fsz build` runs every guard and fails the build if one returns false. For any other F# compiler a guard is a function nothing calls.

- `unit -> bool` states one fact (Lean's `#guard`).
- With parameters of **finite types** a guard is a statement about all their values (Lean's `decide`): every case is tried, and the first that fails is named:
  `guard does not hold: threePressesComeBack (Dimmed true) (counterexample.fs:25)`.
  Finite: `unit`, `bool`, `byte`, `sbyte`, `int16`, `uint16`, `char`, and tuples, records and unions of finite types; at most 1 000 000 cases. `int`, `string`, lists and recursive types have no end of values.
- A guard runs as WebAssembly (Wasmtime or Node) compiled by the same back end as the program, so it cannot mean something else there. It is as good a proof as that back end is correct;
  there is no independent kernel yet.
- Guards need not be `Terminating`; one that does not end keeps the build from ending.

Tests: `tests/zero/wasm/cases/guards.fs` (must build), `tests/zero/wasm/rejected/` (must not).

## Evaluation at compile time (implemented, 2026-12-23)

```fsharp
type ComptimeAttribute() =        // in the namespace FSharp.Zero, as above
    inherit System.Attribute()

[<Comptime>]
let crc = Array.init 256 crcOfByte
```

`fsz build` computes the value and the program holds the code that puts it together from constants. For any other F# compiler it is an ordinary `let`, computed at start.

- The computation runs as WebAssembly, compiled by the same back end. Its effects (printing) happen at build time, not when the program runs; an exception fails the build.
- It may use functions, literals and other `Comptime` values. A module value that is computed when the program runs is rejected by name.
- Values: numbers, `bool`, `char`, `string`, unit, arrays, lists, tuples, records and unions of these. No functions, objects, `Map`, `Set` or `Dictionary`. At most 200 000 scalars.
- The value is copied as a tree: two parts that were the same array are two arrays in the program.
- It need not be `Terminating`; a computation that does not end keeps the build from ending.

Tests: `tests/zero/wasm/cases/comptime.fs`, `tests/zero/wasm/rejected/comptime-*.fs`.

## Next, in this order

1. **Refinement and indexed types**: a vector that knows its length.
2. **Dependent functions** with proofs that are erased. This is not an extension of F#'s inference: a small kernel checks an elaborated core for the dependent fragment, and what it accepts is erased
   to the ordinary typed tree. F# code is inferred as today.
3. **Type classes** by dictionary passing, and a stronger **do-notation**.
