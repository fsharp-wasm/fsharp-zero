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

## Contracts: refinements of values (implemented, 2026-12-25)

```fsharp
namespace FSharp.Zero

module Contracts =                              // declared by the program, as the attributes are
    let requires (condition: bool) =
        if not condition then invalidArg "condition" "a requirement does not hold"

    let ensures (property: 'a -> bool) (result: 'a) =
        if not (property result) then invalidOp "a promise does not hold"
        result

    let check (condition: bool) =
        if not condition then invalidOp "a check does not hold"
```

```fsharp
open FSharp.Zero.Contracts

let get (items: int[]) (i: int) =
    requires (0 <= i && i < items.Length)       // every caller has to prove this
    items[i]

let middle (low: int) (high: int) =
    requires (0 <= low && low < high)
    low + (high - low) / 2 |> ensures (fun m -> low <= m && m < high)

let zeros (n: int) =                            // a vector that knows its length
    requires (n >= 0)
    Array.zeroCreate<int> n |> ensures (fun made -> made.Length = n)
```

The three are ordinary functions: any F# compiler type-checks them and tests them as the program runs. `fsz build` and `fsz check` in addition **prove** every `requires` at every call and every `ensures`
where it is written, and fail otherwise:

```
contract-off-by-one.fs(29,30): error: cannot prove `0 <= i && i < items.Length`, which `get` requires; what is known allows i = 0, items.Length = 0
```

- **Known** at a point: the conditions of the branches taken to it (`if`, `match` on constants, what a raising branch has ruled out), the definitions of values, the requirements of the function around it, the promises of what was called,
  `check` (which is tested when the program runs and known after it), the index of a `for`, the condition of a `while`, the lengths of arrays, strings and lists (also through `Array.zeroCreate`, `create`, `init`, `map`, `rev`, `sort`, `copy`, `append`, `sub`),
  the immutable fields of records and tuples.
- **Not known:** what can change (a `mutable` value or field, a `ref`, a `byref`) is anything at each read; what a constructor puts into the fields of a class; the elements of an array; what a loop leaves behind.
- **Arithmetic is .NET's.** `+`, `-`, `*` by a constant count as those of the integers only where the result is proven to fit the type. So `(low + high) / 2` is rejected: the sum of two indices can be negative.
  `/` and `%` are followed for a positive constant; products of two unknowns not at all. `int`, `byte`, `char` and the other types up to 32 bits are followed, `int64` only in comparisons.
- **The prover** (`src/Zero/Prover.fs`, linear arithmetic by Fourier–Motzkin elimination) needs no external solver. It can fail to prove what is true; it is meant never to prove what is false. There is no independent check of it.
- **A function with a contract is called by name, with all its arguments.** It cannot be passed on as a value, and a member that is called through its slot (an override, an interface's) can have none: the caller would not know which body runs.
- The tests stay in the program unless it is built with `--trust-proofs` ([memory.md](memory.md)), which also leaves out the bounds checks of native programs where the index is proven. Cost and size of the tests were not measured.

Tests: `tests/zero/wasm/cases/contracts.fs` (proven, and the same output as .NET), `tests/zero/wasm/rejected/contract-*.fs` (off by one, the overflow of a sum, a mutable index, a broken promise, a function passed on, an override).

### A failed proof shows values (2026-12-31)

The message ends with values that everything known allows and the condition does not hold for: the elimination that found no contradiction is run backwards, taking for each variable the value nearest to 0.
It names what the program names (values, their fields and lengths, at most 8). They are what the **prover knows**, not a run of the program: a value the facts do not restrict may never occur, and the answer
is then to say what restricts it (`requires`, a condition, `check`).

### Invariants of records (2026-12-31)

A record can say what all its values satisfy. It stays F#: a property whose body calls `invariant`.

```fsharp
namespace FSharp.Zero

module Contracts =
    let invariant (condition: bool) = condition
...
type Cursor =
    { Items: int[]
      At: int }

    member this.Invariant = invariant (0 <= this.At && this.At < this.Items.Length)
```

- **Every construction proves it**, `{ c with At = c.At + 1 }` included. There is no other way to make a record, so there is no unchecked path through F# code.
- **Every value is assumed to have it**: a parameter, a field, an element, a result. `c.Items[c.At]` needs no test and no `requires`.
- **Only immutable records of the heap**: a `mutable` field or a struct record (whose default is all zeros) could break it, and is rejected.
- Under .NET the property is an ordinary `bool` that nothing reads. Unions and struct records have no invariants yet.

```
cannot prove `0 <= this.At && this.At < this.Items.Length`, which every `Cursor` promises; what is known allows ...
```

Tests: `cases/invariants.fs` (the same output as .NET), `rejected/invariant-construction.fs`, `rejected/invariant-mutable.fs`.

In a `.fsz` file the same is written in the signature, `(i: int when 0 <= i)`, and nothing of it runs: [language.md](language.md).

## Next, in this order

1. **Indexed types**: the length as part of the type (`Vector<n>`), and conditions on unions; `.fsz` syntax for the invariant of a record.
2. **Dependent functions** with proofs that are erased. This is not an extension of F#'s inference: a small kernel checks an elaborated core for the dependent fragment, and what it accepts is erased
   to the ordinary typed tree. F# code is inferred as today.
3. **Type classes** by dictionary passing, and a stronger **do-notation**.
