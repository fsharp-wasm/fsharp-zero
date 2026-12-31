# `.fsz`: the language on top of F#

2026-12-26. Built: **`when` on parameters and results**. Everything else here (conditions on types, `Vector<n>`, the restrictions) is a design.

`.fs` is F# and keeps its meaning. `.fsz` is our own language, derived from it. Both can be in one program.

## Principles

1. **One way to say a thing.**
2. **What a function needs and promises is in its signature**, and proven when the program is built.
3. **Nothing fails silently**: no null, no unchecked conversion, every `match` complete.
4. **Written for people and for machines alike**: the signature is the specification, and a diagnostic says what was required and what was known.

## Conditions on types: `when`

```fsharp
let middle (low: int when 0 <= low) (high: int when low < high) : (m: int when low <= m && m < high) =
    low + (high - low) / 2

let get (items: int[]) (i: int when 0 <= i && i < items.Length) = items[i]

let zeros (n: int when n >= 0) : (v: int[] when v.Length = n) = Array.zeroCreate n
```

On a parameter it is `requires`, on a result `ensures`. A condition may name the parameters before it and its own. `fsz` proves it at every call and where the result is made, and then **runs nothing of it**: no check, and a
result with a condition leaves tail calls as they are.

- Works on `let` functions, members and values, with one or several arguments. Elsewhere (a lambda, a constructor, a member called through its slot) the build fails; nothing is ignored.
- A function with a condition is called by name with all its arguments; passing it on as a value fails the build.
- What the prover knows is [linear arithmetic, branches, lengths and fields](lean.md). What it cannot follow it rejects.
- **`.fs` is untouched**: the compiler's token filter produces the two new tokens only in `.fsz` files, and all 862 parser states of F# keep every action they had (compared 2026-12-26). `when 'a : comparison` keeps
  its meaning in both.
- Another build of this repository's compiler (`fsc`) reads `.fsz` too and runs the conditions, with `src/Zero/prelude/31_refinements.fs` added. There a condition on a result does keep a call from being a tail call.

### Designed, not built

On a type a condition would hold wherever a value of it is made:

```fsharp
type Nat = n: int when n >= 0
type Range = { Low: int; High: int } when Low <= High
```

## Data

One declaration of data is meant to give all that follows from it: the type, the check of its condition at the boundary (`string -> Result<Range, Invalid>`), its codec, and its layout in memory. Units of measure stay
as they are in F#. Lengths become part of types (`Vector<n>`).

## Left out

| Not in `.fsz` | Instead | Why |
| --- | --- | --- |
| `null`, `isNull`, `Unchecked.defaultof` | `option` | a value is there or the type says it may not be |
| incomplete `match` (a warning in F#) | an error | |
| `inherit`, abstract classes, `:?`, `:?>` | unions, records, later type classes | what a value can be is closed and known |
| `mutable` fields, `ref`, `byref`, `outref` | new values | [the memory manager](memory.md) updates in place where it can, and immutable data forms no cycle |
| `new`, events, reflection | functions; `actor` and streams from the libraries | .NET's object model has no host here |
| exceptions for expected failures | `Result` | exceptions are for faults of the program |

Where code written without mutation has to write in place, [`[<InPlace>]`](memory.md) says so and the build checks it; it works in `.fs` and `.fsz` alike.

A `mutable` local that does not leave its function stays, and so do arrays. A value that comes from an `.fs` file is checked where it enters: a null or a broken condition stops there.

## Order

1. ~~The front end reads `.fsz` with `when` on parameters and results.~~ done 2026-12-26
2. Conditions on types: ~~records~~ (as F#, [lean.md](lean.md), 2026-12-31), unions, and `when` on the type in `.fsz`.
3. The restrictions, each with a diagnostic that names what to write instead.
4. `Vector<n>`, then type classes.
