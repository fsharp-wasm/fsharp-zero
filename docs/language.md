# `.fsz`: the language on top of F#

2026-12-26. **A design.** Built so far: the meaning of `when` as [contracts](lean.md) written with `requires` and `ensures`, and their prover. The syntax and the restrictions below are not implemented.

`.fs` is F# and keeps its meaning. `.fsz` is our own language, derived from it. Both can be in one program.

## Principles

1. **One way to say a thing.**
2. **What a function needs and promises is in its signature**, and proven when the program is built.
3. **Nothing fails silently**: no null, no unchecked conversion, every `match` complete.
4. **Written for people and for machines alike**: the signature is the specification, and a diagnostic says what was required and what was known.

## Conditions on types: `when`

```fsharp
type Nat = n: int when n >= 0
type Range = { Low: int; High: int } when Low <= High

let middle (low: Nat) (high: int when high > low) : (m: int when low <= m && m < high) =
    low + (high - low) / 2

let get (items: int[]) (i: Nat when i < items.Length) = items[i]

let zeros (n: Nat) : (v: int[] when v.Length = n) = Array.zeroCreate n
```

On a parameter it is `requires`, on a result `ensures`; on a type it holds wherever a value of it is made. These forms are syntax errors in F# today (checked with our fork's compiler), so no F# program changes its meaning.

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

A `mutable` local that does not leave its function stays, and so do arrays. A value that comes from an `.fs` file is checked where it enters: a null or a broken condition stops there.

## Order

1. The front end reads `.fsz` with `when` on parameters and results.
2. Conditions on records and unions.
3. The restrictions, each with a diagnostic that names what to write instead.
4. `Vector<n>`, then type classes.
