# Lean features

Dated 2026-12-22. All of them are opt-in: a program that does not ask for them means what it means in F#.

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

## Next, in this order

1. **Evaluation at compile time** of terminating functions (literals computed by functions).
2. **Refinement and indexed types**: a vector that knows its length.
3. **Dependent functions** with proofs that are erased. This is not an extension of F#'s inference: a small kernel checks an elaborated core for the dependent fragment, and what it accepts is erased
   to the ordinary typed tree. F# code is inferred as today.
4. **Type classes** by dictionary passing, and a stronger **do-notation**.
