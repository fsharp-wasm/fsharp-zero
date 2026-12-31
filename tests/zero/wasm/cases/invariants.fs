// what a record promises of all its values: proven wherever one is made, known wherever one is met, so that neither an
// access nor a function has to ask again.  `invariant` is an ordinary function: .NET and any test can call the member
namespace FSharp.Zero

module Contracts =
    let requires (condition: bool) =
        if not condition then invalidArg "condition" "a requirement does not hold"

    let invariant (condition: bool) = condition

namespace Demo

open FSharp.Zero.Contracts

/// an index that is inside, by construction
type Cursor =
    { Items: int[]
      At: int }

    member this.Invariant = invariant (0 <= this.At && this.At < this.Items.Length)

type Range =
    { Low: int
      High: int }

    member this.Invariant = invariant (0 <= this.Low && this.Low <= this.High && this.High <= 1000)

module Program =
    let current (c: Cursor) = c.Items[c.At]

    /// the branch is what proves the new cursor
    let next (c: Cursor) =
        if c.At + 1 < c.Items.Length then { c with At = c.At + 1 } else c

    let start (items: int[]) =
        if items.Length > 0 then Some { Items = items; At = 0 } else None

    let length (r: Range) : int =
        r.High - r.Low

    let rec middle (r: Range) =
        requires (r.Low < r.High)
        r.Low + length r / 2

    /// input from outside: checked once, and the type carries it from here
    let parse (low: int) (high: int) =
        if 0 <= low && low <= high && high <= 1000 then Ok { Low = low; High = high } else Error "not a range"

    let rec walk (c: Cursor) (sum: int) =
        let sum = sum + current c
        if c.At = c.Items.Length - 1 then sum else walk (next c) sum

    [<EntryPoint>]
    let main _ =
        match start [| 3; 1; 4; 1; 5 |] with
        | Some c -> printfn "%d %d %b" (current c) (walk c 0) c.Invariant
        | None -> printfn "empty"

        for low, high in [ 2, 9; 9, 2; -1, 5; 7, 7 ] do
            match parse low high with
            | Ok r when r.Low < r.High -> printfn "%d..%d: middle %d of %d" r.Low r.High (middle r) (length r)
            | Ok r -> printfn "%d..%d is empty" r.Low r.High
            | Error why -> printfn "%d %d: %s" low high why

        0
