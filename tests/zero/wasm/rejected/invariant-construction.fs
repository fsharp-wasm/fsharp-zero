// expect: cannot prove `0 <= this.At && this.At < this.Items.Length`, which every `Cursor` promises; what is known allows
namespace FSharp.Zero

module Contracts =
    let invariant (condition: bool) = condition

namespace Demo

open FSharp.Zero.Contracts

type Cursor =
    { Items: int[]
      At: int }

    member this.Invariant = invariant (0 <= this.At && this.At < this.Items.Length)

module Program =
    let next (c: Cursor) = { c with At = c.At + 1 }

    [<EntryPoint>]
    let main _ =
        (next { Items = [| 1 |]; At = 0 }).At
