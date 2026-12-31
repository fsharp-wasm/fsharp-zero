// expect: has an invariant, so `Low` cannot be mutable
namespace FSharp.Zero

module Contracts =
    let invariant (condition: bool) = condition

namespace Demo

open FSharp.Zero.Contracts

type Range =
    { mutable Low: int
      High: int }

    member this.Invariant = invariant (this.Low <= this.High)

module Program =
    [<EntryPoint>]
    let main _ = { Low = 1; High = 2 }.Low
