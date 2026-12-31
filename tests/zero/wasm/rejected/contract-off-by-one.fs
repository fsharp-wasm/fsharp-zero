// expect: cannot prove `0 <= i && i < items.Length`, which `get` requires; what is known allows i = 0, items.Length = 0
namespace FSharp.Zero

module Contracts =
    let requires (condition: bool) =
        if not condition then invalidArg "condition" "a requirement does not hold"

    let ensures (property: 'a -> bool) (result: 'a) =
        if not (property result) then invalidOp "a promise does not hold"
        result

    let check (condition: bool) =
        if not condition then invalidOp "a check does not hold"

namespace Demo

open FSharp.Zero.Contracts

module Program =
    let get (items: int[]) (i: int) =
        requires (0 <= i && i < items.Length)
        items[i]

    // one past the end
    let sum (items: int[]) =
        let mutable total = 0

        for i in 0 .. items.Length do
            total <- total + get items i

        total

    [<EntryPoint>]
    let main _ = 0
