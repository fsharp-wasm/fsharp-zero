// expect: cannot prove `0 <= i && i < items.Length`, which `get` requires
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

    let rec search (items: int[]) (wanted: int) (low: int) (high: int) : int =
        requires (0 <= low && low <= high && high <= items.Length)

        if low >= high then
            -1
        else
            let m = (low + high) / 2

            if get items m = wanted then m
            elif get items m < wanted then search items wanted (m + 1) high
            else search items wanted low m

    [<EntryPoint>]
    let main _ = 0
