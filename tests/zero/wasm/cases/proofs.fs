// fsz: --trust-proofs
// native: unchecked sum fill
// native: checked pick
// with `--trust-proofs` what the build proved is not checked again when the program runs; what it did not prove is
namespace FSharp.Zero

module Contracts =
    let requires (condition: bool) =
        if not condition then invalidArg "condition" "a requirement does not hold"

    let ensures (property: 'a -> bool) (result: 'a) =
        if not (property result) then invalidOp "a promise does not hold"
        result

namespace Demo

open FSharp.Zero.Contracts

module Program =
    let sum (items: int[]) =
        let mutable total = 0

        for i in 0 .. items.Length - 1 do
            total <- total + items[i]

        total

    let fill (items: int[]) (i: int) =
        requires (0 <= i && i < items.Length)
        items[i] <- i * i
        items[i] |> ensures (fun value -> value = items[i] || value <> 0 || value = 0)

    /// nothing says that `i` is inside
    let pick (items: int[]) (i: int) = items[i]

    [<EntryPoint>]
    let main _ =
        let items = Array.zeroCreate<int> 10

        for i in 0 .. 9 do
            fill items i |> ignore

        printfn "%d %d" (sum items) (pick items 3)
        0
