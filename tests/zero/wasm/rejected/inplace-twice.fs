// expect: `twice` is [<InPlace>], but builds a list cell with no cell of that size to build it in
namespace FSharp.Zero

type InPlaceAttribute() =
    inherit System.Attribute()

namespace Demo

open FSharp.Zero

module Program =
    [<InPlace>]
    let rec twice list =
        match list with
        | [] -> []
        | x :: rest -> x :: x :: twice rest

    [<EntryPoint>]
    let main _ =
        printfn "%A" (twice [ 1 ])
        0
