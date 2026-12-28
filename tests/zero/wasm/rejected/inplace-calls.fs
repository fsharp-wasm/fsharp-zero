// expect: `label` is [<InPlace>], but calls `spread`, which allocates
namespace FSharp.Zero

type InPlaceAttribute() =
    inherit System.Attribute()

namespace Demo

open FSharp.Zero

module Program =
    let spread x = [ x; x ]

    [<InPlace>]
    let rec label list =
        match list with
        | [] -> []
        | x :: rest -> (spread x).Head :: label rest

    [<EntryPoint>]
    let main _ =
        printfn "%A" (label [ 1 ])
        0
