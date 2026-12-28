// expect: `bump` is [<InPlace>], but builds a list cell
namespace FSharp.Zero

type InPlaceAttribute() =
    inherit System.Attribute()

namespace Demo

open FSharp.Zero

module Program =
    [<InPlace>]
    let rec bump list =
        match list with
        | [] -> []
        | x :: rest -> if x = 0 then list else (x + 1) :: bump rest

    [<EntryPoint>]
    let main _ =
        printfn "%A" (bump [ 1 ])
        0
