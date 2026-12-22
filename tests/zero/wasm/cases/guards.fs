// guards run while fsz builds; for any other F# compiler they are functions nothing calls
namespace FSharp.Zero

type GuardAttribute() =
    inherit System.Attribute()

type TerminatingAttribute() =
    inherit System.Attribute()

namespace Demo

open FSharp.Zero

module Program =
    [<Terminating>]
    let rec insert x sorted =
        match sorted with
        | head :: tail when head < x -> head :: insert x tail
        | _ -> x :: sorted

    [<Terminating>]
    let rec sort list =
        match list with
        | [] -> []
        | head :: tail -> insert head (sort tail)

    let rec isSorted list =
        match list with
        | first :: (second :: _ as rest) -> first <= second && isSorted rest
        | _ -> true

    let private sample length = List.init length (fun i -> i * 31 % 17)

    [<Guard>]
    let sortsTheSample () = sort [ 3; 1; 2 ] = [ 1; 2; 3 ]

    [<Guard>]
    let sortsEveryLengthUpTo50 () =
        [ 0 .. 50 ]
        |> List.forall (fun n ->
            let sorted = sort (sample n)
            isSorted sorted && sorted.Length = n)

    [<EntryPoint>]
    let main _ =
        printfn "%A" (sort (sample 12))
        0
