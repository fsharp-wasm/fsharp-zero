module Modules.Program

open Modules.Library

type Speaker(name: string) =
    interface ISpeaker with
        member _.Speak() = Helpers.shout name

let describe colour =
    match colour with
    | Red -> "red"
    | Green -> "green"
    | Blue n -> sprintf "blue %d" n

[<EntryPoint>]
let main _ =
    printfn "%d %s %d" Helpers.limit (Helpers.shout "hi") (Helpers.sum [ 1; 2; 3 ])
    printfn "%d %s %d" (Helpers.identity 1) (Helpers.identity "two") Helpers.calls
    Helpers.calls <- 10
    printfn "%d %d" Helpers.calls (Helpers.reveal ())

    for c in [ Red; Green; Blue 7 ] do
        printf "%s; " (describe c)

    printfn ""
    let ada = { Name = "Ada"; Age = 36 }
    printfn "%A %b" ada (ada = { Name = "Ada"; Age = 36 })
    let counter = Counter 5
    counter.Next() |> ignore
    printfn "%d" (counter.Next())
    printfn "%s" ((Speaker "ada" :> ISpeaker).Speak())

    try
        raise (Refused "no")
    with
    | Refused reason -> printfn "refused: %s" reason

    0
