// a flexible parameter `#seq<'T>` walked by `for`: the instance has the collection itself
module Demo

let total (items: #seq<int>) =
    let mutable sum = 0

    for i in items do
        sum <- sum * 10 + i

    sum

let inline joined ([<InlineIfLambda>] f: 'a -> string) (items: #seq<'a>) =
    let mutable text = ""

    for i in items do
        text <- text + f i

    text

[<EntryPoint>]
let main _ =
    printfn "%d %d %d" (total [ 1; 2; 3 ]) (total [| 4; 5 |]) (total (seq { 6; 7 }))
    printfn "%d" (total (Set.ofList [ 9; 8 ]))
    printfn "%s %s" (joined string [ 1; 2 ]) (joined string "ab")
    0
