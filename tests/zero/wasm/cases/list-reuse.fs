// native: explains cycle collector: none
// native: reuses
// the library's list functions build into the cells of a list nothing else holds; a shared one stays what it was
let show list = String.concat "," (List.map string list)

let fail n x = if x = n then failwith ("at " + string x) else x

[<EntryPoint>]
let main _ =
    let mutable own = [ 1 .. 8 ]

    for _ in 1 .. 3 do
        own <-
            own
            |> List.map (fun x -> x + 1)
            |> List.filter (fun x -> x % 5 <> 0)
            |> List.mapi (fun i x -> i + x)
            |> List.choose (fun x -> if x > 0 then Some(x + 1) else None)
            |> List.rev

    printfn "%s" (show own)

    let shared = [ "a"; "b"; "c" ]
    let upper = List.map (fun (s: string) -> s + s) shared
    let both = List.append shared upper
    printfn "%s | %s | %s | %s" (show shared) (show upper) (show both) (show (List.rev shared))
    printfn "%s | %s" (show (List.filter (fun s -> s <> "b") shared)) (show shared)
    printfn "%s" (show (List.append [ 1; 2 ] (List.append [ 3 ] [ 4; 5 ])))

    try
        printfn "%s" (show (List.map (fail 3) [ 1 .. 5 ]))
    with e ->
        printfn "%s" e.Message

    let mutable kept = [ 1 .. 5 ]

    try
        kept <- List.map (fail 4) kept
    with e ->
        printfn "%s, still %s" e.Message (show kept)

    try
        printfn "%s" (show (List.filter (fun x -> fail 2 x > 0) (List.map id own)))
    with e ->
        printfn "%s" e.Message

    printfn "%A %A" (List.map2 (+) [ 1; 2 ] [ 3; 4 ]) (List.partition (fun x -> x > 2) [ 1 .. 4 ])
    0
