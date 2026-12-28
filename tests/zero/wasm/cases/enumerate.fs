open System.Collections.Generic

/// pairs of neighbours, by hand: the reason to take an enumerator at all
let pairs (source: seq<'a>) =
    [
        use items = source.GetEnumerator()

        if items.MoveNext() then
            let mutable previous = items.Current

            while items.MoveNext() do
                yield previous, items.Current
                previous <- items.Current
    ]

let rec total (items: IEnumerator<int>) acc =
    if items.MoveNext() then total items (acc + items.Current) else acc

let fold3 (f: 'a -> 'b -> 'c -> 'a) (state: 'a) (xs: ('b * 'c) list) =
    let f = OptimizedClosures.FSharpFunc<_, _, _, _>.Adapt(f)
    List.fold (fun acc (b, c) -> f.Invoke(acc, b, c)) state xs

let describe (text: string | null) =
    match text with
    | Null -> "nothing"
    | NonNull t -> t.ToUpper()

[<EntryPoint>]
let main _ =
    printfn "%A" (pairs [ 1; 2; 3; 4 ])
    printfn "%A %A" (pairs [| "a"; "b" |]) (pairs (Set.ofList [ 3; 1; 2 ]))
    printfn "%A" (pairs (Seq.init 0 id))
    printfn "%d" (total ((seq { 1..100 }).GetEnumerator()) 0)
    let add = OptimizedClosures.FSharpFunc<_, _, _>.Adapt(fun (a: int) (b: int) -> a * 10 + b)
    printfn "%d %d" (add.Invoke(4, 2)) (fold3 (fun a b c -> a + b * c) 0 [ 1, 2; 3, 4 ])
    printfn "%s %s" (describe "x") (describe null)
    printfn "%s" (nonNull "kept")
    let missing: string | null = null

    try
        printfn "%s" (nonNull missing)
    with :? System.NullReferenceException as error ->
        printfn "%s" error.Message
    0
