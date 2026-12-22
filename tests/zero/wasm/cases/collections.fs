module Collections

type Inventory =
    { Name: string
      Stock: Map<string, int>
      Tags: Set<string> }

let add item count stock =
    Map.change item (fun old -> Some(count + defaultArg old 0)) stock

[<EntryPoint>]
let main _ =
    let stock = Map.empty |> add "apple" 3 |> add "pear" 1 |> add "apple" 2
    printfn "%A %d %b %b" stock stock.Count (stock.ContainsKey "pear") (Map.containsKey "kiwi" stock)
    printfn "%A %A %d" (Map.tryFind "apple" stock) (stock.TryFind "kiwi") stock.["apple"]

    for KeyValue(k, v) in stock do
        printf "%s=%d " k v

    for kv in stock do
        printf "%s:%d " kv.Key kv.Value

    printfn ""

    let big = Map.ofList [ for i in 1 .. 200 -> (i * 37) % 201, i ]
    printfn "%d %A" big.Count (big |> Map.toList |> List.truncate 5)
    let odd = big |> Map.filter (fun k _ -> k % 2 = 1)
    let without = List.fold (fun m k -> Map.remove k m) big [ 1 .. 100 ]
    printfn "%d %d %d" (Map.count odd) without.Count (Map.fold (fun s _ v -> s + v) 0 without)
    printfn "%A" (without |> Map.map (fun k v -> k + v) |> Seq.truncate 3 |> Seq.toList)

    let same = Map [ "pear", 1; "apple", 5 ]
    printfn "%b %b %d" (stock = same) (stock = Map.add "fig" 1 same) (compare stock same)

    try
        Map.find "kiwi" stock |> ignore
    with :? System.Collections.Generic.KeyNotFoundException ->
        printfn "no kiwi"

    let letters = set [ 'm'; 'i'; 's'; 's'; 'i'; 's'; 's'; 'i'; 'p'; 'p'; 'i' ]
    let others = Set.ofSeq "simple"
    printfn "%A %d %b" letters letters.Count (letters.Contains 's')
    printfn "%A" (Set.union letters others)
    printfn "%A" (Set.intersect letters others)
    printfn "%A" (letters - others)
    printfn "%A %b" (Set.map System.Char.ToUpper others) (Set.isSubset (set [ 'p' ]) letters)
    printfn "%b %c %c" (letters = set "ipsm") (Set.minElement others) (Set.maxElement others)

    for c in letters do
        printf "%c" c

    printfn ""
    let words = [ "b"; "a"; "c"; "a"; "b" ]
    printfn "%A %d" (Set.toList (Set.ofList words)) (words |> Set.ofList |> Seq.length)

    let byParity = [ 1 .. 10 ] |> List.fold (fun m x -> add (if x % 2 = 0 then "even" else "odd") x m) Map.empty

    let inventory =
        { Name = "shop"
          Stock = byParity
          Tags = set [ "fresh"; "local" ] }

    printfn "%A" inventory
    printfn "%b" (inventory = { inventory with Tags = Set.add "fresh" inventory.Tags })
    printfn "%A" (Map.partition (fun _ v -> v > 26) byParity)
    printfn "%A %A" (Map.empty<int, string>) (Set.empty<int>)
    0
