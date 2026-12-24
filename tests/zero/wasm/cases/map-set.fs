/// `Map` and `Set`: every function and member, their order, equality, printing and what they raise
module MapSetCase

open System
open System.Collections.Generic

let raises (action: unit -> unit) =
    try
        action ()
        printfn "no exception"
    with
    | :? KeyNotFoundException -> printfn "KeyNotFoundException"
    | :? ArgumentException -> printfn "ArgumentException"

/// a spread of keys that is neither ascending nor descending
let scattered n = [ for i in 1..n -> i * 7919 % n ]

type Key = { Group: string; Number: int }

[<EntryPoint>]
let main _ =
    let m = Map [ 3, "c"; 1, "a"; 2, "b"; 1, "z" ]
    printfn "%A" m
    printfn "%d %b %s %b %A %A" m.Count m.IsEmpty m.[1] (m.ContainsKey 4) (m.TryFind 2) (m.Add(4, "d").Remove 1)
    printfn "%A %A" (Seq.toList m.Keys) (Seq.toList m.Values)

    let found, value = m.TryGetValue 3
    printfn "%b %s" found value

    let empty: Map<int, string> = Map.empty
    printfn "%b %d %d %b" (Map.isEmpty empty) (Map.count m) empty.Count (Map.containsKey 2 m)
    printfn "%A" (empty |> Map.add 5 "e" |> Map.add 4 "d" |> Map.remove 9 |> Map.toList)
    printfn "%s %A %A" (Map.find 2 m) (Map.tryFind 9 m) (Map.toArray m)
    printfn "%A" (Map.ofList [ "b", 1; "a", 2 ], Map.ofArray [| 2, 'x' |], Map.ofSeq (seq { yield 1, 1.5 }))

    for KeyValue(k, v) in Map.map (fun k v -> $"{k}{v}") m do
        printf "%d=%s;" k v

    printfn ""
    printfn "%A" (Map.filter (fun k _ -> k > 1) m)
    printfn "%A" (Map.partition (fun k _ -> k % 2 = 1) m)
    printfn "%s %s" (Map.fold (fun s k v -> s + string k + v) "" m) (Map.foldBack (fun k v s -> s + string k + v) m "")
    Map.iter (fun k v -> printf "%d%s " k v) m
    printfn "%b %b" (Map.exists (fun _ v -> v = "b") m) (Map.forall (fun k _ -> k > 1) m)
    printfn "%A %s" (Map.tryPick (fun k v -> if k > 1 then Some v else None) m) (Map.pick (fun k v -> if k > 2 then Some v else None) m)
    printfn "%A %d" (Map.tryFindKey (fun _ v -> v = "b") m) (Map.findKey (fun _ v -> v = "c") m)
    printfn "%A" (Map.change 1 (Option.map (fun v -> v + "!")) m)
    for changed in [ Map.change 2 (fun _ -> None) m; Map.change 7 (fun _ -> Some "g") m; Map.change 7 id m ] do
        printfn "%A" changed
    printfn "%A" (Map.toSeq m |> Seq.map fst |> Seq.toList)

    raises (fun () -> Map.find 9 m |> ignore)
    raises (fun () -> m.[9] |> ignore)
    raises (fun () -> Map.pick (fun _ _ -> None: int option) m |> ignore)
    raises (fun () -> Map.findKey (fun _ _ -> false) m |> ignore)

    let big = scattered 1000 |> List.fold (fun m k -> Map.add k (k * 2) m) Map.empty
    let thinned = scattered 1000 |> List.fold (fun m k -> if k % 3 = 0 then Map.remove k m else m) big
    printfn "%d %d %d %d" big.Count thinned.Count (Map.fold (fun s k v -> s + v - k) 0 thinned) thinned.[998]

    let ordered = List.fold (fun m k -> Map.add k () m) Map.empty [ 1..10000 ]
    printfn "%d %b" ordered.Count (ordered.ContainsKey 10000)

    printfn "%b %b %d" (m = Map [ 1, "z"; 2, "b"; 3, "c" ]) (m < Map.add 0 "" m) (compare m (Map.remove 3 m))
    printfn "%b" (m.GetHashCode() = (Map [ 3, "c"; 2, "b"; 1, "z" ]).GetHashCode())

    let byRecord = Map [ { Group = "b"; Number = 1 }, 1; { Group = "a"; Number = 2 }, 2 ]
    printfn "%A" (Map.toList byRecord)
    printfn "%A" (Map [ "nested", Map [ 1, set [ 2; 3 ] ] ])

    let s = set [ 5; 3; 8; 3; 1 ]
    printfn "%A %d %b %b" s s.Count s.IsEmpty (s.Contains 8)
    printfn "%A %A" (s.Add 2) (s.Remove 5)
    printfn "%A %A %b" (Set.add 9 s) (Set.remove 1 s) (Set.contains 9 s)
    printfn "%d %b %A" (Set.count s) (Set.isEmpty Set.empty<int>) (Set.singleton "x")
    printfn "%A %A %A" (Set.toList s) (Set.toArray s) (Set.toSeq s |> Seq.toList)
    printfn "%A %A %A" (Set.ofList [ 2; 1 ]) (Set.ofArray [| "b"; "a" |]) (Set.ofSeq (seq { 'b'; 'a' }))

    let t = set [ 3; 4; 5 ]
    printfn "%A %A %A" (Set.union s t) (Set.intersect s t) (Set.difference s t)
    printfn "%A %A" (s + t) (s - t)
    printfn "%A" (Set.unionMany [ s; t; set [ 100 ] ])
    printfn "%A %A" (Set.filter (fun x -> x > 2) s) (Set.partition (fun x -> x > 2) s)
    printfn "%A %A" (Set.map (fun x -> x % 3) s) (Set.map string s)
    printfn "%d %d" (Set.fold (fun a x -> a * 10 + x) 0 s) (Set.foldBack (fun x a -> a * 10 + x) s 0)
    Set.iter (printf "%d ") s
    printfn "%b %b" (Set.exists ((=) 3) s) (Set.forall (fun x -> x > 1) s)
    printfn "%b %b %b" (Set.isSubset (set [ 1; 3 ]) s) (Set.isSuperset s t) (s.IsSubsetOf(Set.add 0 s))
    printfn "%d %d" (Set.minElement s) (Set.maxElement s)
    printfn "%b %d" (s = set [ 1; 3; 5; 8 ]) (compare s t)
    printfn "%A" [ for x in s -> x ]

    raises (fun () -> Set.minElement Set.empty<int> |> ignore)
    raises (fun () -> Set.maxElement Set.empty<int> |> ignore)

    let large = scattered 1000 |> List.fold (fun s k -> Set.add k s) Set.empty
    let kept = scattered 1000 |> List.fold (fun s k -> if k % 3 = 0 then Set.remove k s else s) large
    printfn "%d %d %d %d" large.Count kept.Count (Set.minElement kept) (Set.maxElement kept)
    0
