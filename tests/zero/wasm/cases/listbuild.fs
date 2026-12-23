// lists built front to back: the order of the calls, shared tails, lists that are not touched afterwards
[<EntryPoint>]
let main _ =
    let trace name x =
        printf "%s%d " name x
        x

    printfn "| %A" (List.init 4 (trace "i"))
    printfn "| %A" (List.map (trace "m") [ 1; 2; 3 ])
    printfn "| %A" (List.mapi (fun i x -> trace "n" (i * x)) [ 4; 5 ])
    printfn "| %A" (List.filter (fun x -> (trace "f" x) % 2 = 0) [ 1..6 ])
    printfn "| %A" (List.choose (fun x -> if x > 2 then Some(trace "c" x) else None) [ 1..5 ])
    printfn "| %A" (List.collect (fun x -> [ trace "k" x; x * 10 ]) [ 1; 2; 3 ])
    printfn "%A %A %A" (List.map id ([]: int list)) (List.filter (fun _ -> false) [ 1 ]) (List.init 0 id)

    let first = [ 1; 2 ]
    let second = [ 3; 4 ]
    let both = first @ second
    printfn "%A %A %A %A %A" first second both ([] @ second) (first @ [])
    printfn "%b %d" (System.Object.ReferenceEquals(List.skip 2 both, second)) (List.length both)
    let more = both @ [ 5 ] @ List.map (fun x -> x + 1) both
    printfn "%A %A" both more
    printfn "%A" (List.concat [ first; []; second; first ])
    printfn "%d %d" (List.sum (List.map id [ 1..1000000 ])) (List.length (List.filter (fun x -> x % 3 = 0) [ 1..1000000 ]))
    0
