/// `concat` takes any sequence of lists or arrays, not only a list of them
module Concat

[<EntryPoint>]
let main _ =
    printfn "%A" (Array.concat [ [| 1 |]; [| 2; 3 |] ])
    printfn "%A" (Array.concat [| [| 1 |]; [||]; [| 2 |] |])
    printfn "%A" (Array.concat (Seq.ofList [ [| 'a' |]; [| 'b' |] ]))
    printfn "%A" (Array.concat (set [ [| 2 |]; [| 1 |] ]))
    printfn "%A" (Array.concat (ResizeArray [ [| "x" |]; [| "y" |] ]))
    printfn "%A" (List.concat [ [ 1 ]; [ 2; 3 ] ])
    printfn "%A" (List.concat [| [ 1 ]; []; [ 2 ] |])
    printfn "%A" (List.concat (seq { for i in 1 .. 3 -> [ i; i ] }))
    printfn "%A" (Seq.concat [| [ 1 ]; [ 2 ] |] |> Seq.toList)
    printfn "%A" (Seq.concat [ [| 1 |]; [| 2 |] ] |> Seq.toList)
    printfn "%A" (Seq.concat (Seq.map (fun x -> [ x ]) [ 1; 2 ]) |> Seq.toList)
    printfn "%A" ([ [ 1 ]; [ 2 ] ] |> Seq.concat |> Seq.toList)
    printfn "%A" (Seq.collect (fun x -> [ x; x ]) [ 1; 2 ] |> Seq.toList)
    printfn "%A" ([| 1; 2 |] |> Seq.collect (fun x -> [| x |]) |> Seq.toList)
    printfn "%A" ([ "ab"; "c" ] |> Seq.collect id |> Seq.toList)
    printfn "%A" (Seq.collect (fun x -> set [ x; -x ]) [ 1; 2 ] |> Seq.toArray)
    let twice x = [ x; x ]
    printfn "%A" ([ 3 ] |> Seq.collect twice |> Seq.toList)
    0
