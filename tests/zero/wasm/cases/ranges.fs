// ranges into collections, sorting and number text, at their edges
open System

[<EntryPoint>]
let main _ =
    printfn "%A" [ 1..5 ]
    printfn "%A %A" [ 5..1 ] [| 3..3 |]
    printfn "%A" [ 10 .. -3 .. 1 ]
    printfn "%A" [| 0..4..11 |]
    printfn "%A" [ Int32.MaxValue - 2 .. Int32.MaxValue ]
    printfn "%A" [ Int32.MinValue .. Int32.MinValue + 2 ]
    printfn "%A" [ Int32.MaxValue - 5 .. 3 .. Int32.MaxValue ]
    printfn "%A" (List.ofSeq (seq { 1..3 }), Seq.toArray [ 2..4 ])
    printfn "%d %d" ([ 1..100000 ] |> List.sum) ([| 1..100000 |] |> Array.length)

    try
        printfn "%A" [ 1..0..2 ]
    with :? ArgumentException ->
        printfn "a step of zero"

    let pairs = [ for i in 0..20 -> (i * 7) % 5, i ]
    printfn "%A" (List.sortBy fst pairs)
    printfn "%A" (Array.sortBy fst (Array.ofList pairs))
    printfn "%A %A" (List.sort ([]: int list)) (Array.sort [| 1 |])
    printfn "%A" (Array.sortDescending [| 3; 1; 2; 9; 0; 5; 4 |])
    printfn "%b" (List.sort [ for i in 0..1000 -> (i * 7919) % 1009 ] |> List.pairwise |> List.forall (fun (a, b) -> a <= b))

    let numbers = [| 5; 1; 4 |]
    let sorted = Array.sort numbers
    printfn "%A %A" numbers sorted
    Array.sortInPlace numbers
    printfn "%A" numbers

    printfn "%A" (Array.filter (fun x -> x % 2 = 0) [| 1..10 |], Array.choose (fun x -> if x > 3 then Some(x * x) else None) [| 1..6 |])
    printfn "%A" (Array.map string [| 0; -1; Int32.MinValue; Int32.MaxValue |])
    printfn "%d %d %d %d" 0L Int64.MinValue Int64.MaxValue 4294967296L
    printfn "%u %u %x %X %o" UInt64.MaxValue 4294967295u 255 Int64.MinValue 8
    0
