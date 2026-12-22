module Sequences

let squares = seq { for i in 1 .. 1000000 -> i * i }

let rec fibs a b =
    seq {
        yield a
        yield! fibs b (a + b)
    }

type Disposable(name: string) =
    interface System.IDisposable with
        member _.Dispose() = printfn "disposed %s" name

[<EntryPoint>]
let main _ =
    let a = [ for i in 1 .. 3 -> i * i ]

    let b =
        [|
            for x in a do
                if x > 1 then yield x
                yield! [ 0 ]
        |]

    let c =
        seq {
            let mutable i = 0

            while i < 3 do
                printfn "producing %d" i
                yield i
                i <- i + 1
        }

    let d = [ 1 .. 5 ]
    let e = [| 'a' .. 'e' |]
    printfn "%A %A %A %A" a b d e
    printfn "%A" [ 10 .. -3 .. 1 ]

    for x in c do
        printfn "consuming %d" x

    printfn "%d %d" (Seq.sum (Seq.map ((*) 2) d)) (Seq.length c)
    printfn "%A" (squares |> Seq.filter (fun x -> x % 2 = 0) |> Seq.take 3 |> Seq.toList)
    printfn "%A" (fibs 0 1 |> Seq.skip 10 |> Seq.truncate 5 |> Seq.toArray)
    printfn "%A" (Seq.append [ 1; 2 ] [| 3 |] |> List.ofSeq)
    printfn "%A" (List.ofSeq "abc", Array.ofSeq (Seq.singleton 1), Seq.head squares, Seq.isEmpty Seq.empty<int>)
    printfn "%A" (Seq.unfold (fun n -> if n < 100 then Some(n, n * 3) else None) 1 |> Seq.toList)
    printfn "%A" (seq { 1 .. 3 } |> Seq.map (fun x -> x, x * x) |> Seq.toList)
    printfn "%d %d" (Seq.max d) (Seq.minBy (fun x -> -x) d)
    printfn "%A" (Seq.zip d "xy" |> Seq.toList)
    printfn "%A" ([ 3; 1; 2; 3; 1 ] |> Seq.distinct |> Seq.sort |> Seq.toList)

    for key, items in [ 1 .. 6 ] |> Seq.groupBy (fun x -> x % 3) do
        printf "%d:%A " key (Seq.toList items)

    printfn ""
    let lazySeq = seq { 1 .. 4 }
    printfn "%A" lazySeq

    let guarded =
        seq {
            use _ = new Disposable("inside seq")

            try
                yield 1
                yield 2
            finally
                printfn "finally"
        }

    for x in guarded do
        printfn "got %d" x

    let mutable total = 0

    for x in Seq.init 5 id do
        total <- total + x

    printfn "%d %s" total (String.concat ", " (Seq.map string d))

    let nested =
        [
            for i in 1 .. 3 do
                for j in i .. 3 do
                    if i <> j then
                        i, j
        ]

    printfn "%A" nested
    0
