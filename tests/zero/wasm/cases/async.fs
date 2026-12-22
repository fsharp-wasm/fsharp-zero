// `async { }`: sequencing, loops, exceptions, resources and the combinators, on one thread here and on the pool under .NET
module Demo

open System

let double x = async { return x * 2 }

let failing () : Async<int> = async { return failwith "boom" }

let resource name =
    { new IDisposable with
        member _.Dispose() = printfn "closed %s" name }

let summed (items: int list) =
    async {
        let mutable total = 0

        for item in items do
            let! twice = double item
            total <- total + twice

        return total
    }

let counting limit =
    async {
        let mutable i = 0

        while i < limit do
            do! async { i <- i + 1 }

        return i
    }

let guarded () =
    async {
        try
            try
                return! failing ()
            finally
                printfn "finally"
        with error ->
            printfn "caught %s" error.Message
            return -1
    }

let using' () =
    async {
        use _a = resource "a"
        use! b = async { return resource "b" }
        printfn "working"
        return 1
    }

let delayed name (milliseconds: int) =
    async {
        do! Async.Sleep milliseconds
        return name
    }

[<EntryPoint>]
let main _ =
    let run = Async.RunSynchronously
    printfn "%d" (run (double 21))
    printfn "%d %d" (run (summed [ 1..100 ])) (run (counting 100000))
    printfn "%d" (run (guarded ()))
    printfn "%d" (run (using' ()))

    let parallelled = Async.Parallel [ delayed "slow" 40; delayed "fast" 5; delayed "middle" 20 ]
    printfn "%A" (run parallelled)
    printfn "%A" (run (Async.Sequential [ for i in 1..4 -> double i ]))

    match run (Async.Catch(failing ())) with
    | Choice1Of2 value -> printfn "value %d" value
    | Choice2Of2 error -> printfn "error %s" error.Message

    async {
        do! async { return () }
        do! Async.Sleep 1
        do! run (double 1) |> double |> Async.Ignore
        printfn "done"
    }
    |> run

    try
        run (failing ()) |> ignore
    with error ->
        printfn "raised %s" error.Message

    Async.StartImmediate(async { printfn "started at once" })
    0
