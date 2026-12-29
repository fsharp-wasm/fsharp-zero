// values of the flow of control (`AsyncLocal`) across waits, `Parallel` and `RunSynchronously`, and `ThreadLocal`,
// whose factory is a delegate without parameters
module Demo

open System.Threading

let private holder = AsyncLocal<int voption>()
let private name = AsyncLocal<string>()

let private perThread = new ThreadLocal<ResizeArray<int>>(fun () -> ResizeArray [ 1 ])

let show (where: string) =
    printfn "%s: %A %s" where holder.Value (if isNull name.Value then "-" else name.Value)

let child (i: int) =
    async {
        // under .NET the children run side by side until they wait: nothing is printed before that
        let inherited = holder.Value
        holder.Value <- ValueSome i
        do! Async.Sleep(100 * (4 - i))
        show $"child {i} inherited %A{inherited} and after sleeping"
        return i
    }

[<EntryPoint>]
let main _ =
    show "unset"
    holder.Value <- ValueSome 100
    name.Value <- "main"

    let flow =
        async {
            let! results = Async.Parallel [ child 1; child 2; child 3 ]
            show "after parallel"
            holder.Value <- ValueSome 200
            do! Async.Sleep 5
            show "after own write and sleep"
            return Array.sum results
        }

    printfn "%d" (Async.RunSynchronously flow)
    perThread.Value.Add 2
    printfn "%d" perThread.Value.Count
    let answer = System.Func<int>(fun () -> 42)
    let report = System.Action(fun () -> printfn "reported")
    printfn "%d" (answer.Invoke())
    report.Invoke()
    0
