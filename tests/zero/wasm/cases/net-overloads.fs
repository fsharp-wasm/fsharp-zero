/// Members and overloads of .NET that share the library's code with a relative: readers, exceptions with a cause,
/// `TryUpdate`, `sizeof` and `IntrinsicFunctions.Dispose`
module NetOverloads

open System
open System.Collections.Concurrent
open System.IO

type Resource(name: string) =
    interface IDisposable with
        member _.Dispose() = printfn "disposed %s" name

let mutable causes = 0

let cause () =
    causes <- causes + 1
    exn "inner"

let attempt (action: unit -> unit) =
    try
        action ()
    with
    | :? ArgumentOutOfRangeException as e -> printfn "range: %s" e.Message
    | :? ArgumentNullException as e -> printfn "null: %s" e.Message
    | :? ArgumentException as e -> printfn "argument: %s" e.Message
    | :? InvalidOperationException as e -> printfn "operation: %s" e.Message
    | e -> printfn "other: %s" e.Message

[<EntryPoint>]
let main _ =
    use reader = new StringReader("one\ntwo\r\nthree")
    let mutable line = reader.ReadLine()

    while not (isNull line) do
        printfn "[%s]" line
        line <- reader.ReadLine()

    printfn "%d" (reader.Read())

    let rest = new StringReader("abc")
    printfn "%c%s" (char (rest.Read())) (rest.ReadToEnd())

    attempt (fun () -> raise (InvalidOperationException("wrong token", cause ())))
    attempt (fun () -> raise (ArgumentException("bad value", cause ())))
    attempt (fun () -> raise (ArgumentException("bad value", "name")))
    printfn "%d" causes

    let table = ConcurrentDictionary<string, int>()
    table["a"] <- 1
    printfn "%b %b %b" (table.TryUpdate("a", 2, 1)) (table.TryUpdate("a", 3, 1)) (table.TryUpdate("b", 1, 0))
    printfn "%d %d" table["a"] table.Count

    printfn "%d %d %d %d" sizeof<byte> sizeof<char> sizeof<int> sizeof<float>

    LanguagePrimitives.IntrinsicFunctions.Dispose(new Resource("first"))
    LanguagePrimitives.IntrinsicFunctions.Dispose(Unchecked.defaultof<Resource>)
    0
