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

    let sign (n: int) = compare n 0
    let ignoreCase = StringComparison.OrdinalIgnoreCase
    printfn "%d %d %d" (sign (String.Compare("abc", "ABC", ignoreCase))) (sign (String.Compare("abc", "abd", StringComparison.Ordinal))) (sign (String.Compare(null, "a", ignoreCase)))
    printfn "%d %d" (String.Compare("op_Add", 3, "Add", 0, 3, StringComparison.Ordinal)) (sign (String.Compare("ab", 1, "a", 0, 5, StringComparison.Ordinal)))
    printfn "%b %b %b %b" (String.Equals("a", "A", ignoreCase)) ("a".Equals("A", ignoreCase)) ("a".Equals("a")) (String.Equals("a", "b"))
    printfn "%b" ("word".GetHashCode() = String('w', 1).GetHashCode() + ("word".GetHashCode() - "w".GetHashCode()))

    for bytes in
        [ BitConverter.GetBytes 0x01020304
          BitConverter.GetBytes -2L
          BitConverter.GetBytes 'A'
          BitConverter.GetBytes true
          BitConverter.GetBytes 513us
          BitConverter.GetBytes 1.5
          BitConverter.GetBytes -2.5f ] do
        printfn "%s" (BitConverter.ToString bytes)

    IO.TextWriter.Null.WriteLine "nowhere"
    fprintfn IO.TextWriter.Null "%d" 1
    let frozen = readOnlyDict [ "a", 1; "b", 2 ]
    printfn "%d %d %d" frozen.Count frozen["b"] (List<int>.Empty.Length)

    let data = [| 0x80uy; 0xffuy; 0x01uy; 0x02uy; 0x03uy; 0x04uy; 0x05uy; 0x06uy; 0x40uy |]
    printfn "%d %d %d %d" (BitConverter.ToInt16(data, 0)) (BitConverter.ToUInt16(data, 0)) (BitConverter.ToInt32(data, 1)) (BitConverter.ToUInt32(data, 0))
    printfn "%d %d" (BitConverter.ToInt64(data, 1)) (BitConverter.ToUInt64(data, 0))
    printfn "%b %c %g %g" (BitConverter.ToBoolean(data, 2)) (BitConverter.ToChar(data, 2)) (BitConverter.ToSingle(data, 5)) (BitConverter.ToDouble(data, 1))
    attempt (fun () -> BitConverter.ToInt32(data, 7) |> ignore)
    attempt (fun () -> BitConverter.ToInt32(data, 9) |> ignore)

    let items = [ 1; 2; 3; 4; 5 ]
    printfn "%A %A %A %A %A" items[1..3] items[..0] items[3..] items[4..2] items[-2..10]
    0
