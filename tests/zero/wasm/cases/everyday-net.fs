/// What ordinary programs take from .NET: its exceptions, the overloads of strings, `Failure`, enumerators of lists
module EverydayNet

open System
open System.Collections.Generic
open System.Globalization

[<Measure>]
type m

let caught (run: unit -> unit) =
    try
        run ()
        printfn "nothing"
    with
    | :? ArgumentOutOfRangeException as e -> printfn "range: %s" e.Message
    | :? ArgumentException as e -> printfn "argument: %s" e.Message
    | :? IndexOutOfRangeException as e -> printfn "index: %s" e.Message
    | :? KeyNotFoundException as e -> printfn "key: %s" e.Message
    | :? ObjectDisposedException -> printfn "disposed"
    | :? OperationCanceledException as e -> printfn "cancelled: %s" e.Message
    | Failure text -> printfn "failure: %s" text
    | e -> printfn "other: %s" e.Message

[<EntryPoint>]
let main _ =
    caught (fun () -> raise (IndexOutOfRangeException "past the end"))
    caught (fun () -> raise (KeyNotFoundException "no such key"))
    caught (fun () -> raise (ArgumentOutOfRangeException("count", "too many")))
    caught (fun () -> raise (ArgumentException "bad"))
    caught (fun () -> raise (ObjectDisposedException "stream"))
    caught (fun () -> raise (OperationCanceledException "stopped"))
    caught (fun () -> failwith "boom")
    caught (fun () -> raise (Exception "plain"))

    let text = "abracadabra"
    printfn "%d %d %d" (text.IndexOf "bra") (text.IndexOf("bra", 2)) (text.IndexOf("a", 4, 3))
    printfn "%d %d" (text.IndexOf("BRA", StringComparison.OrdinalIgnoreCase)) (text.IndexOf("z", StringComparison.Ordinal))
    printfn "%d %d" (text.LastIndexOf "bra") (text.IndexOf('a', 1))
    printfn "%s %s" (String.Concat("ab", "cd", "ef")) (String.Concat [ "x"; "y" ])
    printfn "%b %b %b" (Char.IsLower(text, 0)) (Char.IsUpper("aB", 1)) (Char.IsDigit("a1", 1))

    let n = 42
    let x = 2.5
    let c = 'q'
    printfn "%s %s %s" (n.ToString()) (x.ToString()) (c.ToString())
    printfn "%s %s" (n.ToString CultureInfo.InvariantCulture) (x.ToString CultureInfo.InvariantCulture)
    printfn "%s %s" (n.ToString "D5") (x.ToString("F3", CultureInfo.InvariantCulture))

    let table = Map [ 1, "one"; 2, "two" ]

    match table.TryGetValue 2 with
    | true, v -> printfn "%s" v
    | _ -> printfn "-"

    let mutable found = "?"
    printfn "%b [%s]" (table.TryGetValue(3, &found)) found

    let numbers = ResizeArray [ 3; 1; 2 ]
    let mutable e = numbers.GetEnumerator()

    while e.MoveNext() do
        printf "%d;" e.Current

    printfn ""

    let distance = LanguagePrimitives.Int32WithMeasure<m> 5
    let rate = LanguagePrimitives.FloatWithMeasure<m> 1.5
    printfn "%d %g" (int distance) (float rate)
    0
