// Tuples whose parts are wanted as sequences, ToString of a struct, comparison of numbers, and the like.
type Handler = { Name: string; Run: int -> int }

[<Struct>]
type Span = { From: int; To: int }

type Named(name: string) =
    member _.Take(label: string, items: seq<string>, count: int) =
        printfn "%s %s %s %d" name label (String.concat "," items) count

[<EntryPoint>]
let main _ =
    let h = { Name = "n"; Run = fun x -> x + 1 }
    let shown = sprintf "%A" h
    printfn "%b %b %d" (shown.Contains "<fun") (shown.Contains "\"n\"") (h.Run 1)

    let arguments = "l", [| "a"; "b" |], 2
    Named("n").Take arguments
    let pair: seq<string> * seq<int> = [| "x" |], [ 1; 2 ]
    printfn "%d %d" (Seq.length (fst pair)) (Seq.sum (snd pair))

    let s = { From = 1; To = 2 }
    printfn "%s" (s.ToString().Replace("\n", " "))

    try
        invalidArg "x" "bad"
    with :? System.ArgumentException as e ->
        printfn "%s" e.Message

    let n = 5
    printfn "%d %d %d" (n.CompareTo 7) ("b".CompareTo "a" |> sign) (compare 1L 1L)
    printfn "%s %s" (defaultIfNull "fallback" null) (defaultIfNull "fallback" "value")

    let add a b = a + b
    printfn "%A %A" (ValueOption.map2 add (ValueSome 1) (ValueSome 2)) (ValueOption.map2 add ValueNone (ValueSome 2))
    0
