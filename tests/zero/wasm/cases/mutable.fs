module Mutable

open System
open System.Collections.Generic
open System.Text

type Node(name: string) =
    member _.Name = name

type Id = { Value: int }

let dump (d: Dictionary<string, int>) =
    String.Join(",", [ for kv in d -> kv.Key + "=" + string kv.Value ])

[<EntryPoint>]
let main _ =
    let list = ResizeArray [ 5; 3; 9; 1 ]
    list.Add 7
    list.Insert(1, 100)
    list.RemoveAt 0
    printfn "%d %d %d %b %d" list.Count list.[0] (list.IndexOf 9) (list.Contains 1) (list.FindIndex(fun x -> x > 50))
    printfn "%b %b %d" (list.Remove 100) (list.Remove 100) (list.RemoveAll(fun x -> x % 3 = 0))
    list.Sort()
    printfn "%A %A" list (list.ToArray())
    list.Sort(fun a b -> compare b a)
    list.AddRange [ 2; 4 ]
    list.Reverse()
    printfn "%A %b %b %d" (List.ofSeq list) (list.Exists(fun x -> x = 4)) (list.TrueForAll(fun x -> x > 0)) (Seq.sum list)
    printfn "%d %d" (list.Find(fun x -> x > 4)) (list.FindAll(fun x -> x < 5)).Count

    for i in 0 .. 100 do
        list.Add i

    list.[0] <- -1
    printfn "%d %d %A" list.Count list.[0] (list.GetRange(5, 3))

    try
        list.[1000] |> ignore
    with :? ArgumentOutOfRangeException | :? ArgumentException ->
        printfn "out of range"

    let d = Dictionary<string, int>()

    for i, key in List.indexed [ "a"; "b"; "c"; "d"; "e" ] do
        d.Add(key, i)

    d.Remove "b" |> ignore
    d.Remove "d" |> ignore
    d.["f"] <- 5
    d.["g"] <- 6
    d.["h"] <- 7
    d.["a"] <- 10
    printfn "%s %d" (dump d) d.Count
    printfn "%b %b %b" (d.TryAdd("a", 1)) (d.ContainsKey "h") (d.Remove "zz")

    match d.TryGetValue "c", d.TryGetValue "b" with
    | (true, c), (false, b) -> printfn "%d %d" c b
    | _ -> printfn "unexpected"

    try
        d.Add("a", 0)
    with :? ArgumentException ->
        printfn "duplicate"

    printfn "%d %d" (Seq.length d.Keys) (Seq.sum d.Values)

    for KeyValue(k, v) in d do
        if v > 5 then printf "%s;" k

    printfn ""

    let big = Dictionary<int * string, Id>()

    for i in 0 .. 5000 do
        big.[(i, string i)] <- { Value = i }

    for i in 0 .. 2 .. 5000 do
        big.Remove((i, string i)) |> ignore

    printfn "%d %d %b" big.Count big.[(4999, "4999")].Value (big.ContainsKey((4998, "4998")))

    let first = Node "first"
    let owners = Dictionary<Node, int>()
    owners.[first] <- 1
    owners.[Node "first"] <- 2
    printfn "%d %d %b" owners.Count owners.[first] (first = Node "first")

    let seen = HashSet<Id>()
    printfn "%b %b %b" (seen.Add { Value = 1 }) (seen.Add { Value = 1 }) (seen.Contains { Value = 2 })
    let letters = HashSet "mississippi"
    printfn "%d %s" letters.Count (String(Seq.toArray letters))

    let queue = Queue<int>()

    for i in 1 .. 10 do
        queue.Enqueue i

    let a = queue.Dequeue()
    let b = queue.Dequeue()
    queue.Enqueue 11
    printfn "%d %d %d %d %A" a b (queue.Peek()) queue.Count (List.ofSeq queue)

    let stack = Stack<string>()
    stack.Push "x"
    stack.Push "y"
    stack.Push "z"
    printfn "%s %s %d %A" (stack.Pop()) (stack.Peek()) stack.Count (List.ofSeq stack)

    let sb = StringBuilder("start ")
    sb.Append('c').Append(' ').Append(42).Append(' ').Append(1.5).Append(true) |> ignore
    sb.AppendLine().AppendLine("line") |> ignore
    printfn "%s%d" (sb.ToString()) sb.Length
    printfn "[%s]" (string (sb.Clear()))

    let answer =
        lazy
            (printfn "computing"
             42)

    printfn "%b" answer.IsValueCreated
    printfn "%d %d %b" answer.Value (answer.Force()) answer.IsValueCreated

    let mutable parsed = 0
    printfn "%b %d" (Int32.TryParse("77", &parsed)) parsed

    match Int64.TryParse "x1" with
    | true, v -> printfn "%d" v
    | false, v -> printfn "not a number (%d)" v

    printfn "%b %b %b" (hash (1, "a") = hash (1, "a")) (hash [ 1; 2 ] = hash [ 1; 2 ]) (hash (Some 1.0) = hash (Some 1.0))
    printfn "%A" (dict [ 1, "one"; 2, "two" ]).[2]
    0
