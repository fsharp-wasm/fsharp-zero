// `LinkedList<T>`: nodes that know their list, both ends, and what .NET refuses.
open System
open System.Collections.Generic

let show (list: LinkedList<int>) =
    let forward = [ for x in list -> x ]
    let backward = List.unfold (fun (node: LinkedListNode<int>) -> if isNull node then None else Some(node.Value, node.Previous)) list.Last
    printfn "%d %A %A" list.Count forward backward

let refused (what: unit -> unit) =
    try
        what ()
        printfn "done"
    with
    | :? InvalidOperationException as e -> printfn "%s" e.Message
    | :? ArgumentException -> printfn "argument"

[<EntryPoint>]
let main _ =
    let list = LinkedList<int>()
    show list
    let two = list.AddFirst 2
    let four = list.AddLast 4
    list.AddBefore(two, 1) |> ignore
    list.AddAfter(two, 3) |> ignore
    let zero = LinkedListNode 0
    list.AddFirst zero
    show list
    printfn "%b %b %b" (zero.List = list) (two.Next.Value = 3) (isNull list.First.Previous)
    refused (fun () -> list.AddLast zero)
    refused (fun () -> LinkedList<int>().Remove zero)
    refused (fun () -> list.Remove(null: LinkedListNode<int>))
    // a node moves to the other end, as a cache does
    list.Remove zero
    printfn "%b %b" (isNull zero.List) (isNull zero.Next)
    list.AddLast zero
    four.Value <- 40
    show list
    printfn "%b %b %b" (list.Remove 3) (list.Remove 3) (list.Contains 40)
    list.RemoveFirst()
    list.RemoveLast()
    show list
    printfn "%d %d" (list.Find 40).Value (list.FindLast 2).Value

    let other = LinkedList<int>([ 5; 6; 5 ])
    printfn "%b %b %b" (other = list) (other = other) (obj.ReferenceEquals(other.Find 5, other.FindLast 5))
    other.Clear()
    show other
    refused (fun () -> other.RemoveFirst())

    // many nodes, removed while walking
    let many = LinkedList<string>()

    for i in 1..1000 do
        many.AddLast(string i) |> ignore

    let mutable node = many.First

    while not (isNull node) do
        let next = node.Next

        if node.Value.EndsWith "0" then
            many.Remove node

        node <- next

    printfn "%d %s %s" many.Count many.First.Value many.Last.Value
    0
