// identity: objects as keys, `HashIdentity.Reference`, `PhysicalHash` and `ConditionalWeakTable`

open System
open System.Collections.Generic
open System.Runtime.CompilerServices

type Node(name: string) =
    let mutable visits = 0
    member _.Name = name
    member _.Visits = visits
    member _.Visit() = visits <- visits + 1

type Key = { Id: int; mutable Note: string }

[<EntryPoint>]
let main _ =
    let nodes = [| for i in 0 .. 999 -> Node(string (i % 10)) |]

    let seen = Dictionary<Node, int>(HashIdentity.Reference)
    for i, node in Array.indexed nodes do
        seen[node] <- i
    printfn "%d %d %b" seen.Count seen[nodes[500]] (seen.ContainsKey(Node "0"))

    let plain = HashSet<Node>(nodes)
    printfn "%d %b" plain.Count (plain.Contains nodes[7])

    let stable = LanguagePrimitives.PhysicalHash nodes[3]
    nodes[3].Visit()
    printfn "%b %b" (stable = LanguagePrimitives.PhysicalHash nodes[3]) (hash nodes[3] = hash nodes[3])

    let a, b = { Id = 1; Note = "a" }, { Id = 1; Note = "a" }
    let byReference = Dictionary<Key, string>(HashIdentity.Reference)
    byReference[a] <- "first"
    byReference[b] <- "second"
    a.Note <- "changed"
    printfn "%d %s %s" byReference.Count byReference[a] byReference[b]
    printfn "%b %b" (LanguagePrimitives.PhysicalEquality a a) (LanguagePrimitives.PhysicalEquality a b)

    let table = ConditionalWeakTable<Node, string>()
    let factory = ConditionalWeakTable<Node, string>.CreateValueCallback(fun n -> n.Visit(); n.Name + "!")
    printfn "%s %s %d" (table.GetValue(nodes[1], factory)) (table.GetValue(nodes[1], factory)) nodes[1].Visits

    match table.TryGetValue nodes[2] with
    | true, value -> printfn "there: %s" value
    | _ ->
        table.Add(nodes[2], "two")
        printfn "added %s" (snd (table.TryGetValue nodes[2]))

    table.AddOrUpdate(nodes[2], "again")
    printfn "%s %b %b" (snd (table.TryGetValue nodes[2])) (table.Remove nodes[2]) (table.Remove nodes[2])
    printfn "%d" (List.length (List.distinct [ nodes[0]; nodes[0]; nodes[10] ]))
    0
