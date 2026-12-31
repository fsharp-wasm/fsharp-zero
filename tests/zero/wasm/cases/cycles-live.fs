// much that lives and much that dies beside it, each piece of garbage with an edge into what is held: the collector
// waits longer the more it had to walk for nothing, or it walks the large ring every 10 000 suspects
// native: walks under 3000000
module Demo

type Node =
    { Value: int
      mutable Next: Node option
      mutable Back: Node option }

let node value = { Value = value; Next = None; Back = None }

[<EntryPoint>]
let main _ =
    let head = node 0
    let mutable last = head

    for i in 1 .. 100000 do
        let next = node i
        last.Next <- Some next
        last <- next

    last.Next <- Some head

    let mutable total = 0

    for round in 1 .. 100000 do
        let a = node round
        let b = node round
        a.Next <- Some b
        b.Next <- Some a
        a.Back <- Some head
        total <- (total + b.Value) % 1000003

    printfn "%d %d" total head.Value
    0
