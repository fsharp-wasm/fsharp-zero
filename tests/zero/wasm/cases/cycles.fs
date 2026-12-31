// structures that reach themselves: rings, back links, a graph, a closure and an array that hold themselves, with
// immutable data hanging on them.  Natively the collector frees what nothing outside holds, over many collections,
// while what is still held stays whole
// native: explains Node.Next -> Option.Some(0) -> Node
// native: explains array[] -> Box.Items -> array
// native: explains Actor.Handle -> closure.c1 -> Actor
module Demo

type Node =
    { Value: int
      Label: string list
      mutable Next: Node option
      mutable Back: Node option }

let node (value: int) =
    { Value = value
      Label = [ string value; "node" ]
      Next = None
      Back = None }

/// a ring of `size` nodes, linked both ways
let ring (first: int) (size: int) =
    let head = node first
    let mutable last = head

    for i in 1 .. size - 1 do
        let next = node (first + i)
        last.Next <- Some next
        next.Back <- Some last
        last <- next

    last.Next <- Some head
    head.Back <- Some last
    head

let rec sum (from: Node) (steps: int) (total: int) =
    if steps = 0 then
        total
    else
        match from.Next with
        | Some next -> sum next (steps - 1) (total + from.Value + from.Label.Length)
        | None -> total

type Box = { mutable Items: obj[] }

/// holds itself, and through an `obj` what never can: the collector goes by what a value is, not by the field
type Holder =
    { mutable Held: obj
      mutable Also: Node option
      mutable Self: Holder option }

type Actor =
    { mutable Handle: int -> int
      Count: int ref }

[<EntryPoint>]
let main _ =
    // one that lives through all of it
    let kept = ring 1000 7
    let mutable total = 0

    for round in 1 .. 30000 do
        let temporary = ring round (1 + round % 5)
        total <- total + sum temporary 6 0

        // an edge into the live ring from a dying one, and out again
        if round % 3 = 0 then
            temporary.Back <- Some kept

    printfn "%d" total
    printfn "%d" (sum kept 21 0)

    // a graph rewired again and again: what one rewiring drops is a cycle or part of one
    let nodes = Array.init 64 node

    for round in 0 .. 20000 do
        let a = nodes[round % 64]
        let b = nodes[(round * 7 + 3) % 64]
        a.Next <- Some b
        b.Back <- Some a

        if round % 11 = 0 then
            nodes[(round * 5) % 64] <- node round

    let mutable reached = 0

    for n in nodes do
        reached <- (reached + sum n 4 0) % 100000

    printfn "%d" reached

    // an array and a closure that hold themselves
    let mutable calls = 0

    for round in 1 .. 12000 do
        let box = { Items = Array.zeroCreate 2 }
        box.Items[0] <- box :> obj
        let actor = { Handle = id; Count = ref 0 }

        actor.Handle <-
            fun x ->
                actor.Count.Value <- actor.Count.Value + 1
                x + round

        calls <- (calls + actor.Handle 1 + actor.Count.Value + box.Items.Length) % 1000000

    printfn "%d" calls

    let keeper = { Held = null; Also = None; Self = None }
    let mutable shared = []

    for round in 1 .. 12000 do
        let mine = node round
        let words = [ string round; "words" ]

        let holder =
            { Held = (if round % 2 = 0 then box words else box (mine, string round))
              Also = Some mine
              Self = None }

        holder.Self <- Some holder

        if round % 1000 = 0 then
            keeper.Held <- holder.Held
            keeper.Also <- holder.Also
            shared <- words

    printfn "%s %d" (String.concat " " shared) (match keeper.Also with Some n -> n.Value + n.Label.Length | None -> 0)
    printfn "%d %s" (sum kept 7 0) (String.concat "," kept.Label)
    0
