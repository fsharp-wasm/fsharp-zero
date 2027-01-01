// small doubly linked rings that die at once, each with an edge into one that lives: garbage that counting alone
// never frees
module Bench

type Node =
    { Value: int
      mutable Next: Node option
      mutable Back: Node option }

let ring (first: int) (size: int) =
    let head = { Value = first; Next = None; Back = None }
    let mutable last = head

    for i in 1 .. size - 1 do
        let next = { Value = first + i; Next = None; Back = Some last }
        last.Next <- Some next
        last <- next

    last.Next <- Some head
    head.Back <- Some last
    head

let rec walk (from: Node) (steps: int) (total: int) =
    if steps = 0 then
        total
    else
        match from.Next with
        | Some next -> walk next (steps - 1) ((total + from.Value) % 1000003)
        | None -> total

[<EntryPoint>]
let main _ =
    let kept = ring 0 1000
    let mutable total = 0

    for round in 1 .. 1000000 do
        total <- (total + walk (ring round 5) 7 0) % 1000003

    System.Console.WriteLine(string total + " " + string (walk kept 3000 0))
    0
