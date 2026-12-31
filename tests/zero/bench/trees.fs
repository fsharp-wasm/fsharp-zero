// binary trees: many small immutable values that die together, beside one that lives (the shootout benchmark, depth 21)
module Bench

type Tree =
    | Leaf
    | Node of Tree * Tree

let rec make depth =
    if depth = 0 then Leaf else Node(make (depth - 1), make (depth - 1))

let rec check tree =
    match tree with
    | Leaf -> 0
    | Node(l, r) -> 1 + check l + check r

[<EntryPoint>]
let main _ =
    let max = 21
    let longLived = make max
    let mutable depth = 4

    while depth <= max do
        let rounds = 1 <<< (max - depth + 4)
        let mutable total = 0

        for _ in 1 .. rounds do
            total <- total + check (make depth)

        printfn "%d trees of depth %d check: %d" rounds depth total
        depth <- depth + 2

    printfn "long lived check: %d" (check longLived)
    0
