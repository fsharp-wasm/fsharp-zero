// many small immutable values that die together, beside one that lives (the shootout's binary trees, depth 21)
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
    let deepest = 21
    let longLived = make deepest

    for depth in 4 .. 2 .. deepest do
        let rounds = 1 <<< (deepest - depth + 4)
        let mutable total = 0

        for _ in 1 .. rounds do
            total <- total + check (make depth)

        System.Console.WriteLine(string rounds + " " + string depth + " " + string total)

    System.Console.WriteLine(string (check longLived))
    0
