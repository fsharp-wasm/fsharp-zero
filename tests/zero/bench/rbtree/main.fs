// a persistent red-black tree under inserts, every 100 000th version kept: unshared paths can be built in place,
// shared ones have to be copied (Okasaki's balance)
module Bench

type Color =
    | Red
    | Black

type Tree =
    | Empty
    | Node of Color * Tree * int * Tree

let balance color left key right =
    match color, left, key, right with
    | Black, Node(Red, Node(Red, a, x, b), y, c), z, d
    | Black, Node(Red, a, x, Node(Red, b, y, c)), z, d
    | Black, a, x, Node(Red, Node(Red, b, y, c), z, d)
    | Black, a, x, Node(Red, b, y, Node(Red, c, z, d)) -> Node(Red, Node(Black, a, x, b), y, Node(Black, c, z, d))
    | _ -> Node(color, left, key, right)

let insert key tree =
    let rec go tree =
        match tree with
        | Empty -> Node(Red, Empty, key, Empty)
        | Node(color, left, k, right) ->
            if key < k then balance color (go left) k right
            elif key > k then balance color left k (go right)
            else tree

    match go tree with
    | Node(_, left, k, right) -> Node(Black, left, k, right)
    | Empty -> Empty

let rec fold f state tree =
    match tree with
    | Empty -> state
    | Node(_, left, k, right) -> fold f (f (fold f state left) k) right

[<EntryPoint>]
let main _ =
    let mutable tree = Empty
    let mutable kept = []

    for i in 1 .. 1000000 do
        tree <- insert (int ((int64 i * 7919L) % 1000003L)) tree

        if i % 100000 = 0 then
            kept <- tree :: kept

    for snapshot in tree :: kept do
        System.Console.WriteLine(string (fold (fun a k -> (a + k) % 1000003) 0 snapshot))

    0
