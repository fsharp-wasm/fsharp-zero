// native: reuses
// what `[<InPlace>]` accepts: every cell built is paid for by one taken apart.  Any other F# compiler ignores the mark
namespace FSharp.Zero

type InPlaceAttribute() =
    inherit System.Attribute()

namespace Demo

open FSharp.Zero

type Tree =
    | Leaf
    | Node of Tree * int * Tree

type Point = { X: int; Y: int }

module Program =
    [<InPlace>]
    let rec inc list =
        match list with
        | [] -> []
        | x :: rest -> x + 1 :: inc rest

    [<InPlace>]
    let rec reverse (acc: int list) list =
        match list with
        | x :: rest -> reverse (x :: acc) rest
        | [] -> acc

    [<InPlace>]
    let rec evens list =
        match list with
        | [] -> []
        | x :: rest -> if x % 2 = 0 then x :: evens rest else evens rest

    [<InPlace>]
    let rec map tree =
        match tree with
        | Leaf -> Leaf
        | Node(l, x, r) -> Node(map l, x * 10, map r)

    [<InPlace>]
    let turn point =
        match point with
        | { X = x; Y = y } -> { X = -y; Y = x }

    /// what a path that raises builds is its exception, and needs no cell
    [<InPlace>]
    let rec upTo (limit: int) list =
        match list with
        | [] -> []
        | x :: rest -> if x = limit then failwith ("reached " + string x) else x :: upTo limit rest

    /// marked and never called: checked all the same
    [<InPlace>]
    let swap pair =
        match pair with
        | a, b -> b, a

    let rec insert key tree =
        match tree with
        | Leaf -> Node(Leaf, key, Leaf)
        | Node(l, k, r) -> if key < k then Node(insert key l, k, r) else Node(l, k, insert key r)

    let rec keys tree =
        match tree with
        | Leaf -> []
        | Node(l, k, r) -> keys l @ (k :: keys r)

    [<EntryPoint>]
    let main _ =
        let mutable list = [ 1 .. 8 ]
        let shared = list

        for _ in 1 .. 4 do
            list <- reverse [] (inc list)

        printfn "%A %A %A" list shared (evens (inc list))

        let mutable tree = Leaf

        for key in [ 4; 2; 6; 1; 3 ] do
            tree <- insert key tree

        let before = tree
        tree <- map (map tree)
        printfn "%A %A" (keys before) (keys tree)

        let mutable point = { X = 1; Y = 2 }

        for _ in 1 .. 3 do
            point <- turn point

        printfn "%A" point

        try
            printfn "%A" (upTo 3 (inc [ 0; 1; 2 ]))
        with e ->
            printfn "%s" e.Message

        0
