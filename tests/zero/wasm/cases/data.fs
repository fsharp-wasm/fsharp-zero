module Data

type Point = { X: int; Y: int }
type Account = { Owner: string; mutable Balance: int }

type Shape =
    | Circle of radius: float
    | Rect of width: float * height: float
    | Empty

type Tree<'a> =
    | Leaf
    | Node of Tree<'a> * 'a * Tree<'a>

let area shape =
    match shape with
    | Circle r -> 3.0 * r * r
    | Rect(w, h) -> w * h
    | Empty -> 0.0

let rec insert v tree =
    match tree with
    | Leaf -> Node(Leaf, v, Leaf)
    | Node(l, x, r) when v < x -> Node(insert v l, x, r)
    | Node(l, x, r) -> Node(l, x, insert v r)

let rec walk f tree =
    match tree with
    | Leaf -> ()
    | Node(l, x, r) ->
        walk f l
        f x
        walk f r

[<EntryPoint>]
let main _ =
    let p = { X = 1; Y = 2 }
    let q = { p with Y = 5 }
    printfn "%d %d %b %b %b" q.X q.Y (p = q) (p = { X = 1; Y = 2 }) (p < q)
    let a = { Owner = "ada"; Balance = 10 }
    a.Balance <- a.Balance + 5
    printfn "%s %d" a.Owner a.Balance

    for s in [ Circle 1.0; Rect(2.0, 3.0); Empty ] do
        printf "%.1f " (area s)

    printfn ""
    printfn "%b %b %b" (Circle 1.0 = Circle 1.0) (Circle 1.0 = Empty) (compare (Rect(1.0, 1.0)) (Circle 9.0) > 0)

    let numbers = [ 5; 2; 8; 1 ]
    let mutable tree = Leaf

    for n in numbers do
        tree <- insert n tree

    walk (printf "%d ") tree
    printfn ""
    let mutable words = Leaf

    for w in [| "pear"; "apple"; "fig" |] do
        words <- insert w words

    walk (printf "%s ") words
    printfn ""
    let o = Some 3
    let n: int option = None

    match o, n with
    | Some v, None -> printfn "some %d and none" v
    | _ -> printfn "other"

    printfn "%b %b %b %b" o.IsSome n.IsNone (o = Some 3) (Option.isSome n)
    let x, y = (10, "ten")
    printfn "%d %s %b %d" x y ((1, "a") < (1, "b")) (compare [ 1; 2 ] [ 1 ])
    printfn "%b %b" ([ 1; 2; 3 ] = [ 1; 2; 3 ]) ([| 1; 2 |] = [| 1; 2 |])
    let cell = ref 1
    cell.Value <- cell.Value + 1
    incr cell
    printfn "%d" !cell
    0
