// union cases without fields are one instance each, as under .NET
type Shade =
    | Light
    | Dark
    | Grey of int

type Tree<'a> =
    | Leaf
    | Node of Tree<'a> * 'a * Tree<'a>

let same (a: 'a) (b: 'a) = System.Object.ReferenceEquals(a, b)
let empty () : int list = []

let rec insert v tree =
    match tree with
    | Leaf -> Node(Leaf, v, Leaf)
    | Node(l, x, r) when v < x -> Node(insert v l, x, r)
    | Node(l, x, r) -> Node(l, x, insert v r)

[<EntryPoint>]
let main _ =
    printfn "%b %b %b %b" (same Light Light) (same Light Dark) (same (Grey 1) (Grey 1)) (same (empty ()) [])
    printfn "%b %b" (same (Leaf: Tree<int>) Leaf) (same (List.tail [ 1 ]) [])
    printfn "%A %A %A" (List.fold (fun t v -> insert v t) Leaf [ 2; 1 ]) [ Light; Dark; Grey 3 ] (empty ())
    printfn "%b %b" (Light < Dark) (Grey 1 = Grey 1)
    0
