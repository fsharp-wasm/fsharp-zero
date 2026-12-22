module Boxing

open System
open System.Collections.Generic

type IShow =
    abstract Show: unit -> string

type Point =
    { X: int
      Y: int }

    interface IShow with
        member p.Show() = sprintf "(%d,%d)" p.X p.Y

type Shape =
    | Circle of float
    | Square of float

    member s.Area =
        match s with
        | Circle r -> 3.0 * r * r
        | Square a -> a * a

    interface IShow with
        member s.Show() = "area " + string (int s.Area)

    override s.ToString() = "shape"

[<CustomEquality; CustomComparison>]
type Key =
    { Id: int
      Tag: string }

    override x.Equals(o) =
        match o with
        | :? Key as k -> k.Id = x.Id
        | _ -> false

    override x.GetHashCode() = x.Id

    interface IComparable with
        member x.CompareTo o = compare x.Id (o :?> Key).Id

type Greeter(name: string) =
    interface IShow with
        member _.Show() = "hello " + name

type Resource(name: string) =
    member _.Name = name

    interface IDisposable with
        member _.Dispose() = printfn "closing %s" name

let showAll (items: IShow list) =
    for item in items do
        printfn "%s" (item.Show())

let describe (value: obj) =
    match value with
    | null -> "null"
    | :? int as i -> "int " + string i
    | :? string as s -> "string " + s
    | :? float as f -> sprintf "float %g" f
    | :? Point as p -> "point " + string p.X
    | :? Greeter -> "greeter"
    | :? IShow as s -> "shows " + s.Show()
    | _ -> "other " + string value

let viaConstraint (x: #IShow) = x.Show()

let using (make: unit -> #IDisposable) =
    use r = make ()
    ignore r

[<EntryPoint>]
let main _ =
    showAll [ { X = 1; Y = 2 }; Circle 2.0; Greeter "you" ]
    let things: obj list = [ box 1; box "a"; box 2.5; box { X = 3; Y = 4 }; Greeter "x"; Square 2.0; box 'c'; null; box true ]

    for thing in things do
        printfn "%s" (describe thing)

    printfn "%b %b %b" (box 1 = box 1) (box 1 = box 2) (box "a" = box "a")
    printfn "%b %b" (box { X = 1; Y = 1 } = box { X = 1; Y = 1 }) ((box 5).Equals(box 5L))
    printfn "%d %s" (unbox<int> (box 42)) (box "cast" :?> string)

    try
        box "nope" :?> int |> ignore
    with :? InvalidCastException ->
        printfn "invalid cast"

    printfn "%O %O %O" (box 7) (Circle 1.0) (Greeter "o")
    printfn "%s" (viaConstraint { X = 9; Y = 9 })
    let a = { Id = 1; Tag = "a" }
    let b = { Id = 1; Tag = "b" }
    let c = { Id = 2; Tag = "a" }
    printfn "%b %b %b" (a = b) (a = c) (a < c)
    printfn "%A" (List.sortDescending [ a; c ] |> List.map (fun k -> k.Id))
    printfn "%b %d" (Set.contains b (set [ a; c ])) (Set.count (set [ a; b; c ]))
    let byLength = { new IComparer<string> with member _.Compare(x, y) = compare x.Length y.Length }
    printfn "%A" (List.sortWith (fun x y -> byLength.Compare(x, y)) [ "ccc"; "a"; "bb" ])
    let gate = obj ()
    printfn "%d %b" (lock gate (fun () -> 3)) (gate = obj ())
    using (fun () -> new Resource("r1"))
    0
