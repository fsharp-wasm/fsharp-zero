// cells that are only read where they are made are not made; closures that capture nothing are made once
// native: allocates under 31000
module Demo

type Point = { X: int; Y: int }
type Counter = { mutable N: int }

type Shape =
    | Square of int
    | Rect of int * int

let mutable private order = []

let private said (n: int) =
    order <- n :: order
    n

/// `match a, b with` makes no tuple
let rec dot (a: int list) (b: int list) (total: int) =
    match a, b with
    | x :: xs, y :: ys -> dot xs ys (total + x * y)
    | _ -> total

/// none of these cells leaves the function
let local (n: int) =
    let pair = said n, said (n + 1)
    let point = { X = fst pair; Y = snd pair }
    let shape = if n % 2 = 0 then Square point.X else Rect(point.X, point.Y)
    let some = Some point.Y

    let area =
        match shape with
        | Square side -> side * side
        | Rect(w, h) -> w * h

    match some with
    | Some y -> area + y
    | None -> area

/// these are kept, written or handed on, and stay cells
let kept (n: int) =
    let counter = { N = n }
    counter.N <- counter.N + 1
    let pair = n, n
    let captured = (fun () -> fst pair)
    let given = (n, n + 1)
    let sum = List.sum [ counter.N; captured (); snd given ]
    sum, given

/// one instance for one expression, as .NET has it
let private same () =
    let funs = [ for _ in 1..2 -> fun (x: int) -> x + 1 ]
    LanguagePrimitives.PhysicalEquality funs[0] funs[1]

[<EntryPoint>]
let main _ =
    let a = [ 1..100 ]
    let b = [ 101..200 ]
    let mutable total = 0

    for i in 1..100 do
        total <- total + dot a b 0 % 1000

    for i in 1..10000 do
        order <- []
        total <- (total + local i) % 1000003

    for x in [ 1; 2; 3 ] do
        total <- total + List.length (List.filter (fun y -> y > x) a)

    printfn "%d %A %A %b" total order (kept 4) (same ())
    0
