// what reference counting can get wrong in a native program: a value used again after its last use was taken too
// early, one that is lost when an exception passes by, and one that replaces itself
type Item = { Name: string; Tags: string list }

type Shape =
    | Point
    | Circle of centre: Item * radius: int
    | Group of Shape list

type Box = { mutable Held: Item }

let item n = { Name = "item " + string n; Tags = [ string n; string (n * n) ] }

let fail (n: int) : Item =
    if n % 3 = 0 then failwith ("no item " + string n)
    item n

let both (a: Item) (b: Item) = a.Name + " and " + b.Name

/// the second argument raises while the first is already there
let attempt n =
    try
        both (item n) (fail n)
    with e ->
        e.Message

let rec describe shape =
    match shape with
    | Point -> "point"
    | Circle(c, r) when r > 2 -> "large circle at " + c.Name
    | Circle(c, _) -> "circle at " + c.Name
    | Group shapes -> "group of " + (shapes |> List.map describe |> String.concat ", ")

/// the last element: the array is read for its length while it is being indexed
let last (items: string[]) = items[items.Length - 1]

let shifted () =
    let items = [| for i in 1..8 -> string i |]
    // the ranges overlap, both ways
    System.Array.Copy(items, 0, items, 2, 5)
    let first = String.concat " " items
    System.Array.Copy(items, 3, items, 1, 5)
    first + " | " + String.concat " " items

let replaced () =
    let box = { Held = item 0 }
    let mutable seen = []

    for i in 1..20 do
        let before = box.Held
        box.Held <- { before with Name = before.Name + "." }
        box.Held <- if i % 2 = 0 then box.Held else before
        seen <- box.Held.Name :: seen

    box.Held <- box.Held
    box.Held.Name + " " + string seen.Length

let closures () =
    let shared = item 7
    let readers = [ for i in 1..3 -> fun () -> shared.Name + "/" + string i ]
    let mutable current = shared

    let swap () =
        let old = current
        current <- item (old.Tags.Length + current.Tags.Length)
        old.Name

    let a = swap ()
    let b = swap ()
    String.concat "; " [ for read in readers -> read () ] + "; " + a + "; " + b + "; " + current.Name

/// raised through several frames that each hold something, and raised again on the way
let rec deep n (held: Item) : string =
    if n = 0 then
        failwith held.Name
    else
        let mine = item n

        try
            deep (n - 1) mine + held.Name
        with e when n % 4 = 0 ->
            failwith (e.Message + " < " + mine.Name)

let interrupted () =
    let mutable total = 0

    for i in 1..30 do
        let kept = item i

        try
            let other = fail i
            total <- total + other.Tags.Length + kept.Tags.Length
        with _ ->
            total <- total - kept.Name.Length

    total

[<EntryPoint>]
let main _ =
    for i in 1..6 do
        printfn "%s" (attempt i)

    let c = item 3
    printfn "%s" (describe (Group [ Point; Circle(c, 1); Circle(c, 5); Group [ Circle(c, 3); Point ] ]))
    printfn "%s %s" (last [| "a"; "b"; c.Name |]) c.Name
    printfn "%s" (shifted ())
    printfn "%s" (replaced ())
    printfn "%s" (closures ())

    try
        printfn "%s" (deep 10 (item 99))
    with e ->
        printfn "%s" e.Message

    printfn "%d" (interrupted ())
    printfn "%A" (Array.create 3 c.Tags)
    0
