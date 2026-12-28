// native: reuses
// a cell taken apart is built into again when nothing else holds it.  A shared one must stay what it was, whatever
// path the program takes between the two
type Tree =
    | Leaf
    | Node of Tree * string * Tree

let show list = String.concat "," (List.map string list)

/// in place when the list is its own
let rec inc list =
    match list with
    | [] -> []
    | x :: rest -> x + 1 :: inc rest

/// the cell is carried over a tail call
let rec reverse (acc: int list) list =
    match list with
    | x :: rest -> reverse (x :: acc) rest
    | [] -> acc

/// one branch builds, the other does not
let rec evens list =
    match list with
    | [] -> []
    | x :: rest -> if x % 2 = 0 then x :: evens rest else evens rest

/// the whole cell is used after it was taken apart
let rec bump list =
    match list with
    | [] -> []
    | x :: rest -> if x = 0 then list else (x + 1) :: bump rest

/// raises between taking a cell apart and building into it
let rec upTo limit list =
    match list with
    | [] -> []
    | x :: rest -> if x = limit then failwith ("reached " + string x) else x :: upTo limit rest

let rec insert (key: string) tree =
    match tree with
    | Leaf -> Node(Leaf, key, Leaf)
    | Node(l, k, r) ->
        if key < k then Node(insert key l, k, r)
        elif key > k then Node(l, k, insert key r)
        else Node(l, key, r)

let rec keys tree =
    match tree with
    | Leaf -> []
    | Node(l, k, r) -> keys l @ (k :: keys r)

let swap pair =
    let a, b = pair
    b, a

/// the argument is only looked at, and made for the call
let rec total list =
    match list with
    | [] -> 0
    | x :: rest -> x + total rest

let firstName (names: string list) =
    match names with
    | name :: _ -> name
    | [] -> "nobody"

let keeper (list: int list) = fun () -> total list

[<EntryPoint>]
let main _ =
    let mutable own = [ 1 .. 6 ]

    for _ in 1 .. 3 do
        own <- inc own

    printfn "%s" (show own)

    let shared = [ 1 .. 6 ]
    printfn "%s then %s" (show (inc shared)) (show shared)
    printfn "%s then %s" (show (reverse [] shared)) (show shared)
    printfn "%s" (show (evens (inc shared)))
    printfn "%s %s" (show (bump [ 1; 2; 0; 3 ])) (show (bump shared))

    let mutable kept = [ 1 .. 5 ]

    try
        kept <- upTo 4 kept
    with e ->
        printfn "%s, still %s" e.Message (show kept)

    try
        printfn "%s" (show (upTo 2 (inc [ 0; 1; 2 ])))
    with e ->
        printfn "%s" e.Message

    let mutable tree = Leaf

    for word in [ "m"; "c"; "x"; "a"; "d"; "m" ] do
        tree <- insert word tree

    let before = tree
    tree <- insert "b" tree
    printfn "%s | %s" (String.concat "" (keys before)) (String.concat "" (keys tree))

    let mutable pair = ("left", "right")

    for _ in 1 .. 3 do
        pair <- swap pair

    printfn "%A" pair

    let mutable twice = [ 1; 2 ]
    twice <- (if total twice > 0 then inc twice @ twice else twice)
    printfn "%s" (show twice)

    printfn "%d %d" (total (inc [ 1; 2; 3 ])) (total shared)
    printfn "%s" (firstName [ "a" + string (total shared) ])

    let later = keeper (inc shared)
    printfn "%d" (later ())
    0
