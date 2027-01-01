// what `--explain` says of each cell: built in place, counted and why not better, or watched for cycles
// native: reuses
// native: explains rung 5 in place
// native: explains handed over to `Add`, not only lent to it
// native: explains is used again after it is taken apart
// native: explains stored in `Cache.Last`
// native: explains its type can reach itself, Ring.Next
module Demo

type Cache = { mutable Last: int option }
type Ring = { Id: int; mutable Next: Ring option }

/// the list is this function's own: each cell is built where the one read was
let rec bump (items: int list) =
    match items with
    | [] -> []
    | x :: rest -> x + 1 :: bump rest

/// the caller keeps the list: the cells are offered, and new ones are made as it is shared when the program runs
let rec copied (items: int list) =
    match items with
    | [] -> []
    | x :: rest -> x :: copied rest

[<EntryPoint>]
let main _ =
    let cache = { Last = None }
    let seen = System.Collections.Generic.Dictionary<int, int * int>()
    let items = [ 1; 2; 3 ]
    let twin = copied items

    for x in bump twin do
        cache.Last <- Some x
        seen.Add(x, (x, x * x))

    let ring = { Id = 1; Next = None }
    ring.Next <- Some ring
    printfn "%A %A %d %d" cache.Last items seen.Count ring.Id
    0
