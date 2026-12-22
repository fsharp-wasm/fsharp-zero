/// FSharp.Core's `List` functions; iterative or tail recursive, so that long lists do not grow the stack.
module FSharp.Zero.Prelude.ListModule

open FSharp.Zero.Prelude

let private empty () = invalidArg "list" "The input list was empty."

let private notFound () =
    Wasm.keyNotFound "An index satisfying the predicate was not found in the collection."

let isEmpty (list: 'a list) = FSharpList.get_IsEmpty list
let length (list: 'a list) = FSharpList.get_Length list
let head (list: 'a list) = FSharpList.get_Head list
let tail (list: 'a list) = FSharpList.get_Tail list

let tryHead (list: 'a list) =
    match list with
    | x :: _ -> Some x
    | [] -> None

let rev (list: 'a list) =
    let mutable result = []

    for x in list do
        result <- x :: result

    result

let append (first: 'a list) (second: 'a list) =
    let mutable result = second

    for x in rev first do
        result <- x :: result

    result

let singleton (value: 'a) = [ value ]
let ofSeq (source: Sequence<'a>) = Sequences.toList source
let toSeq (list: 'a list) = Sequences.ofList list

let map (f: 'a -> 'b) (list: 'a list) =
    let mutable result = []

    for x in list do
        result <- f x :: result

    rev result

let mapi (f: int -> 'a -> 'b) (list: 'a list) =
    let mutable result = []
    let mutable i = 0

    for x in list do
        result <- f i x :: result
        i <- i + 1

    rev result

let map2 (f: 'a -> 'b -> 'c) (first: 'a list) (second: 'b list) =
    let rec go a b result =
        match a, b with
        | x :: a, y :: b -> go a b (f x y :: result)
        | [], [] -> rev result
        | _ -> invalidArg "list2" "The lists had different lengths."

    go first second []

let indexed (list: 'a list) = mapi (fun i x -> i, x) list

let iter (f: 'a -> unit) (list: 'a list) =
    for x in list do
        f x

let iteri (f: int -> 'a -> unit) (list: 'a list) =
    let mutable i = 0

    for x in list do
        f i x
        i <- i + 1

let iter2 (f: 'a -> 'b -> unit) (first: 'a list) (second: 'b list) =
    let rec go a b =
        match a, b with
        | x :: a, y :: b ->
            f x y
            go a b
        | [], [] -> ()
        | _ -> invalidArg "list2" "The lists had different lengths."

    go first second

let fold (f: 's -> 'a -> 's) (state: 's) (list: 'a list) =
    let mutable acc = state

    for x in list do
        acc <- f acc x

    acc

let foldBack (f: 'a -> 's -> 's) (list: 'a list) (state: 's) =
    let mutable acc = state

    for x in rev list do
        acc <- f x acc

    acc

let reduce (f: 'a -> 'a -> 'a) (list: 'a list) =
    match list with
    | x :: rest -> fold f x rest
    | [] -> empty ()

let scan (f: 's -> 'a -> 's) (state: 's) (list: 'a list) =
    let mutable acc = state
    let mutable result = [ state ]

    for x in list do
        acc <- f acc x
        result <- acc :: result

    rev result

let filter (f: 'a -> bool) (list: 'a list) =
    let mutable result = []

    for x in list do
        if f x then result <- x :: result

    rev result

let where (f: 'a -> bool) (list: 'a list) = filter f list

let choose (f: 'a -> 'b option) (list: 'a list) =
    let mutable result = []

    for x in list do
        match f x with
        | Some y -> result <- y :: result
        | None -> ()

    rev result

let partition (f: 'a -> bool) (list: 'a list) =
    let mutable yes = []
    let mutable no = []

    for x in list do
        if f x then yes <- x :: yes else no <- x :: no

    rev yes, rev no

let collect (f: 'a -> 'b list) (list: 'a list) =
    let mutable result = []

    for x in list do
        for y in f x do
            result <- y :: result

    rev result

let concat (lists: 'a list list) = collect id lists

let init (count: int) (f: int -> 'a) =
    if count < 0 then invalidArg "count" "The input must be non-negative."
    let mutable result = []

    for i in count - 1 .. -1 .. 0 do
        result <- f i :: result

    // the elements are made last to first; `List.init` calls in this order only for its result
    result

let replicate (count: int) (value: 'a) = init count (fun _ -> value)

let rec tryFind (f: 'a -> bool) (list: 'a list) =
    match list with
    | x :: rest -> if f x then Some x else tryFind f rest
    | [] -> None

let find (f: 'a -> bool) (list: 'a list) =
    match tryFind f list with
    | Some x -> x
    | None -> notFound ()

let rec tryPick (f: 'a -> 'b option) (list: 'a list) =
    match list with
    | x :: rest ->
        match f x with
        | None -> tryPick f rest
        | found -> found
    | [] -> None

let pick (f: 'a -> 'b option) (list: 'a list) =
    match tryPick f list with
    | Some x -> x
    | None -> notFound ()

let tryFindIndex (f: 'a -> bool) (list: 'a list) =
    let rec go i rest =
        match rest with
        | x :: rest -> if f x then Some i else go (i + 1) rest
        | [] -> None

    go 0 list

let findIndex (f: 'a -> bool) (list: 'a list) =
    match tryFindIndex f list with
    | Some i -> i
    | None -> notFound ()

let rec exists (f: 'a -> bool) (list: 'a list) =
    match list with
    | x :: rest -> f x || exists f rest
    | [] -> false

let rec forall (f: 'a -> bool) (list: 'a list) =
    match list with
    | x :: rest -> f x && forall f rest
    | [] -> true

let contains (value: 'a) (list: 'a list) = exists (fun x -> x = value) list

let rec private skipUpTo (n: int) (list: 'a list) =
    match list with
    | _ :: rest when n > 0 -> skipUpTo (n - 1) rest
    | _ -> list

let tryItem (index: int) (list: 'a list) =
    if index < 0 then None else tryHead (skipUpTo index list)

let item (index: int) (list: 'a list) =
    match tryItem index list with
    | Some x -> x
    | None -> invalidArg "index" "The index was outside the range of elements in the list."

let nth (list: 'a list) (index: int) = item index list

let tryLast (list: 'a list) = tryHead (rev list)

let last (list: 'a list) =
    match tryLast list with
    | Some x -> x
    | None -> empty ()

let private insufficient () =
    invalidOp "The input sequence has an insufficient number of elements."

let take (count: int) (list: 'a list) =
    let mutable result = []
    let mutable rest = list

    for _ in 1 .. count do
        match rest with
        | x :: more ->
            result <- x :: result
            rest <- more
        | [] -> insufficient ()

    rev result

let truncate (count: int) (list: 'a list) =
    let mutable result = []
    let mutable rest = list

    for _ in 1 .. count do
        match rest with
        | x :: more ->
            result <- x :: result
            rest <- more
        | [] -> ()

    rev result

let skip (count: int) (list: 'a list) =
    let mutable rest = list

    for _ in 1 .. count do
        match rest with
        | _ :: more -> rest <- more
        | [] -> insufficient ()

    rest

let splitAt (index: int) (list: 'a list) = take index list, skip index list

let rec takeWhile (f: 'a -> bool) (list: 'a list) =
    let mutable result = []
    let mutable rest = list

    while (match rest with
           | x :: _ -> f x
           | [] -> false) do
        result <- head rest :: result
        rest <- tail rest

    rev result

let rec skipWhile (f: 'a -> bool) (list: 'a list) =
    match list with
    | x :: rest when f x -> skipWhile f rest
    | _ -> list

let zip (first: 'a list) (second: 'b list) = map2 (fun a b -> a, b) first second

let unzip (list: ('a * 'b) list) =
    map (fun (a, _) -> a) list, map (fun (_, b) -> b) list

let pairwise (list: 'a list) =
    match list with
    | [] -> []
    | _ :: rest ->
        let mutable previous = list
        let mutable result = []

        for x in rest do
            result <- (head previous, x) :: result
            previous <- tail previous

        rev result

/// merge sort: stable
let sortWith (order: 'a -> 'a -> int) (list: 'a list) =
    let rec merge a b result =
        match a, b with
        | x :: ar, y :: br ->
            if order x y <= 0 then merge ar b (x :: result)
            else merge a br (y :: result)
        | [], rest
        | rest, [] -> append (rev result) rest

    let rec sort n (items: 'a list) =
        if n <= 1 then
            truncate n items
        else
            let half = n / 2
            merge (sort half items) (sort (n - half) (skip half items)) []

    sort (length list) list

let sort (list: 'a list) = sortWith compare list
let sortDescending (list: 'a list) = sortWith (fun a b -> compare b a) list
let sortBy (key: 'a -> 'k) (list: 'a list) = sortWith (fun a b -> compare (key a) (key b)) list
let sortByDescending (key: 'a -> 'k) (list: 'a list) = sortWith (fun a b -> compare (key b) (key a)) list

let distinctBy (key: 'a -> 'k) (list: 'a list) =
    let mutable seen: 'k list = []
    let mutable result = []

    for x in list do
        let k = key x

        if not (contains k seen) then
            seen <- k :: seen
            result <- x :: result

    rev result

let distinct (list: 'a list) = distinctBy id list

let groupBy (key: 'a -> 'k) (list: 'a list) =
    let keys = distinct (map key list)
    map (fun k -> k, filter (fun x -> key x = k) list) keys

let countBy (key: 'a -> 'k) (list: 'a list) =
    map (fun (k, items) -> k, length items) (groupBy key list)

let max (list: 'a list) = reduce (fun a b -> if a < b then b else a) list
let min (list: 'a list) = reduce (fun a b -> if a < b then a else b) list

let maxBy (key: 'a -> 'k) (list: 'a list) =
    reduce (fun a b -> if key a < key b then b else a) list

let minBy (key: 'a -> 'k) (list: 'a list) =
    reduce (fun a b -> if key b < key a then b else a) list

let inline sum (list: ^T list) =
    let mutable acc = Wasm.zero< ^T > ()

    for x in list do
        acc <- acc + x

    acc

let inline sumBy (f: 'a -> ^U) (list: 'a list) =
    let mutable acc = Wasm.zero< ^U > ()

    for x in list do
        acc <- acc + f x

    acc

let toArray (list: 'a list) =
    let result = Array.zeroCreate<'a> (length list)
    let mutable i = 0

    for x in list do
        result.[i] <- x
        i <- i + 1

    result

let ofArray (array: 'a[]) =
    let mutable result = []

    for i in array.Length - 1 .. -1 .. 0 do
        result <- array.[i] :: result

    result
