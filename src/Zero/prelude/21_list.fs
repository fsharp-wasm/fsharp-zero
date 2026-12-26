/// FSharp.Core's `List` functions; iterative or tail recursive, so that long lists do not grow the stack.
module FSharp.Zero.Prelude.ListModule

open FSharp.Zero.Prelude

let private emptyInput () = invalidArg "list" "The input list was empty."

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

/// a list built front to back: every cell is made once
[<Sealed>]
type private Builder<'a>() =
    let mutable first: 'a list = []
    let mutable last: 'a list = []

    /// takes a list of one as the next cell
    member _.Link(cell: 'a list) =
        if last.IsEmpty then first <- cell else Wasm.setTail last cell

        last <- cell

    member this.Add(value: 'a) = this.Link [ value ]

    /// ends the list with `rest`, which is shared and not copied
    member _.Close(rest: 'a list) : 'a list =
        if last.IsEmpty then
            rest
        else
            Wasm.setTail last rest
            first

// The functions that give a list of what they read walk it with `match` and make each cell in the same function
// (`Link`, not `Add`): natively the cell just taken apart is then built into again, where nothing else holds the list.

let rev (list: 'a list) =
    let rec go result list =
        match list with
        | x :: rest -> go (x :: result) rest
        | [] -> result

    go [] list

let append (first: 'a list) (second: 'a list) =
    let result = Builder<'a>()

    let rec go list =
        match list with
        | x :: rest ->
            result.Link [ x ]
            go rest
        | [] -> result.Close second

    go first

let singleton (value: 'a) = [ value ]
let ofSeq (source: Sequence<'a>) = Sequences.toList source
let toSeq (list: 'a list) = Sequences.ofList list

let map (f: 'a -> 'b) (list: 'a list) =
    let result = Builder<'b>()

    let rec go list =
        match list with
        | x :: rest ->
            result.Link [ f x ]
            go rest
        | [] -> result.Close []

    go list

let mapi (f: int -> 'a -> 'b) (list: 'a list) =
    let result = Builder<'b>()

    let rec go i list =
        match list with
        | x :: rest ->
            result.Link [ f i x ]
            go (i + 1) rest
        | [] -> result.Close []

    go 0 list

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
    | [] -> emptyInput ()

let scan (f: 's -> 'a -> 's) (state: 's) (list: 'a list) =
    let mutable acc = state
    let mutable result = [ state ]

    for x in list do
        acc <- f acc x
        result <- acc :: result

    rev result

let filter (f: 'a -> bool) (list: 'a list) =
    let result = Builder<'a>()

    let rec go list =
        match list with
        | x :: rest ->
            if f x then result.Link [ x ]
            go rest
        | [] -> result.Close []

    go list

let where (f: 'a -> bool) (list: 'a list) = filter f list

let choose (f: 'a -> 'b option) (list: 'a list) =
    let result = Builder<'b>()

    let rec go list =
        match list with
        | x :: rest ->
            match f x with
            | Some y -> result.Link [ y ]
            | None -> ()

            go rest
        | [] -> result.Close []

    go list

let partition (f: 'a -> bool) (list: 'a list) =
    let mutable yes = []
    let mutable no = []

    for x in list do
        if f x then yes <- x :: yes else no <- x :: no

    rev yes, rev no

let collect (f: 'a -> 'b list) (list: 'a list) =
    let result = Builder<'b>()

    for x in list do
        for y in f x do
            result.Add y

    result.Close []

let concat (lists: Sequence<'a list>) = collect id (Sequences.toList lists)

let init (count: int) (f: int -> 'a) =
    if count < 0 then invalidArg "count" "The input must be non-negative."
    let result = Builder<'a>()

    for i in 0 .. count - 1 do
        result.Add(f i)

    result.Close []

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
    | None -> emptyInput ()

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

/// `list.[first .. last]`: what of that range the list has
let slice (list: 'a list) (first: int option) (last: int option) : 'a list =
    let first = max 0 (defaultArg first 0)
    let mutable rest = list
    let mutable at = 0

    while at < first && not rest.IsEmpty do
        rest <- rest.Tail
        at <- at + 1

    match last with
    | None -> rest
    | Some last -> truncate (last - first + 1) rest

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
    let items = Array.zeroCreate<'a> (length list)
    let mutable at = 0

    for x in list do
        items.[at] <- x
        at <- at + 1

    let sorted = Sorting.merge order items
    let mutable result = []

    for i in sorted.Length - 1 .. -1 .. 0 do
        result <- sorted.[i] :: result

    result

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
        acc <- Checked.(+) acc x

    acc

let inline sumBy (f: 'a -> ^U) (list: 'a list) =
    let mutable acc = Wasm.zero< ^U > ()

    for x in list do
        acc <- Checked.(+) acc (f x)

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

let empty<'a> : 'a list = []

let rangeInt32 (first: int) (step: int) (last: int) : int list =
    let mutable result = []

    for k in IntRanges.count first step last - 1 .. -1 .. 0 do
        result <- (first + k * step) :: result

    result

let exactlyOne (list: 'a list) =
    match list with
    | [ x ] -> x
    | [] -> invalidArg "source" "The input sequence was empty."
    | _ -> invalidArg "source" "The input sequence contains more than one element."

let tryExactlyOne (list: 'a list) =
    match list with
    | [ x ] -> Some x
    | _ -> None

let inline average (list: ^T list) =
    if isEmpty list then invalidArg "source" "The input sequence was empty."
    Wasm.divideByInt (sum list) (length list)

let inline averageBy (f: 'a -> ^U) (list: 'a list) =
    if isEmpty list then invalidArg "source" "The input sequence was empty."
    Wasm.divideByInt (sumBy f list) (length list)

let iteri2 (f: int -> 'a -> 'b -> unit) (first: 'a list) (second: 'b list) =
    let mutable i = 0

    iter2
        (fun a b ->
            f i a b
            i <- i + 1)
        first
        second

let fold2 (f: 's -> 'a -> 'b -> 's) (state: 's) (first: 'a list) (second: 'b list) =
    let mutable acc = state
    iter2 (fun a b -> acc <- f acc a b) first second
    acc

let zip3 (first: 'a list) (second: 'b list) (third: 'c list) =
    map2 (fun (a, b) c -> a, b, c) (zip first second) third

let map3 (f: 'a -> 'b -> 'c -> 'd) (first: 'a list) (second: 'b list) (third: 'c list) =
    map (fun (a, b, c) -> f a b c) (zip3 first second third)

let unzip3 (list: ('a * 'b * 'c) list) =
    map (fun (a, _, _) -> a) list, map (fun (_, b, _) -> b) list, map (fun (_, _, c) -> c) list

let mapi2 (f: int -> 'a -> 'b -> 'c) (first: 'a list) (second: 'b list) =
    mapi (fun i (a, b) -> f i a b) (zip first second)

let foldBack2 (f: 'a -> 'b -> 's -> 's) (first: 'a list) (second: 'b list) (state: 's) =
    foldBack (fun (a, b) acc -> f a b acc) (zip first second) state

let exists2 (f: 'a -> 'b -> bool) (first: 'a list) (second: 'b list) =
    exists (fun (a, b) -> f a b) (zip first second)

let forall2 (f: 'a -> 'b -> bool) (first: 'a list) (second: 'b list) =
    forall (fun (a, b) -> f a b) (zip first second)

let compareWith (order: 'a -> 'a -> int) (first: 'a list) (second: 'a list) =
    let rec go a b =
        match a, b with
        | x :: a, y :: b ->
            let c = order x y
            if c <> 0 then c else go a b
        | [], [] -> 0
        | [], _ -> -1
        | _ -> 1

    go first second

let mapFold (f: 's -> 'a -> 'b * 's) (state: 's) (list: 'a list) =
    let mutable acc = state

    let mapped =
        map
            (fun x ->
                let y, next = f acc x
                acc <- next
                y)
            list

    mapped, acc

let mapFoldBack (f: 'a -> 's -> 'b * 's) (list: 'a list) (state: 's) =
    let mapped, final = mapFold (fun acc x -> f x acc) state (rev list)
    rev mapped, final

let scanBack (f: 'a -> 's -> 's) (list: 'a list) (state: 's) =
    fold (fun acc x -> f x (head acc) :: acc) [ state ] (rev list)

let reduceBack (f: 'a -> 'a -> 'a) (list: 'a list) =
    match rev list with
    | x :: rest -> fold (fun acc y -> f y acc) x rest
    | [] -> emptyInput ()

let findBack (f: 'a -> bool) (list: 'a list) = find f (rev list)
let tryFindBack (f: 'a -> bool) (list: 'a list) = tryFind f (rev list)

let tryFindIndexBack (f: 'a -> bool) (list: 'a list) =
    match tryFindIndex f (rev list) with
    | Some i -> Some(length list - 1 - i)
    | None -> None

let findIndexBack (f: 'a -> bool) (list: 'a list) =
    match tryFindIndexBack f list with
    | Some i -> i
    | None -> notFound ()

let unfold (f: 's -> ('a * 's) option) (seed: 's) =
    let mutable state = seed
    let mutable result = []
    let mutable more = true

    while more do
        match f state with
        | Some(x, next) ->
            result <- x :: result
            state <- next
        | None -> more <- false

    rev result

let chunkBySize (size: int) (list: 'a list) =
    if size <= 0 then invalidArg "chunkSize" "The input must be positive."

    unfold
        (fun rest ->
            if isEmpty rest then
                None
            else
                let chunk = truncate size rest
                Some(chunk, skip (length chunk) rest))
        list

let splitInto (count: int) (list: 'a list) =
    if count <= 0 then invalidArg "count" "The input must be positive."
    let n = length list
    let parts = if n < count then n else count
    let mutable rest = list
    let mutable result = []

    // the first `n % parts` chunks take one element more
    for i in 0 .. parts - 1 do
        let size = n / parts + (if i < n % parts then 1 else 0)
        result <- take size rest :: result
        rest <- skip size rest

    rev result

let windowed (size: int) (list: 'a list) =
    if size <= 0 then invalidArg "windowSize" "The input must be positive."
    let n = length list
    let mutable rest = list
    let mutable result = []

    for _ in size .. n do
        result <- take size rest :: result
        rest <- tail rest

    rev result

let allPairs (first: 'a list) (second: 'b list) =
    collect (fun a -> map (fun b -> a, b) second) first

let except (excluded: Sequence<'a>) (list: 'a list) =
    let without = Sequences.toList excluded
    filter (fun x -> not (contains x without)) (distinct list)

let private indexError () =
    invalidArg "index" "index must be within bounds of the list"

let private at (index: int) (upTo: int) (list: 'a list) =
    if index < 0 || index > length list - upTo then indexError ()
    take index list, skip index list

let insertManyAt (index: int) (values: Sequence<'a>) (list: 'a list) =
    let before, after = at index 0 list
    append before (append (Sequences.toList values) after)

let insertAt (index: int) (value: 'a) (list: 'a list) =
    let before, after = at index 0 list
    append before (value :: after)

let removeManyAt (index: int) (count: int) (list: 'a list) =
    let before, after = at index count list
    append before (skip count after)

let removeAt (index: int) (list: 'a list) = removeManyAt index 1 list

let updateAt (index: int) (value: 'a) (list: 'a list) =
    let before, after = at index 1 list
    append before (value :: tail after)

let transpose (lists: Sequence<'a list>) =
    let rows = Sequences.toList lists

    match rows with
    | [] -> []
    | first :: _ ->
        let width = length first

        if exists (fun row -> length row <> width) rows then
            invalidArg "lists" "The lists had different lengths."

        init width (fun i -> map (item i) rows)
