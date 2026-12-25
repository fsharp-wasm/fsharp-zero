/// FSharp.Core's `Array` functions.  `zeroCreate`, `length`, `get` and `set` are the machine's own.
module FSharp.Zero.Prelude.ArrayModule

open FSharp.Zero.Prelude

let private emptyInput () = invalidArg "array" "The input array was empty."

let init (count: int) (f: int -> 'a) =
    if count < 0 then invalidArg "count" "The input must be non-negative."
    let result = Array.zeroCreate<'a> count

    for i in 0 .. count - 1 do
        result.[i] <- f i

    result

let create (count: int) (value: 'a) = init count (fun _ -> value)
let empty<'a> : 'a[] = Array.zeroCreate<'a> 0
let singleton (value: 'a) = create 1 value
let isEmpty (array: 'a[]) = array.Length = 0
let ofSeq (source: Sequence<'a>) = Sequences.toArray source
let toSeq (array: 'a[]) = Sequences.ofArray array

let blit (source: 'a[]) (sourceIndex: int) (target: 'a[]) (targetIndex: int) (count: int) =
    if sourceIndex < targetIndex then
        for i in count - 1 .. -1 .. 0 do
            target.[targetIndex + i] <- source.[sourceIndex + i]
    else
        for i in 0 .. count - 1 do
            target.[targetIndex + i] <- source.[sourceIndex + i]

let sub (array: 'a[]) (start: int) (count: int) = init count (fun i -> array.[start + i])
let copy (array: 'a[]) = sub array 0 array.Length

let fill (array: 'a[]) (start: int) (count: int) (value: 'a) =
    for i in start .. start + count - 1 do
        array.[i] <- value

let map (f: 'a -> 'b) (array: 'a[]) =
    let result = Array.zeroCreate<'b> array.Length

    for i in 0 .. array.Length - 1 do
        result.[i] <- f array.[i]

    result
let mapi (f: int -> 'a -> 'b) (array: 'a[]) = init array.Length (fun i -> f i array.[i])
let indexed (array: 'a[]) = init array.Length (fun i -> i, array.[i])

let iter (f: 'a -> unit) (array: 'a[]) =
    for i in 0 .. array.Length - 1 do
        f array.[i]

let iteri (f: int -> 'a -> unit) (array: 'a[]) =
    for i in 0 .. array.Length - 1 do
        f i array.[i]

let fold (f: 's -> 'a -> 's) (state: 's) (array: 'a[]) =
    let mutable acc = state

    for i in 0 .. array.Length - 1 do
        acc <- f acc array.[i]

    acc

let foldBack (f: 'a -> 's -> 's) (array: 'a[]) (state: 's) =
    let mutable acc = state

    for i in array.Length - 1 .. -1 .. 0 do
        acc <- f array.[i] acc

    acc

let reduce (f: 'a -> 'a -> 'a) (array: 'a[]) =
    if array.Length = 0 then emptyInput ()
    let mutable acc = array.[0]

    for i in 1 .. array.Length - 1 do
        acc <- f acc array.[i]

    acc

let rev (array: 'a[]) = init array.Length (fun i -> array.[array.Length - 1 - i])
let toList (array: 'a[]) = ListModule.ofArray array
let ofList (list: 'a list) = ListModule.toArray list

let rangeInt32 (first: int) (step: int) (last: int) : int[] =
    let result = Array.zeroCreate<int> (IntRanges.count first step last)

    for i in 0 .. result.Length - 1 do
        result.[i] <- first + i * step

    result

let append (first: 'a[]) (second: 'a[]) =
    let result = Array.zeroCreate<'a> (first.Length + second.Length)
    blit first 0 result 0 first.Length
    blit second 0 result first.Length second.Length
    result

let choose (f: 'a -> 'b option) (array: 'a[]) =
    let kept = Array.zeroCreate<'b> array.Length
    let mutable count = 0

    for x in array do
        match f x with
        | Some y ->
            kept.[count] <- y
            count <- count + 1
        | None -> ()

    if count = kept.Length then kept else sub kept 0 count

let filter (f: 'a -> bool) (array: 'a[]) =
    let kept = Array.zeroCreate<'a> array.Length
    let mutable count = 0

    for x in array do
        if f x then
            kept.[count] <- x
            count <- count + 1

    if count = kept.Length then kept else sub kept 0 count

let where (f: 'a -> bool) (array: 'a[]) = filter f array
let collect (f: 'a -> 'b[]) (array: 'a[]) = ofList (ListModule.collect (fun x -> toList (f x)) (toList array))
let concat (arrays: Sequence<'a[]>) =
    ofList (ListModule.collect toList (Sequences.toList arrays))
let partition (f: 'a -> bool) (array: 'a[]) = filter f array, filter (fun x -> not (f x)) array

let tryFindIndex (f: 'a -> bool) (array: 'a[]) =
    let mutable i = 0

    while i < array.Length && not (f array.[i]) do
        i <- i + 1

    if i < array.Length then Some i else None

let findIndex (f: 'a -> bool) (array: 'a[]) =
    match tryFindIndex f array with
    | Some i -> i
    | None -> Wasm.keyNotFound "An index satisfying the predicate was not found in the collection."

let tryFind (f: 'a -> bool) (array: 'a[]) =
    match tryFindIndex f array with
    | Some i -> Some array.[i]
    | None -> None

let find (f: 'a -> bool) (array: 'a[]) = array.[findIndex f array]
let exists (f: 'a -> bool) (array: 'a[]) = OptionModule.isSome (tryFindIndex f array)
let forall (f: 'a -> bool) (array: 'a[]) = not (exists (fun x -> not (f x)) array)
let contains (value: 'a) (array: 'a[]) = exists (fun x -> x = value) array
let zip (first: 'a[]) (second: 'b[]) = init first.Length (fun i -> first.[i], second.[i])

let sortWith (order: 'a -> 'a -> int) (array: 'a[]) = Sorting.merge order (copy array)

let sort (array: 'a[]) = sortWith compare array
let sortDescending (array: 'a[]) = sortWith (fun a b -> compare b a) array
let sortBy (key: 'a -> 'k) (array: 'a[]) = sortWith (fun a b -> compare (key a) (key b)) array
let sortByDescending (key: 'a -> 'k) (array: 'a[]) = sortWith (fun a b -> compare (key b) (key a)) array

let sortInPlace (array: 'a[]) =
    let sorted = sort array
    blit sorted 0 array 0 array.Length

let distinct (array: 'a[]) = ofList (ListModule.distinct (toList array))

let groupBy (key: 'a -> 'k) (array: 'a[]) =
    ofList (ListModule.map (fun (k, items) -> k, ofList items) (ListModule.groupBy key (toList array)))

let countBy (key: 'a -> 'k) (array: 'a[]) = ofList (ListModule.countBy key (toList array))
let tryHead (array: 'a[]) = if array.Length = 0 then None else Some array.[0]
let head (array: 'a[]) = if array.Length = 0 then emptyInput () else array.[0]
let tryLast (array: 'a[]) = if array.Length = 0 then None else Some array.[array.Length - 1]
let last (array: 'a[]) = if array.Length = 0 then emptyInput () else array.[array.Length - 1]
let item (index: int) (array: 'a[]) = array.[index]
let tryItem (index: int) (array: 'a[]) = if index < 0 || index >= array.Length then None else Some array.[index]
let tail (array: 'a[]) = if array.Length = 0 then emptyInput () else sub array 1 (array.Length - 1)
let skip (count: int) (array: 'a[]) = ofList (ListModule.skip count (toList array))
let take (count: int) (array: 'a[]) = ofList (ListModule.take count (toList array))
let truncate (count: int) (array: 'a[]) = ofList (ListModule.truncate count (toList array))
let scan (f: 's -> 'a -> 's) (state: 's) (array: 'a[]) = ofList (ListModule.scan f state (toList array))
let pairwise (array: 'a[]) = ofList (ListModule.pairwise (toList array))
let map2 (f: 'a -> 'b -> 'c) (first: 'a[]) (second: 'b[]) =
    if first.Length <> second.Length then invalidArg "array2" "The arrays have different lengths."
    init first.Length (fun i -> f first.[i] second.[i])

let distinctBy (key: 'a -> 'k) (array: 'a[]) = ofList (ListModule.distinctBy key (toList array))
let maxBy (key: 'a -> 'k) (array: 'a[]) = reduce (fun a b -> if key a < key b then b else a) array
let minBy (key: 'a -> 'k) (array: 'a[]) = reduce (fun a b -> if key b < key a then b else a) array
let tryPick (f: 'a -> 'b option) (array: 'a[]) = ListModule.tryPick f (toList array)
let pick (f: 'a -> 'b option) (array: 'a[]) = ListModule.pick f (toList array)
let reduceBack (f: 'a -> 'a -> 'a) (array: 'a[]) =
    let mutable acc = last array

    for i in array.Length - 2 .. -1 .. 0 do
        acc <- f array.[i] acc

    acc

let max (array: 'a[]) = reduce (fun a b -> if a < b then b else a) array
let min (array: 'a[]) = reduce (fun a b -> if a < b then a else b) array

let inline sum (array: ^T[]) =
    let mutable acc = Wasm.zero< ^T > ()

    for i in 0 .. array.Length - 1 do
        acc <- Checked.(+) acc array.[i]

    acc

let inline sumBy (f: 'a -> ^U) (array: 'a[]) =
    let mutable acc = Wasm.zero< ^U > ()

    for i in 0 .. array.Length - 1 do
        acc <- Checked.(+) acc (f array.[i])

    acc

// ── what the list functions define ────────────────────────────────────────────

let private pairs (first: 'a[]) (second: 'b[]) =
    if first.Length <> second.Length then invalidArg "array2" "The arrays have different lengths."
    ListModule.zip (toList first) (toList second)

let private lists (chunks: 'a list list) = ofList (ListModule.map ofList chunks)

let replicate (count: int) (value: 'a) = create count value
let exactlyOne (array: 'a[]) = ListModule.exactlyOne (toList array)
let tryExactlyOne (array: 'a[]) = ListModule.tryExactlyOne (toList array)
let inline average (array: ^T[]) =
    if array.Length = 0 then invalidArg "array" "The input array was empty."
    Wasm.divideByInt (sum array) array.Length

let inline averageBy (f: 'a -> ^U) (array: 'a[]) =
    if array.Length = 0 then invalidArg "array" "The input array was empty."
    Wasm.divideByInt (sumBy f array) array.Length

let iter2 (f: 'a -> 'b -> unit) (first: 'a[]) (second: 'b[]) =
    ListModule.iter (fun (a, b) -> f a b) (pairs first second)

let iteri2 (f: int -> 'a -> 'b -> unit) (first: 'a[]) (second: 'b[]) =
    ListModule.iteri (fun i (a, b) -> f i a b) (pairs first second)

let fold2 (f: 's -> 'a -> 'b -> 's) (state: 's) (first: 'a[]) (second: 'b[]) =
    ListModule.fold (fun acc (a, b) -> f acc a b) state (pairs first second)

let foldBack2 (f: 'a -> 'b -> 's -> 's) (first: 'a[]) (second: 'b[]) (state: 's) =
    ListModule.foldBack (fun (a, b) acc -> f a b acc) (pairs first second) state

let exists2 (f: 'a -> 'b -> bool) (first: 'a[]) (second: 'b[]) =
    ListModule.exists (fun (a, b) -> f a b) (pairs first second)

let forall2 (f: 'a -> 'b -> bool) (first: 'a[]) (second: 'b[]) =
    ListModule.forall (fun (a, b) -> f a b) (pairs first second)

let mapi2 (f: int -> 'a -> 'b -> 'c) (first: 'a[]) (second: 'b[]) =
    ofList (ListModule.mapi (fun i (a, b) -> f i a b) (pairs first second))

let zip3 (first: 'a[]) (second: 'b[]) (third: 'c[]) =
    ofList (ListModule.zip3 (toList first) (toList second) (toList third))

let map3 (f: 'a -> 'b -> 'c -> 'd) (first: 'a[]) (second: 'b[]) (third: 'c[]) =
    ofList (ListModule.map3 f (toList first) (toList second) (toList third))

let unzip (array: ('a * 'b)[]) = map (fun (a, _) -> a) array, map (fun (_, b) -> b) array
let unzip3 (array: ('a * 'b * 'c)[]) =
    map (fun (a, _, _) -> a) array, map (fun (_, b, _) -> b) array, map (fun (_, _, c) -> c) array

let compareWith (order: 'a -> 'a -> int) (first: 'a[]) (second: 'a[]) =
    ListModule.compareWith order (toList first) (toList second)

let mapFold (f: 's -> 'a -> 'b * 's) (state: 's) (array: 'a[]) =
    let mapped, final = ListModule.mapFold f state (toList array)
    ofList mapped, final

let mapFoldBack (f: 'a -> 's -> 'b * 's) (array: 'a[]) (state: 's) =
    let mapped, final = ListModule.mapFoldBack f (toList array) state
    ofList mapped, final

let scanBack (f: 'a -> 's -> 's) (array: 'a[]) (state: 's) = ofList (ListModule.scanBack f (toList array) state)
let reduceBy (f: 'a -> 'a -> 'a) (array: 'a[]) = reduce f array
let findBack (f: 'a -> bool) (array: 'a[]) = ListModule.findBack f (toList array)
let tryFindBack (f: 'a -> bool) (array: 'a[]) = ListModule.tryFindBack f (toList array)
let findIndexBack (f: 'a -> bool) (array: 'a[]) = ListModule.findIndexBack f (toList array)
let tryFindIndexBack (f: 'a -> bool) (array: 'a[]) = ListModule.tryFindIndexBack f (toList array)
let takeWhile (f: 'a -> bool) (array: 'a[]) = ofList (ListModule.takeWhile f (toList array))
let skipWhile (f: 'a -> bool) (array: 'a[]) = ofList (ListModule.skipWhile f (toList array))
let splitAt (index: int) (array: 'a[]) =
    let before, after = ListModule.splitAt index (toList array)
    ofList before, ofList after

let unfold (f: 's -> ('a * 's) option) (seed: 's) = ofList (ListModule.unfold f seed)
let chunkBySize (size: int) (array: 'a[]) = lists (ListModule.chunkBySize size (toList array))
let splitInto (count: int) (array: 'a[]) = lists (ListModule.splitInto count (toList array))
let windowed (size: int) (array: 'a[]) = lists (ListModule.windowed size (toList array))
let allPairs (first: 'a[]) (second: 'b[]) = ofList (ListModule.allPairs (toList first) (toList second))
let except (excluded: Sequence<'a>) (array: 'a[]) = ofList (ListModule.except excluded (toList array))
let insertAt (index: int) (value: 'a) (array: 'a[]) = ofList (ListModule.insertAt index value (toList array))
let insertManyAt (index: int) (values: Sequence<'a>) (array: 'a[]) =
    ofList (ListModule.insertManyAt index values (toList array))

let removeAt (index: int) (array: 'a[]) = ofList (ListModule.removeAt index (toList array))
let removeManyAt (index: int) (count: int) (array: 'a[]) =
    ofList (ListModule.removeManyAt index count (toList array))

let updateAt (index: int) (value: 'a) (array: 'a[]) = ofList (ListModule.updateAt index value (toList array))
let transpose (arrays: Sequence<'a[]>) =
    lists (ListModule.transpose (Sequences.ofList (ListModule.map toList (Sequences.toList arrays))))

let sortInPlaceBy (key: 'a -> 'k) (array: 'a[]) =
    let sorted = sortBy key array
    blit sorted 0 array 0 array.Length

let sortInPlaceWith (order: 'a -> 'a -> int) (array: 'a[]) =
    let sorted = sortWith order array
    blit sorted 0 array 0 array.Length
