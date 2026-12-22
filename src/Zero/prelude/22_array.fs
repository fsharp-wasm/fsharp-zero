/// FSharp.Core's `Array` functions.  `zeroCreate`, `length`, `get` and `set` are the machine's own.
module FSharp.Zero.Prelude.ArrayModule

open FSharp.Zero.Prelude

let private empty () = invalidArg "array" "The input array was empty."

let init (count: int) (f: int -> 'a) =
    if count < 0 then invalidArg "count" "The input must be non-negative."
    let result = Array.zeroCreate<'a> count

    for i in 0 .. count - 1 do
        result.[i] <- f i

    result

let create (count: int) (value: 'a) = init count (fun _ -> value)
let empty'<'a> () = Array.zeroCreate<'a> 0
let singleton (value: 'a) = create 1 value
let isEmpty (array: 'a[]) = array.Length = 0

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

let map (f: 'a -> 'b) (array: 'a[]) = init array.Length (fun i -> f array.[i])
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
    if array.Length = 0 then empty ()
    let mutable acc = array.[0]

    for i in 1 .. array.Length - 1 do
        acc <- f acc array.[i]

    acc

let rev (array: 'a[]) = init array.Length (fun i -> array.[array.Length - 1 - i])
let toList (array: 'a[]) = ListModule.ofArray array
let ofList (list: 'a list) = ListModule.toArray list

let append (first: 'a[]) (second: 'a[]) =
    let result = Array.zeroCreate<'a> (first.Length + second.Length)
    blit first 0 result 0 first.Length
    blit second 0 result first.Length second.Length
    result

let choose (f: 'a -> 'b option) (array: 'a[]) =
    ofList (ListModule.choose f (toList array))

let filter (f: 'a -> bool) (array: 'a[]) =
    ofList (ListModule.filter f (toList array))

let where (f: 'a -> bool) (array: 'a[]) = filter f array
let collect (f: 'a -> 'b[]) (array: 'a[]) = ofList (ListModule.collect (fun x -> toList (f x)) (toList array))
let concat (arrays: 'a[] list) = ofList (ListModule.collect toList arrays)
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

let sortWith (order: 'a -> 'a -> int) (array: 'a[]) =
    ofList (ListModule.sortWith order (toList array))

let sort (array: 'a[]) = sortWith compare array
let sortDescending (array: 'a[]) = sortWith (fun a b -> compare b a) array
let sortBy (key: 'a -> 'k) (array: 'a[]) = sortWith (fun a b -> compare (key a) (key b)) array
let sortByDescending (key: 'a -> 'k) (array: 'a[]) = sortWith (fun a b -> compare (key b) (key a)) array

let sortInPlace (array: 'a[]) =
    let sorted = sort array
    blit sorted 0 array 0 array.Length

let distinct (array: 'a[]) = ofList (ListModule.distinct (toList array))

let max (array: 'a[]) = reduce (fun a b -> if a < b then b else a) array
let min (array: 'a[]) = reduce (fun a b -> if a < b then a else b) array

let inline sum (array: ^T[]) =
    let mutable acc = Wasm.zero< ^T > ()

    for i in 0 .. array.Length - 1 do
        acc <- acc + array.[i]

    acc

let inline sumBy (f: 'a -> ^U) (array: 'a[]) =
    let mutable acc = Wasm.zero< ^U > ()

    for i in 0 .. array.Length - 1 do
        acc <- acc + f array.[i]

    acc
