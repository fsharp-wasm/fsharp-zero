/// FSharp.Core's `Seq` functions, and the helpers sequence expressions are made of.  Lazy, as in FSharp.Core.
namespace FSharp.Zero.Prelude

module SeqModule =
    let empty<'a> : Sequence<'a> = Sequences.make (fun () -> fun () -> None)

    let singleton (value: 'a) =
        Sequences.make (fun () ->
            let taken = ref false

            fun () ->
                if taken.Value then
                    None
                else
                    taken.Value <- true
                    Some value)

    let delay (make: unit -> Sequence<'a>) = Sequences.make (fun () -> (make ()).Start())
    let ofList (list: 'a list) = Sequences.ofList list
    let ofArray (array: 'a[]) = Sequences.ofArray array
    let toList (source: Sequence<'a>) = Sequences.toList source
    let toArray (source: Sequence<'a>) = Sequences.toArray source
    let iter (f: 'a -> unit) (source: Sequence<'a>) = Sequences.iterate f source

    let collect (f: 'a -> Sequence<'b>) (source: Sequence<'a>) =
        Sequences.make (fun () ->
            let outer = source.Start()
            let inner: (unit -> 'b option) option ref = ref None

            let rec next () =
                match inner.Value with
                | Some current ->
                    match current () with
                    | Some x -> Some x
                    | None ->
                        inner.Value <- None
                        next ()
                | None ->
                    match outer () with
                    | Some x ->
                        inner.Value <- Some((f x).Start())
                        next ()
                    | None -> None

            next)

    let append (first: Sequence<'a>) (second: Sequence<'a>) = collect id (Sequences.ofList [ first; second ])
    let concat (sources: Sequence<Sequence<'a>>) = collect id sources

    let choose (f: 'a -> 'b option) (source: Sequence<'a>) =
        Sequences.make (fun () ->
            let input = source.Start()

            let rec next () =
                match input () with
                | Some x ->
                    match f x with
                    | None -> next ()
                    | found -> found
                | None -> None

            next)

    let map (f: 'a -> 'b) (source: Sequence<'a>) = choose (fun x -> Some(f x)) source
    let filter (f: 'a -> bool) (source: Sequence<'a>) = choose (fun x -> if f x then Some x else None) source
    let where (f: 'a -> bool) (source: Sequence<'a>) = filter f source

    let mapi (f: int -> 'a -> 'b) (source: Sequence<'a>) =
        delay (fun () ->
            let index = ref -1

            map
                (fun x ->
                    index.Value <- index.Value + 1
                    f index.Value x)
                source)

    let indexed (source: Sequence<'a>) = mapi (fun i x -> i, x) source

    let unfold (f: 's -> ('a * 's) option) (seed: 's) =
        Sequences.make (fun () ->
            let state = ref seed

            fun () ->
                match f state.Value with
                | Some(x, s) ->
                    state.Value <- s
                    Some x
                | None -> None)

    let initInfinite (f: int -> 'a) = unfold (fun i -> Some(f i, i + 1)) 0

    let init (count: int) (f: int -> 'a) =
        if count < 0 then invalidArg "count" "The input must be non-negative."
        unfold (fun i -> if i < count then Some(f i, i + 1) else None) 0

    let takeWhile (f: 'a -> bool) (source: Sequence<'a>) =
        Sequences.make (fun () ->
            let input = source.Start()
            let ended = ref false

            fun () ->
                if ended.Value then
                    None
                else
                    match input () with
                    | Some x when f x -> Some x
                    | _ ->
                        ended.Value <- true
                        None)

    let private insufficient () =
        invalidOp "The input sequence has an insufficient number of elements."

    let private limit (count: int) (short: unit -> unit) (source: Sequence<'a>) =
        Sequences.make (fun () ->
            let input = source.Start()
            let left = ref count

            fun () ->
                if left.Value <= 0 then
                    None
                else
                    left.Value <- left.Value - 1

                    match input () with
                    | None ->
                        short ()
                        None
                    | found -> found)

    let take (count: int) (source: Sequence<'a>) = limit count insufficient source
    let truncate (count: int) (source: Sequence<'a>) = limit count ignore source

    let private dropping (count: int) (short: unit -> unit) (source: Sequence<'a>) =
        Sequences.make (fun () ->
            let input = source.Start()
            let left = ref count

            fun () ->
                while left.Value > 0 do
                    left.Value <- left.Value - 1

                    match input () with
                    | None ->
                        left.Value <- 0
                        short ()
                    | Some _ -> ()

                input ())

    let skip (count: int) (source: Sequence<'a>) = dropping count insufficient source

    let skipWhile (f: 'a -> bool) (source: Sequence<'a>) =
        delay (fun () ->
            let skipping = ref true

            filter
                (fun x ->
                    if skipping.Value && not (f x) then skipping.Value <- false
                    not skipping.Value)
                source)

    let rec private pull (next: unit -> 'a option) (f: 'a -> 'b option) : 'b option =
        match next () with
        | Some x ->
            match f x with
            | None -> pull next f
            | found -> found
        | None -> None

    let tryPick (f: 'a -> 'b option) (source: Sequence<'a>) = pull (source.Start()) f
    let tryFind (f: 'a -> bool) (source: Sequence<'a>) = tryPick (fun x -> if f x then Some x else None) source
    let tryHead (source: Sequence<'a>) = tryPick Some source
    let exists (f: 'a -> bool) (source: Sequence<'a>) = OptionModule.isSome (tryFind f source)
    let forall (f: 'a -> bool) (source: Sequence<'a>) = not (exists (fun x -> not (f x)) source)
    let contains (value: 'a) (source: Sequence<'a>) = exists (fun x -> x = value) source
    let isEmpty (source: Sequence<'a>) = OptionModule.isNone (tryHead source)

    let private notFound () =
        Wasm.keyNotFound "An index satisfying the predicate was not found in the collection."

    let private emptyInput () = invalidArg "source" "The input sequence was empty."

    let pick (f: 'a -> 'b option) (source: Sequence<'a>) =
        match tryPick f source with
        | Some x -> x
        | None -> notFound ()

    let find (f: 'a -> bool) (source: Sequence<'a>) =
        match tryFind f source with
        | Some x -> x
        | None -> notFound ()

    let head (source: Sequence<'a>) =
        match tryHead source with
        | Some x -> x
        | None -> emptyInput ()

    let fold (f: 's -> 'a -> 's) (state: 's) (source: Sequence<'a>) =
        let mutable acc = state
        iter (fun x -> acc <- f acc x) source
        acc

    let reduce (f: 'a -> 'a -> 'a) (source: Sequence<'a>) = ListModule.reduce f (toList source)
    let scan (f: 's -> 'a -> 's) (state: 's) (source: Sequence<'a>) = delay (fun () -> ofList (ListModule.scan f state (toList source)))
    let length (source: Sequence<'a>) = fold (fun n _ -> n + 1) 0 source
    let last (source: Sequence<'a>) = ListModule.last (toList source)
    let tryLast (source: Sequence<'a>) = ListModule.tryLast (toList source)
    let item (index: int) (source: Sequence<'a>) = ListModule.item index (toList source)
    let rev (source: Sequence<'a>) = delay (fun () -> ofList (ListModule.rev (toList source)))
    let cache (source: Sequence<'a>) = ofList (toList source)

    /// the whole source is read when the result is first asked for, and again for every enumeration
    let private strict (f: 'a list -> 'b list) (source: Sequence<'a>) = delay (fun () -> ofList (f (toList source)))

    let sortWith (order: 'a -> 'a -> int) (source: Sequence<'a>) = strict (ListModule.sortWith order) source
    let sort (source: Sequence<'a>) = strict ListModule.sort source
    let sortDescending (source: Sequence<'a>) = strict ListModule.sortDescending source
    let sortBy (key: 'a -> 'k) (source: Sequence<'a>) = strict (ListModule.sortBy key) source
    let sortByDescending (key: 'a -> 'k) (source: Sequence<'a>) = strict (ListModule.sortByDescending key) source
    let distinct (source: Sequence<'a>) = strict ListModule.distinct source
    let distinctBy (key: 'a -> 'k) (source: Sequence<'a>) = strict (ListModule.distinctBy key) source
    let pairwise (source: Sequence<'a>) = strict ListModule.pairwise source

    let groupBy (key: 'a -> 'k) (source: Sequence<'a>) =
        delay (fun () ->
            ofList (ListModule.map (fun (k, items) -> k, ofList items) (ListModule.groupBy key (toList source))))

    let countBy (key: 'a -> 'k) (source: Sequence<'a>) = strict (ListModule.countBy key) source

    let zip (first: Sequence<'a>) (second: Sequence<'b>) =
        Sequences.make (fun () ->
            let a = first.Start()
            let b = second.Start()

            fun () ->
                match a () with
                | None -> None
                | Some x ->
                    match b () with
                    | Some y -> Some(x, y)
                    | None -> None)

    let max (source: Sequence<'a>) = reduce (fun a b -> if a < b then b else a) source
    let min (source: Sequence<'a>) = reduce (fun a b -> if a < b then a else b) source
    let maxBy (key: 'a -> 'k) (source: Sequence<'a>) = reduce (fun a b -> if key a < key b then b else a) source
    let minBy (key: 'a -> 'k) (source: Sequence<'a>) = reduce (fun a b -> if key b < key a then b else a) source

    let inline sum (source: Sequence< ^T >) =
        let mutable acc = Wasm.zero< ^T > ()
        let next = source.Start()
        let mutable more = true

        while more do
            match next () with
            | Some x -> acc <- Checked.(+) acc x
            | None -> more <- false

        acc

    let inline sumBy (f: 'a -> ^U) (source: Sequence<'a>) =
        let mutable acc = Wasm.zero< ^U > ()
        let next = source.Start()
        let mutable more = true

        while more do
            match next () with
            | Some x -> acc <- Checked.(+) acc (f x)
            | None -> more <- false

        acc

    let private lists (chunks: 'a list) = ofList chunks
    let private arrays (f: 'a list -> 'b list list) (source: Sequence<'a>) =
        strict (fun items -> ListModule.map ListModule.toArray (f items)) source

    let readonly (source: Sequence<'a>) = delay (fun () -> source)
    let toSeq (source: Sequence<'a>) = source
    let exactlyOne (source: Sequence<'a>) = ListModule.exactlyOne (toList source)
    let tryExactlyOne (source: Sequence<'a>) = ListModule.tryExactlyOne (toList source)

    let inline average (source: Sequence< ^T >) =
        let items = toList source
        if ListModule.isEmpty items then invalidArg "source" "The input sequence was empty."
        Wasm.divideByInt (ListModule.sum items) (ListModule.length items)

    let inline averageBy (f: 'a -> ^U) (source: Sequence<'a>) =
        let items = toList source
        if ListModule.isEmpty items then invalidArg "source" "The input sequence was empty."
        Wasm.divideByInt (ListModule.sumBy f items) (ListModule.length items)

    let replicate (count: int) (value: 'a) = init count (fun _ -> value)
    let zip3 (first: Sequence<'a>) (second: Sequence<'b>) (third: Sequence<'c>) =
        map (fun ((a, b), c) -> a, b, c) (zip (zip first second) third)

    let map2 (f: 'a -> 'b -> 'c) (first: Sequence<'a>) (second: Sequence<'b>) =
        map (fun (a, b) -> f a b) (zip first second)

    let map3 (f: 'a -> 'b -> 'c -> 'd) (first: Sequence<'a>) (second: Sequence<'b>) (third: Sequence<'c>) =
        map (fun (a, b, c) -> f a b c) (zip3 first second third)

    let mapi2 (f: int -> 'a -> 'b -> 'c) (first: Sequence<'a>) (second: Sequence<'b>) =
        mapi (fun i (a, b) -> f i a b) (zip first second)

    let iter2 (f: 'a -> 'b -> unit) (first: Sequence<'a>) (second: Sequence<'b>) =
        iter (fun (a, b) -> f a b) (zip first second)

    let iteri (f: int -> 'a -> unit) (source: Sequence<'a>) = ListModule.iteri f (toList source)
    let iteri2 (f: int -> 'a -> 'b -> unit) (first: Sequence<'a>) (second: Sequence<'b>) =
        ListModule.iteri (fun i (a, b) -> f i a b) (toList (zip first second))

    let fold2 (f: 's -> 'a -> 'b -> 's) (state: 's) (first: Sequence<'a>) (second: Sequence<'b>) =
        fold (fun acc (a, b) -> f acc a b) state (zip first second)

    let exists2 (f: 'a -> 'b -> bool) (first: Sequence<'a>) (second: Sequence<'b>) =
        exists (fun (a, b) -> f a b) (zip first second)

    let forall2 (f: 'a -> 'b -> bool) (first: Sequence<'a>) (second: Sequence<'b>) =
        forall (fun (a, b) -> f a b) (zip first second)

    let foldBack (f: 'a -> 's -> 's) (source: Sequence<'a>) (state: 's) = ListModule.foldBack f (toList source) state
    let foldBack2 (f: 'a -> 'b -> 's -> 's) (first: Sequence<'a>) (second: Sequence<'b>) (state: 's) =
        ListModule.foldBack (fun (a, b) acc -> f a b acc) (toList (zip first second)) state

    let compareWith (order: 'a -> 'a -> int) (first: Sequence<'a>) (second: Sequence<'a>) =
        ListModule.compareWith order (toList first) (toList second)

    let tryFindIndex (f: 'a -> bool) (source: Sequence<'a>) = ListModule.tryFindIndex f (toList source)
    let findIndex (f: 'a -> bool) (source: Sequence<'a>) = ListModule.findIndex f (toList source)
    let findBack (f: 'a -> bool) (source: Sequence<'a>) = ListModule.findBack f (toList source)
    let tryFindBack (f: 'a -> bool) (source: Sequence<'a>) = ListModule.tryFindBack f (toList source)
    let findIndexBack (f: 'a -> bool) (source: Sequence<'a>) = ListModule.findIndexBack f (toList source)
    let tryFindIndexBack (f: 'a -> bool) (source: Sequence<'a>) = ListModule.tryFindIndexBack f (toList source)
    let tryItem (index: int) (source: Sequence<'a>) = ListModule.tryItem index (toList source)
    let nth (index: int) (source: Sequence<'a>) = item index source
    let tail (source: Sequence<'a>) = skip 1 source
    let mapFold (f: 's -> 'a -> 'b * 's) (state: 's) (source: Sequence<'a>) =
        let mapped, final = ListModule.mapFold f state (toList source)
        lists mapped, final

    let mapFoldBack (f: 'a -> 's -> 'b * 's) (source: Sequence<'a>) (state: 's) =
        let mapped, final = ListModule.mapFoldBack f (toList source) state
        lists mapped, final

    let scanBack (f: 'a -> 's -> 's) (source: Sequence<'a>) (state: 's) =
        delay (fun () -> ofList (ListModule.scanBack f (toList source) state))

    let reduceBack (f: 'a -> 'a -> 'a) (source: Sequence<'a>) = ListModule.reduceBack f (toList source)
    let chunkBySize (size: int) (source: Sequence<'a>) = arrays (ListModule.chunkBySize size) source
    let splitInto (count: int) (source: Sequence<'a>) = arrays (ListModule.splitInto count) source
    let windowed (size: int) (source: Sequence<'a>) = arrays (ListModule.windowed size) source
    let allPairs (first: Sequence<'a>) (second: Sequence<'b>) =
        delay (fun () -> ofList (ListModule.allPairs (toList first) (toList second)))

    let except (excluded: Sequence<'a>) (source: Sequence<'a>) = strict (ListModule.except excluded) source
    let insertAt (index: int) (value: 'a) (source: Sequence<'a>) = strict (ListModule.insertAt index value) source
    let insertManyAt (index: int) (values: Sequence<'a>) (source: Sequence<'a>) =
        strict (ListModule.insertManyAt index values) source

    let removeAt (index: int) (source: Sequence<'a>) = strict (ListModule.removeAt index) source
    let removeManyAt (index: int) (count: int) (source: Sequence<'a>) =
        strict (ListModule.removeManyAt index count) source

    let updateAt (index: int) (value: 'a) (source: Sequence<'a>) = strict (ListModule.updateAt index value) source
    let transpose (sources: Sequence<Sequence<'a>>) =
        delay (fun () ->
            let rows = ListModule.map toList (toList sources)
            ofList (ListModule.map ofList (ListModule.transpose (Sequences.ofList rows))))

module RuntimeHelpers =
    let EnumerateWhile (guard: unit -> bool) (body: Sequence<'a>) =
        SeqModule.collect (fun () -> body) (SeqModule.takeWhile (fun () -> guard ()) (SeqModule.initInfinite (fun _ -> ())))

    let EnumerateUsing (resource: 'r :> System.IDisposable) (body: 'r -> Sequence<'a>) =
        let source = SeqModule.delay (fun () -> body resource)

        Sequences.make (fun () ->
            let input = source.Start()

            fun () ->
                match input () with
                | None ->
                    resource.Dispose()
                    None
                | found -> found)

    let EnumerateThenFinally (source: Sequence<'a>) (compensation: unit -> unit) =
        Sequences.make (fun () ->
            let input = source.Start()
            let ended = ref false

            let finish () =
                if not ended.Value then
                    ended.Value <- true
                    compensation ()

            fun () ->
                if ended.Value then
                    None
                else
                    try
                        let found = input ()
                        if OptionModule.isNone found then finish ()
                        found
                    with _ ->
                        finish ()
                        reraise ())
