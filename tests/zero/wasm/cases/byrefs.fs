// A `byref` that points into something: a field, an element of an array, a module value.  Read and written where it is,
// so that two names of one place see each other.
open System.Threading

let bump (hits: byref<int>) = hits <- hits + 1

let fill (slot: byref<(int * string) option>, version: int, name: string) =
    slot <- Some(version, name + string version)
    slot.Value |> snd

type Cache(name: string) =
    let mutable count = 0
    let mutable stored: (int * string) option = None
    member _.Name = name
    member _.Count = count

    member _.Get(version: int) =
        bump &count
        stored

    member _.Cached(version: int) =
        match stored with
        | Some(v, text) when v = version -> text
        | _ -> fill (&stored, version, name)

type Totals = { mutable Sum: int; mutable Items: int }

let inline cached (version: int) (cache: byref<(int * 'T) option>) (compute: unit -> 'T) =
    match cache with
    | Some(v, value) when v = version -> value
    | _ ->
        let value = compute ()
        cache <- Some(version, value)
        value

let add (target: byref<int>) (amount: int) = target <- target + amount
let twice (target: byref<int>) = add &target 1; add &target 1
let swap (a: byref<'a>, b: byref<'a>) =
    let t = a
    a <- b
    b <- t

/// the same place under two names: a copy in and out would not see it
let aliased (first: byref<int>) (second: byref<int>) =
    first <- 1
    second <- second + 10
    first

let seen (slot: byref<int>) (look: unit -> int) =
    slot <- slot + 5
    look ()

let mutable total = 0

type Holder() =
    let mutable entries: (int * int list) option = None
    let mutable bumps = 0
    member _.Entries(version) =
        let inside = &bumps
        inside <- inside + 1
        cached version &entries (fun () -> [ version; bumps ])
    member _.Bumps = bumps

[<EntryPoint>]
let main _ =
    let cache = Cache "c"
    cache.Get 1 |> ignore
    cache.Get 1 |> ignore
    printfn "%d %s %s %s" cache.Count (cache.Cached 1) (cache.Cached 1) (cache.Cached 2)

    let totals = { Sum = 0; Items = 0 }
    add &totals.Sum 40
    twice &totals.Sum
    add &totals.Items 1
    printfn "%d %d" totals.Sum totals.Items

    let numbers = [| 1; 2; 3; 4 |]
    add &numbers[1] 100
    twice &numbers[2]
    swap (&numbers[0], &numbers[3])
    swap (&totals.Sum, &numbers[1])
    printfn "%A %d" numbers totals.Sum

    printfn "%d %d" (aliased &totals.Items &totals.Items) totals.Items
    printfn "%d" (seen &numbers[0] (fun () -> numbers[0]))

    add &total 7
    twice &total
    printfn "%d" total

    let mutable local = 1
    swap (&local, &numbers[3])
    printfn "%d %d" local numbers[3]

    let holder = Holder()
    printfn "%A %A %A %d" (holder.Entries 1) (holder.Entries 1) (holder.Entries 2) holder.Bumps

    let first = &numbers[2]
    first <- first + 1
    numbers[2] <- numbers[2] + 1
    printfn "%d %d" first numbers[2]

    let mutable index = 0
    let slot = &numbers[index]
    index <- 3
    slot <- -1
    printfn "%A" numbers

    let text = Interlocked.Increment(&totals.Items)
    printfn "%d" text

    let pairs = [| System.Collections.Generic.KeyValuePair(1.5, "a") |]
    let pair = &pairs[0]
    printfn "%.1f %s" pair.Key pair.Value
    0
