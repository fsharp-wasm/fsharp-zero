// native: explains Event.Handlers -> List.Cons(0) -> tuple(1) -> closure.c0 -> Event
// What F# publishes as events: handlers added and removed, and the functions of Event and Observable.
type Watched() =
    let changed = Event<string>()
    member _.Changed = changed.Publish
    member _.Change(what: string) = changed.Trigger what

type Counter() =
    let ticked = Event<int * string>()
    member _.Ticked = ticked.Publish
    member _.Tick n = ticked.Trigger(n, "tick")

[<EntryPoint>]
let main _ =
    let watched = Watched()
    watched.Change "nobody listens"
    watched.Changed.Add(printfn "first %s")
    let second = watched.Changed.Subscribe(printfn "second %s")
    watched.Change "a"
    second.Dispose()
    watched.Change "b"

    let lengths =
        watched.Changed |> Event.map String.length |> Event.filter (fun n -> n > 1)

    lengths |> Event.add (printfn "length %d")
    watched.Change "ccc"
    watched.Change "d"

    let counter = Counter()
    let other = Counter()
    let both = Event.merge counter.Ticked other.Ticked
    both |> Event.choose (fun (n, s) -> if n % 2 = 0 then Some $"{s} {n}" else None) |> Event.add (printfn "%s")
    let small, large = counter.Ticked |> Event.partition (fun (n, _) -> n < 3)
    small.Add(fun (n, _) -> printfn "small %d" n)
    large.Add(fun (n, _) -> printfn "large %d" n)

    for i in 1..4 do
        counter.Tick i

    other.Tick 10

    // a handler added while the event is triggered is called from the next trigger on
    let again = Event<int>()

    again.Publish.Add(fun n ->
        printfn "outer %d" n
        if n = 1 then again.Publish.Add(printfn "inner %d"))

    again.Trigger 1
    again.Trigger 2

    let observed = watched.Changed |> Observable.map (fun s -> s + "!")
    use _ = observed |> Observable.subscribe (printfn "observed %s")
    watched.Change "e"
    0
