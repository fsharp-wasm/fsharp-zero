// static state of a type: initialised in the order of the declarations, before the entry point
let first =
    printfn "module value before the type"
    1

type Counter private () =
    static let mutable count = 0
    static let names = [ "a"; "b" ]
    static do printfn "init"
    static member val Label = "counter" with get, set
    static member Next() = count <- count + 1; count
    static member Names = names

let second =
    printfn "module value after the type, sees %d" (Counter.Next())
    2

type Registry() =
    static let mutable entries: Map<string, int> = Map.empty
    static member val Total = 0 with get, set
    static member Add(name: string) =
        entries <- entries.Add(name, entries.Count)
        Registry.Total <- Registry.Total + first + second
    static member Entries = Map.toList entries

/// one state per instantiation, made when it is first used
type Cache<'T> private () =
    static let mutable hits = 0
    static let empty: 'T list = []
    static do printfn "a cache is made"
    static member Empty = empty
    static member Hit() =
        hits <- hits + 1
        hits

[<EntryPoint>]
let main _ =
    printfn "start"
    printfn "%d %d %A %s" (Counter.Next()) (Counter.Next()) Counter.Names Counter.Label
    Counter.Label <- "x"
    printfn "%s" Counter.Label
    printfn "before the caches"
    printfn "%d %d" (Cache<int>.Hit()) (Cache<int>.Hit())
    printfn "%d %A %A" (Cache<string>.Hit()) Cache<int>.Empty Cache<string>.Empty
    Registry.Add "x"
    Registry.Add "y"
    printfn "%d %A" Registry.Total Registry.Entries
    0
