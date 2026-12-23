open System
open System.Collections.Generic
open System.Threading

type Node(name: string) as this =
    let shown = lazy (this.Name + "!")
    member _.Name = name
    member _.Shown = shown.Force()

[<EntryPoint>]
let main _ =
    let text = "Straße.FS"

    for comparison in [ StringComparison.Ordinal; StringComparison.OrdinalIgnoreCase ] do
        printf
            "%b %b %b %b; "
            (text.StartsWith("Str", comparison))
            (text.StartsWith("str", comparison))
            (text.EndsWith(".FS", comparison))
            (text.EndsWith(".fs", comparison))

    printfn ""
    let pair = KeyValuePair<string, int>("a", 1)
    printfn "%s=%d %A" pair.Key pair.Value (match pair with KeyValue(k, v) -> v, k)

    let a, b = [ 1 ], [ 1 ]

    printfn
        "%b %b %b %b"
        (LanguagePrimitives.PhysicalEquality a b)
        (LanguagePrimitives.PhysicalEquality a a)
        (Unchecked.equals a b)
        (Unchecked.equals a [ 2 ])

    let gate = obj ()
    Monitor.Enter gate
    Thread.MemoryBarrier()
    Monitor.Exit gate
    GC.SuppressFinalize gate
    printfn "%s %d" (Node "n").Shown ((string 12345).Length + (12345).ToString().Length)
    0
