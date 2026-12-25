/// `Interlocked` and `Volatile` on every kind of place: local, module value, field, static field, `ref`, array element, `byref`
module Atomics

open System
open System.Threading

let mutable private ids = 0

type Counter() =
    let mutable count = -1
    static let mutable total = 0L
    member _.Next() = Interlocked.Increment(&count)
    member _.Count = count
    static member Add(v: int64) = Interlocked.Add(&total, v)
    static member Total = Interlocked.Read(&total)

type Flags =
    { mutable Disposed: int
      mutable Name: string }

let bump (x: byref<int>) = Interlocked.Increment(&x)

let mutable private evaluated = 0

let pick (items: 'a[]) =
    evaluated <- evaluated + 1
    items

[<EntryPoint>]
let main _ =
    printfn "%d %d %d" (Interlocked.Increment(&ids)) (Interlocked.Increment(&ids)) (Interlocked.Decrement(&ids))

    let counter = Counter()
    printfn "%d %d %d" (counter.Next()) (counter.Next()) counter.Count
    printfn "%d %d %d" (Counter.Add 5L) (Counter.Add 7L) Counter.Total

    let flags = { Disposed = 0; Name = "first" }
    let dispose () = Interlocked.Exchange(&flags.Disposed, 1) = 0
    printfn "%b %b %d" (dispose ()) (dispose ()) flags.Disposed
    let before = Interlocked.Exchange(&flags.Name, "second")
    printfn "%s %s" before flags.Name

    // references are compared by identity, floats by their bits
    let name = flags.Name
    let other = String.Concat("sec", "ond")
    printfn "%s %s" (Interlocked.CompareExchange(&flags.Name, "no", other)) flags.Name
    printfn "%s %s" (Interlocked.CompareExchange(&flags.Name, "yes", name)) flags.Name

    let mutable ratio = Double.NaN
    printfn "%b" (Double.IsNaN(Interlocked.CompareExchange(&ratio, 1.5, Double.NaN)))
    printfn "%g" ratio
    let mutable zero = 0.0f
    Interlocked.CompareExchange(&zero, 1.0f, -0.0f) |> ignore
    printfn "%g" zero

    let cells = [| ref 10L; ref 20L |]
    Interlocked.Add(cells[1], 5L) |> ignore
    printfn "%d %d" cells[0].Value cells[1].Value

    let items = [| 1; 2; 3 |]
    printfn "%d %d" (Interlocked.Add(&(pick items).[1], 40)) evaluated
    printfn "%d %d" (Interlocked.CompareExchange(&items[2], 9, 3)) items[2]
    printfn "%d %d %d" (Interlocked.Or(&items[0], 6)) (Interlocked.And(&items[0], 5)) items[0]

    let mutable local = 1
    printfn "%d %d" (bump &local) local
    let alias = &local
    printfn "%d %d" (Interlocked.Add(&alias, 10)) local

    Volatile.Write(&local, Volatile.Read(&ids) + 100)
    Interlocked.MemoryBarrier()
    printfn "%d" local

    let mutable large = Int32.MaxValue
    printfn "%d" (Interlocked.Increment(&large))
    let mutable unsigned = 0u
    printfn "%d" (Interlocked.Decrement(&unsigned))
    0
