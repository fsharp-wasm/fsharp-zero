// the monotonic clock: it goes forward, by at least the time slept, in the units `Frequency` says
module Demo

open System.Diagnostics

[<EntryPoint>]
let main _ =
    let start = Stopwatch.GetTimestamp()
    let mutable last = start
    let mutable ordered = true

    for _ in 1 .. 1000 do
        let now = Stopwatch.GetTimestamp()
        ordered <- ordered && now >= last
        last <- now

    Async.Sleep 50 |> Async.RunSynchronously
    let elapsed = (Stopwatch.GetTimestamp() - start) * 1000L / Stopwatch.Frequency
    printfn "%b %b %b" ordered (elapsed >= 45L) (elapsed < 30000L)
    0
