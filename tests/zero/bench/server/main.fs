// requests that allocate, some of it kept in a rolling cache, a larger structure now and then: the longest a single
// request takes is what a pause looks like.  Latencies go to stderr, in microseconds
module Bench

open System.Diagnostics

type Tree =
    | Leaf
    | Node of Tree * int * Tree

let rec make depth key =
    if depth = 0 then Leaf else Node(make (depth - 1) (2 * key), key, make (depth - 1) (2 * key + 1))

let rec sum tree =
    match tree with
    | Leaf -> 0
    | Node(l, k, r) -> (sum l + k + sum r) % 1000003

type Session =
    { Id: int
      Headers: (int * int) list
      Data: Tree }

let empty = { Id = 0; Headers = []; Data = Leaf }

let request (i: int) =
    let headers = [ for h in 1 .. 20 -> h, i + h ]

    { Id = i
      Headers = headers
      Data = make (if i % 1000 = 0 then 14 else 3) (i % 100) }

[<EntryPoint>]
let main _ =
    let cache = Array.create 20000 empty
    let latencies = Array.zeroCreate<int> 1000000
    let mutable total = 0
    let requests = 200000

    for i in 1 .. requests do
        let start = Stopwatch.GetTimestamp()
        let session = request i
        total <- (total + sum session.Data + List.sumBy snd session.Headers % 1000 + cache[(i * 7) % cache.Length].Id % 1000) % 1000003
        cache[i % cache.Length] <- session
        let micros = int ((Stopwatch.GetTimestamp() - start) * 1000000L / Stopwatch.Frequency)
        let slot = min micros (latencies.Length - 1)
        latencies[slot] <- latencies[slot] + 1

    let mutable seen = 0
    let mutable p999 = -1
    let mutable longest = 0

    for micros in 0 .. latencies.Length - 1 do
        seen <- seen + latencies[micros]

        if p999 < 0 && seen >= requests - requests / 1000 then
            p999 <- micros

        if latencies[micros] > 0 then
            longest <- micros

    System.Console.WriteLine(string total)
    System.Console.Error.WriteLine("latency " + string p999 + " " + string longest)
    0
