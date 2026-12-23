// values the build computes and the program only puts together; under .NET they are computed at start
namespace FSharp.Zero

[<System.AttributeUsage(System.AttributeTargets.Method ||| System.AttributeTargets.Field ||| System.AttributeTargets.Property)>]
type ComptimeAttribute() =
    inherit System.Attribute()

namespace App

open FSharp.Zero

type Tree =
    | Leaf
    | Node of Tree * int * Tree

type Entry = { Name: string; Weight: float; Small: float32; Flags: bool[] }

module Tables =
    let rec insert v tree =
        match tree with
        | Leaf -> Node(Leaf, v, Leaf)
        | Node(l, x, r) when v < x -> Node(insert v l, x, r)
        | Node(l, x, r) -> Node(l, x, insert v r)

    let primesBelow (limit: int) =
        let composite = Array.zeroCreate<bool> limit

        [| for i in 2 .. limit - 1 do
               if not composite.[i] then
                   for j in i * i .. i .. limit - 1 do
                       if j >= 0 then composite.[j] <- true

                   yield i |]

    let crcTable () =
        Array.init 256 (fun n ->
            (uint32 n, [ 1..8 ])
            ||> List.fold (fun c _ -> if c &&& 1u = 1u then 0xEDB88320u ^^^ (c >>> 1) else c >>> 1))

    [<Comptime>]
    let primes = primesBelow 20000

    [<Comptime>]
    let crc = crcTable ()

    // a value computed from another one
    [<Comptime>]
    let lastPrimes = primes |> Array.toList |> List.rev |> List.truncate 5

    [<Comptime>]
    let tree = [ 5; 3; 8; 1; 4 ] |> List.fold (fun t v -> insert v t) Leaf

    [<Comptime>]
    let entries =
        [ { Name = "a b\n\"ü€\""; Weight = sqrt 2.0; Small = 1.5f; Flags = [| true; false |] }
          { Name = ""; Weight = -0.0; Small = nanf; Flags = [||] } ],
        (Some 3, (None: int option), 'x', -7y, 200uy, -30000s, System.Int64.MinValue, System.UInt64.MaxValue, 4000000000u)

    [<Comptime>]
    let bytes = [| 0uy; 128uy; 255uy |]

    [<Comptime>]
    let nothing = (), ([||]: int[]), ([]: string list)

    [<Comptime>]
    let total =
        List.sum [ 1 .. 1000 ]

    // computed when the program runs
    let later = primes.Length + crc.Length

module Program =
    open Tables

    [<EntryPoint>]
    let main _ =
        printfn "%d %d %A %A" primes.Length (Array.sum primes) lastPrimes (Array.truncate 8 primes)
        printfn "%d %u %u %u" crc.Length crc.[1] crc.[255] (Array.fold (^^^) 0u crc)
        let rec inorder t = [ match t with
                              | Leaf -> ()
                              | Node(l, x, r) ->
                                  yield! inorder l
                                  yield x
                                  yield! inorder r ]

        printfn "%A" (inorder tree)
        printfn "%b" (tree = List.fold (fun t v -> insert v t) Leaf [ 5; 3; 8; 1; 4 ])
        let list, rest = entries

        for e in list do
            printfn "[%s] %.15f %f %A %b" e.Name e.Weight (float e.Small) e.Flags (1.0 / e.Weight < 0.0)

        let a, b, c, d, e, f, g, h, i = rest
        printfn "%A %A %A %A %A" a b c d e
        printfn "%A %A %A %A" f g h i
        printfn "%A %A" bytes nothing
        printfn "%d %d" total later
        // a value of its own: writing to it is allowed
        primes.[0] <- 100
        printfn "%d %d" primes.[0] lastPrimes.Head
        0
