// contracts: what fsz proves when it builds, any other F# compiler checks when the program runs
namespace FSharp.Zero

module Contracts =
    /// what a caller has to make true
    let requires (condition: bool) =
        if not condition then invalidArg "condition" "a requirement does not hold"

    /// what a function promises of its result
    let ensures (property: 'a -> bool) (result: 'a) =
        if not (property result) then invalidOp "a promise does not hold"
        result

    /// a condition that is looked at when the program runs, and known after it
    let check (condition: bool) =
        if not condition then invalidOp "a check does not hold"

namespace Demo

open FSharp.Zero.Contracts

module Program =
    let get (items: int[]) (i: int) =
        requires (0 <= i && i < items.Length)
        items[i]

    let first (items: int[]) =
        requires (items.Length > 0)
        get items 0

    let last (items: int[]) =
        if items.Length = 0 then -1 else get items (items.Length - 1)

    let orZero (items: int[]) i =
        if i < 0 || i >= items.Length then 0 else get items i

    // a guard that raises leaves what it has ruled out behind
    let at (items: int[]) i =
        if i < 0 then failwith "negative"
        if i >= items.Length then failwith "too far"
        get items i

    /// the middle of two indices, between them: this is proven without the sum of the two, which could wrap around
    let middle (low: int) (high: int) =
        requires (0 <= low && low < high)
        low + (high - low) / 2 |> ensures (fun m -> low <= m && m < high)

    let rec search (items: int[]) (wanted: int) (low: int) (high: int) : int =
        requires (0 <= low && low <= high && high <= items.Length)

        if low >= high then
            -1
        else
            let m = middle low high
            let found = get items m

            if found = wanted then m
            elif found < wanted then search items wanted (m + 1) high
            else search items wanted low m

    let sum (items: int[]) =
        let mutable total = 0

        for i in 0 .. items.Length - 1 do
            total <- total + get items i

        total

    /// a vector that knows its length
    let zeros (n: int) =
        requires (n >= 0)
        Array.zeroCreate<int> n |> ensures (fun made -> made.Length = n)

    let append (a: int[]) (b: int[]) =
        Array.append a b |> ensures (fun joined -> joined.Length = a.Length + b.Length)

    let dot (a: int[]) (b: int[]) =
        requires (a.Length = b.Length)
        let mutable total = 0

        for i in 0 .. a.Length - 1 do
            total <- total + get a i * get b i

        total

    let clamp (low: int) (high: int) (value: int) =
        requires (low <= high)
        ensures (fun r -> low <= r && r <= high) (max low (min high value))

    type Grid = { Width: int; Height: int; Cells: int[] }

    let cell (grid: Grid) (x: int) (y: int) =
        requires (0 <= x && x < grid.Width)
        requires (0 <= y && y < grid.Height)
        check (grid.Cells.Length = grid.Width * grid.Height)
        let index = y * grid.Width + x
        check (0 <= index && index < grid.Cells.Length)
        get grid.Cells index

    let table = [| 2; 3; 5; 7; 11; 13 |]

    type Cursor() =
        member _.Peek(items: int[], i: int) =
            requires (0 <= i && i < items.Length)
            get items i

    [<EntryPoint>]
    let main _ =
        printfn "%d %d %d %d" (first table) (last table) (orZero table 9) (at table 2)
        printfn "%d %d" (search table 7 0 table.Length) (search table 4 0 table.Length)
        printfn "%d %d" (sum table) (get table 5)
        let v = append (zeros 3) table
        printfn "%d %d" v.Length (get (zeros 3) 2)
        printfn "%d" (dot (append (zeros 3) table) (append table (zeros 3)))
        let picked = clamp 0 (table.Length - 1) 40
        printfn "%d %d" picked (get table picked)
        let grid = { Width = 3; Height = 2; Cells = table }
        if grid.Width > 2 && grid.Height > 1 then printfn "%d" (cell grid 2 1)
        printfn "%d" (Cursor().Peek(table, 1))

        try
            printfn "%d" (at table 6)
        with e ->
            printfn "%s" e.Message

        0
