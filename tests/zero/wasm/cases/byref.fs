/// `byref`: the address of a mutable local passed to functions and members, forwarded, aliased and `[<Out>]`
module ByRef

open System.Runtime.InteropServices

let increment (x: byref<int>) = x <- x + 1

let twice (x: byref<int>) =
    increment &x
    increment &x

let swap (a: byref<'T>) (b: byref<'T>) =
    let kept = a
    a <- b
    b <- kept

let both (a: byref<int>, b: byref<string>) =
    a <- a * 10
    b <- b + "!"

let rec find (key: int) (items: (int * string) list) (found: byref<string>) =
    match items with
    | [] -> false
    | (k, v) :: _ when k = key ->
        found <- v
        true
    | _ :: rest -> find key rest &found

let failAfter (x: byref<int>) =
    x <- 7
    failwith "late"

/// a `byref` handed on to a .NET `out` parameter, and used where its value is meant
let lookup (table: System.Collections.Generic.Dictionary<int, int>) key (value: byref<int>) =
    let ok = table.TryGetValue(key, &value)
    ok, value.ToString()

type Table() =
    member _.TryFind(key: int, [<Out>] value: byref<string>) =
        value <- (if key = 1 then "one" else "none")
        key = 1

[<EntryPoint>]
let main _ =
    let mutable n = 1
    increment &n
    twice &n
    printfn "%d" n

    let mutable a = 1
    let mutable b = 2
    swap &a &b
    printfn "%d %d" a b

    let mutable s = "s"
    let mutable t = "t"
    swap &s &t
    printfn "%s %s" s t

    both (&a, &s)
    printfn "%d %s" a s

    let mutable found = "?"
    printfn "%b %s" (find 2 [ 1, "one"; 2, "two" ] &found) found
    printfn "%b %s" (find 3 [ 1, "one" ] &found) found

    // the same variable twice: one cell, not two copies
    let mutable same = 5
    swap &same &same
    increment &same
    printfn "%d" same

    // what was written before an exception stays written
    let mutable partial = 0

    try
        failAfter &partial
    with e ->
        printfn "%s %d" e.Message partial

    let r = &n
    r <- r + 100
    increment &r
    printfn "%d %d" n r

    let table = Table()
    let mutable name = ""
    printfn "%b %s" (table.TryFind(1, &name)) name

    match table.TryFind 2 with
    | ok, value -> printfn "%b %s" ok value

    // a .NET `out` parameter of a local that is also passed by address
    let mutable parsed = 0
    printfn "%b %d" (System.Int32.TryParse("42", &parsed)) parsed
    increment &parsed
    printfn "%d %s" parsed (parsed.ToString())

    let squares = System.Collections.Generic.Dictionary<int, int>()
    squares[3] <- 9
    let mutable square = 0
    printfn "%A %d" (lookup squares 3 &square) square

    let mutable total = 0

    for i in 1..5 do
        let mutable step = i
        twice &step
        total <- total + step

    printfn "%d" total
    0
