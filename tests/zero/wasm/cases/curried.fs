// function values of several arguments: applied at once, one at a time, and the order of the effects
let trace (name: string) (value: 'a) =
    printf "%s " name
    value

let apply2 (f: int -> int -> int) = f (trace "a" 1) (trace "b" 2)
let apply3 (f: int -> int -> int -> int) = f (trace "a" 1) (trace "b" 2) (trace "c" 3)
let add3 (a: int) (b: int) (c: int) = a * 100 + b * 10 + c
let pair (x: int, y: int) (z: int) = x + y + z

let staged (a: int) =
    printf "staged "
    fun (b: int) -> a + b

let rec times (n: int) (f: int -> int -> int) (acc: int) =
    if n = 0 then acc else times (n - 1) f (f acc n)

[<EntryPoint>]
let main _ =
    let k = 7
    let plus = fun a b -> a + b * k
    printfn "%d" (apply2 plus)
    printfn "%d" (apply2 (+))
    printfn "%d" (apply2 (fun a -> printf "outer "; fun b -> a - b))
    printfn "%d" (apply2 staged)
    printfn "%d" (apply3 add3)
    printfn "%d" (apply3 (fun a b c -> a + b + c + k))
    printfn "%d" (apply3 (fun a b -> printf "two "; fun c -> a + b + c))
    printfn "%d" (apply3 (fun a -> printf "one "; fun b c -> a + b + c))

    let partial = plus 10
    printfn "%d %d" (partial 1) (partial 2)
    let first = add3 1
    let second = first 2
    printfn "%d %d" (second 3) (first 4 5)
    printfn "%d" ((fun a b c d e -> a + b * 2 + c * 3 + d * 4 + e * 5 + k) 1 2 3 4 5)
    let five = (fun a b c d e -> [ a; b; c; d; e; k ])
    let three = five 1 2 3
    printfn "%A %A" (three 4 5) (three 6 7)
    printfn "%A %d" (List.map (pair (1, 2)) [ 3; 4 ]) (List.fold (fun a (x, y) -> a + x * y) 0 [ 3, 4; 5, 6 ])
    printfn "%d" (List.fold (+) 0 [ 1..100 ] + times 100000 (fun a b -> (a + b) % 9973) 0)
    printfn "%A" (List.map2 (fun a b -> a + b) [ 1; 2 ] [ 3; 4 ], List.map (add3 1 2) [ 3; 4 ])
    printfn "%A" (List.sortWith (fun a b -> compare b a) [ 2; 9; 4 ])
    let compose f g x = g (f x)
    let inc = (+) 1
    printfn "%d %d" (compose inc inc 1) ((inc >> inc >> (*) 3) 1)

    try
        apply2 (fun a b -> if a < b then failwith "raised inside" else 0) |> printfn "%d"
    with Failure message ->
        printfn "%s" message

    0
