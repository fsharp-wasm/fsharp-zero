module Functions

let add a b = a + b
let apply f x = f x
let twice f = f >> f
let compose (f: int -> int) g x = g (f x)
let counter () =
    let mutable n = 0

    fun () ->
        n <- n + 1
        n

let inline square x = x * x

let rec isEven n = if n = 0 then true else isOdd (n - 1)
and isOdd n = if n = 0 then false else isEven (n - 1)

let pair (a, b) c = a + b + c

[<EntryPoint>]
let main _ =
    let inc = add 1
    printfn "%d %d %d" (inc 2) (apply inc 3) (apply (add 10) 4)
    let next = counter ()
    next () |> ignore
    printfn "%d" (next ())
    printfn "%d %d" (5 |> inc |> (*) 3) (compose inc ((*) 2) 5)
    printfn "%d %f" (square 7) (square 1.5)
    printfn "%b %b" (isEven 100000) (isOdd 7)
    let offset = 100
    let shifted x = x + offset
    let rec down n = if n = 0 then offset else down (n - 1)
    printfn "%d %d" (shifted 1) (down 5)
    let fs = [ add; (-); fun a b -> a * b + offset ]

    for f in fs do
        printf "%d " (f 8 3)

    printfn ""
    let t = (1, 2)
    printfn "%d %d" (pair t 3) (pair (4, 5) 6)
    let identity x = x
    printfn "%d %s" (identity 5) (identity "five")
    let show = printfn "value %d"
    show 1
    show 2
    0
