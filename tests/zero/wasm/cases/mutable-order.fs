// an argument is the value it had when it was computed, also if a later argument writes the variable
let three (a: int) (b: int) (c: int) = a * 100 + b * 10 + c
let tupled (a: int, b: int) (c: int) = a * 100 + b * 10 + c

[<EntryPoint>]
let main _ =
    let apply (f: int -> int -> int -> int) =
        let mutable x = 1
        f x (x <- 5; x) x

    printfn "%d %d" (apply three) (apply (fun a b c -> a * 100 + b * 10 + c))

    let mutable x = 1
    let held = x, (x <- 2; x), x
    printfn "%A" held
    let mutable y = 1
    printfn "%d" (three y (y <- 7; y) y)
    let mutable z = 1
    let pair = 8, 9
    printfn "%d %d" (tupled (z, (z <- 3; z)) z) (tupled pair (z <- 4; z))
    let mutable w = 1
    printfn "%A" [ w; (w <- 2; w); w ]
    let mutable m = 1
    printfn "%d %d" (max m (m <- 9; 0)) (m + (m <- 20; m))
    let mutable s = "a"
    printfn "%s" (s + (s <- "b"; s) + s)
    0
