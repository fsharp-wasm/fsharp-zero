module Hello

let rec fib n =
    if n < 2 then n else fib (n - 1) + fib (n - 2)

[<EntryPoint>]
let main _ =
    printfn "hello %s, fib(20) = %d" "world" (fib 20)
    eprintfn "this goes to stderr"
    printfn "umlauts and more: äöü € 𝔽"
    0
