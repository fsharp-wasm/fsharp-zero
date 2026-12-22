module Interpolation

type P = { Name: string; Age: int }

[<EntryPoint>]
let main _ =
    let n = -42
    let s = "text"
    let r = { Name = "Ada"; Age = 36 }
    printfn $"n={n} next={n + 1} {s}|{1.5:F2} {n,6}|{n,-6}|{7:D3} {n:D4} {255:X} {255:x4} {3:F} {2.675:F2}"
    let typed: string = $"%d{n} %s{s} %5d{n} %-5s{s}| %.3f{2.0} 100%% %A{r} %b{true} %c{'x'}"
    printfn "%s" typed
    printfn $"{true} {'c'} {3.0} {0.1} {1e20} {None} {Some 3} {[ 1; 2 ]} {(1, s)}"
    printfn $"{r}"
    let name = "nested"
    let inner = $"""<{$"[{name}]"}>"""
    eprintfn $"{inner}"
    printfn "%s" (sprintf $"{r.Name} is {r.Age}")
    let total = List.sum [ 1; 2; 3 ]
    printfn $"""sum={total} doubled={[ for x in 1 .. 3 -> x * 2 ] |> List.map string |> String.concat ","}"""

    try
        failwithf $"bad {n}"
    with e ->
        printfn $"{e.Message}"

    0
