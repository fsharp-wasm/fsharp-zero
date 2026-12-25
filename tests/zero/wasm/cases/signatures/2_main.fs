module Signatures.Main

open Signatures

[<EntryPoint>]
let main _ =
    let a: Shapes.Ref = { Name = "a" }
    let b: Shapes.Entity = { Name = "b" }
    printfn "%b %b" (Shapes.same a a) (Shapes.same a b)
    printfn "%s" (Shapes.names [ a; b ])
    let text, n = Shapes.pair "x"
    let number, _ = Shapes.pair 5
    printfn "%s %d %d" text n number
    let table = Shapes.Table<int>()
    table["k"] <- 1
    printfn "%d %d" (Shapes.count table) (Shapes.fallback ValueNone)
    printfn "%s" (Shapes.Nested.twice b)
    0
