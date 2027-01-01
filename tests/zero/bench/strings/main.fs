// text built, joined and split again, over and over
module Bench

[<EntryPoint>]
let main _ =
    let mutable total = 0

    for round in 1 .. 40 do
        let names = [| for i in 1 .. 20000 -> "item-" + string (i * round) |]
        let parts = (String.concat "," names).Split(',')

        for part in parts do
            total <- (total + part.Length + (if part.EndsWith "7" then 1 else 0)) % 1000003

    System.Console.WriteLine(string total)
    0
