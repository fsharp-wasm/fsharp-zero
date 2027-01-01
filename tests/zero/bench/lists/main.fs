// a list nothing else holds, mapped, filtered and reversed 300 times: what reuse is for
module Bench

[<EntryPoint>]
let main _ =
    let mutable items = List.init 100000 id
    let mutable total = 0

    for round in 1 .. 300 do
        items <- items |> List.map (fun x -> (x + round) % 1000003) |> List.filter (fun x -> x >= 0) |> List.rev
        total <- (total + List.head items) % 1000003

    System.Console.WriteLine(string total + " " + string (List.fold (fun a x -> (a + x) % 1000003) 0 items))
    0
