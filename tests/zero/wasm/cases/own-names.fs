/// Names the library uses are still the program's: top-level modules like those of `fsharp-wasm-core`
module MapModule

type MapHandle = { Name: string }

let add (x: int) (y: int) = x * y

[<EntryPoint>]
let main _ =
    printfn "%s %d" { Name = "mine" }.Name (add 6 7)
    printfn "%A %d" (Map.add 1 2 Map.empty) (Set.count (set [ 1; 2 ]))
    printfn "%d" (System.Int32.Parse "41" + 1)
    0
