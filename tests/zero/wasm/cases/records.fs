// enums and anonymous records
module Demo

type Colour =
    | Red = 0
    | Green = 1
    | Blue = 4

type Code =
    | Low = 1uy
    | High = 200uy

type Paint = { Colour: Colour; Coats: int }

let describe colour =
    match colour with
    | Colour.Red -> "warm"
    | Colour.Blue -> "cold"
    | _ -> "other"

let show (x: 'a) = sprintf "%A" x

[<EntryPoint>]
let main _ =
    let c = Colour.Blue
    printfn "%s %s %d %d" (describe c) (describe Colour.Green) (int c) (int Code.High)
    printfn "%A %A %s %s" c (enum<Colour> 1) (string Colour.Red) (c.ToString())
    printfn "%A %A %O" (enum<Colour> 7) Code.Low Code.High
    printfn "%b %b %b" (c = Colour.Blue) (Colour.Red < c) (c > enum<Colour> 9)
    printfn "%A" [ Colour.Red; Colour.Blue ]
    printfn "%A" { Colour = c; Coats = 2 }
    printfn "%A %A" (Some Colour.Green) (show 1, show Colour.Green)

    let person = {| Name = "a"; Age = 3 |}
    let older = {| person with Age = 4 |}
    let wider = {| older with City = "b" |}
    printfn "%s %d %d %s" person.Name person.Age older.Age wider.City
    printfn "%b %b %b" (person = older) (person < older) (person = {| Age = 3; Name = "a" |})
    printfn "%A" person
    printfn "%A" wider
    printfn "%A" [ {| X = 1; Y = 2.5 |} ]
    printfn "%s" (show {| Flag = true; Items = [ 1; 2 ] |})

    let counts = [ Colour.Red; Colour.Blue; Colour.Red ] |> List.countBy id
    printfn "%A" counts
    0
