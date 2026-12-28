// F# lets a function that takes an `obj` be given anything: it coerces the function, not the argument
let kind (x: obj) =
    match x with
    | :? int as n when n > 0 -> "positive"
    | :? int -> "number"
    | _ -> "other"

let both (a: obj) (b: obj) = kind a + " " + kind b

let apply (f: int -> string) = f 7

[<EntryPoint>]
let main _ =
    printfn "%s %s %s" (kind 3) (kind -3) (kind "x")
    printfn "%s" (both 1 "y")
    printfn "%A" (List.map kind [ 1; -1; 0 ])
    printfn "%s %s" (apply kind) (apply (both 2))
    let mutable made = 0
    let make () =
        made <- made + 1
        kind
    printfn "%A %d" (List.map (make ()) [ 1; 2; 3 ]) made
    0
