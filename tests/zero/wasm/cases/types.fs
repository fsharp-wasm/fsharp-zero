module Types

// same shape, different types: a type test must tell them apart
exception Missing of string
exception Denied of string

let describe (e: exn) =
    match e with
    | Missing what -> "missing " + what
    | Denied what -> "denied " + what
    | _ -> "other"

[<EntryPoint>]
let main _ =
    for e in [ Missing "a"; Denied "b" ] do
        printfn "%s | %b %b" (describe e) (e :? Missing) (e :? Denied)

    0
