module Exceptions

exception Overdrawn of amount: int

let check n =
    if n < 0 then invalidArg "n" "must not be negative"
    elif n = 0 then failwith "zero"
    else n

let withdraw balance amount =
    if amount > balance then
        raise (Overdrawn(amount - balance))

    balance - amount

[<EntryPoint>]
let main _ =
    for n in [ 1; 0; -1 ] do
        try
            printfn "ok %d" (check n)
        with e ->
            printfn "error: %s" e.Message

    try
        withdraw 10 25 |> ignore
    with
    | Overdrawn missing -> printfn "overdrawn by %d" missing
    | e -> printfn "other %s" e.Message

    try
        try
            failwith "inner"
        finally
            printfn "finally runs"
    with Failure message ->
        printfn "failure: %s" message

    let attempt () =
        try
            try
                raise (System.InvalidOperationException "again")
            with _ ->
                printfn "rethrowing"
                reraise ()
        with e ->
            printfn "got %s" e.Message

    attempt ()
    failwithf "fatal %d" 42
