module Control

[<EntryPoint>]
let main _ =
    for i in 1 .. 3 do
        printf "%d;" i

    for i = 3 downto 1 do
        printf "%d;" i

    for i in 10 .. -3 .. 1 do
        printf "%d;" i

    for i in 0 .. 0 do
        printf "one;"

    for i in 1 .. 0 do
        printf "never;"

    printfn ""

    for x in [ 1; 2; 3 ] do
        printf "%d " x

    for x in [| "a"; "b" |] do
        printf "%s " x

    for c in "xyz" do
        printf "%c" c

    printfn ""
    let mutable n = 0

    while n < 5 do
        n <- n + 2

    printfn "%d" n

    let classify i =
        match i with
        | 0 -> "zero"
        | 1
        | 2 -> "small"
        | _ when i < 0 -> "negative"
        | _ -> "large"

    for i in -1 .. 3 do
        printf "%s," (classify i)

    printfn ""

    match "b" with
    | "a" -> printfn "A"
    | "b" -> printfn "B"
    | _ -> printfn "?"

    let rec loop i acc =
        if i > 1000000 then acc else loop (i + 1) (acc + int64 i)

    printfn "%d" (loop 1 0L)
    0
