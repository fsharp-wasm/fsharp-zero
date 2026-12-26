// a function that calls itself in its place: all arguments are computed before a parameter changes, and what was
// made from a parameter in one round keeps the value it had then
let rec gcd a b = if b = 0 then a else gcd b (a % b)

let rec rotate n a b c =
    if n = 0 then sprintf "%d %d %d" a b c else rotate (n - 1) c a b

let rec thunks i (made: (unit -> int) list) =
    if i = 4 then List.rev made
    else thunks (i + 1) ((fun () -> i) :: made)

let rec count (n: int) (acc: int64) =
    match n % 3 with
    | _ when n = 0 -> acc
    | 0 -> count (n - 1) (acc + 3L)
    | 1 -> count (n - 1) (acc + 1L)
    | _ -> count (n - 1) acc

let rec even n = if n = 0 then true else odd (n - 1)
and odd n = if n = 0 then false else even (n - 1)

[<EntryPoint>]
let main _ =
    printfn "%d %s" (gcd 1071 462) (rotate 4 1 2 3)
    printfn "%A" [ for thunk in thunks 0 [] -> thunk () ]
    printfn "%d %b" (count 3000000 0L) (even 100001)
    0
