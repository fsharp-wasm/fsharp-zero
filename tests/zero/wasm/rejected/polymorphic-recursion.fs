// expect: polymorphic recursion (depth)
// .NET makes the instances as the program runs; a compiler that makes them ahead of time cannot
let rec depth<'a> (value: 'a) (n: int) : int =
    if n = 0 then 0 else 1 + depth<'a list> [ value ] (n - 1)

[<EntryPoint>]
let main argv =
    printfn "%d" (depth 1 argv.Length)
    0
