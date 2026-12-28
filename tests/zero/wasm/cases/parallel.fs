// Array.Parallel: the results are those of the sequential functions.
[<EntryPoint>]
let main _ =
    let xs = Array.Parallel.init 6 id
    let squares = xs |> Array.Parallel.map (fun x -> x * x)
    let tagged = squares |> Array.Parallel.mapi (fun i s -> i + s)
    let odd = tagged |> Array.Parallel.choose (fun t -> if t % 2 = 1 then Some t else None)
    let twice = odd |> Array.Parallel.collect (fun t -> [| t; t |])
    let seen = Array.zeroCreate<int> 6
    xs |> Array.Parallel.iter (fun x -> seen[x] <- x + 1)
    xs |> Array.Parallel.iteri (fun i x -> seen[i] <- seen[i] * x)
    printfn "%A %A %A" squares twice seen
    0
