// `bool[]` and `byte[]` are packed arrays: everything an array does, at the ends of the element range
type Flag =
    | Off = 0uy
    | On = 200uy

[<EntryPoint>]
let main _ =
    let bytes = [| 0uy; 127uy; 128uy; 255uy |]
    let flags = Array.zeroCreate<bool> 4
    flags.[1] <- true
    printfn "%A %A" bytes flags
    printfn "%d %d" (bytes |> Array.sumBy int) bytes.[3]
    printfn "%A %A" (Array.sort [| 9uy; 3uy; 200uy |]) (Array.rev flags)
    printfn "%A %A" (Array.map (fun b -> b + 1uy) bytes) (Array.filter id flags)
    printfn "%A %A" (Array.copy bytes) (Array.append flags [| true |])
    printfn "%b %b %b" (bytes = Array.copy bytes) (bytes < [| 0uy; 128uy |]) (flags = Array.create 4 false)
    printfn "%A %A" (List.ofArray bytes) (Array.ofList [ Flag.On; Flag.Off ])
    printfn "%A %A" "az09"B [| for i in 250 .. 258 -> byte i |]
    printfn "%A %d" (Array.init 3 (fun i -> i % 2 = 0)) (hash bytes - hash bytes)

    let boxed: obj = box bytes

    match boxed with
    | :? (byte[]) as again -> printfn "bytes %d" again.Length
    | _ -> printfn "other"

    let signed = [| -128y; -1y; 127y |]
    printfn "%A %d" signed (int signed.[0])
    0
