module Numbers

let div (a: int) (b: int) = a / b

[<EntryPoint>]
let main _ =
    let big = System.Int32.MaxValue
    printfn "%d %d %d" (big + 1) (-7 / 2) (-7 % 2)
    printfn "%d %d" 123456789012345L (123456789L * 1000000007L)
    printfn "%d %d %d" (200uy + 100uy) (100y + 100y) (30000s + 30000s)
    printfn "%d %u %d" 4294967295u 3000000000u (4000000000u / 3u)
    printfn "%x %X %o %08x" 255 -1 64 3054
    printfn "[%5d] [%-5d] [%05d] [%+d] [% d]" 42 42 -42 7 7
    printfn "%d %d %d" (6 &&& 3) (6 ||| 3) (6 ^^^ 3)
    printfn "%d %d %d" (1 <<< 31) (-16 >>> 2) (~~~5)
    printfn "%d %d %d %d" (int 3.9) (int -3.9) (int 'A') (int64 -1)
    printfn "%c %d %d" (char 66) (byte 300) (uint16 -1)
    printfn "%f %.2f %.0f %8.3f|" 3.14159265358979 2.675 2.5 -1.0005
    printfn "%f %f" (1.0 / 3.0) (float 7 / float 2)
    printfn "%d %d %b %b" (abs -5) (max 3 9) (nan = nan) (1.5 < 2.0)
    printfn "%s %s %s %s" (string 42) (string -1L) (string true) (string 'z')

    try
        printfn "%d" (div 1 0)
    with e ->
        printfn "caught: %s" e.Message

    0
