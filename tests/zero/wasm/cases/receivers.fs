type Counter() =
    let mutable errorNum = 42
    let mutable big = 7L
    let ratio = 0.5
    member _.Text = errorNum.ToString("0000") + " " + big.ToString() + " " + ratio.ToString()
    member _.Order = errorNum.CompareTo 41
    member _.Bump() = errorNum <- errorNum + 1

[<EntryPoint>]
let main _ =
    let c = Counter()
    printfn "%s %d %s %s" c.Text c.Order ((-7).ToString("000")) (255uy.ToString("00000"))
    c.Bump()
    printfn "%s" c.Text
    let pairs = [| System.Collections.Generic.KeyValuePair(1, "a") |]
    printfn "%d %s %s" pairs[0].Key pairs[0].Value (string (box pairs[0].Value))
    0
