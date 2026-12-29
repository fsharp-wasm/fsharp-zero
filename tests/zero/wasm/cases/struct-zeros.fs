// .NET's default of a struct is a struct of defaults, also in the elements of `Array.zeroCreate`
module Demo

[<Struct>]
type Choice3 =
    | First of number: int * label: string
    | Second

[<Struct>]
type Pair = { Left: int voption; Right: Choice3 }

type Holder() =
    [<DefaultValue>]
    val mutable private held: int voption

    member this.Held = this.held

let show (v: int voption) =
    match v with
    | ValueSome x -> string x
    | ValueNone -> "none"

let describe (c: Choice3) =
    match c with
    | First(n, label) -> sprintf "%d %s" n (if isNull label then "null" else label)
    | Second -> "second"

let first<'T> () : 'T[] = Array.zeroCreate<'T> 2

[<EntryPoint>]
let main _ =
    printfn "%s" (show Unchecked.defaultof<int voption>)
    printfn "%s" (describe Unchecked.defaultof<Choice3>)
    let pair = Unchecked.defaultof<Pair>
    printfn "%s %s" (show pair.Left) (describe pair.Right)
    let struct (a, b) = Unchecked.defaultof<struct (int * int voption)>
    printfn "%d %s" a (show b)
    printfn "%s" (show (first<int voption> ()).[1])
    printfn "%s" (describe (first<Choice3> ()).[0])
    printfn "%s" (show (Holder().Held))
    printfn "%b" (isNull Unchecked.defaultof<string>)
    0
