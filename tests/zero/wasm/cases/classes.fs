module Classes

type IShape =
    abstract Area: unit -> float
    abstract Name: string

type IScaled =
    inherit IShape
    abstract Scale: factor: float * offset: float -> float

type Named(name: string) =
    let mutable uses = 0
    member _.Name = name

    member this.Use() =
        uses <- uses + 1
        uses

    abstract Describe: unit -> string
    default _.Describe() = "named " + name
    override this.ToString() = "Named " + name

type Special(name: string, extra: int) =
    inherit Named(name)
    member val Count = 0 with get, set
    override this.Describe() = sprintf "special %d, %s" extra (base.Describe())

type Plain() =
    member _.Hello(a: string, b: int) = sprintf "%s=%d" a b

[<AbstractClass>]
type Animal() =
    abstract Sound: unit -> string
    member this.Speak() = "says " + this.Sound()

type Dog() =
    inherit Animal()
    override _.Sound() = "woof"

type Circle(r: float) =
    interface IShape with
        member _.Area() = 3.0 * r * r
        member _.Name = "circle"

type Square(side: float) =
    interface IScaled with
        member _.Scale(factor, offset) = side * factor + offset

    interface IShape with
        member _.Area() = side * side
        member _.Name = "square"

type Stack<'a>() =
    let mutable items: 'a list = []
    member _.Push(x: 'a) = items <- x :: items
    member _.Count = List.length items

    member _.Pop() =
        match items with
        | top :: rest ->
            items <- rest
            Some top
        | [] -> None

type Node(value: int) =
    let mutable next: Node option = None
    member _.Value = value

    member _.Next
        with get () = next
        and set v = next <- v

type Vec =
    { X: int
      Y: int }

    member v.Length2 = v.X * v.X + v.Y * v.Y
    static member (+)(a, b) = { X = a.X + b.X; Y = a.Y + b.Y }
    override v.ToString() = sprintf "<%d,%d>" v.X v.Y

let total (shapes: IShape list) =
    shapes |> List.fold (fun sum shape -> sum + shape.Area()) 0.0

[<EntryPoint>]
let main _ =
    let n = Named "n"
    let s = Special("s", 7)
    s.Count <- 3

    for x in [ n; s :> Named ] do
        let used = x.Use()
        printfn "%s %d %s %O" x.Name used (x.Describe()) x

    printfn "%d %s" (n.Use()) (s.ToString())

    match (s :> Named) with
    | :? Special as sp -> printfn "count %d" sp.Count
    | _ -> printfn "no"

    match n with
    | :? Special -> printfn "wrong"
    | _ -> printfn "not special"

    printfn "%s" (Plain().Hello("a", 1))
    let animal = Dog() :> Animal
    printfn "%s %s" (animal.Speak()) (Dog().Sound())

    let amplitude = 2.0

    let other =
        { new IShape with
            member _.Area() = amplitude
            member this.Name = "expression " + string (this.Area()) }

    let shapes: IShape list = [ Circle 1.0; Square 2.0; other ]

    for sh in shapes do
        printfn "%s %f %b" sh.Name (sh.Area()) (sh :? IScaled)

        match sh with
        | :? IScaled as scaled -> printfn "scaled %f %s" (scaled.Scale(10.0, 0.5)) scaled.Name
        | _ -> ()

    printfn "%f" (total shapes)

    let stack = Stack<string>()
    stack.Push "a"
    stack.Push "b"
    let numbers = Stack<int>()
    numbers.Push 1
    printfn "%d %d %A %A %A" stack.Count numbers.Count (stack.Pop()) (stack.Pop()) (stack.Pop())

    let first = Node 1
    first.Next <- Some(Node 2)

    match first.Next with
    | Some second -> printfn "%d -> %d" first.Value second.Value
    | None -> ()

    printfn "%b %b" (first = first) (first = Node 1)

    let v = { X = 1; Y = 2 } + { X = 3; Y = 4 }
    printfn "%d %O %s" v.Length2 v (string v)

    let boxed = box s

    match boxed with
    | :? Named as named -> printfn "boxed %s" named.Name
    | _ -> printfn "boxed other"

    printfn "%s" ((boxed :?> Special).Describe())

    do
        use _ =
            { new System.IDisposable with
                member _.Dispose() = printfn "disposed %s" n.Name }

        printfn "inside"

    try
        (box n :?> Special) |> ignore
    with :? System.InvalidCastException ->
        printfn "invalid cast"

    0
