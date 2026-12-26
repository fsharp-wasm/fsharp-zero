// values in a recursive group: an object that names itself, a partial application, a record that leads back to itself

#nowarn "40"

type IVisit =
    abstract Visit: int -> int

let traverse (visitor: IVisit) n = visitor.Visit n

let search (limit: int) =
    let rec visitor =
        { new IVisit with
            member _.Visit n = if n >= limit then n else traverse visitor (n + 1) }

    traverse visitor 0

let walk (items: int list) =
    let mutable calls = 0

    let rec walkWith (scale: int) (items: int list) =
        match items with
        | [] -> 0
        | head :: tail -> head * scale + walkAll tail

    and walkAll = walkWith 2

    and walkOdd =
        calls <- calls + 1
        fun items -> walkAll (List.filter (fun x -> x % 2 = 1) items)

    walkOdd items + calls

type Node = { Name: string; Next: unit -> Node }

[<EntryPoint>]
let main _ =
    printfn "%d %d" (search 5) (walk [ 1; 2; 3 ])
    let rec loop = { Name = "loop"; Next = fun () -> loop }
    printfn "%s %b" (loop.Next().Next()).Name (obj.ReferenceEquals(loop.Next(), loop))
    let rec evens = seq { yield 0; yield! Seq.map ((+) 2) evens }
    printfn "%A" (Seq.toList (Seq.truncate 4 evens))
    0
