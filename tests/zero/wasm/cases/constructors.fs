type Base(v: int) =
    member _.V = v

type Plain =
    val x: int
    val mutable y: string
    new(x) = { x = x; y = "-" }
    new() as this =
        Plain(7)
        then this.y <- "made"

type Derived =
    inherit Base
    val w: int
    new(v) = { inherit Base(v * 2); w = v }

type Self =
    val mutable n: int
    new(n) as this =
        { n = n }
        then this.n <- this.n + 1

type Deep(a: int) =
    member _.A = a
    new() = Deep(5)

type Lazy =
    val mutable z: int
    [<DefaultValue>] val mutable unset: string
    new() = { z = 2 }

[<EntryPoint>]
let main _ =
    let p, q = Plain 3, Plain()
    printfn "%d %s %d %s" p.x p.y q.x q.y
    let d = Derived 4
    printfn "%d %d %d" d.V d.w (Self 1).n
    printfn "%d %d %b" (Deep()).A (Lazy()).z (isNull (Lazy()).unset)
    0
