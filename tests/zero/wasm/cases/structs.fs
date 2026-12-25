// methods of immutable structs held in fields and arrays, single precision mathematics and bit casts
open System

[<Struct>]
type Vec =
    { X: float32; Y: float32 }

    member v.Length = MathF.Sqrt(v.X * v.X + v.Y * v.Y)
    member v.Add(o: Vec) = { X = v.X + o.X; Y = v.Y + o.Y }

[<Struct>]
type Size = { Width: int; Height: int } with
    member s.Area = s.Width * s.Height

/// as the flags of the compiler's own tree: a struct with a constructor, kept in a field that changes
[<Struct>]
type Flags(bits: int64) =
    member _.IsSet = bits &&& 1L <> 0L
    member _.Bits = bits
    member _.With(more: int64) = Flags(bits ||| more)

type Node =
    { mutable NodeFlags: Flags }

    member n.IsSet = n.NodeFlags.IsSet
    member n.Set() = n.NodeFlags <- n.NodeFlags.With 1L

type Holder() =
    let mutable flags = Flags 6L
    static let mutable shared = Flags 8L
    member _.Bits = flags.Bits
    member _.Change() = flags <- flags.With 1L
    static member Shared = shared.Bits

type Shape =
    | Circle of center: Vec * radius: float32
    | Box of at: Vec * size: Size

type Sprite = { Position: Vec; Extent: Size }

let measure (shape: Shape) =
    match shape with
    | Circle(c, r) -> c.Length + r
    | Box(at, size) -> at.Length + float32 size.Area

[<EntryPoint>]
let main _ =
    let points = [| { X = 3.0f; Y = 4.0f }; { X = -1.5f; Y = 0.25f } |]
    let sprite = { Position = points.[0]; Extent = { Width = 3; Height = 7 } }
    printfn "%f %f %d" sprite.Position.Length (points.[1].Add(sprite.Position)).X sprite.Extent.Area
    printfn "%f %f" points.[0].Length (points.[0].Add points.[1]).Length
    printfn "%f %f" (measure (Circle(points.[1], 2.0f))) (measure (Box(points.[0], sprite.Extent)))

    for x in [ 0.0f; 0.5f; -2.5f; 2.5f; 123.456f ] do
        printfn
            "%.6f %.6f %.6f %.6f %.6f %.6f %.6f"
            (MathF.Sin x)
            (MathF.Cos x)
            (MathF.Atan2(x, 1.0f))
            (MathF.Floor x)
            (MathF.Ceiling x)
            (MathF.Round x)
            (MathF.Truncate x)

    printfn "%f %f %f" (MathF.Max(1.0f, 2.0f)) (MathF.Abs -3.5f) (MathF.Pow(2.0f, 10.0f))
    let node = { NodeFlags = Flags 0L }
    let before = node.NodeFlags
    printfn "%b %d" node.IsSet node.NodeFlags.Bits
    node.Set()
    printfn "%b %d %b" node.IsSet node.NodeFlags.Bits before.IsSet
    let holder = Holder()
    printfn "%d" holder.Bits
    holder.Change()
    printfn "%d %d" holder.Bits Holder.Shared
    let mutable at = points.[0]
    printf "%f " at.Length
    at <- at.Add at
    printfn "%f %f" at.Length (at.Add points.[1]).Y
    let bits = BitConverter.SingleToInt32Bits 1.5f
    printfn "%d %f %d %f" bits (BitConverter.Int32BitsToSingle(bits + 1)) (BitConverter.DoubleToInt64Bits -2.0) (BitConverter.Int64BitsToDouble 4611686018427387904L)
    printfn "%b %b %b" (Char.IsControl '\n') (Char.IsControl 'a') (Char.IsControl '\u009f')
    0
