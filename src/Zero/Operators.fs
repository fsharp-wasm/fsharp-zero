/// F#'s operators on the shapes of the layout: arithmetic as .NET does it, conversions, structural equality and order.
module internal FSharp.Zero.Wasm.Operators

open FSharp.Compiler.Text
open FSharp.Compiler.TypedTree
open FSharp.Compiler.TypedTreeOps
open WasmGc.Core.AST
open FSharp.Zero.Wasm.Layout
open FSharp.Zero.Wasm.Ir

/// The exception kinds, as the runtime library names them
[<RequireQualifiedAccess>]
module Kind =
    [<Literal>]
    let Failure = 0

    [<Literal>]
    let Argument = 1

    [<Literal>]
    let InvalidOperation = 2

    [<Literal>]
    let KeyNotFound = 3

    [<Literal>]
    let ArgumentNull = 4

    [<Literal>]
    let DivideByZero = 5

    [<Literal>]
    let InvalidCast = 6

    [<Literal>]
    let ArgumentOutOfRange = 7

    [<Literal>]
    let NotSupported = 8

    [<Literal>]
    let Overflow = 9

    [<Literal>]
    let NullReference = 10

    /// the .NET exception types the back end knows: the kinds each stands for (itself and what derives from it)
    let types =
        dict [
            "System.ArgumentException", [ Argument; ArgumentNull; ArgumentOutOfRange ]
            "System.ArithmeticException", [ DivideByZero; Overflow ]
            "System.OverflowException", [ Overflow ]
            "System.ArgumentNullException", [ ArgumentNull ]
            "System.ArgumentOutOfRangeException", [ ArgumentOutOfRange ]
            "System.InvalidOperationException", [ InvalidOperation ]
            "System.Collections.Generic.KeyNotFoundException", [ KeyNotFound ]
            "System.DivideByZeroException", [ DivideByZero ]
            "System.InvalidCastException", [ InvalidCast ]
            "System.NotSupportedException", [ NotSupported ]
            "System.NullReferenceException", [ NullReference ]
        ]

    let ofType (fullName: string) =
        match types.TryGetValue fullName with
        | true, kinds -> Some kinds
        | _ -> None

/// wraps a result of `byte`, `int16` and the like back into its range
let normalize (bits: int) (signed: bool) (e: WExpr) =
    match bits with
    | 8
    | 16 when signed -> binary WBinaryOp.ShrS WType.I32 (binary WBinaryOp.Shl WType.I32 e (i32 (32 - bits))) (i32 (32 - bits))
    | 8
    | 16 -> binary WBinaryOp.And WType.I32 e (i32 ((1 <<< bits) - 1))
    | _ -> e

/// `view`: a type that is compared through another, and the way there (a map through its entries);
/// `custom`: `Equals` or `CompareTo` where the type, or the value, decides
type Operators
    (
        layout: Layout,
        ir: ModuleBuilder,
        runtime: string -> WExpr list -> WExpr,
        view: TType -> (TType * (WExpr -> WExpr)) option,
        custom: TType -> string -> (WExpr -> WExpr -> WExpr) option
    ) =

    let text = WType.Ref(StringTypeIdx, true)

    member _.Raise(kind: int, message: WExpr) : WExpr =
        let exn = layout.ExceptionType
        WExpr.Throw(WExpr.StructNew(exn, [ i32 kind; message ], WType.Ref(exn, true)))

    member this.Arithmetic(m: range, operator: string, shape: Shape, a: WExpr, b: WExpr) : WExpr =
        match shape with
        | Shape.Int32(bits, signed) ->
            let apply op a b = normalize bits signed (binary op WType.I32 a b)
            this.Integral(m, operator, signed, WType.I32, i32 0, apply, a, b)
        | Shape.Int64 signed -> this.Integral(m, operator, signed, WType.I64, i64 0L, (fun op -> binary op WType.I64), a, b)
        | Shape.Float32
        | Shape.Float64 ->
            let ty = shape.WFloat

            match operator with
            | "op_Addition" -> binary WBinaryOp.Add ty a b
            | "op_Subtraction" -> binary WBinaryOp.Sub ty a b
            | "op_Multiply" -> binary WBinaryOp.Mul ty a b
            | "op_Division" -> binary WBinaryOp.DivS ty a b
            | "op_Modulus" when ty = WType.F64 -> runtime "Fmod" [ a; b ]
            | "op_Modulus" ->
                // exact in double precision, so exact after rounding back
                let promote e = WExpr.Unary(WUnaryOp.PromoteF32, e, WType.F64)
                WExpr.Unary(WUnaryOp.DemoteF64, runtime "Fmod" [ promote a; promote b ], WType.F32)
            | _ -> unsupported m "%s on floating point numbers" operator
        | Shape.String when operator = "op_Addition" -> runtime "concat" [ a; b ]
        | _ -> unsupported m "%s on this type" operator

    member private this.Integral
        (m: range, operator: string, signed: bool, ty: WType, zero: WExpr, apply: WBinaryOp -> WExpr -> WExpr -> WExpr, a: WExpr, b: WExpr)
        : WExpr =
        let divide op =
            match b with
            | WExpr.Const(WConst.I32 n) when n <> 0 && n <> -1 -> apply op a b
            | WExpr.Const(WConst.I64 n) when n <> 0L && n <> -1L -> apply op a b
            | _ ->
                // operands in order, then the check .NET would make
                ir.Bind(
                    a,
                    fun a ->
                        ir.Bind(
                            b,
                            fun b ->
                                let message = ir.Literal "Attempted to divide by zero."

                                WExpr.If(
                                    compare WCompareOp.Eq b zero,
                                    this.Raise(Kind.DivideByZero, message),
                                    apply op a b,
                                    ty
                                )
                        )
                )

        match operator with
        | "op_Addition" -> apply WBinaryOp.Add a b
        | "op_Subtraction" -> apply WBinaryOp.Sub a b
        | "op_Multiply" -> apply WBinaryOp.Mul a b
        | "op_Division" -> divide (if signed then WBinaryOp.DivS else WBinaryOp.DivU)
        | "op_Modulus" -> divide (if signed then WBinaryOp.RemS else WBinaryOp.RemU)
        | "op_BitwiseAnd" -> apply WBinaryOp.And a b
        | "op_BitwiseOr" -> apply WBinaryOp.Or a b
        | "op_ExclusiveOr" -> apply WBinaryOp.Xor a b
        | _ -> unsupported m "%s on integers" operator

    /// `<<<` and `>>>`: the count is an int32 whatever is shifted
    member _.Shift(m: range, left: bool, shape: Shape, value: WExpr, count: WExpr) : WExpr =
        match shape with
        | Shape.Int32(bits, signed) ->
            let count =
                match bits with
                | 8
                | 16 -> binary WBinaryOp.And WType.I32 count (i32 (bits - 1))
                | _ -> count

            let op =
                if left then WBinaryOp.Shl
                elif signed then WBinaryOp.ShrS
                else WBinaryOp.ShrU

            normalize bits signed (binary op WType.I32 value count)
        | Shape.Int64 signed ->
            let op =
                if left then WBinaryOp.Shl
                elif signed then WBinaryOp.ShrS
                else WBinaryOp.ShrU

            binary op WType.I64 value (WExpr.Unary(WUnaryOp.ExtendI32S, count, WType.I64))
        | _ -> unsupported m "a shift of this type"

    member _.Negate(m: range, shape: Shape, a: WExpr) : WExpr =
        match shape with
        | Shape.Int32(bits, signed) -> normalize bits signed (WExpr.Unary(WUnaryOp.Neg, a, WType.I32))
        | Shape.Int64 _ -> WExpr.Unary(WUnaryOp.Neg, a, WType.I64)
        | Shape.Float32 -> WExpr.Unary(WUnaryOp.Neg, a, WType.F32)
        | Shape.Float64 -> WExpr.Unary(WUnaryOp.Neg, a, WType.F64)
        | _ -> unsupported m "negation of this type"

    /// `int`, `byte`, `float`, `char` …
    member _.Convert(m: range, target: Shape, source: Shape, e: WExpr) : WExpr =
        let unary op ty e = WExpr.Unary(op, e, ty)
        // an unsigned 32 bit number as a signed 64 bit one
        let widened e = unary WUnaryOp.ExtendI32U WType.I64 e

        match target, source with
        | Shape.Int32(bits, signed), Shape.Int32 _ -> normalize bits signed e
        | Shape.Int32(bits, signed), Shape.Int64 _ -> normalize bits signed (unary WUnaryOp.WrapI64 WType.I32 e)
        | Shape.Int32(32, false), (Shape.Float32 | Shape.Float64) ->
            let value =
                if source.WFloat = WType.F32 then unary WUnaryOp.PromoteF32 WType.F64 e else e

            unary WUnaryOp.WrapI64 WType.I32 (unary WUnaryOp.TruncSatF64S WType.I64 value)
        | Shape.Int32(bits, signed), Shape.Float64 -> normalize bits signed (unary WUnaryOp.TruncSatF64S WType.I32 e)
        | Shape.Int32(bits, signed), Shape.Float32 -> normalize bits signed (unary WUnaryOp.TruncSatF32S WType.I32 e)
        | Shape.Int64 _, Shape.Int32(_, true) -> unary WUnaryOp.ExtendI32S WType.I64 e
        | Shape.Int64 _, Shape.Int32(_, false) -> widened e
        | Shape.Int64 _, Shape.Int64 _ -> e
        | Shape.Int64 signed, (Shape.Float32 | Shape.Float64) ->
            let value = if source.WFloat = WType.F32 then unary WUnaryOp.PromoteF32 WType.F64 e else e
            let truncated v = unary WUnaryOp.TruncSatF64S WType.I64 v

            if signed then
                truncated value
            else
                // from 2^63 on the signed instruction saturates: truncate what is above it and set the top bit
                let half = WExpr.Const(WConst.F64 9223372036854775808.0)

                ir.Bind(
                    value,
                    fun value ->
                        let upper =
                            binary
                                WBinaryOp.Or
                                WType.I64
                                (truncated (binary WBinaryOp.Sub WType.F64 value half))
                                (i64 System.Int64.MinValue)

                        WExpr.If(compare WCompareOp.LtS value half, truncated value, upper, WType.I64)
                )
        | (Shape.Float32 | Shape.Float64), _ ->
            let ty = target.WFloat

            match source with
            | Shape.Int32(32, false) -> unary WUnaryOp.ConvertI64S ty (widened e)
            | Shape.Int32 _ -> unary WUnaryOp.ConvertI32S ty e
            | Shape.Int64 true -> unary WUnaryOp.ConvertI64S ty e
            // no unsigned instruction: above 2^63 convert half, the lost bit kept so that the rounding is right
            | Shape.Int64 false ->
                ir.Bind(
                    e,
                    fun e ->
                        let halved =
                            binary
                                WBinaryOp.Or
                                WType.I64
                                (binary WBinaryOp.ShrU WType.I64 e (i64 1L))
                                (binary WBinaryOp.And WType.I64 e (i64 1L))

                        let half = unary WUnaryOp.ConvertI64S ty halved

                        WExpr.If(
                            compare WCompareOp.LtS e (i64 0L),
                            binary WBinaryOp.Add ty half half,
                            unary WUnaryOp.ConvertI64S ty e,
                            ty
                        )
                )
            | Shape.Float32 when ty = WType.F64 -> unary WUnaryOp.PromoteF32 ty e
            | Shape.Float64 when ty = WType.F32 -> unary WUnaryOp.DemoteF64 ty e
            | Shape.Float32
            | Shape.Float64 -> e
            | _ -> unsupported m "this conversion to a floating point number"
        | _ -> unsupported m "this conversion"

    member this.Equal(m: range, ty: TType, a: WExpr, b: WExpr) : WExpr =
        match view ty, custom ty "Equals" with
        | Some(seen, convert), _ -> this.Equal(m, seen, convert a, convert b)
        | None, Some equals -> equals a b
        | None, None -> this.EqualShape(m, ty, a, b)

    member private this.EqualShape(m: range, ty: TType, a: WExpr, b: WExpr) : WExpr =
        match layout.Shape ty with
        | Shape.Int32 _
        | Shape.Int64 _
        | Shape.Float32
        | Shape.Float64 -> compare WCompareOp.Eq a b
        | Shape.String -> runtime "equalStrings" [ a; b ]
        | Shape.Exception
        | Shape.Object _ -> compare WCompareOp.RefEq a b
        | Shape.Function _ -> unsupported m "equality of functions"
        | Shape.Opaque -> unsupported m "equality of values whose type is not known (obj)"
        | shape -> WExpr.Call(this.Equality(m, ty, shape), [ a; b ], WType.I32)

    member private this.Equality(m: range, ty: TType, shape: Shape) : string =
        let w = layout.WType ty
        let key = layout.Key ty

        ir.Generated(
            $"eq{key}",
            [ "a", w; "b", w ],
            WType.I32,
            fun self ->
                let a = WExpr.LocalGet("a", w)
                let b = WExpr.LocalGet("b", w)

                // field by field, the last field of the same type in tail position (lists do not grow the stack)
                let allEqual (fields: (TType * WExpr * WExpr) list) =
                    let rec chain fields =
                        match fields with
                        | [] -> i32 1
                        | [ (t, x, y) ] when layout.Key t = key -> WExpr.TailCall(self, [ x; y ], WType.I32)
                        | [ (t, x, y) ] -> this.Equal(m, t, x, y)
                        | (t, x, y) :: rest -> andAlso (this.Equal(m, t, x, y)) (chain rest)

                    chain fields

                match shape with
                | Shape.Tuple _
                | Shape.Record _ -> allEqual (this.Components(shape, a, b))
                | Shape.Union(tcref, args) ->
                    let union = layout.Union(tcref, args)
                    let tag x = WExpr.StructGet(x, 0, WType.I32)

                    ir.Bind(
                        tag a,
                        fun tagA ->
                            let cases =
                                tcref.UnionCasesAsList
                                |> List.mapi (fun i case -> i, case)
                                |> List.filter (fun (i, _) -> not (snd union.Cases[i]).IsEmpty)

                            let sameCase =
                                List.foldBack
                                    (fun (i, case) other ->
                                        let index, fieldTypes = union.Cases[i]
                                        let cast x = WExpr.Cast(x, WType.Ref(index, true))

                                        let fields =
                                            layout.CaseTypes(tcref, args, case)
                                            |> List.mapi (fun f t ->
                                                let get x = WExpr.StructGet(cast x, f + 1, fieldTypes[f])
                                                t, get a, get b)

                                        WExpr.If(equalsI32 tagA (i32 i), allEqual fields, other, WType.I32))
                                    cases
                                    (i32 1)

                            andAlso (equalsI32 tagA (tag b)) sameCase
                    )
                | Shape.Array element ->
                    this.Elements(
                        ty,
                        element,
                        a,
                        b,
                        (fun la lb -> WExpr.If(equalsI32 la lb, i32 -1, i32 0, WType.I32)),
                        (fun x y -> this.Equal(m, element, x, y)),
                        (fun r -> isZero r),
                        (i32 0),
                        (i32 1)
                    )
                | _ -> unsupported m "equality of this type"
        )

    /// the fields of two tuples or records, pairwise
    member private _.Components(shape: Shape, a: WExpr, b: WExpr) : (TType * WExpr * WExpr) list =
        let types, wtypes =
            match shape with
            | Shape.Tuple elements -> elements, List.map layout.WType elements
            | Shape.Record(tcref, args) ->
                let types = layout.FieldTypes(tcref, args)
                types, List.map layout.WType types
            | _ -> [], []

        List.zip types wtypes
        |> List.mapi (fun i (t, w) -> t, WExpr.StructGet(a, i, w), WExpr.StructGet(b, i, w))

    /// A walk over two arrays: `lengths` decides from the lengths (-1: go on), then element by element until one decides
    member private _.Elements
        (ty: TType, element: TType, a: WExpr, b: WExpr, lengths, each: WExpr -> WExpr -> WExpr, decides: WExpr -> WExpr, ifNull: WExpr, atEnd: WExpr)
        : WExpr =
        let w = layout.WType element
        ignore ty
        let la = WExpr.LocalGet("la", WType.I32)
        let lb = WExpr.LocalGet("lb", WType.I32)
        let i = WExpr.LocalGet("i", WType.I32)
        let r = WExpr.LocalGet("r", WType.I32)

        let loop =
            WExpr.Loop(
                "each",
                WExpr.If(
                    compare WCompareOp.LtS i la,
                    WExpr.Sequence
                        [
                            WExpr.Assign("r", each (WExpr.ArrayGet(a, i, w)) (WExpr.ArrayGet(b, i, w)))
                            WExpr.If(decides r, WExpr.Return(Some r), WExpr.Nop, WType.Void)
                            WExpr.Assign("i", add i (i32 1))
                            WExpr.Continue("each", [])
                        ],
                    WExpr.Nop,
                    WType.Void
                ),
                WType.Void
            )

        WExpr.If(
            orElse (WExpr.RefIsNull a) (WExpr.RefIsNull b),
            ifNull,
            WExpr.Let(
                "la",
                WExpr.ArrayLen a,
                WExpr.Let(
                    "lb",
                    WExpr.ArrayLen b,
                    WExpr.Let(
                        "early",
                        lengths la lb,
                        WExpr.If(
                            compare WCompareOp.Ne (WExpr.LocalGet("early", WType.I32)) (i32 -1),
                            WExpr.LocalGet("early", WType.I32),
                            WExpr.LetMut("i", i32 0, WExpr.LetMut("r", i32 0, WExpr.Sequence [ loop; atEnd ])),
                            WType.I32
                        )
                    )
                )
            ),
            WType.I32
        )

    /// equal values have equal hashes; the numbers themselves are not .NET's
    member this.Hash(m: range, ty: TType, value: WExpr) : WExpr =
        match view ty, custom ty "GetHashCode" with
        | Some(seen, convert), _ -> this.Hash(m, seen, convert value)
        | None, Some hashed -> hashed value value
        | None, None ->
            let folded (bits: WExpr) =
                ir.Bind(
                    bits,
                    fun bits ->
                        binary
                            WBinaryOp.Xor
                            WType.I32
                            (WExpr.Unary(WUnaryOp.WrapI64, bits, WType.I32))
                            (WExpr.Unary(WUnaryOp.WrapI64, binary WBinaryOp.ShrU WType.I64 bits (i64 32L), WType.I32))
                )

            // adding zero turns -0.0 into 0.0, which it equals
            let floating (x: WExpr) =
                folded (WExpr.Unary(WUnaryOp.ReinterpretF64ToI64, binary WBinaryOp.Add WType.F64 x (WExpr.Const(WConst.F64 0.0)), WType.I64))

            match layout.Shape ty with
            | Shape.Int32 _ -> value
            | Shape.Int64 _ -> folded value
            | Shape.Float32 -> floating (WExpr.Unary(WUnaryOp.PromoteF32, value, WType.F64))
            | Shape.Float64 -> floating value
            | Shape.String -> runtime "hashString" [ value ]
            | Shape.Exception
            | Shape.Function _ -> i32 0
            | shape ->
                let w = layout.WType ty

                let name =
                    ir.Generated(
                        $"hash{layout.Key ty}",
                        [ "a", w ],
                        WType.I32,
                        fun _ -> this.HashShape(m, ty, shape, WExpr.LocalGet("a", w))
                    )

                WExpr.Call(name, [ value ], WType.I32)

    member private this.HashShape(m: range, ty: TType, shape: Shape, a: WExpr) : WExpr =
        let combine (seed: WExpr) (fields: (TType * WExpr) list) =
            (seed, fields)
            ||> List.fold (fun h (t, x) ->
                binary WBinaryOp.Add WType.I32 (binary WBinaryOp.Mul WType.I32 h (i32 31)) (this.Hash(m, t, x)))

        match shape with
        | Shape.Tuple _
        | Shape.Record _ -> combine (i32 17) [ for t, x, _ in this.Components(shape, a, a) -> t, x ]
        | Shape.Union(tcref, args) ->
            let union = layout.Union(tcref, args)
            let tag = WExpr.StructGet(a, 0, WType.I32)

            List.foldBack
                (fun (i, case) other ->
                    let index, fieldTypes = union.Cases[i]

                    let fields =
                        layout.CaseTypes(tcref, args, case)
                        |> List.mapi (fun f t -> t, WExpr.StructGet(WExpr.Cast(a, WType.Ref(index, true)), f + 1, fieldTypes[f]))

                    WExpr.If(equalsI32 tag (i32 i), combine (i32 i) fields, other, WType.I32))
                (tcref.UnionCasesAsList
                 |> List.indexed
                 |> List.filter (fun (i, _) -> not (snd union.Cases[i]).IsEmpty))
                tag
        | Shape.Array _ -> WExpr.If(WExpr.RefIsNull a, i32 0, WExpr.ArrayLen a, WType.I32)
        | _ -> unsupported m "the hash of this type"

    /// negative, zero or positive, as `compare` returns it
    member this.Order(m: range, ty: TType, a: WExpr, b: WExpr) : WExpr =
        match view ty, custom ty "CompareTo" with
        | Some(seen, convert), _ -> this.Order(m, seen, convert a, convert b)
        | None, Some compare -> compare a b
        | None, None -> this.OrderShape(m, ty, a, b)

    member private this.OrderShape(m: range, ty: TType, a: WExpr, b: WExpr) : WExpr =
        match layout.Shape ty with
        | Shape.String -> runtime "compareStrings" [ a; b ]
        | shape ->
            let w = layout.WType ty

            let name =
                ir.Generated(
                    $"cmp{layout.Key ty}",
                    [ "a", w; "b", w ],
                    WType.I32,
                    fun self -> this.Ordering(m, ty, shape, self, WExpr.LocalGet("a", w), WExpr.LocalGet("b", w))
                )

            WExpr.Call(name, [ a; b ], WType.I32)

    member private this.Ordering(m: range, ty: TType, shape: Shape, self: string, a: WExpr, b: WExpr) : WExpr =
        let pick cond x y = WExpr.If(cond, x, y, WType.I32)
        let less, greater = this.LessGreater shape

        let lexicographic (fields: (TType * WExpr * WExpr) list) =
            let key = layout.Key ty

            let rec chain fields =
                match fields with
                | [] -> i32 0
                | [ (t, x, y) ] when layout.Key t = key -> WExpr.TailCall(self, [ x; y ], WType.I32)
                | [ (t, x, y) ] -> this.Order(m, t, x, y)
                | (t, x, y) :: rest ->
                    ir.Bind(this.Order(m, t, x, y), fun r -> WExpr.If(isZero r, chain rest, r, WType.I32))

            chain fields

        match shape with
        | Shape.Int32 _
        | Shape.Int64 _ -> pick (compare less a b) (i32 -1) (pick (compare greater a b) (i32 1) (i32 0))
        | Shape.Float32
        | Shape.Float64 ->
            // NaN is below every number and equal to itself
            pick
                (compare less a b)
                (i32 -1)
                (pick
                    (compare greater a b)
                    (i32 1)
                    (pick
                        (compare WCompareOp.Eq a b)
                        (i32 0)
                        (pick (compare WCompareOp.Eq a a) (i32 1) (pick (compare WCompareOp.Eq b b) (i32 -1) (i32 0)))))
        | Shape.Tuple _
        | Shape.Record _ -> lexicographic (this.Components(shape, a, b))
        | Shape.Union(tcref, args) ->
            let union = layout.Union(tcref, args)
            let tag x = WExpr.StructGet(x, 0, WType.I32)

            ir.Bind(
                tag a,
                fun tagA ->
                    let sameCase =
                        List.foldBack
                            (fun (i, case) other ->
                                let index, fieldTypes = union.Cases[i]
                                let cast x = WExpr.Cast(x, WType.Ref(index, true))

                                let fields =
                                    layout.CaseTypes(tcref, args, case)
                                    |> List.mapi (fun f t ->
                                        let get x = WExpr.StructGet(cast x, f + 1, fieldTypes[f])
                                        t, get a, get b)

                                WExpr.If(equalsI32 tagA (i32 i), lexicographic fields, other, WType.I32))
                            (tcref.UnionCasesAsList
                             |> List.indexed
                             |> List.filter (fun (i, _) -> not (snd union.Cases[i]).IsEmpty))
                            (i32 0)

                    ir.Bind(
                        binary WBinaryOp.Sub WType.I32 tagA (tag b),
                        fun difference -> WExpr.If(isZero difference, sameCase, difference, WType.I32)
                    )
            )
        | Shape.Array element ->
            // shorter arrays come first, as in .NET
            this.Elements(
                ty,
                element,
                a,
                b,
                (fun la lb -> WExpr.If(equalsI32 la lb, i32 -1, pick (compare WCompareOp.LtS la lb) (i32 -2) (i32 1), WType.I32)),
                (fun x y -> this.Order(m, element, x, y)),
                (fun r -> compare WCompareOp.Ne r (i32 0)),
                (pick (WExpr.RefIsNull a) (pick (WExpr.RefIsNull b) (i32 0) (i32 -1)) (i32 1)),
                (i32 0)
            )
        | _ -> unsupported m "comparison of this type"

    member private _.LessGreater(shape: Shape) =
        match shape with
        | Shape.Int32(bits, false) when bits = 32 -> WCompareOp.LtU, WCompareOp.GtU
        | Shape.Int64 false -> WCompareOp.LtU, WCompareOp.GtU
        | _ -> WCompareOp.LtS, WCompareOp.GtS

    /// `<`, `<=`, `>`, `>=`
    member this.Relation(m: range, operator: string, ty: TType, a: WExpr, b: WExpr) : WExpr =
        let shape = layout.Shape ty
        let less, greater = this.LessGreater shape

        let op (less: WCompareOp) (greater: WCompareOp) =
            match operator with
            | "op_LessThan" -> less
            | "op_GreaterThan" -> greater
            | "op_LessThanOrEqual" -> (if less = WCompareOp.LtU then WCompareOp.LeU else WCompareOp.LeS)
            | _ -> (if greater = WCompareOp.GtU then WCompareOp.GeU else WCompareOp.GeS)

        match shape with
        | Shape.Int32 _
        | Shape.Int64 _
        | Shape.Float32
        | Shape.Float64 -> compare (op less greater) a b
        | _ -> compare (op WCompareOp.LtS WCompareOp.GtS) (this.Order(m, ty, a, b)) (i32 0)
