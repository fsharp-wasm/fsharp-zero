/// Values computed when the program is built.  The build runs a module that computes each `Comptime` value and writes
/// down the scalars it is made of, guided by its type; the program then holds the code that puts the same value
/// together from constants.  `Write` and `Read` walk a type in the same order.
module internal FSharp.Zero.Wasm.Comptime

open System
open System.Collections.Generic
open FSharp.Compiler.TcGlobals
open FSharp.Compiler.TypedTree
open FSharp.Compiler.TypedTreeOps
open WasmGc.Core.AST
open FSharp.Zero.Wasm.Layout
open FSharp.Zero.Wasm.Ir

/// more scalars than this would be more code than the computation they replace is worth
[<Literal>]
let Limit = 200_000

/// the character before a scalar on standard output; what the computation prints itself passes through
[<Literal>]
let Marker = '\u0001'

let private loop (ir: ModuleBuilder) (condition: WExpr) (body: WExpr list) =
    let label = ir.Fresh "comptime_loop"

    WExpr.Loop(
        label,
        WExpr.If(condition, WExpr.Sequence(body @ [ WExpr.Continue(label, []) ]), WExpr.Nop, WType.Void),
        WType.Void
    )

/// `token` writes one `int64`; `fail` rejects a type
type Writer(g: TcGlobals, layout: Layout, ir: ModuleBuilder, token: WExpr -> WExpr, fail: string -> WExpr) =
    let functions = Dictionary<string, string>()
    let extend e = WExpr.Unary(WUnaryOp.ExtendI32S, e, WType.I64)

    /// the statement that writes `value`; one function per type, so that recursive types recurse
    member this.Write(ty: TType, value: WExpr) : WExpr =
        let key = layout.Key ty

        let name =
            match functions.TryGetValue key with
            | true, name -> name
            | _ ->
                let name = ir.Fresh "comptime"
                functions[key] <- name
                let wty = layout.WType ty
                ir.AddFunction(name, [ "value", wty ], WType.Void, this.Body(ty, WExpr.LocalGet("value", wty)))
                name

        WExpr.Call(name, [ value ], WType.Void)

    member private this.Elements(element: TType, elementType: WType, array: WExpr, write: WExpr -> WExpr) =
        let at = "at"
        let index = WExpr.LocalGet(at, WType.I32)

        WExpr.LetMut(
            at,
            i32 0,
            WExpr.Sequence
                [
                    token (extend (WExpr.ArrayLen array))
                    loop
                        ir
                        (compare WCompareOp.LtS index (WExpr.ArrayLen array))
                        [
                            write (WExpr.ArrayGet(array, index, elementType))
                            WExpr.Assign(at, WExpr.Binary(WBinaryOp.Add, index, i32 1, WType.I32))
                        ]
                ]
        )

    member private this.Fields(types: TType list, target: WExpr, offset: int) =
        [ for i, ty in List.indexed types -> this.Write(ty, WExpr.StructGet(target, i + offset, layout.WType ty)) ]

    member private this.Body(ty: TType, value: WExpr) : WExpr =
        let statements list = WExpr.Sequence(list @ [ WExpr.Nop ])

        match layout.Shape ty with
        | _ when isUnitTy g ty -> WExpr.Nop
        | Shape.Int32 _ -> token (extend value)
        | Shape.Int64 _ -> token value
        | Shape.Float64 -> token (WExpr.Unary(WUnaryOp.ReinterpretF64ToI64, value, WType.I64))
        | Shape.Float32 -> token (extend (WExpr.Unary(WUnaryOp.ReinterpretF32ToI32, value, WType.I32)))
        | Shape.String -> this.Elements(g.char_ty, WType.I32, value, fun c -> token (extend c))
        | Shape.Array element ->
            this.Elements(element, layout.WType element, value, fun item -> this.Write(element, item))
        | Shape.Tuple elements -> statements (this.Fields(elements, value, 0))
        | Shape.Record(tcref, args) -> statements (this.Fields(layout.FieldTypes(tcref, args), value, 0))
        // a list is written element by element: recursion as deep as the list is long would not end well
        | Shape.Union(tcref, args) when tyconRefEq g tcref g.list_tcr_canon ->
            let union = layout.Union(tcref, args)
            let cons, _ = union.Cases[g.cons_ucref.Index]
            let element = args.Head
            let cursor = WExpr.LocalGet("cursor", WType.Ref(union.Base, true))
            let cell = WExpr.Cast(cursor, WType.Ref(cons, true))

            WExpr.LetMut(
                "cursor",
                value,
                statements
                    [
                        loop
                            ir
                            (compare WCompareOp.Eq (WExpr.StructGet(cursor, 0, WType.I32)) (i32 g.cons_ucref.Index))
                            [
                                token (i64 1L)
                                this.Write(element, WExpr.StructGet(cell, 1, layout.WType element))
                                WExpr.Assign("cursor", WExpr.StructGet(cell, 2, WType.Ref(union.Base, true)))
                            ]
                        token (i64 0L)
                    ]
            )
        | Shape.Union(tcref, args) ->
            let union = layout.Union(tcref, args)
            let tag = WExpr.StructGet(value, 0, WType.I32)

            statements
                [
                    yield token (extend tag)

                    for i, case in List.indexed tcref.UnionCasesAsList do
                        let types = layout.CaseTypes(tcref, args, case)

                        if not types.IsEmpty then
                            let index, _ = union.Cases[i]
                            let typed = WExpr.Cast(value, WType.Ref(index, true))

                            yield
                                WExpr.If(
                                    compare WCompareOp.Eq tag (i32 i),
                                    statements (this.Fields(types, typed, 1)),
                                    WExpr.Nop,
                                    WType.Void
                                )
                ]
        | _ -> fail "a value of this type cannot be computed when the program is built"

/// reads the scalars of one value after the other and returns the code that makes it
type Reader(g: TcGlobals, layout: Layout, ir: ModuleBuilder, scalars: int64 array, fail: string -> WExpr) =
    let mutable position = 0

    let next () =
        let scalar = scalars[position]
        position <- position + 1
        scalar

    let structure index fields =
        WExpr.StructNew(index, fields, WType.Ref(index, true))

    member this.Read(ty: TType) : WExpr =
        let readAll types = [ for ty in types -> this.Read ty ]

        match layout.Shape ty with
        | _ when isUnitTy g ty -> i32 0
        | Shape.Int32 _ -> i32 (int (next ()))
        | Shape.Int64 _ -> i64 (next ())
        | Shape.Float64 -> WExpr.Const(WConst.F64(BitConverter.Int64BitsToDouble(next ())))
        | Shape.Float32 -> WExpr.Const(WConst.F32(BitConverter.Int32BitsToSingle(int (next ()))))
        | Shape.String ->
            let chars = Array.init (int (next ())) (fun _ -> char (next ()))

            if chars.Length > 10000 then
                fail "a string of more than 10000 characters computed when the program is built"
            else
                ir.Literal(String chars)
        | Shape.Array element ->
            let items = List.init (int (next ())) (fun _ -> this.Read element)
            let index = layout.ArrayType element
            let arrayType = WType.Ref(index, true)
            let name = ir.Fresh "array"
            let array = WExpr.LocalGet(name, arrayType)

            WExpr.Let(
                name,
                WExpr.ArrayNew(index, i32 items.Length, defaultOf (layout.WType element), arrayType),
                WExpr.Sequence([ for i, item in List.indexed items -> WExpr.ArraySet(array, i32 i, item) ] @ [ array ])
            )
        | Shape.Tuple elements ->
            let fields = readAll elements
            structure (layout.TupleType(List.map layout.WType elements)) fields
        | Shape.Record(tcref, args) ->
            let fields = readAll (layout.FieldTypes(tcref, args))
            structure (layout.RecordType(tcref, args)) fields
        | Shape.Union(tcref, args) when tyconRefEq g tcref g.list_tcr_canon ->
            let union = layout.Union(tcref, args)
            let cons, _ = union.Cases[g.cons_ucref.Index]
            let listType = WType.Ref(union.Base, true)

            let items =
                [
                    while next () = 1L do
                        yield this.Read args.Head
                ]

            let name = ir.Fresh "list"
            let list = WExpr.LocalGet(name, listType)

            let prepend item =
                WExpr.Assign(name, WExpr.StructNew(cons, [ i32 g.cons_ucref.Index; item; list ], listType))

            WExpr.LetMut(
                name,
                ir.Case(fst union.Cases[g.nil_ucref.Index], g.nil_ucref.Index, listType),
                WExpr.Sequence(List.map prepend (List.rev items) @ [ list ])
            )
        | Shape.Union(tcref, args) ->
            let union = layout.Union(tcref, args)
            let tag = int (next ())
            let index, _ = union.Cases[tag]
            let fields = readAll (layout.CaseTypes(tcref, args, tcref.UnionCasesAsList[tag]))
            let unionType = WType.Ref(union.Base, true)

            if fields.IsEmpty then
                ir.Case(index, tag, unionType)
            else
                WExpr.StructNew(index, i32 tag :: fields, unionType)
        | _ -> fail "a value of this type cannot be computed when the program is built"
