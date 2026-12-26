/// Values as text: `string x` and `%O`, and the F# layout of `%A`.  One generated function per type.
module internal FSharp.Zero.Wasm.Printer

open FSharp.Compiler.TcGlobals
open FSharp.Compiler.Text
open FSharp.Compiler.TypedTree
open FSharp.Compiler.TypedTreeOps
open WasmGc.Core.AST
open FSharp.Zero.Wasm.Layout
open FSharp.Zero.Wasm.Ir
open FSharp.Zero.Wasm.Operators

/// What the printer needs of the compiler: functions of the library (with their type arguments) and closures
[<NoEquality; NoComparison>]
type Host =
    {
        Call: string -> TType list -> WExpr list -> WExpr
        Closure: TType -> TType -> (WExpr -> WExpr) -> WExpr
        /// the virtual `ToString` of an object
        ToString: WExpr -> WExpr
        /// the `ToString` a record or union declares itself
        Override: TType -> WExpr -> WExpr option
        /// `%A` of an `obj`
        Pretty: WExpr -> WExpr
        /// the entries of a mutable collection of .NET, as a list
        Items: TType -> WExpr -> (TType * WExpr) option
        Constant: Const -> TType -> WExpr
    }

type Printer(g: TcGlobals, layout: Layout, ir: ModuleBuilder, ops: Operators, host: Host) =

    let text = WType.Ref(StringTypeIdx, true)

    let call name arguments = host.Call name [] arguments

    let concat (parts: WExpr list) =
        let strings = layout.ArrayTypeOf text
        call "concatAll" [ WExpr.ArrayNewFixed(strings, parts, WType.Ref(strings, true)) ]

    let strings (parts: WExpr list) =
        let strings = layout.ArrayTypeOf text
        WExpr.ArrayNewFixed(strings, parts, WType.Ref(strings, true))

    let isListType (ty: TType) = isListTy g ty

    member private this.Integer(m: range, bits: int, signed: bool, value: WExpr) =
        let wide = ops.Convert(m, Shape.Int64 signed, Shape.Int32(bits, signed), value)
        call (if signed then "int64ToString" else "uint64ToString") [ wide ]

    member private this.Float(shape: Shape, value: WExpr) =
        match shape with
        | Shape.Float32 -> call "singleToString" [ WExpr.Unary(WUnaryOp.PromoteF32, value, WType.F64) ]
        | _ -> call "floatToString" [ value ]

    /// `string x`, `%O`, `{x}`
    member this.Text(m: range, ty: TType, value: WExpr) : WExpr =
        match host.Override ty value with
        | Some text -> text
        | None -> this.Plain(m, ty, value)

    /// the name of the case with this number; the number itself when there is none
    member private this.Enum(m: range, ty: TType, value: WExpr) : WExpr =
        let tcref = tcrefOfAppTy g ty

        if HasFSharpAttribute g g.attrib_FlagsAttribute tcref.Attribs then
            unsupported m "the text of a flags enum"

        let number = underlyingTypeOfEnumTy g ty

        ir.Bind(
            value,
            fun value ->
                (tcref.AllFieldsArray, this.Plain(m, number, value))
                ||> Array.foldBack (fun field otherwise ->
                    match field.LiteralValue with
                    | Some literal when field.IsStatic ->
                        let is = compare WCompareOp.Eq value (host.Constant literal number)
                        WExpr.If(is, ir.Literal field.LogicalName, otherwise, text)
                    | _ -> otherwise)
        )

    member private this.Plain(m: range, ty: TType, value: WExpr) : WExpr =
        match layout.Shape ty with
        | _ when isFSharpEnumTy g ty -> this.Enum(m, ty, value)
        | _ when typeEquiv g ty g.char_ty -> call "charToString" [ value ]
        | _ when typeEquiv g ty g.bool_ty -> call "boolToString" [ value ]
        | Shape.String -> ir.Bind(value, fun s -> WExpr.If(WExpr.RefIsNull s, ir.Literal "", s, text))
        | Shape.Int32(0, _) -> andThen [ value ] (ir.Literal "")
        | Shape.Int32(bits, signed) -> this.Integer(m, bits, signed, value)
        | Shape.Int64 signed -> call (if signed then "int64ToString" else "uint64ToString") [ value ]
        | Shape.Float32
        | Shape.Float64 as shape -> this.Float(shape, value)
        | Shape.Union(tcref, [ element ]) when tyconRefEq g tcref g.option_tcr_canon ->
            // `Some(x)`: an option's own ToString
            ir.Bind(
                value,
                fun value ->
                    let union = layout.Union(tcref, [ element ])
                    let index, fields = union.Cases[1]
                    let held = WExpr.StructGet(WExpr.Cast(value, WType.Ref(index, true)), 1, fields[0])

                    WExpr.If(
                        WExpr.StructGet(value, 0, WType.I32),
                        concat [ ir.Literal "Some("; this.Text(m, element, held); ir.Literal ")" ],
                        ir.Literal "",
                        text
                    )
            )
        | Shape.Exception -> WExpr.StructGet(value, 1, text)
        | Shape.Object _
        | Shape.Opaque -> host.ToString value
        // an anonymous record's `ToString` is its `%A`
        | _ when isAnonRecdTy g ty -> this.Pretty(m, ty, value)
        // .NET's tuples show their items by `ToString`, without the quotes of `%A`
        | Shape.Tuple elements ->
            ir.Bind(
                value,
                fun value ->
                    let items =
                        elements
                        |> List.mapi (fun i element ->
                            this.Text(m, element, WExpr.StructGet(value, i, layout.WType element)))
                        |> List.reduce (fun all item -> concat [ all; ir.Literal ", "; item ])

                    concat [ ir.Literal "("; items; ir.Literal ")" ]
            )
        | Shape.Record _
        | Shape.Union _ -> this.Pretty(m, ty, value)
        | _ -> unsupported m "the text of a value of this type"

    /// `%A`
    member this.Pretty(m: range, ty: TType, value: WExpr) : WExpr =
        match host.Items ty value with
        | Some(items, entries) ->
            let element = destListTy g items
            host.Call "bracketed" [ element ] [ ir.Literal "seq ["; this.Each(m, element); entries ]
        | None ->

        match layout.Shape ty with
        | _ when isFSharpEnumTy g ty -> this.Enum(m, ty, value)
        | Shape.Record(_, [ element ]) when layout.IsSeq ty ->
            host.Call "seqLayout" [ element ] [ this.Each(m, element); value ]
        | Shape.Record(tcref, [ key; item ]) when fullName tcref = "FSharp.Zero.Prelude.KeyValue`2" ->
            ir.Bind(
                value,
                fun pair ->
                    let part i (ty: TType) =
                        this.Pretty(m, ty, WExpr.StructGet(pair, i, layout.WType ty))

                    host.Call "keyValue" [] [ part 0 key; part 1 item ]
            )
        | Shape.Record(tcref, ([ key; item ] as args)) when fullName tcref = "FSharp.Wasm.Core.MapModule.MapHandle`2" ->
            let pair = mkRefTupledTy g args
            host.Call "bracketed" [ pair ] [ ir.Literal "map ["; this.Each(m, pair); host.Call "mapPairs" [ key; item ] [ value ] ]
        | Shape.Record(tcref, [ element ]) when fullName tcref = "FSharp.Wasm.Core.SetModule.SetHandle`1" ->
            host.Call "bracketed" [ element ] [ ir.Literal "set ["; this.Each(m, element); host.Call "setItems" [ element ] [ value ] ]
        | _ when typeEquiv g ty g.char_ty -> call "character" [ value ]
        | _ when typeEquiv g ty g.bool_ty -> WExpr.If(value, ir.Literal "true", ir.Literal "false", text)
        | Shape.String -> call "quoted" [ value ]
        | Shape.Int32(0, _) -> andThen [ value ] (ir.Literal "()")
        | Shape.Int32(bits, signed) ->
            let suffix =
                match bits, signed with
                | 8, true -> "y"
                | 8, false -> "uy"
                | 16, true -> "s"
                | 16, false -> "us"
                | _, false -> "u"
                | _ -> ""

            let digits = this.Integer(m, bits, signed, value)
            if suffix = "" then digits else concat [ digits; ir.Literal suffix ]
        | Shape.Int64 signed ->
            concat
                [
                    call (if signed then "int64ToString" else "uint64ToString") [ value ]
                    ir.Literal(if signed then "L" else "UL")
                ]
        | Shape.Float32
        | Shape.Float64 as shape ->
            let wide = ops.Convert(m, Shape.Float64, shape, value)
            let digits = call "floatToPrecision" [ wide; i32 10; i32 0 ]
            call "number" [ digits; ir.Literal(if shape.WFloat = WType.F32 then "f" else "") ]
        | Shape.Exception -> WExpr.StructGet(value, 1, text)
        | Shape.Object _ -> host.ToString value
        | Shape.Opaque -> host.Pretty value
        // .NET shows the name its compiler gave the closure (`<fun:main@10>`), which no program can depend on
        | Shape.Function _ -> andThen [ value ] (ir.Literal "<fun>")
        | shape ->
            let w = layout.WType ty

            let name =
                ir.Generated(
                    $"show{layout.Key ty}",
                    [ "v", w ],
                    text,
                    fun _ -> this.Body(m, ty, shape, WExpr.LocalGet("v", w))
                )

            WExpr.Call(name, [ value ], text)

    member private this.Each(m: range, element: TType) =
        host.Closure element g.string_ty (fun x -> this.Pretty(m, element, x))

    member private this.Body(m: range, ty: TType, shape: Shape, v: WExpr) : WExpr =
        let record (names: string seq) (types: TType list) =
            let names = [ for name in names -> ir.Literal name ]

            let values =
                types |> List.mapi (fun i t -> this.Pretty(m, t, WExpr.StructGet(v, i, layout.WType t)))

            call "record" [ strings names; strings values ]

        match stripTyEqns g ty, shape with
        | TType_anon(info, elements), _ -> record info.SortedNames elements
        | _, Shape.Tuple elements ->
            let parts =
                elements |> List.mapi (fun i t -> this.Pretty(m, t, WExpr.StructGet(v, i, layout.WType t)))

            call "sequence" [ ir.Literal "("; ir.Literal ", "; strings parts; ir.Literal ")" ]
        | _, Shape.Array element -> host.Call "array" [ element ] [ this.Each(m, element); v ]
        | _, Shape.Union(_, [ element ]) when isListType ty -> host.Call "list" [ element ] [ this.Each(m, element); v ]
        | _, Shape.Record(tcref, args) ->
            record [ for f in tcref.TrueInstanceFieldsAsList -> f.LogicalName ] (layout.FieldTypes(tcref, args))
        | _, Shape.Union(tcref, args) ->
            let union = layout.Union(tcref, args)
            let tag = WExpr.StructGet(v, 0, WType.I32)

            let case (i: int) (case: UnionCase) =
                let index, fieldTypes = union.Cases[i]
                let cast = WExpr.Cast(v, WType.Ref(index, true))

                let fields =
                    layout.CaseTypes(tcref, args, case)
                    |> List.mapi (fun f t -> t, WExpr.StructGet(cast, f + 1, fieldTypes[f]))

                this.Applied(m, case.LogicalName, fields)

            let cases = tcref.UnionCasesAsList

            cases
            |> List.indexed
            |> List.rev
            |> List.fold
                (fun other (i, c) ->
                    match other with
                    | None -> Some(case i c)
                    | Some other -> Some(WExpr.If(equalsI32 tag (i32 i), case i c, other, text)))
                None
            |> Option.defaultWith (fun () -> unsupported m "a union without cases")
        | _ -> unsupported m "%%A of this type"

    /// `Name`, `Name field` or `Name (a, b)`: how union cases and F# exceptions read
    member this.Applied(m: range, name: string, fields: (TType * WExpr) list) : WExpr =
        match fields with
        | [] -> ir.Literal name
        | [ (t, field) ] ->
            ir.Bind(
                field,
                fun field ->
                    let argument = this.Pretty(m, t, field)

                    let argument =
                        match layout.Shape t with
                        // an application inside an application takes parentheses
                        | Shape.Union(tcref, args) when not (isListType t) ->
                            let union = layout.Union(tcref, args)
                            let tag = WExpr.StructGet(field, 0, WType.I32)

                            let withFields =
                                (i32 0, List.indexed (List.ofArray union.Cases))
                                ||> List.fold (fun any (i, (_, fields)) ->
                                    if fields.IsEmpty then any else orElse (equalsI32 tag (i32 i)) any)

                            ir.Bind(
                                argument,
                                fun a -> WExpr.If(withFields, call "parenthesized" [ a ], a, text)
                            )
                        | _ -> argument

                    call "applied" [ ir.Literal name; argument ]
            )
        | _ ->
            let parts = [ for t, field in fields -> this.Pretty(m, t, field) ]

            concat
                [
                    ir.Literal(name + " ")
                    call "sequence" [ ir.Literal "("; ir.Literal ", "; strings parts; ir.Literal ")" ]
                ]
