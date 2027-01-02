/// Small builders over the WasmIR, and the module being put together
module internal FSharp.Zero.Wasm.Ir

open System.Collections.Generic
open WasmGc.Core.AST

let i32 (n: int) = WExpr.Const(WConst.I32 n)
let i64 (n: int64) = WExpr.Const(WConst.I64 n)
/// unit is a value like any other: an i32 that nobody reads
let unitValue = i32 0
let isZero e = WExpr.Unary(WUnaryOp.Eqz, e, WType.I32)
let compare op a b = WExpr.Compare(op, a, b)
let equalsI32 a b = compare WCompareOp.Eq a b
let binary op ty a b = WExpr.Binary(op, a, b, ty)
let add a b = binary WBinaryOp.Add WType.I32 a b
let andAlso a b = WExpr.If(a, b, i32 0, WType.I32)
let orElse a b = WExpr.If(a, i32 1, b, WType.I32)

/// runs `statements` for their effects, then yields `value`
/// what a statement does: sequences in it are inlined, and a constant, whose value nobody takes, is left out
let rec private actions (statement: WExpr) : WExpr list =
    match statement with
    | WExpr.Sequence inner -> List.collect actions inner
    | WExpr.Const _ -> []
    | _ -> [ statement ]

let andThen (statements: WExpr list) (value: WExpr) =
    match List.collect actions statements with
    | [] -> value
    | statements -> WExpr.Sequence(statements @ [ value ])

let effect e = andThen [ e ] unitValue

/// The value every mutable slot has before it is assigned
let defaultOf (ty: WType) =
    match ty with
    | WType.I32 -> i32 0
    | WType.I64 -> i64 0L
    | WType.F32 -> WExpr.Const(WConst.F32 0.0f)
    | WType.F64 -> WExpr.Const(WConst.F64 0.0)
    | WType.Ref(index, _) -> WExpr.Const(WConst.Null(WType.Ref(index, true)))
    | other -> WExpr.Const(WConst.Null other)

/// the marker of locals that are written again, so that reading one is not the same as holding its value
[<Literal>]
let private mutableMarker = "mut!"

let mutableName (name: string) = mutableMarker + name

type ModuleBuilder() =
    let functions = ResizeArray<WFuncDecl>()
    let globals = ResizeArray<WGlobalDecl>()
    let constants = Dictionary<string, string * WExpr>()
    let generated = Dictionary<string, string>()
    let mutable counter = 0

    member _.Fresh(prefix: string) =
        counter <- counter + 1
        $"{prefix}${counter}"

    member _.AddFunction(name: string, parameters: (string * WType) list, result: WType, body: WExpr) =
        functions.Add
            {
                Name = name
                Params = parameters
                Result = result
                Locals = []
                Body = body
                Exported = false
            }

    /// A helper function generated once per `key`; its body may refer to itself by name
    member this.Generated(key: string, parameters: (string * WType) list, result: WType, body: string -> WExpr) =
        match generated.TryGetValue key with
        | true, name -> name
        | _ ->
            let name = this.Fresh key
            generated[key] <- name
            this.AddFunction(name, parameters, result, body name)
            name

    member this.AddGlobal(name: string, ty: WType) =
        globals.Add
            {
                Name = name
                Type = ty
                Init = defaultOf ty
                Mutable = true
                Exported = false
            }

    /// Reads `value` through a local, so that it is evaluated once however often `use'` reads it
    member this.Bind(value: WExpr, use': WExpr -> WExpr) =
        match value with
        | WExpr.LocalGet(name, _) when not (name.StartsWith mutableMarker) -> use' value
        | WExpr.Const _ -> use' value
        | _ ->
            let name = this.Fresh "v"
            WExpr.Let(name, value, use' (WExpr.LocalGet(name, exprWType value)))

    member this.BindAll(values: WExpr list, use': WExpr list -> WExpr) =
        match values with
        | [] -> use' []
        | value :: rest -> this.Bind(value, fun v -> this.BindAll(rest, fun vs -> use' (v :: vs)))

    /// A value made once, before anything runs: one global per key
    member private this.Constant(key: string, prefix: string, ty: WType, make: unit -> WExpr) : WExpr =
        let name =
            match constants.TryGetValue key with
            | true, (name, _) -> name
            | _ ->
                let name = this.Fresh prefix
                this.AddGlobal(name, ty)
                constants[key] <- (name, make ())
                name

        WExpr.GlobalGet(name, ty)

    /// A string literal: one array per distinct text
    member this.Literal(text: string) =
        let ty = WType.Ref(StringTypeIdx, true)

        this.Constant(
            $"str:{text}",
            "str",
            ty,
            fun () ->
                // engines limit `array.new_fixed` to 10000 elements
                if text.Length > 10000 then
                    failwith "a string literal longer than 10000 characters"

                WExpr.ArrayNewFixed(StringTypeIdx, [ for c in text -> i32 (int c) ], ty)
        )

    /// A union case without fields: one instance, as under .NET
    member this.Case(index: int, tag: int, ty: WType) =
        this.Constant($"case:{index}:{tag}", "case", ty, fun () -> WExpr.StructNew(index, [ i32 tag ], ty))

    /// A closure that captures nothing: one instance, as under .NET
    member this.Static(code: string, envType: int, ty: WType) =
        this.Constant($"closure:{code}", "closure", ty, fun () -> WExpr.StructNew(envType, [ WExpr.FuncRef code ], ty))

    /// The statements that make the constants
    member _.ConstantInits =
        [ for name, value in constants.Values -> WExpr.GlobalSet(name, value) ]

    member _.Functions = List.ofSeq functions
    member _.Globals = List.ofSeq globals
