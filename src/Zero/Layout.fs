/// How F# types lie in WebAssembly GC.  Every type here is monomorphic: the lowering instantiates generic code per type.
module internal FSharp.Zero.Wasm.Layout

open System.Collections.Generic
open FSharp.Compiler.TcGlobals
open FSharp.Compiler.Text
open FSharp.Compiler.TypedTree
open FSharp.Compiler.TypedTreeOps
open WasmGc.Core.AST

/// Something the back end does not compile yet.  Reported with its place; never compiled to something that traps or lies.
exception Unsupported of what: string * range: range

let unsupported (m: range) fmt =
    Printf.ksprintf (fun what -> raise (Unsupported(what, m))) fmt

let private unchanging (tycon: Entity) =
    tycon.AllFieldsArray |> Array.forall (fun f -> not f.IsMutable)

/// A class, or a struct with a constructor or `val` fields and nothing that changes: both are objects here
let isClass (tcref: TyconRef) =
    let tycon = tcref.Deref

    tycon.IsFSharpClassTycon
    || tycon.IsFSharpStructOrEnumTycon
       && not (tycon.IsStructRecordOrUnionTycon || tycon.IsEnumTycon)
       && unchanging tycon

/// What the values of an F# type are at run time
/// an F# struct without mutable fields: its address can only be used to read it, so a copy of the value does
let isImmutableStruct (g: TcGlobals) (ty: TType) =
    match tryTcrefOfAppTy g ty with
    | ValueSome tcref ->
        tcref.Deref.IsFSharpStructOrEnumTycon
        && unchanging tcref.Deref
    | ValueNone -> false

[<RequireQualifiedAccess; NoEquality; NoComparison>]
type Shape =
    /// bool, char and the integers up to 32 bits (`bits`, `signed`), unit among them (bits = 0)
    | Int32 of bits: int * signed: bool
    | Int64 of signed: bool
    | Float32
    | Float64
    | String
    | Array of element: TType
    | Tuple of elements: TType list
    | Function of domain: TType * range: TType
    | Record of tcref: TyconRef * args: TType list
    | Union of tcref: TyconRef * args: TType list
    | Exception
    /// a class or an interface: a reference to the object root, cast where its fields are read
    | Object of tcref: TyconRef * args: TType list
    /// `obj` and type variables nothing ever fixed
    | Opaque

    /// a number without a fraction; not bool (1 bit) and not unit
    member this.IsIntegral =
        match this with
        | Int32(bits, _) -> bits > 1
        | Int64 _ -> true
        | _ -> false

    member this.IsFloat =
        match this with
        | Float32
        | Float64 -> true
        | _ -> false

    member this.WFloat =
        match this with
        | Float32 -> WType.F32
        | _ -> WType.F64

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

    [<Literal>]
    let IndexOutOfRange = 11

    [<Literal>]
    let ObjectDisposed = 12

    [<Literal>]
    let Cancelled = 13

    [<Literal>]
    let IO = 14

    [<Literal>]
    let FileNotFound = 15

    [<Literal>]
    let DirectoryNotFound = 16

    [<Literal>]
    let UnauthorizedAccess = 17

    /// the .NET exceptions that are made of a message alone, and what each says when it is given none
    let constructed =
        dict [
            "System.Exception", (Failure, "Exception of type 'System.Exception' was thrown.")
            "System.ArgumentException", (Argument, "Value does not fall within the expected range.")
            "System.InvalidOperationException",
            (InvalidOperation, "Operation is not valid due to the current state of the object.")
            "System.Collections.Generic.KeyNotFoundException",
            (KeyNotFound, "The given key was not present in the dictionary.")
            "System.NotSupportedException", (NotSupported, "Specified method is not supported.")
            "System.NullReferenceException", (NullReference, "Object reference not set to an instance of an object.")
            "System.InvalidCastException", (InvalidCast, "Specified cast is not valid.")
            "System.DivideByZeroException", (DivideByZero, "Attempted to divide by zero.")
            "System.OverflowException", (Overflow, "Arithmetic operation resulted in an overflow.")
            "System.IndexOutOfRangeException", (IndexOutOfRange, "Index was outside the bounds of the array.")
            "System.OperationCanceledException", (Cancelled, "The operation was canceled.")
            "System.IO.IOException", (IO, "I/O error occurred.")
            "System.IO.FileNotFoundException", (FileNotFound, "Unable to find the specified file.")
            "System.IO.DirectoryNotFoundException",
            (DirectoryNotFound, "Attempted to access a path that is not on the disk.")
            "System.UnauthorizedAccessException",
            (UnauthorizedAccess, "Attempted to perform an unauthorized operation.")
        ]

    /// the .NET exception types the back end knows: the kinds each stands for (itself and what derives from it)
    let types =
        dict [
            "System.ArgumentException", [ Argument; ArgumentNull; ArgumentOutOfRange ]
            "System.ArithmeticException", [ DivideByZero; Overflow ]
            "System.OverflowException", [ Overflow ]
            "System.ArgumentNullException", [ ArgumentNull ]
            "System.ArgumentOutOfRangeException", [ ArgumentOutOfRange ]
            "System.InvalidOperationException", [ InvalidOperation; ObjectDisposed ]
            "System.ObjectDisposedException", [ ObjectDisposed ]
            "System.IndexOutOfRangeException", [ IndexOutOfRange ]
            "System.OperationCanceledException", [ Cancelled ]
            "System.IO.IOException", [ IO; FileNotFound; DirectoryNotFound ]
            "System.IO.FileNotFoundException", [ FileNotFound ]
            "System.IO.DirectoryNotFoundException", [ DirectoryNotFound ]
            "System.UnauthorizedAccessException", [ UnauthorizedAccess ]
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

let private primitives =
    dict [
        "System.Boolean", Shape.Int32(1, false)
        "System.Char", Shape.Int32(16, false)
        "System.SByte", Shape.Int32(8, true)
        "System.Byte", Shape.Int32(8, false)
        "System.Int16", Shape.Int32(16, true)
        "System.UInt16", Shape.Int32(16, false)
        "System.Int32", Shape.Int32(32, true)
        "System.UInt32", Shape.Int32(32, false)
        "System.Int64", Shape.Int64 true
        "System.UInt64", Shape.Int64 false
        "System.IntPtr", Shape.Int64 true
        "System.UIntPtr", Shape.Int64 false
        "System.Single", Shape.Float32
        "System.Double", Shape.Float64
        "System.String", Shape.String
        "System.Exception", Shape.Exception
        for name in Kind.types.Keys do
            name, Shape.Exception
        "System.StringSplitOptions", Shape.Int32(32, true)
        "System.Object", Shape.Opaque
        "Microsoft.FSharp.Core.Unit", Shape.Int32(0, false)
    ]

/// The .NET full name a type constructor is compiled to (`Microsoft.FSharp.Collections.FSharpList`1`)
let fullName (tcref: TyconRef) =
    try
        tcref.CompiledRepresentationForNamedType.FullName
    with _ ->
        tcref.DisplayName

/// The closure ABI: `code` takes the closure itself and one argument
[<NoEquality; NoComparison>]
type Signature =
    {
        FuncType: int
        Base: int
        Argument: WType
        Result: WType
    }

[<NoEquality; NoComparison>]
type UnionLayout =
    {
        Base: int
        /// per case, in the order of the tags: its struct (the base itself for a case without fields) and its field types
        Cases: (int * WType list)[]
    }

type Layout(g: TcGlobals, redirect: TyconRef -> TyconRef voption) =
    let types = ResizeArray<WTypeDeclEntry>()
    let memo = Dictionary<string, int>()
    let unions = Dictionary<string, UnionLayout>()
    let exceptionKinds = Dictionary<string, int>()

    let add name definition =
        types.Add { Name = $"{name}_{types.Count}"; Def = definition }
        types.Count - 1

    let define index definition =
        types[index] <- { types[index] with Def = definition }

    let getOrAdd key name definition =
        match memo.TryGetValue key with
        | true, index -> index
        | _ ->
            let index = add name (definition ())
            memo[key] <- index
            index

    let field name ty isMutable =
        { Name = name; Type = ty; Mutable = isMutable }

    // index 0: the base of all closures; index 1: strings and every array of 32-bit elements, `char[]` among them
    do
        add "AnyFn" (WTypeDef.Struct([], None)) |> ignore
        add "chars" (WTypeDef.Array(WType.I32, true)) |> ignore
        memo["array:i32"] <- 1

    member _.Types = List.ofSeq types

    /// what the keys or values of a dictionary are: a sequence here, a collection class of its own in .NET
    member private _.AsSequence(ty: TType) : TType voption =
        match stripTyEqns g ty with
        | TType_app(tcref, [ key; value ], _) ->
            match fullName tcref with
            | "System.Collections.Generic.Dictionary`2.KeyCollection" -> ValueSome(mkSeqTy g key)
            | "System.Collections.Generic.Dictionary`2.ValueCollection" -> ValueSome(mkSeqTy g value)
            | _ -> ValueNone
        | _ -> ValueNone

    /// whether F# sees the type as `seq<'T>`, whatever stands for it here
    member this.IsSeq(ty: TType) =
        match stripTyEqns g ty with
        | TType_app(tcref, [ _ ], _) -> fullName tcref = "System.Collections.Generic.IEnumerable`1"
        | _ -> (this.AsSequence ty).IsSome

    /// the F# function type of a delegate of .NET
    member _.DelegateTy(ty: TType) : TType option =
        match stripTyEqns g ty with
        | TType_app(tcref, args, _) ->
            let curried domains range =
                Some(List.foldBack (mkFunTy g) (if List.isEmpty domains then [ g.unit_ty ] else domains) range)

            match fullName tcref with
            // the only one of them without type arguments
            | "System.Action" -> curried [] g.unit_ty
            | _ when args.IsEmpty -> None
            | "System.Comparison`1" -> curried [ args.Head; args.Head ] g.int32_ty
            | "System.Predicate`1" -> curried args g.bool_ty
            | "System.Converter`2" -> curried [ args.Head ] args.Tail.Head
            | "System.Runtime.CompilerServices.ConditionalWeakTable`2.CreateValueCallback" ->
                curried [ args.Head ] args.Tail.Head
            | name when name.StartsWith "System.Func`" -> curried (List.take (args.Length - 1) args) (List.last args)
            | name when name.StartsWith "System.Action`" -> curried args g.unit_ty
            // the delegate of an event: `IEvent<'T>` names it, though no value of it is made
            | "Microsoft.FSharp.Control.FSharpHandler`1" -> curried [ g.obj_ty_ambivalent; args.Head ] g.unit_ty
            | name when name.StartsWith "Microsoft.FSharp.Core.OptimizedClosures.FSharpFunc`" ->
                curried (List.take (args.Length - 1) args) (List.last args)
            | _ -> None
        | _ -> None

    member this.Shape(ty: TType) : Shape =
        match stripTyEqnsAndMeasureEqns g ty with
        | TType_tuple(_, elements) -> Shape.Tuple elements
        | TType_fun(domain, codomain, _) -> Shape.Function(domain, codomain)
        | ty when isArray1DTy g ty -> Shape.Array(destArrayTy g ty)
        // `this` of a struct's member and the address of a field: the struct itself, which nothing can write
        | ty when isByrefTy g ty && isImmutableStruct g (destByrefTy g ty) -> this.Shape(destByrefTy g ty)
        // an enum is its number; its names matter only where it is printed
        | ty when isEnumTy g ty -> this.Shape(underlyingTypeOfEnumTy g ty)
        // a delegate is the function it stands for
        | ty when (this.DelegateTy ty).IsSome -> this.Shape((this.DelegateTy ty).Value)
        | ty when (this.AsSequence ty).IsSome -> this.Shape((this.AsSequence ty).Value)
        | TType_app(tcref, args, _) ->
            let tcref = this.Own tcref

            match primitives.TryGetValue(fullName tcref) with
            | true, shape -> shape
            // a span that can only be read and covers its whole array is that array; slices are not there yet
            | _ when fullName tcref = "System.ReadOnlySpan`1" -> Shape.Array args.Head
            // a format kept as a value: its text, and the printer it makes of what takes the line
            | _ when fullName tcref = "Microsoft.FSharp.Core.PrintfFormat`4" || fullName tcref = "Microsoft.FSharp.Core.PrintfFormat`5" ->
                let printer, result = args[0], args[3]
                Shape.Tuple [ g.string_ty; mkFunTy g (mkFunTy g g.string_ty result) printer ]
            | _ when tcref.IsUnionTycon -> Shape.Union(tcref, args)
            | _ when tcref.IsRecordTycon -> Shape.Record(tcref, args)
            | _ when tcref.IsFSharpException -> Shape.Exception
            // the one culture there is, the invariant one: a value that says nothing
            | _ when fullName tcref = "System.Globalization.CultureInfo" -> Shape.Opaque
            // .NET's abstract comparers: what the library makes of them is an object with the interfaces
            | _ when fullName tcref = "System.StringComparer" || fullName tcref = "System.Collections.Generic.Comparer`1" ->
                Shape.Object(tcref, args)
            // interfaces of .NET too: the program may implement them
            | _ when isClass tcref || isInterfaceTy g ty -> Shape.Object(tcref, args)
            | _ -> unsupported tcref.Range "the type %s" (fullName tcref)
        | TType_ucase(ucref, args) -> Shape.Union(ucref.TyconRef, args)
        | TType_forall(_, body) -> this.Shape body
        | TType_var _
        | TType_measure _ -> Shape.Opaque
        // an anonymous record is the tuple of its fields, which the typed tree holds in the order of their names
        | TType_anon(_, elements) -> Shape.Tuple elements

    /// The type as it is implemented, where `tcref` is a view of it
    member _.Own(tcref: TyconRef) : TyconRef =
        match redirect tcref with
        | ValueSome own -> own
        | ValueNone -> tcref

    /// A name for a type that is the same for equal types: the key of generic instantiations
    member this.Key(ty: TType) : string =
        // types with the layout of another that print differently
        match stripTyEqnsAndMeasureEqns g ty with
        | TType_anon(info, elements) ->
            let fields = Array.map2 (fun name t -> $"{name}:{this.Key t}") info.SortedNames (Array.ofList elements)
            "{" + String.concat ";" fields + "}"
        | ty when isFSharpEnumTy g ty -> fullName (tcrefOfAppTy g ty)
        | _ ->

        match this.Shape ty with
        | Shape.Int32(bits, signed) -> $"i{bits}{(if signed then 's' else 'u')}"
        | Shape.Int64 signed -> if signed then "l" else "ul"
        | Shape.Float32 -> "f"
        | Shape.Float64 -> "d"
        | Shape.String -> "S"
        | Shape.Array element -> $"[{this.Key element}]"
        | Shape.Tuple elements -> $"({this.Keys elements})"
        | Shape.Function(domain, codomain) -> $"({this.Key domain}>{this.Key codomain})"
        | Shape.Record(tcref, args)
        | Shape.Union(tcref, args) ->
            // by name: each file sees the types of other files as its own copy
            if args.IsEmpty then fullName tcref else $"{fullName tcref}<{this.Keys args}>"
        | Shape.Exception -> "exn"
        | Shape.Object(tcref, args) ->
            if args.IsEmpty then fullName tcref else $"{fullName tcref}<{this.Keys args}>"
        | Shape.Opaque -> "o"

    member this.Keys(tys: TType list) =
        tys |> List.map this.Key |> String.concat ","

    member this.WType(ty: TType) : WType =
        match this.Shape ty with
        | Shape.Int32 _ -> WType.I32
        | Shape.Int64 _ -> WType.I64
        | Shape.Float32 -> WType.F32
        | Shape.Float64 -> WType.F64
        | Shape.String -> WType.Ref(StringTypeIdx, true)
        | Shape.Array element -> WType.Ref(this.ArrayType element, true)
        | Shape.Tuple elements -> WType.Ref(this.TupleType(elements |> List.map this.WType), true)
        | Shape.Function _ -> WType.Ref(AnyFnTypeIdx, true)
        | Shape.Record(tcref, args) -> WType.Ref(this.RecordType(tcref, args), true)
        | Shape.Union(tcref, args) -> WType.Ref((this.Union(tcref, args)).Base, true)
        | Shape.Exception -> WType.Ref(this.ExceptionType, true)
        | Shape.Object _ -> WType.Ref(this.ObjectType, true)
        | Shape.Opaque -> WType.AnyRef

    member this.ArrayTypeOf(element: WType) : int =
        getOrAdd $"array:{wTypeKey element}" "array" (fun () -> WTypeDef.Array(element, true))

    /// `bool[]` and `byte[]` are packed; `char[]` shares the type of strings and `sbyte[]` needs the sign
    member this.ArrayType(element: TType) : int =
        match this.Shape element with
        | Shape.Int32((1 | 8), false) -> this.ArrayTypeOf WType.I8
        | _ -> this.ArrayTypeOf(this.WType element)

    member _.TupleType(elements: WType list) : int =
        getOrAdd $"tuple:{wTypesKey elements}" "tuple" (fun () ->
            WTypeDef.Struct([ for i, ty in List.indexed elements -> field $"_{i}" ty false ], None))

    /// (kind, message): what `failwith`, `invalidArg` and F# exceptions throw
    member _.ExceptionType: int =
        getOrAdd "exn" "exn" (fun () ->
            WTypeDef.Struct([ field "kind" WType.I32 false; field "message" (WType.Ref(StringTypeIdx, true)) false ], None))

    /// The kind that tells the values of one F# exception from all others.  The struct type cannot: WebAssembly GC
    /// identifies types of the same structure, so two exceptions with the same fields are one type to `ref.test`.
    member _.ExceptionKind(tcref: TyconRef) : int =
        match exceptionKinds.TryGetValue(fullName tcref) with
        | true, kind -> kind
        | _ ->
            // the kinds below are those of the .NET exception types
            let kind = 16 + exceptionKinds.Count
            exceptionKinds[fullName tcref] <- kind
            kind

    /// an F# exception: the base and its own fields
    member this.ExceptionCase(tcref: TyconRef) : int * WType list =
        let fields = [ for f in tcref.TrueInstanceFieldsAsList -> this.WType f.FormalType ]

        let index =
            getOrAdd $"exn:{fullName tcref}" tcref.LogicalName (fun () ->
                let own = [ for i, ty in List.indexed fields -> field $"_{i}" ty false ]

                WTypeDef.Struct(
                    [ field "kind" WType.I32 false; field "message" (WType.Ref(StringTypeIdx, true)) false ] @ own,
                    Some this.ExceptionType
                ))

        index, fields

    member private this.Instantiate(tcref: TyconRef, args: TType list, ty: TType) =
        instType (mkTyparInst (tcref.Typars) args) ty

    member this.FieldTypes(tcref: TyconRef, args: TType list) : TType list =
        [ for f in tcref.TrueInstanceFieldsAsList -> this.Instantiate(tcref, args, f.FormalType) ]

    member this.RecordType(tcref: TyconRef, args: TType list) : int =
        let key = this.Key(TType_app(tcref, args, g.knownWithoutNull))

        match memo.TryGetValue key with
        | true, index -> index
        | _ ->
            // the index is taken before the fields are looked at: a record may refer to itself
            let index = add tcref.LogicalName (WTypeDef.Struct([], None))
            memo[key] <- index

            let fields =
                List.map2
                    (fun (f: RecdField) ty -> field f.LogicalName (this.WType ty) f.IsMutable)
                    tcref.TrueInstanceFieldsAsList
                    (this.FieldTypes(tcref, args))

            define index (WTypeDef.Struct(fields, None))
            index

    /// what every object starts with: the number of its type, and its identity, a number given when first asked for
    member private _.ObjectHeader = [ field "type" WType.I32 false; field "identity" WType.I32 true ]

    /// the root of all class instances and object expressions
    member this.ObjectType: int =
        getOrAdd "object" "object" (fun () -> WTypeDef.Struct(this.ObjectHeader, None))

    /// The base class of an F# class, when it has one below `obj`
    member _.BaseClass(tcref: TyconRef, args: TType list) : (TyconRef * TType list) option =
        match tcref.TypeContents.tcaug_super with
        | Some ty ->
            match stripTyEqns g (instType (mkTyparInst tcref.Typars args) ty) with
            | TType_app(super, superArgs, _) when not (isObjTyAnyNullness g ty || fullName super = "System.ValueType") ->
                Some(super, superArgs)
            | _ -> None
        | None -> None

    /// the fields of a class, those of its base classes first
    member this.ClassFields(tcref: TyconRef, args: TType list) : (string * TType) list =
        let tcref = this.Own tcref

        let inherited =
            match this.BaseClass(tcref, args) with
            | Some(super, superArgs) -> this.ClassFields(super, superArgs)
            | None -> []

        // all instance fields: those a constructor parameter becomes are compiler generated
        inherited
        @ [
            for f in tcref.AllInstanceFieldsAsList -> f.LogicalName, this.Instantiate(tcref, args, f.FormalType)
        ]

    /// the index of a class's own field in its struct
    member this.ClassField(tcref: TyconRef, args: TType list, name: string) : int =
        let tcref = this.Own tcref

        let inherited =
            match this.BaseClass(tcref, args) with
            | Some(super, superArgs) -> this.ClassFields(super, superArgs).Length
            | None -> 0

        this.ObjectHeader.Length + inherited + (tcref.AllInstanceFieldsAsList |> List.findIndex (fun f -> f.LogicalName = name))

    member this.ClassType(tcref: TyconRef, args: TType list) : int =
        let tcref = this.Own tcref

        let key = "class:" + this.Key(TType_app(tcref, args, g.knownWithoutNull))

        match memo.TryGetValue key with
        | true, index -> index
        | _ ->
            let super =
                match this.BaseClass(tcref, args) with
                | Some(super, superArgs) -> this.ClassType(super, superArgs)
                | None -> this.ObjectType

            // mutable to WebAssembly, also where F# is not: the constructor writes them after the allocation
            let fields =
                this.ObjectHeader @ [ for name, ty in this.ClassFields(tcref, args) -> field name (this.WType ty) true ]

            getOrAdd key tcref.LogicalName (fun () -> WTypeDef.Struct(fields, Some super))

    /// the struct of an object expression: the fields of its base class, then what it captures
    member this.ExpressionType(super: int, fields: (string * WType * bool) list) : int =
        let shape = fields |> List.map (fun (_, ty, isMutable) -> $"{wTypeKey ty}{isMutable}") |> String.concat ","

        getOrAdd $"expression:{super}:{shape}" "expression" (fun () ->
            WTypeDef.Struct(
                this.ObjectHeader @ [ for name, ty, isMutable in fields -> field name ty isMutable ],
                Some super
            ))

    member this.CaseTypes(tcref: TyconRef, args: TType list, case: UnionCase) : TType list =
        [ for f in case.RecdFields -> this.Instantiate(tcref, args, f.FormalType) ]

    member this.Union(tcref: TyconRef, args: TType list) : UnionLayout =
        let key = this.Key(TType_app(tcref, args, g.knownWithoutNull))

        match unions.TryGetValue key with
        | true, layout -> layout
        | _ ->
            let tag = field "tag" WType.I32 false
            let baseIndex = add tcref.LogicalName (WTypeDef.Struct([ tag ], None))
            let cases = tcref.UnionCasesAsList

            // registered before the fields are looked at, so that a union may refer to itself
            let layout =
                {
                    Base = baseIndex
                    Cases = [| for _ in cases -> baseIndex, [] |]
                }

            unions[key] <- layout

            try
                cases
                |> List.iteri (fun i case ->
                    let fields = this.CaseTypes(tcref, args, case) |> List.map this.WType

                    if not fields.IsEmpty then
                        // the tail of a list cell is written once more by the library, which appends to lists it has just built
                        let isTail i = i = 1 && tyconRefEq g tcref g.list_tcr_canon
                        let fieldDefs = [ for i, ty in List.indexed fields -> field $"_{i}" ty (isTail i) ]
                        let index = add $"{tcref.LogicalName}_{case.LogicalName}" (WTypeDef.Struct(tag :: fieldDefs, Some baseIndex))
                        layout.Cases[i] <- index, fields)
            with _ ->
                // a survey goes on after a type that has no layout: nothing may find this one half made
                unions.Remove key |> ignore
                reraise ()

            layout

    member this.Signature(argument: WType, result: WType) : Signature =
        let key = $"{wTypeKey argument}>{wTypeKey result}"

        let funcType =
            getOrAdd $"code:{key}" "code" (fun () ->
                WTypeDef.Func([ WType.Ref(AnyFnTypeIdx, false); argument ], result))

        let baseType =
            getOrAdd $"closure:{key}" "closure" (fun () ->
                WTypeDef.Struct([ field "code" (WType.Ref(funcType, true)) false ], Some AnyFnTypeIdx))

        {
            FuncType = funcType
            Base = baseType
            Argument = argument
            Result = result
        }

    /// The struct of one closure: the code and what it captured.  `captureMutable` for the members of a recursive group.
    member this.ClosureType(signature: Signature, captures: WType list, captureMutable: bool) : int =
        this.Environment(signature.Base, [ signature.FuncType ], captures, captureMutable)

    /// the struct of one closure: the code pointers its base declares, then what it captured
    member this.Environment(parent: int, codes: int list, captures: WType list, captureMutable: bool) : int =
        let pointers = codes |> List.map string |> String.concat ","

        getOrAdd $"env:{parent}:{pointers}:{captureMutable}:{wTypesKey captures}" "env" (fun () ->
            let captured = [ for i, ty in List.indexed captures -> field $"c{i}" ty captureMutable ]
            WTypeDef.Struct(this.CodeFields codes @ captured, Some parent))

    member private _.CodeFields(codes: int list) =
        codes |> List.mapi (fun i code -> field $"code{i}" (WType.Ref(code, true)) false)

    /// Closures of a function that returns a function have a second entry which takes both arguments at once, as
    /// `InvokeFast` does under .NET: the type of that code, and the base of those closures
    member this.Uncurried(outer: Signature, inner: Signature) : struct (int * int) =
        let code =
            getOrAdd $"code2:{wTypeKey outer.Argument}>{wTypeKey inner.Argument}>{wTypeKey inner.Result}" "code" (fun () ->
                WTypeDef.Func([ WType.Ref(AnyFnTypeIdx, false); outer.Argument; inner.Argument ], inner.Result))

        let baseType =
            getOrAdd $"closure2:{outer.Base}:{code}" "closure" (fun () ->
                WTypeDef.Struct(this.CodeFields [ outer.FuncType; code ], Some outer.Base))

        struct (code, baseType)
