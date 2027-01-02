/// From the checked tree to WasmIR.
///
/// The program is compiled by demand from the entry point and the module initialisers: a function is compiled once
/// per instantiation of its type parameters, so nothing that runs ever sees a generic.  Local functions are lifted: what
/// they read from their surroundings becomes leading parameters, so a local loop allocates nothing.  A function used as
/// a value becomes a chain of closures, one per argument group.
module internal FSharp.Zero.Wasm.Compile

open System
open System.Collections.Generic
open System.IO
open Internal.Utilities.Collections
open FSharp.Compiler
open FSharp.Compiler.AbstractIL.IL
open FSharp.Compiler.DiagnosticsLogger
open FSharp.Compiler.Syntax
open FSharp.Compiler.TcGlobals
open FSharp.Compiler.Text
open FSharp.Compiler.TypedTree
open FSharp.Compiler.TypedTreeBasics
open FSharp.Compiler.TypedTreeOps
open WasmGc.Core.AST
open FSharp.Zero.Wasm.Layout
open FSharp.Zero.Wasm.Symbols
open FSharp.Zero.Wasm.Ir
open FSharp.Zero.Wasm.Operators
open FSharp.Zero.Wasm.Objects
open FSharp.Zero.Wasm.Printer

/// A module binding, a member, or a lifted local function
[<NoEquality; NoComparison>]
type Function =
    {
        Val: Val
        Typars: Typars
        /// the argument groups; none for a value
        Groups: Val list list
        Body: Expr
        /// what a lifted function reads from its surroundings
        Captures: Val list
        IsLocal: bool
        /// the type parameters around a lifted function, which it may use
        Enclosing: Typars
        /// `base`, another name for the first parameter
        Base: Val option
    }

[<NoEquality; NoComparison>]
type Env =
    {
        /// the instantiation of the type parameters in scope
        Types: TyparInstantiation
        /// parameters and local values
        Names: Map<Stamp, string * WType>
        Tail: bool
        /// the exception of the innermost handler
        Caught: WExpr option
        /// the object a constructor is building
        Self: WExpr option
        /// the `byref`s that point into something rather than to a cell of their own: what reads each
        Places: Map<Stamp, WExpr>
    }

/// A `byref` parameter that is given a place: a field, an element or a module value
[<NoEquality; NoComparison>]
type private Placed =
    {
        /// tells apart the instances of a function, one for each kind of place it is given
        Kind: string
        /// the types of the values the place is made of: an object, or an array and an index
        Operands: WType list
        Read: WExpr list -> WExpr
    }

/// What a place is made of: the values its read takes, and the read of other such values
let private (|Operands|_|) (read: WExpr) =
    match read with
    | WExpr.LocalGet _
    | WExpr.GlobalGet _ -> Some([], fun (_: WExpr list) -> read)
    | WExpr.StructGet(target, field, ty) -> Some([ target ], fun o -> WExpr.StructGet(o.Head, field, ty))
    | WExpr.ArrayGet(array, index, ty) -> Some([ array; index ], fun o -> WExpr.ArrayGet(o[0], o[1], ty))
    | _ -> None

/// writes the place that `read` reads
let private write (read: WExpr) (value: WExpr) =
    match read with
    | WExpr.LocalGet(name, _) -> WExpr.Assign(name, value)
    | WExpr.GlobalGet(name, _) -> WExpr.GlobalSet(name, value)
    | WExpr.StructGet(target, field, _) -> WExpr.StructSet(target, field, value)
    | WExpr.ArrayGet(array, index, _) -> WExpr.ArraySet(array, index, value)
    | other -> failwithf "not a place: %A" other

let private placeKind (read: WExpr) =
    match read with
    | WExpr.GlobalGet(name, _) -> $"g:{name}"
    | WExpr.StructGet(target, field, _) -> $"f:{wTypeKey (exprWType target)}.{field}"
    | WExpr.ArrayGet(array, _, _) -> $"e:{wTypeKey (exprWType array)}"
    | other -> failwithf "not a place: %A" other

/// Something that takes its arguments in groups
[<NoEquality; NoComparison>]
type Callee =
    {
        /// values that come before the arguments (what a lifted function captured)
        Prefix: WExpr list
        Groups: TType list list
        Result: TType
        /// the prefix and all parameters of all groups; `true` when the call is in tail position
        Invoke: bool -> WExpr list -> WExpr
    }

let private notTail (env: Env) = { env with Tail = false }

/// Is a value of this type the address of a variable that is read and written through it?  `this` of a struct and what
/// only reads an immutable struct (`inref`) are the value itself
let private byAddress (g: TcGlobals) (ty: TType) =
    isByrefTy g ty
    && not (isInByrefTy g ty && isImmutableStruct g (destByrefTy g ty))

/// The mutable local whose address this is
let private (|AddressOfLocal|_|) (e: Expr) =
    match stripDebugPoints e with
    | Expr.Op(TOp.LValueOp(LAddrOf _, vref), _, [], _) when
        vref.Deref.IsMutable && not vref.Deref.HasDeclaringEntity
        ->
        ValueSome vref.Deref
    | _ -> ValueNone

/// The mutable locals in `expr` whose address goes to a `byref`: an argument of an F# function or `let r = &x`.  Each of
/// them lives in a reference cell, which is what the `byref` is
let private addressed (g: TcGlobals) (found: HashSet<Stamp>) (expr: Expr) =
    let note (formal: TType) (argument: Expr) =
        match argument with
        | AddressOfLocal v when byAddress g formal -> found.Add v.Stamp |> ignore
        | _ -> ()

    let folder =
        { ExprFolder0 with
            exprIntercept =
                fun _ next state e ->
                    match e with
                    | Expr.App(Expr.Val(f, _, _), _, _, arguments, _) ->
                        let domains, _ = stripFunTy g (snd (tryDestForallTy g f.Type))
                        // the receiver of a method is not handed on as an address
                        let skip = if f.IsInstanceMember && not f.IsExtensionMember then 1 else 0

                        for domain, argument in Seq.zip (List.skip (min skip domains.Length) domains) (Seq.skip (min skip arguments.Length) arguments) do
                            match stripDebugPoints argument with
                            | Expr.Op(TOp.Tuple _, _, elements, _) when isRefTupleTy g domain ->
                                for formal, element in Seq.zip (destRefTupleTy g domain) elements do
                                    note formal element
                            | _ -> note domain argument
                    | Expr.Let(TBind(alias, value, _), _, _, _) -> note alias.Type value
                    | _ -> ()

                    next state e
        }

    FoldExpr folder () expr

let rec private strip (e: Expr) =
    match e with
    | Expr.Link r -> strip r.Value
    | Expr.DebugPoint(_, inner) -> strip inner
    | _ -> e

/// whether two function types take something else somewhere: what F# coerces a whole function for
let rec private takesOther (g: TcGlobals) (toType: TType) (fromType: TType) : bool =
    isFunTy g toType
    && isFunTy g fromType
    && (not (typeEquiv g (domainOfFunTy g toType) (domainOfFunTy g fromType))
        || takesOther g (rangeOfFunTy g toType) (rangeOfFunTy g fromType))

/// `f 3` where `f` takes an `obj`: F# coerces the function, not the argument.  The arguments a function coerced from
/// `fromType` to `toType` is given, each coerced to what the function takes, and the two types of what is left
let rec private widened (g: TcGlobals) (m: range) (toType: TType) (fromType: TType) (arguments: Expr list) =
    match arguments with
    | argument :: rest when isFunTy g toType && isFunTy g fromType ->
        let given, toRange = destFunTy g toType
        let taken, fromRange = destFunTy g fromType

        let argument =
            if typeEquiv g given taken then argument
            else mkCoerceExpr (argument, taken, m, given)

        let rest, toLeft, fromLeft = widened g m toRange fromRange rest
        argument :: rest, toLeft, fromLeft
    | _ -> arguments, toType, fromType

let rec private stripCoerce (e: Expr) =
    match strip e with
    | Expr.Op(TOp.Coerce, _, [ e ], _) -> stripCoerce e
    | e -> e

/// The text of a string literal
let private literalString (e: Expr) =
    match stripDebugPoints e with
    | Expr.Const(Const.String text, _, _) -> Some text
    | _ -> None

/// There are no cultures: an argument that asks for the invariant one, or for none, is left out of the call.  A value
/// of the type `CultureInfo` can only be that one
let private withoutCulture (g: TcGlobals) (method: ILMethodRef) (arguments: Expr list) =
    let takesCulture (ty: ILType) =
        match ty with
        | ILType.Boxed spec ->
            match spec.TypeRef.FullName with
            | "System.IFormatProvider"
            | "System.Globalization.CultureInfo" -> true
            | _ -> false
        | _ -> false

    let invariant (e: Expr) =
        match stripDebugPoints (stripCoerce e) with
        | Expr.Op(TOp.ILCall(ilMethRef = property), _, [], _) -> property.Name = "get_InvariantCulture"
        | Expr.Const(Const.Zero, _, _) -> true
        | Expr.Val(vref, _, _) ->
            match tryTcrefOfAppTy g vref.Type with
            | ValueSome tcref -> tcref.CompiledRepresentationForNamedType.FullName = "System.Globalization.CultureInfo"
            | _ -> false
        | _ -> false

    let receivers = arguments.Length - method.ArgTypes.Length

    if receivers < 0 || not (List.exists takesCulture method.ArgTypes) then
        method, arguments
    else
        let ownArguments = List.skip receivers arguments

        let kept =
            List.zip method.ArgTypes ownArguments
            |> List.filter (fun (ty, e) -> not (takesCulture ty && invariant e))

        ILMethodRef.Create(
            method.DeclaringTypeRef,
            method.CallingConv,
            method.Name,
            method.GenericArity,
            List.map fst kept,
            method.ReturnType
        ),
        List.take receivers arguments @ List.map snd kept

let private localName (v: Val) =
    let name = $"{v.LogicalName}_{v.Stamp}"
    if v.IsMutable then mutableName name else name

/// how deep the type arguments of a type nest
let rec private nesting (g: TcGlobals) (ty: TType) : int =
    match stripTyEqns g ty with
    | TType_app(_, parts, _)
    | TType_tuple(_, parts)
    | TType_anon(_, parts) -> parts |> List.fold (fun deepest part -> max deepest (1 + nesting g part)) 0
    | TType_fun(domain, range, _) -> 1 + max (nesting g domain) (nesting g range)
    | _ -> 0

/// the type parameters in scope
let private enclosing (env: Env) : Typars =
    env.Types |> List.map fst |> List.distinctBy _.Stamp

let private isFloating (e: WExpr) =
    match exprWType e with
    | WType.F32
    | WType.F64 -> true
    | _ -> false

/// without the type variables inference left open, which nothing depends on
let rec private unchoose (e: Expr) =
    match strip e with
    | Expr.TyChoose(_, body, _) -> unchoose body
    | e -> e

/// The type parameters and argument groups of a function expression
let private parts (e: Expr) =
    let rec lambdas (e: Expr) =
        match unchoose e with
        | Expr.Lambda(_, _, _, vals, body, _, _) ->
            let groups, body = lambdas body
            vals :: groups, body
        | _ -> [], e

    match unchoose e with
    | Expr.TyLambda(_, typars, body, _, _) -> typars, lambdas body
    | _ -> [], lambdas e

/// `this` of a constructor and `base`, which the outermost lambda of a member carries
let rec private receivers (e: Expr) =
    match unchoose e with
    | Expr.TyLambda(_, _, body, _, _) -> receivers body
    | Expr.Lambda(_, self, baseVal, _, _, _, _) -> self, baseVal
    | _ -> None, None

/// whether a call of the member goes through its slot
let private isVirtual (vref: ValRef) =
    match vref.MemberInfo with
    | Some info when
        info.MemberFlags.IsInstance
        && (info.MemberFlags.IsDispatchSlot || info.MemberFlags.IsOverrideOrExplicitImpl)
        ->
        let tycon = vref.MemberApparentEntity
        tycon.IsFSharpInterfaceTycon || isClass tycon
    | _ -> false

/// `fun () -> body`, `fun i -> body` as loops and handlers come
let private (|Thunk|_|) (e: Expr) =
    match strip e with
    | Expr.Lambda(_, _, _, [ v ], body, _, _) -> Some(v, body)
    | _ -> None

/// the last part of a full type name, without its arity: `ListModule`, `FSharpList`
let private shortName (full: string) =
    let last = full.Substring(full.LastIndexOfAny([| '.'; '+' |]) + 1)

    match last.IndexOf '`' with
    | -1 -> last
    | i -> last.Substring(0, i)

/// what .NET's `Type.ToString` calls a type: `+` between a type and the one it is nested in
let private reflectionName (tcref: TyconRef) =
    let compiled = tcref.CompiledRepresentationForNamedType
    String.concat "+" (compiled.Enclosing @ [ compiled.Name ])

let private printers =
    HashSet [
        "printf"
        "printfn"
        "eprintf"
        "eprintfn"
        "sprintf"
        "failwithf"
        "ksprintf"
        "kprintf"
        "bprintf"
        "fprintf"
        "fprintfn"
        "kfprintf"
        "kbprintf"
    ]

/// a call of the constructor of `PrintfFormat`, as the checker writes a literal format
let private (|NewFormat|_|) (e: Expr) =
    match e with
    | Expr.App(f, _, _, arguments, _) ->
        match stripExpr f with
        | Expr.Val(vref, _, _) when vref.LogicalName = ".ctor" ->
            match vref.ApparentEnclosingEntity with
            | Parent entity when shortName (fullName entity) = "PrintfFormat" -> Some arguments
            | _ -> None
        | _ -> None
    | _ -> None

/// the printer a format makes, and what that printer results in
let private formatTypes (g: TcGlobals) (format: TType) =
    match stripTyEqns g format with
    | TType_app(_, printer :: _ :: _ :: result :: _, _) -> printer, result
    | _ -> failwithf "not the type of a format: %s" (NicePrint.minimalStringOfType (DisplayEnv.Empty g) format)

/// the fields every object starts with (Layout's `ObjectHeader`): the number of its type and its identity
[<Literal>]
let private objectFields = 2

let private header (number: int) = [ i32 number; i32 0 ]

/// the attribute of a guard: a function the build runs, and fails when it returns false
[<Literal>]
let private guardAttribute = "FSharp.Zero.GuardAttribute"

/// the attribute of a value the build computes, so that the program holds the result
[<Literal>]
let private comptimeAttribute = "FSharp.Zero.ComptimeAttribute"

/// the attribute of a function that builds no cell it does not take apart (Native/InPlace.fs)
[<Literal>]
let private inPlaceAttribute = "FSharp.Zero.InPlaceAttribute"

/// `a .. b` or `a .. step .. b` over `int`, as the source of a collection
[<return: Struct>]
let private (|IntRange|_|) (g: TcGlobals) (e: Expr) =
    let rec range (e: Expr) =
        match stripCoerce e with
        | Expr.App(f, _, _, arguments, _) ->
            match strip f, arguments with
            | Expr.Val(vref, _, _), [ inner ] when vref.LogicalName = "seq" -> range inner
            | Expr.Val(vref, _, _), [ first; last ] when vref.LogicalName = "op_Range" -> ValueSome(first, None, last)
            | Expr.Val(vref, _, _), [ first; step; last ] when vref.LogicalName = "op_RangeStep" ->
                ValueSome(first, Some step, last)
            | _ -> ValueNone
        | _ -> ValueNone

    match range e with
    | ValueSome(first, _, _) as found when typeEquiv g (tyOfExpr g first) g.int32_ty -> found
    | _ -> ValueNone

/// What the module does when it starts
[<RequireQualifiedAccess>]
type Start =
    /// the program: initialisers, then the entry point
    | Program
    /// the initialisers, then every guard; the exit code is 1 if one does not hold
    | Guards
    /// only the `Comptime` values, each written down after it is computed
    | Evaluate

/// .NET types the library implements: the library's type that stands for each, and the module of its methods
let private libraryTypes =
    [
        "System.Collections.Generic.List`1", "ResizeArray`1", "ResizeArrays"
        "System.Collections.Generic.Dictionary`2", "Dictionary`2", "Dictionaries"
        // `dict` and the interfaces code declares its parameters with
        "System.Collections.Generic.IDictionary`2", "Dictionary`2", "Dictionaries"
        "System.Collections.Generic.IReadOnlyDictionary`2", "Dictionary`2", "Dictionaries"
        "System.Collections.Concurrent.ConcurrentDictionary`2", "Dictionary`2", "Dictionaries"
        "System.Runtime.CompilerServices.ConditionalWeakTable`2", "ConditionalWeakTable`2", "ConditionalWeakTables"
        "System.Text.Encoding", "TextEncoding", "Encodings"
        "System.Buffers.ArrayPool`1", "ArrayPool`1", "ArrayPools"
        "System.IO.DirectoryInfo", "DirectoryInfo", "DirectoryInfos"
        "System.IO.TextWriter", "TextWriter", "TextWriters"
        "System.IO.StringWriter", "TextWriter", "StringWriters"
        "System.IO.StreamWriter", "TextWriter", "StreamWriters"
        "System.IO.TextReader", "TextReader", "TextReaders"
        "System.IO.StringReader", "TextReader", "StringReaders"
        "System.IO.StreamReader", "TextReader", "StreamReaders"
        "System.Collections.Generic.HashSet`1", "HashSet`1", "HashSets"
        "System.Collections.Generic.Queue`1", "Queue`1", "Queues"
        "System.Collections.Generic.Stack`1", "Stack`1", "Stacks"
        "System.Collections.Generic.LinkedList`1", "LinkedList`1", "LinkedLists"
        "System.Collections.Generic.LinkedListNode`1", "LinkedListNode`1", "LinkedListNodes"
        "System.Text.StringBuilder", "StringBuilder", "StringBuilders"
        "System.Lazy`1", "Deferred`1", "Deferreds"
        "System.Threading.ThreadLocal`1", "Deferred`1", "ThreadLocals"
        "System.Threading.AsyncLocal`1", "AsyncLocalOf`1", "AsyncLocals"
        "Microsoft.FSharp.Control.FSharpEvent`1", "Event`1", "FSharpEvent"
        "System.Collections.Generic.IEnumerator`1", "Enumerator`1", "Enumerators"
        "System.Collections.Generic.List`1.Enumerator", "Enumerator`1", "Enumerators"
    ]

let private methodModules =
    dict [
        for name, _, methods in libraryTypes -> name, methods
        yield "System.String", "Strings"
        yield "System.Char", "Chars"
        yield "System.UInt16", "UInt16s"
        yield "System.Boolean", "Booleans"
        yield "System.Array", "SystemArrays"
        yield "System.StringComparer", "StringComparers"
        yield "System.Collections.Generic.Comparer`1", "Comparers"
        yield "System.MemoryExtensions", "Spans"
        yield "System.ReadOnlySpan`1", "Spans"
        yield "System.Int32", "Int32s"
        yield "System.Int64", "Int64s"
        yield "System.Double", "Doubles"
        yield "System.Single", "Singles"
        yield "System.Collections.IEnumerator", "Enumerators"
        yield "System.IO.Path", "Paths"
        yield "System.IO.File", "Files"
        yield "System.Console", "Consoles"
        yield "System.IO.Directory", "Directories"
        yield "System.Environment", "Environments"
        yield "System.Diagnostics.Stopwatch", "Stopwatches"
        yield "System.Threading.CancellationToken", "Cancellations"
        yield "System.Collections.Generic.KeyValuePair`2", "KeyValues"
    ]

/// types of .NET that share the library's type with a more general one
let private indistinct =
    HashSet [
        "System.IO.StringWriter"
        "System.IO.StreamWriter"
        "System.IO.StringReader"
        "System.IO.StreamReader"
        "System.Collections.Concurrent.ConcurrentDictionary`2"
    ]

let private typeMember = System.Text.RegularExpressions.Regex @"^(FSharpMap|FSharpSet)_+(\w+)$"

/// the types of F# and .NET that a type of the library stands for: the library's name, then the other
let private standsFor =
    [
        for name, own, _ in libraryTypes -> own, name
        yield "Sequence`1", "System.Collections.Generic.IEnumerable`1"
        yield "KeyValue`2", "System.Collections.Generic.KeyValuePair`2"
        yield "MapHandle`2", "Microsoft.FSharp.Collections.FSharpMap`2"
        yield "SetHandle`1", "Microsoft.FSharp.Collections.FSharpSet`1"
        yield "AsyncOf`1", "Microsoft.FSharp.Control.FSharpAsync`1"
        yield "AsyncBuilderOf", "Microsoft.FSharp.Control.FSharpAsyncBuilder"
        yield "CancellationOf", "System.Threading.CancellationToken"
        yield "Published`2", "Microsoft.FSharp.Control.IEvent`2"
    ]

/// The calls of WASI preview1 the library makes: its instruction, the import's name and parameters.  Each returns an
/// error number; `proc_exit`, which returns nothing, is apart.
let private hostCalls =
    let i32, i64 = WType.I32, WType.I64

    dict [
        "fdWrite", ("fd_write", [ i32; i32; i32; i32 ])
        "fdRead", ("fd_read", [ i32; i32; i32; i32 ])
        "fdClose", ("fd_close", [ i32 ])
        "fdReaddir", ("fd_readdir", [ i32; i32; i32; i64; i32 ])
        "fdPrestatGet", ("fd_prestat_get", [ i32; i32 ])
        "fdPrestatDirName", ("fd_prestat_dir_name", [ i32; i32; i32 ])
        "pathOpen", ("path_open", [ i32; i32; i32; i32; i32; i64; i64; i32; i32 ])
        "pathFilestatGet", ("path_filestat_get", [ i32; i32; i32; i32; i32 ])
        "pathCreateDirectory", ("path_create_directory", [ i32; i32; i32 ])
        "pathRemoveDirectory", ("path_remove_directory", [ i32; i32; i32 ])
        "pathUnlinkFile", ("path_unlink_file", [ i32; i32; i32 ])
        "pathRename", ("path_rename", [ i32; i32; i32; i32; i32; i32 ])
        "pollOneoff", ("poll_oneoff", [ i32; i32; i32; i32 ])
        "clockTimeGet", ("clock_time_get", [ i32; i64; i32 ])
        "environSizesGet", ("environ_sizes_get", [ i32; i32 ])
        "environGet", ("environ_get", [ i32; i32 ])
        "argsSizesGet", ("args_sizes_get", [ i32; i32 ])
        "argsGet", ("args_get", [ i32; i32 ])
    ]

/// With `survey`, what cannot be compiled is reported and compilation goes on; the module is then not usable.
/// `computed` holds what a `Start.Evaluate` module wrote; without it `Comptime` values are computed at start
type Compiler
    (g: TcGlobals, ?survey: range -> string -> unit, ?computed: int64 array, ?trusted: HashSet<string>, ?sites: Sites.Sites)
    as this =
    let ir = ModuleBuilder()

    /// FSharp.Core's Map and Set and the like are the prelude's own types
    let redirected = Dictionary<string, TyconRef>()

    let layout =
        Layout(
            g,
            fun tcref ->
                match redirected.TryGetValue(fullName tcref) with
                | true, own -> ValueSome own
                | _ -> ValueNone
        )

    let ops =
        Operators(
            layout,
            ir,
            (fun name args -> this.Runtime(name, args)),
            (fun ty -> this.Collection ty),
            (fun ty name -> this.Custom(ty, name))
        )

    let printer =
        Printer(
            g,
            layout,
            ir,
            ops,
            {
                Call = fun name types args -> this.Runtime(name, types, args)
                Closure = fun argument result body -> this.Closure(argument, result, [], fun _ x -> body x)
                ToString = fun value -> this.ToString(value, false)
                Override =
                    fun ty value ->
                        match this.DotNetClass ty with
                        | Some(methods, _) when this.HasLibrary(methods, "ToString_") ->
                            Some(this.Library(methods, "ToString_", [], [ value ]))
                        | _ -> this.Override(ty, "ToString") |> Option.map (fun call -> call value unitValue)
                Pretty = fun value -> this.PrettyObject value
                Constant = fun c ty -> this.Constant(c, ty, Range.range0)
                Items = fun ty value -> (if (this.Mutable ty).IsSome then this.Entries ty else None) |> Option.map (fun (items, convert) -> items, convert value)
            }
        )

    let objects = Objects(layout, ir)

    let rejected what : WExpr = unsupported Range.range0 "%s" what

    // made when first used: the writer calls into the library, which is declared by then
    let writer =
        // the library's function returns unit, which is a value here
        let write scalar =
            WExpr.Sequence [ this.Runtime("comptimeScalar", [ scalar ]); WExpr.Nop ]

        lazy Comptime.Writer(g, layout, ir, write, rejected)

    let reader = lazy Comptime.Reader(g, layout, ir, defaultArg computed [||], rejected)
    /// primary constructors: functions whose first parameter is the object they fill
    let constructors = Dictionary<string, Function>()
    let allocators = Dictionary<string, string>()
    /// the type numbers of classes and object expressions
    let classNumbers = Dictionary<string, int>()
    let functions = Dictionary<string, Function>()
    let guards = ResizeArray<Function>()
    let growsOnly = HashSet<int>()
    /// the functions marked `[<InPlace>]`, and each name one of them was compiled to
    let marked = HashSet<Stamp>()
    let inPlace = ResizeArray<string * Val>()
    /// marked where the mark cannot be checked
    let misplaced = ResizeArray<Val>()
    /// what the program's own files declare, for a survey to compile whether it is reached or not
    let declared = ResizeArray<Function>()
    let library = Dictionary<struct (string * string), Function>()
    let machine = Dictionary<string, string>()
    let instances = Dictionary<string, string>()
    let values = Dictionary<string, string>()
    let pending = Queue<unit -> unit>()
    let libraryInits = ResizeArray<WExpr>()
    let calledHost = HashSet<string>()
    /// the module values of the library, by identity
    let libraryValues = Dictionary<string, Function>()
    let statics = Dictionary<string, string>()
    /// mutable locals that live in a reference cell because their address is passed on
    let boxed = HashSet<Stamp>()
    /// the static constructors of generic types
    let genericStatics = Dictionary<Stamp, Function>()
    let initialisers = ResizeArray<unit -> WExpr>()
    let mutable mode = Start.Program
    let mutable hasComptime = false
    /// the module values of the program that are computed when it runs
    let runtimeValues = Dictionary<string, Val>()
    let mutable entryPoint: Function option = None

    let stringType = WType.Ref(StringTypeIdx, true)
    let noRange = Range.range0

    // ── types ────────────────────────────────────────────────────────────────

    member _.Instantiate(env: Env, ty: TType) = instType env.Types ty

    member this.TypeOf(env: Env, e: Expr) = this.Instantiate(env, tyOfExpr g e)

    member this.WType(env: Env, ty: TType) =
        layout.WType(this.Instantiate(env, ty))

    member private _.TupleOf(types: TType list) =
        match types with
        | [] -> g.unit_ty
        | [ single ] -> single
        | _ -> mkRefTupledTy g types

    member private _.FunctionType(groups: TType list list, result: TType) =
        List.foldBack (fun group range -> mkFunTy g (this.TupleOf group) range) groups result

    // ── closures and calls ───────────────────────────────────────────────────

    /// The function of a closure: the captured values are read from `self`, behind its code pointers
    member private _.Code
        (envType: int, codes: int, captureTypes: WType list, parameters: (string * WType) list, result: WType, body)
        =
        let name = ir.Fresh "fn"
        let self = "self", WType.Ref(AnyFnTypeIdx, false)
        let locals = captureTypes |> List.mapi (fun i ty -> $"c{i}", ty)

        let inner =
            body [ for n, ty in locals -> WExpr.LocalGet(n, ty) ] [ for n, ty in parameters -> WExpr.LocalGet(n, ty) ]

        let inner =
            match locals with
            | [] -> inner
            | _ ->
                let envRef = WType.Ref(envType, true)
                let env = WExpr.LocalGet("env", envRef)

                let bound =
                    List.foldBack
                        (fun (i, (n, ty)) rest -> WExpr.Let(n, WExpr.StructGet(env, i + codes, ty), rest))
                        (List.indexed locals)
                        inner

                WExpr.Let("env", WExpr.Cast(WExpr.LocalGet self, envRef), bound)

        ir.AddFunction(name, self :: parameters, result, inner)
        name

    /// A closure over `captures`; `body` receives the captured values and the argument inside the new function
    member this.Closure(argument: TType, result: TType, captures: WExpr list, body: WExpr list -> WExpr -> WExpr) : WExpr =
        let argumentType = layout.WType argument
        let resultType = layout.WType result
        let signature = layout.Signature(argumentType, resultType)
        let captureTypes = captures |> List.map exprWType
        let envType = layout.ClosureType(signature, captureTypes, false)

        let code =
            this.Code(
                envType,
                1,
                captureTypes,
                [ "arg", argumentType ],
                resultType,
                fun bound arguments -> body bound arguments.Head
            )

        let reference = WType.Ref(AnyFnTypeIdx, true)

        match captures with
        | [] -> ir.Static(code, envType, reference)
        | _ -> WExpr.StructNew(envType, WExpr.FuncRef code :: captures, reference)

    /// A closure for `first -> second -> result`.  `body` takes both arguments; applied to one, the closure
    /// keeps itself and that argument and calls the body when the second arrives
    member this.Closure2
        (first: TType, second: TType, result: TType, captures: WExpr list, body: WExpr list -> WExpr -> WExpr -> WExpr)
        : WExpr =
        let range = mkFunTy g second result
        let outer = layout.Signature(layout.WType first, layout.WType range)
        let inner = layout.Signature(layout.WType second, layout.WType result)
        let struct (code2Type, baseType) = layout.Uncurried(outer, inner)
        let captureTypes = captures |> List.map exprWType
        let envType = layout.Environment(baseType, [ outer.FuncType; code2Type ], captureTypes, false)

        let direct =
            this.Code(
                envType,
                2,
                captureTypes,
                [ "arg", outer.Argument; "arg2", inner.Argument ],
                inner.Result,
                fun bound arguments -> body bound arguments[0] arguments[1]
            )

        let partial =
            this.Code(
                envType,
                2,
                [],
                [ "arg", outer.Argument ],
                outer.Result,
                fun _ arguments ->
                    let self = WExpr.LocalGet("self", WType.Ref(AnyFnTypeIdx, false))

                    this.Closure(
                        second,
                        result,
                        [ self; arguments.Head ],
                        fun kept argument -> WExpr.Call(direct, [ kept[0]; kept[1]; argument ], inner.Result)
                    )
            )

        WExpr.StructNew(envType, WExpr.FuncRef partial :: WExpr.FuncRef direct :: captures, WType.Ref(AnyFnTypeIdx, true))

    /// The closures that take the remaining groups one after the other and then make the call
    member this.Curry(bound: WExpr list, groups: TType list list, callee: Callee) : WExpr =
        let parts (group: TType list) (argument: WExpr) =
            match group with
            | [] -> []
            | [ _ ] -> [ argument ]
            | types -> [ for i, ty in List.indexed types -> WExpr.StructGet(argument, i, layout.WType ty) ]

        match groups with
        | [] -> callee.Invoke true bound
        | [ group ] ->
            this.Closure(
                this.TupleOf group,
                callee.Result,
                bound,
                fun bound argument -> this.Curry(bound @ parts group argument, [], callee)
            )
        | first :: second :: rest ->
            this.Closure2(
                this.TupleOf first,
                this.TupleOf second,
                this.FunctionType(rest, callee.Result),
                bound,
                fun bound a b -> this.Curry(bound @ parts first a @ parts second b, rest, callee)
            )

    /// The cell itself where a `byref` asks for the address of a local that lives in one, and what a `byref` points to
    /// where its value is asked for, as by a method of a struct
    member private this.Passed(env: Env, formal: TType, e: Expr) : WExpr voption =
        match e with
        | AddressOfLocal v when boxed.Contains v.Stamp && isRefCellTy g formal -> ValueSome(this.Local(env, v))
        | _ when not (isRefCellTy g formal) ->
            match this.CellOfExpr(env, e) with
            | ValueSome(cell, element) -> ValueSome(WExpr.StructGet(cell, 0, element))
            | ValueNone -> ValueNone
        | _ -> ValueNone

    member private this.Argument(env: Env, formal: TType, argument: Expr) : WExpr =
        match this.Passed(env, formal, argument) with
        | ValueSome cell -> cell
        | ValueNone -> this.Adapt(this.Expr(env, argument), this.TypeOf(env, argument), formal)

    /// Compiles the arguments for the groups of a callee, in order
    member private this.Arguments
        (env: Env, groups: TType list list, arguments: Expr list, use': WExpr list -> WExpr)
        : WExpr =
        let env = notTail env

        let isLiteralTuple (group: TType list) (e: Expr) =
            match strip e with
            | Expr.Op(TOp.Tuple _, _, items, _) -> items.Length = group.Length
            | _ -> false

        // taking a tuple apart needs a local, and then every argument does, so that the order stays
        let needsLocals =
            List.exists2 (fun (group: TType list) e -> group.Length > 1 && not (isLiteralTuple group e)) groups arguments

        let keep (value: WExpr) (next: WExpr -> WExpr) =
            if needsLocals then ir.Bind(value, next) else next value

        let item (formal: TType) (e: Expr) =
            match this.Passed(env, formal, e) with
            | ValueSome cell -> cell
            | ValueNone -> this.Expr(env, e)

        let rec each (groups: TType list list) (arguments: Expr list) (compiled: WExpr list) =
            match groups, arguments with
            | group :: groups, argument :: arguments ->
                let next values = each groups arguments (compiled @ values)

                match group, strip argument with
                | [], _ -> andThen [ this.Expr(env, argument) ] (next [])
                | [ formal ], _ -> keep (this.Argument(env, formal, argument)) (fun v -> next [ v ])
                | _, Expr.Op(TOp.Tuple _, _, items, _) when items.Length = group.Length ->
                    let rec items' (items: (TType * Expr) list) values =
                        match items with
                        | [] -> next values
                        | (formal, e) :: items -> keep (item formal e) (fun v -> items' items (values @ [ v ]))

                    items' (List.zip group items) []
                | _ ->
                    ir.Bind(
                        this.Expr(env, argument),
                        fun tuple ->
                            next [ for i, ty in List.indexed group -> WExpr.StructGet(tuple, i, layout.WType ty) ]
                    )
            | _ -> use' compiled

        each groups arguments []

    member this.Apply(env: Env, callee: Callee, arguments: Expr list) : WExpr =
        let arity = callee.Groups.Length

        if arguments.Length >= arity then
            let direct, rest = List.splitAt arity arguments

            let call =
                this.Arguments(
                    env,
                    callee.Groups,
                    direct,
                    fun values -> callee.Invoke (env.Tail && rest.IsEmpty) (callee.Prefix @ values)
                )

            this.ApplyClosure(env, call, callee.Result, rest)
        else
            this.Arguments(
                env,
                List.truncate arguments.Length callee.Groups,
                arguments,
                fun values ->
                    ir.BindAll(
                        callee.Prefix @ values,
                        fun bound -> this.Curry(bound, List.skip arguments.Length callee.Groups, callee)
                    )
            )

    /// Applies a function value.  As under .NET, all arguments are computed before the first call, and a
    /// closure that takes two of them is given both at once
    member this.ApplyClosure(env: Env, closure: WExpr, ty: TType, arguments: Expr list) : WExpr =
        let call (tail: bool) (signature: Signature) (closure: WExpr) (value: WExpr) =
            if tail then
                WExpr.TailCallRef(closure, [ value ], signature.FuncType, signature.Base, 0, signature.Result)
            else
                WExpr.ClosureApply(closure, [ value ], signature.FuncType, signature.Base, 0, signature.Result)

        let signature (ty: TType) =
            let domain, range = destFunTy g ty
            layout.Signature(layout.WType domain, layout.WType range), range

        let rec apply (closure: WExpr) (ty: TType) (values: WExpr list) =
            match values with
            | [] -> closure
            | [ value ] -> call env.Tail (fst (signature ty)) closure value
            | a :: b :: rest ->
                let outer, range = signature ty
                let inner, range = signature range
                let struct (code2Type, baseType) = layout.Uncurried(outer, inner)
                let tail = env.Tail && rest.IsEmpty

                let applied =
                    ir.Bind(
                        closure,
                        fun closure ->
                            let name = ir.Fresh "uncurried"
                            let self = WExpr.LocalGet(name, WType.Ref(baseType, false))
                            let code = WExpr.StructGet(self, 1, WType.Ref(code2Type, false))
                            let make = if tail then WExpr.ReturnCallRef else WExpr.CallRef

                            WExpr.If(
                                WExpr.RefTest(closure, WType.Ref(baseType, false)),
                                WExpr.Let(
                                    name,
                                    WExpr.Cast(closure, WType.Ref(baseType, false)),
                                    make (code2Type, [ self; a; b ], code, inner.Result)
                                ),
                                call tail inner (call false outer closure a) b,
                                inner.Result
                            )
                    )

                apply applied range rest

        match arguments with
        | [] -> closure
        | [ argument ] -> apply closure ty [ this.Expr(notTail env, argument) ]
        | _ ->
            ir.BindAll(
                closure :: [ for argument in arguments -> this.Expr(notTail env, argument) ],
                fun values -> apply values.Head ty values.Tail
            )

    // ── functions ────────────────────────────────────────────────────────────

    /// The name of the compiled instance of `fn` for these types, compiled later if it is new
    member private this.Instance(fn: Function, types: TyparInstantiation, ?placed: Map<Stamp, Placed>) : string =
        let placed = defaultArg placed Map.empty
        let places = String.concat ";" [ for KeyValue(stamp, place) in placed -> $"{stamp}={place.Kind}" ]
        let key = $"{fn.Val.Stamp}<{layout.Keys(List.map snd types)}>{places}"

        match instances.TryGetValue key with
        | true, name -> name
        | _ ->
            // `f` that calls `f` of a list of its type has no end of instances: .NET makes them as it runs
            if types |> List.exists (fun (_, ty) -> nesting g ty > 64) then
                unsupported fn.Val.Range "polymorphic recursion (%s)" fn.Val.DisplayName

            let name = ir.Fresh fn.Val.LogicalName
            instances[key] <- name

            if marked.Contains fn.Val.Stamp then
                inPlace.Add((name, fn.Val))
            pending.Enqueue(fun () -> this.CompileFunction(name, fn, types, placed))
            name

    member private this.CompileFunction(name: string, fn: Function, types: TyparInstantiation, placed: Map<Stamp, Placed>) =
        let all =
            [
                for v in fn.Captures @ List.concat fn.Groups ->
                    v,
                    match placed.TryFind v.Stamp with
                    | Some place -> [ for i, ty in List.indexed place.Operands -> $"{localName v}${i}", ty ]
                    | None -> [ localName v, layout.WType(this.ParameterType(types, v)) ]
            ]

        let parameters =
            [ for v, own in all do
                if not (placed.ContainsKey v.Stamp) then
                    yield v, own.Head ]

        let env =
            {
                Types = types
                Names =
                    Map.ofList
                        [
                            yield! [ for v, p in parameters -> v.Stamp, p ]

                            match fn.Base with
                            | Some baseVal -> yield baseVal.Stamp, (snd all.Head).Head
                            | None -> ()
                        ]
                Tail = true
                Caught = None
                Self =
                    if constructors.ContainsKey(identity g fn.Val) then
                        Some(WExpr.LocalGet((snd all.Head).Head))
                    else
                        None
                Places =
                    Map.ofList
                        [
                            for v, own in all do
                                match placed.TryFind v.Stamp with
                                | Some place -> yield v.Stamp, place.Read [ for p in own -> WExpr.LocalGet p ]
                                | None -> ()
                        ]
            }

        let result = layout.WType(this.TypeOf(env, fn.Body))
        ir.AddFunction(name, List.collect snd all, result, this.Expr(env, fn.Body))

    member private this.InstantiationOf(env: Env, fn: Function, typeArguments: TType list) : TyparInstantiation =
        let own =
            fn.Typars
            |> List.mapi (fun i typar ->
                typar,
                (match List.tryItem i typeArguments with
                 | Some ty -> ty
                 | None -> g.obj_ty_ambivalent))

        // each parameter once, however often the function calls itself
        own @ [ for typar in fn.Enclosing -> typar, instType env.Types (mkTyparTy typar) ]

    member private this.CalleeOf(env: Env, fn: Function, typeArguments: TType list) : Callee =
        let types = this.InstantiationOf(env, fn, typeArguments)
        let name = this.Instance(fn, types)
        let result = instType types (tyOfExpr g fn.Body)

        {
            Prefix = [ for v in fn.Captures -> this.Local(env, v) ]
            Groups = [ for group in fn.Groups -> [ for v in group -> this.ParameterType(types, v) ] ]
            Result = result
            Invoke =
                fun tail values ->
                    let ty = layout.WType result

                    if tail then
                        WExpr.TailCall(name, values, ty)
                    else
                        WExpr.Call(name, values, ty)
        }

    /// Does a `byref` given this point into something: a field, an element, a module value, or where a `byref` of this
    /// function points?  The address of a local is its cell
    member private this.IsPlace(env: Env, e: Expr) : bool =
        match stripDebugPoints e with
        | Expr.Sequential(_, rest, NormalSeq, _) -> this.IsPlace(env, rest)
        | Expr.Op(TOp.ValFieldGetAddr(field, _), _, _, _) -> not field.TyconRef.IsStructOrEnumTycon
        | Expr.Op(TOp.ILAsm([ I_ldelema _ ], _), _, [ _; _ ], _) -> true
        | Expr.Op(TOp.LValueOp(LAddrOf _, vref), _, [], _) ->
            (vref.IsMutable && vref.Deref.HasDeclaringEntity) || env.Places.ContainsKey vref.Deref.Stamp
        | Expr.Val(vref, _, _) -> env.Places.ContainsKey vref.Deref.Stamp
        | _ -> false

    /// A call that gives a `byref` a place: the function is compiled for that kind of place, which it reads and writes
    /// where it is.  F# has such a call written out in full, so the arguments are all there.  `ValueNone` for any other
    member private this.CallPlaced
        (env: Env, fn: Function, typeArguments: TType list, arguments: Expr list)
        : WExpr voption =
        let rec split (groups: Val list list) (arguments: Expr list) =
            match groups, arguments with
            | [], rest -> Some([], rest)
            | group :: groups, argument :: arguments ->
                let own =
                    match group, stripDebugPoints argument with
                    | [], _ -> Some [ None, argument ]
                    | [ v ], _ -> Some [ Some v, argument ]
                    | _, Expr.Op(TOp.Tuple _, _, items, _) when items.Length = group.Length ->
                        Some(List.map2 (fun v item -> Some v, item) group items)
                    | _ -> None

                match own, split groups arguments with
                | Some own, Some(others, rest) -> Some(own @ others, rest)
                | _ -> None
            | _ -> None

        let placedAt (v: Val option, e: Expr) =
            match v with
            | Some v -> byAddress g v.Type && not v.IsMemberThisVal && this.IsPlace(env, e)
            | None -> false

        match split fn.Groups arguments with
        | Some(given, rest) when List.exists placedAt given ->
            let types = this.InstantiationOf(env, fn, typeArguments)
            let inner = notTail env
            let returns = instType types (tyOfExpr g fn.Body)

            let call (values: WExpr list) (placed: Map<Stamp, Placed>) =
                let name = this.Instance(fn, types, placed)
                let values = [ for v in fn.Captures -> this.Local(env, v) ] @ values
                let ty = layout.WType returns

                let call =
                    if env.Tail && rest.IsEmpty then
                        WExpr.TailCall(name, values, ty)
                    else
                        WExpr.Call(name, values, ty)

                this.ApplyClosure(env, call, returns, rest)

            // in the order written: each argument is made, or the place it names found, before the next
            let rec each given (values: WExpr list) (placed: Map<Stamp, Placed>) =
                match given with
                | [] -> call values placed
                | ((Some v, e) as argument) :: given when placedAt argument ->
                    this.Place(
                        inner,
                        e,
                        fun (read, _) ->
                            match read with
                            | Operands(operands, rebuild) ->
                                let place =
                                    { Kind = placeKind read
                                      Operands = List.map exprWType operands
                                      Read = rebuild }

                                each given (values @ operands) (placed.Add(v.Stamp, place))
                            | _ -> unsupported e.Range "this address"
                    )
                | (Some v, e) :: given ->
                    let formal = this.ParameterType(types, v)
                    ir.Bind(this.Argument(inner, formal, e), fun value -> each given (values @ [ value ]) placed)
                | (None, e) :: given -> andThen [ this.Expr(inner, e) ] (each given values placed)

            ValueSome(each given [] Map.empty)
        | _ -> ValueNone

    /// A function of the runtime library, by name
    member this.Runtime(name: string, types: TType list, arguments: WExpr list) : WExpr =
        let fn =
            [ "Runtime"; "Float"; "Math"; "Pretty"; "Sequences"; "Numbers"; "Collections"; "FSharpSet" ]
            |> List.tryPick (fun container ->
                match library.TryGetValue(struct (container, name)) with
                | true, fn -> Some fn
                | _ -> None)
            |> Option.defaultWith (fun () -> unsupported noRange "the runtime library has no function %s" name)

        let callee = this.CalleeOf(this.EmptyEnv, fn, types)
        callee.Invoke false arguments

    member this.Runtime(name: string, arguments: WExpr list) : WExpr = this.Runtime(name, [], arguments)

    member private _.EmptyEnv: Env =
        {
            Types = []
            Names = Map.empty
            Tail = false
            Caught = None
            Self = None
            Places = Map.empty
        }

    /// writes a mutable local or module value
    member private this.Store(env: Env, vref: ValRef, value: WExpr) : WExpr =
        match env.Names.TryFind vref.Deref.Stamp with
        | Some(name, ty) when boxed.Contains vref.Deref.Stamp ->
            effect (WExpr.StructSet(WExpr.LocalGet(name, ty), 0, value))
        | Some(name, _) -> WExpr.Assign(name, value)
        | None -> WExpr.GlobalSet(this.ValueGlobal(vref.Deref, layout.WType vref.Deref.Type), value)

    /// The type of a parameter: a `byref` is the reference cell of the variable it points to
    member private _.ParameterType(types: TyparInstantiation, v: Val) : TType =
        let ty = instType types v.Type

        if byAddress g v.Type && not v.IsMemberThisVal then
            mkRefCellTy g (destByrefTy g ty)
        else
            ty

    /// The reference cell a `byref` value holds, and the type in it
    member private this.Cell(env: Env, vref: ValRef) : (WExpr * WType) voption =
        match env.Names.TryFind vref.Deref.Stamp with
        | Some(name, ty) when isByrefTy g vref.Type ->
            let element = destByrefTy g vref.Type

            if ty = this.WType(env, mkRefCellTy g element) then
                ValueSome(WExpr.LocalGet(name, ty), this.WType(env, element))
            else
                ValueNone
        | _ -> ValueNone

    /// `List<T>.Enumerator`: a struct that changes itself in .NET and an object here, so its address is the object
    member private _.IsEnumeratorStruct(ty: TType) =
        match stripTyEqns g ty with
        | TType_app(tcref, _, _) -> fullName tcref = "System.Collections.Generic.List`1.Enumerator"
        | _ -> false

    member private this.CellOfExpr(env: Env, e: Expr) =
        match stripDebugPoints e with
        | Expr.Val(vref, _, _) -> this.Cell(env, vref)
        | _ -> ValueNone

    member private _.Local(env: Env, v: Val) : WExpr =
        match env.Names.TryFind v.Stamp with
        | Some(name, ty) -> WExpr.LocalGet(name, ty)
        | None -> unsupported v.Range "the value %s where it is not in scope" v.DisplayName

    /// The free locals of a lifted function, those of the lifted functions it calls included
    member private _.Captured(env: Env, group: Val list, bodies: Expr list) : Val list =
        let own = HashSet<Stamp>(group |> List.map (fun v -> v.Stamp))

        bodies
        |> List.collect (fun body -> (freeInExpr CollectLocals body).FreeLocals |> Zset.elements)
        |> List.collect (fun v ->
            if own.Contains v.Stamp then
                []
            elif env.Names.ContainsKey v.Stamp then
                [ v ]
            else
                match functions.TryGetValue(identity g v) with
                | true, fn when fn.IsLocal -> fn.Captures
                | _ -> [])
        |> List.distinctBy (fun v -> v.Stamp)
        |> List.sortBy (fun v -> v.Stamp)

    // ── names ────────────────────────────────────────────────────────────────

    /// The global of a module value.  A program's value is set when it starts, in the order of the files; the
    /// library's is set before that, if anything reads or writes it
    member private this.ValueGlobal(v: Val, ty: WType) =
        match values.TryGetValue(identity g v) with
        | true, name -> name
        | _ ->
            let name = ir.Fresh $"g_{v.LogicalName}"
            values[identity g v] <- name
            ir.AddGlobal(name, ty)

            match libraryValues.TryGetValue(identity g v) with
            | true, fn -> libraryInits.Add(WExpr.GlobalSet(name, this.Expr(this.EmptyEnv, fn.Body)))
            | _ -> ()

            name

    /// a static field, one for each instance of its type
    member private _.StaticGlobal(field: RecdFieldRef, types: TType list, ty: WType) : string =
        let key = $"{field.TyconRef.Stamp}<{layout.Keys types}>.{field.FieldName}"

        match statics.TryGetValue key with
        | true, name -> name
        | _ ->
            let name = ir.Fresh $"s_{field.FieldName}"
            statics[key] <- name
            ir.AddGlobal(name, ty)
            name

    /// Reading a static field.  Every member of a generic type asks `init@` before it touches the state, so there the
    /// state of the instance is made on the first ask
    member private this.StaticField(field: RecdFieldRef, types: TType list, ty: WType) : WExpr =
        let read = WExpr.GlobalGet(this.StaticGlobal(field, types, ty), ty)

        match genericStatics.TryGetValue field.TyconRef.Deref.Stamp with
        | true, fn when field.FieldName.StartsWith("init@", StringComparison.Ordinal) ->
            let made = this.StaticGlobal(mkRecdFieldRef field.TyconRef "made@", types, WType.I32)

            let make =
                WExpr.Sequence
                    [
                        WExpr.GlobalSet(made, i32 1)
                        effect ((this.CalleeOf(this.EmptyEnv, fn, types)).Invoke false [ unitValue ])
                        WExpr.Nop
                    ]

            WExpr.Sequence
                [ WExpr.If(WExpr.GlobalGet(made, WType.I32), WExpr.Nop, make, WType.Void); read ]
        | _ -> read

    member private this.ModuleValue(fn: Function) : WExpr =
        let ty = layout.WType(tyOfExpr g fn.Body)
        WExpr.GlobalGet(this.ValueGlobal(fn.Val, ty), ty)

    /// A value used or applied: local, module level, or FSharp.Core's
    member this.Reference(env: Env, vref: ValRef, typeArguments: TType list, arguments: Expr list, m: range) : WExpr =
        let v = vref.Deref

        match env.Places.TryFind v.Stamp with
        | Some read -> this.ApplyClosure(env, read, this.Instantiate(env, destByrefTy g v.Type), arguments)
        | None ->

        match env.Names.TryFind v.Stamp with
        | Some(name, ty) ->
            let local = WExpr.LocalGet(name, ty)

            let value =
                if boxed.Contains v.Stamp then
                    WExpr.StructGet(local, 0, this.WType(env, v.Type))
                else
                    local

            this.ApplyClosure(env, value, this.Instantiate(env, v.Type), arguments)
        | None ->
            match functions.TryGetValue(identity g v) with
            | _ when constructors.ContainsKey(identity g v) ->
                this.Apply(env, this.Construct(constructors[identity g v], typeArguments), arguments)
            | true, fn when fn.Groups.IsEmpty && fn.Typars.IsEmpty && not fn.IsLocal ->
                this.ApplyClosure(env, this.ModuleValue fn, v.Type, arguments)
            | true, fn ->
                match this.CallPlaced(env, fn, typeArguments, arguments) with
                | ValueSome call -> call
                | ValueNone -> this.Apply(env, this.CalleeOf(env, fn, typeArguments), arguments)
            | _ ->
                match machine.TryGetValue(identity g v) with
                | true, "collected" -> this.Collected(env, (instTypes env.Types typeArguments).Head, arguments, m)
                | true, instruction -> this.Intrinsic(env, "Wasm", instruction, vref, typeArguments, arguments, m)
                | _ -> this.External(env, vref, typeArguments, arguments, m)

    /// a delegate is a function here; one without parameters (`Func<'T>`, `Action`) takes `()`
    member private this.InvokeDelegate(env: Env, target: WExpr, ty: TType, arguments: Expr list, m: range) : WExpr =
        let arguments = if arguments.IsEmpty then [ mkUnit g m ] else arguments
        this.ApplyClosure(notTail env, target, ty, arguments)

    /// .NET's default of a type: null and zero, but for a struct the struct of its fields' defaults (`ValueNone`, the
    /// first case of a union).  A struct that can be written stays null: one value would serve every element of an array
    member private this.ZeroOf(ty: TType) : WExpr =
        let made index fields =
            WExpr.StructNew(index, fields, WType.Ref(index, true))

        match layout.Shape ty with
        | Shape.Union(tcref, args) when isStructTy g ty ->
            let union = layout.Union(tcref, args)
            let index, _ = union.Cases[0]
            let reference = WType.Ref(union.Base, true)

            match layout.CaseTypes(tcref, args, tcref.UnionCasesAsList.Head) with
            | [] -> ir.Case(index, 0, reference)
            | fields -> WExpr.StructNew(index, i32 0 :: List.map this.ZeroOf fields, reference)
        | Shape.Record(tcref, args) when
            isStructTy g ty
            && tcref.TrueInstanceFieldsAsList |> List.forall (fun f -> not f.IsMutable)
            ->
            made (layout.RecordType(tcref, args)) (List.map this.ZeroOf (layout.FieldTypes(tcref, args)))
        | Shape.Tuple elements when isStructTupleTy g ty ->
            made (layout.TupleType(List.map layout.WType elements)) (List.map this.ZeroOf elements)
        | _ -> defaultOf (layout.WType ty)

    /// `Wasm.collected finish`: the curried function its type says, built as the source would write it
    member private this.Collected(env: Env, ty: TType, arguments: Expr list, m: range) : WExpr =
        match arguments with
        | finish :: rest ->
            let finishTy = this.TypeOf(env, finish)
            let held, heldExpr = mkCompGenLocal m "finish" finishTy

            let rec collect (ty: TType) (taken: Expr list) : Expr =
                if isFunTy g ty then
                    let domain, range = destFunTy g ty
                    let v, value = mkCompGenLocal m "argument" domain
                    let boxed' = mkCoerceExpr (value, g.obj_ty_ambivalent, m, domain)
                    mkLambda m v (collect range (boxed' :: taken), range)
                else
                    mkApps g ((heldExpr, finishTy), [], [ mkArray (g.obj_ty_ambivalent, List.rev taken, m) ], m)

            let built = mkCompGenLet m held finish (collect ty [])

            let applied =
                if rest.IsEmpty then built
                else mkApps g ((built, ty), [], rest, m)

            this.Expr(env, applied)
        | [] -> unsupported m "`collected` without the function it feeds"

    member private this.External
        (env: Env, vref: ValRef, typeArguments: TType list, arguments: Expr list, m: range)
        : WExpr =
        // a constructor of FSharp.Core's types is a function called `New` here
        let name = if vref.LogicalName = ".ctor" then "New" else vref.LogicalName

        let container =
            match vref.ApparentEnclosingEntity with
            | Parent entity -> shortName (fullName entity)
            | ParentNone -> ""

        match name, arguments with
        | _ when printers.Contains name -> this.Print(env, name, arguments, m)
        | "New", _ when container = "PrintfFormat" -> this.FormatValue(env, List.truncate 4 typeArguments, arguments, m)
        | "GetSlice", list :: bounds when container = "FSharpList" ->
            // the two bounds come as one tuple
            let bounds =
                match List.map stripDebugPoints bounds with
                | [ Expr.Op(TOp.Tuple _, _, items, _) ] -> items
                | bounds -> bounds

            let values = [ for e in list :: bounds -> this.Expr(notTail env, e) ]
            this.Library("ListModule", "slice", [ List.head typeArguments ], values)
        | "get_Empty", _ when container = "FSharpList" ->
            this.Library("ListModule", "empty", [ List.head typeArguments ], [])
        | "get_Value", format :: _ when container = "PrintfFormat" ->
            WExpr.StructGet(this.Expr(notTail env, format), 0, layout.WType g.string_ty)
        // `[ a .. b ]` and `[| a .. b |]` are filled directly instead of through a sequence
        | ("toList" | "toArray" | "ofSeq"), [ IntRange g (first, step, last) ] ->
            let value (e: Expr) = this.Expr(notTail env, e)

            let owner =
                if container = "ArrayModule" || name = "toArray" then
                    "ArrayModule"
                else
                    "ListModule"

            let step =
                match step with
                | Some step -> value step
                | None -> i32 1

            ir.BindAll(
                [ value first; step; value last ],
                fun bounds -> this.Library(owner, "rangeInt32", [], bounds)
            )
        | _ ->
            match library.TryGetValue(struct (container, name)) with
            | true, fn ->
                let (ValReprInfo(_, groups, _)) = arityOfVal vref.Deref
                // a property's getter or a method without arguments takes a unit, which the library's function does not
                let getter = vref.IsMember && not vref.IsConstructor && groups.Length > 0 && List.isEmpty (List.last groups)

                // the prelude's type parameters are found by matching its signature against FSharp.Core's
                let actual =
                    match this.ValType(vref, typeArguments) with
                    | TType_fun(self, TType_fun(_, result, _), flags) when getter -> TType_fun(self, result, flags)
                    | actual -> actual

                let found = Dictionary<Stamp, TType>()
                this.Match(fn.Val.Type, actual, found)

                let typeArguments =
                    [
                        for typar in fn.Typars ->
                            match found.TryGetValue typar.Stamp with
                            | true, ty -> ty
                            | _ -> g.obj_ty_ambivalent
                    ]

                let arguments =
                    if getter && arguments.Length >= groups.Length then
                        List.removeAt (groups.Length - 1) arguments
                    else
                        arguments

                this.Apply(env, this.CalleeOf(env, fn, typeArguments), arguments)
            | _ -> this.Intrinsic(env, container, name, vref, typeArguments, arguments, m)

    member private _.ValType(vref: ValRef, typeArguments: TType list) : TType =
        let typars, tau = tryDestForallTy g vref.Type

        if typars.Length = typeArguments.Length then
            instType (List.zip typars typeArguments) tau
        else
            tau

    /// binds the type parameters of `formal` to what stands at their places in `actual`
    member private this.Match(formal: TType, actual: TType, found: Dictionary<Stamp, TType>) =
        let formal =
            match formal with
            | TType_forall(_, body) -> body
            | _ -> formal

        // the receiver of a member of a struct is passed by address
        let actual = if isByrefTy g actual then destByrefTy g actual else actual

        let all (formals: TType list) (actuals: TType list) =
            if formals.Length = actuals.Length then
                List.iter2 (fun f a -> this.Match(f, a, found)) formals actuals

        match stripTyparEqns formal, stripTyEqnsAndMeasureEqns g actual with
        | TType_var(typar, _), actual -> found[typar.Stamp] <- actual
        | TType_fun(a, b, _), TType_fun(c, d, _) -> all [ a; b ] [ c; d ]
        | TType_tuple(_, f), TType_tuple(_, a) -> all f a
        | formal, actual ->
            match stripTyEqnsAndMeasureEqns g formal, actual with
            | TType_app(_, f, _), TType_app(_, a, _) -> all f a
            | TType_fun(a, b, _), TType_fun(c, d, _) -> all [ a; b ] [ c; d ]
            | _ -> ()

    /// a static member an F# type declares, with the type arguments of the type
    member private _.OwnMember(ty: TType, name: string) : (Function * TType list) option =
        match stripTyEqnsAndMeasureEqns g ty with
        | TType_app(tcref, args, _) when tcref.IsUnionTycon || tcref.IsRecordTycon || isClass tcref ->
            tcref.MembersOfFSharpTyconSorted
            |> List.tryPick (fun vref ->
                match vref.MemberInfo, functions.TryGetValue(identity g vref.Deref) with
                | Some info, (true, fn) when not info.MemberFlags.IsInstance && vref.LogicalName = name -> Some(fn, args)
                | _ -> None)
        | _ -> None

    // ── objects ──────────────────────────────────────────────────────────────

    /// records and unions are sealed: their own overrides (`ToString`, `Equals`, `CompareTo`) are called directly
    member private this.Override(ty: TType, name: string) : (WExpr -> WExpr -> WExpr) option =
        match stripTyEqnsAndMeasureEqns g ty with
        | TType_app(tcref, args, _) when tcref.IsUnionTycon || tcref.IsRecordTycon ->
            tcref.MembersOfFSharpTyconSorted
            |> List.tryPick (fun vref ->
                match vref.MemberInfo, functions.TryGetValue(identity g vref.Deref) with
                | Some info, (true, fn) when info.MemberFlags.IsOverrideOrExplicitImpl && vref.LogicalName = name ->
                    Some(fun value argument -> (this.CalleeOf(this.EmptyEnv, fn, args)).Invoke false [ value; argument ])
                | _ -> None)
        | _ -> None

    /// equality or order a type defines itself, or that only the value knows (`obj`)
    member private this.Custom(ty: TType, name: string) : (WExpr -> WExpr -> WExpr) option =
        match layout.Shape ty with
        | Shape.Object(tcref, args) when this.IsFieldwise(tcref, name) -> Some(this.Fieldwise(tcref, args, name))
        | Shape.Object(tcref, args) when name = "CompareTo" && (this.Comparable(tcref, args)).IsSome ->
            let slot = this.CompareToSlot (this.Comparable(tcref, args)).Value

            // what is null comes before everything
            Some(fun a b ->
                ir.BindAll(
                    [ a; b ],
                    function
                    | [ a; b ] ->
                        WExpr.If(
                            WExpr.RefIsNull a,
                            WExpr.If(WExpr.RefIsNull b, i32 0, i32 -1, WType.I32),
                            WExpr.If(WExpr.RefIsNull b, i32 1, objects.Dispatch(slot, a, [ b ], false), WType.I32),
                            WType.I32
                        )
                    | values -> failwithf "two values were bound, not %d" values.Length
                ))
        | _ when name = "Equals" && (this.DotNetClass ty).IsSome ->
            Some(fun a b -> compare WCompareOp.RefEq a b)
        | Shape.Object _ when name = "GetHashCode" ->
            Some(fun a _ ->
                WExpr.If(WExpr.RefIsNull a, i32 0, objects.Dispatch(this.HashSlot, a, [ unitValue ], false), WType.I32))
        | Shape.Opaque when name = "GetHashCode" ->
            Some(fun a _ ->
                WExpr.If(WExpr.RefIsNull a, i32 0, objects.Dispatch(this.HashSlot, a, [ unitValue ], false), WType.I32))
        | Shape.Object _
        | Shape.Opaque when name = "Equals" ->
            Some(fun a b ->
                ir.Bind(
                    a,
                    fun a ->
                        ir.Bind(
                            b,
                            fun b ->
                                WExpr.If(
                                    WExpr.RefIsNull a,
                                    WExpr.RefIsNull b,
                                    // the slot takes any `obj`
                                    objects.Dispatch(this.EqualsSlot, a, [ b ], false),
                                    WType.I32
                                )
                        )
                ))
        | _ ->
            this.Override(ty, name)
            |> Option.map (fun call -> fun a b -> call a (this.Box(ty, b)))

    /// A struct of F# that says nothing of its own is compared and hashed field by field, as .NET does it: F# marks
    /// such a type with the members it generates
    member private _.IsFieldwise(tcref: TyconRef, name: string) : bool =
        tcref.IsFSharpStructOrEnumTycon
        && not (tcref.IsFSharpEnumTycon || tcref.IsRecordTycon || tcref.IsUnionTycon)
        && (if name = "CompareTo" then
                tcref.GeneratedCompareToValues.IsSome
            else
                tcref.GeneratedHashAndEqualsValues.IsSome)

    /// `Equals`, `GetHashCode` or `CompareTo` of such a struct: that of the tuple of its fields
    member private this.Fieldwise(tcref: TyconRef, args: TType list, name: string) : WExpr -> WExpr -> WExpr =
        let fields = layout.ClassFields(tcref, args)
        // built as it is: `mkRefTupledTy` makes of one type that type itself
        let tuple = TType_tuple(tupInfoRef, List.map snd fields)
        let index = layout.TupleType [ for _, ty in fields -> layout.WType ty ]
        let shape = WType.Ref(layout.ClassType(tcref, args), true)

        let parts (value: WExpr) =
            let read (field: string, ty: TType) =
                WExpr.StructGet(WExpr.Cast(value, shape), layout.ClassField(tcref, args, field), layout.WType ty)

            WExpr.StructNew(index, List.map read fields, WType.Ref(index, true))

        match name with
        | "Equals" -> fun a b -> ops.Equal(noRange, tuple, parts a, parts b)
        | "GetHashCode" -> fun a _ -> ops.Hash(noRange, tuple, parts a)
        | _ -> fun a b -> ops.Order(noRange, tuple, parts a, parts b)

    /// the `IComparable` a class or one of its bases implements
    member private this.Comparable(tcref: TyconRef, args: TType list) : TType option =
        tcref.ImmediateInterfaceTypesOfFSharpTycon
        |> List.tryFind (fun ty -> isAppTy g ty && fullName (tcrefOfAppTy g ty) = "System.IComparable")
        |> Option.orElseWith (fun () ->
            layout.BaseClass(tcref, args) |> Option.bind (fun (super, superArgs) -> this.Comparable(super, superArgs)))

    /// The slots of `obj` that F# fills of itself: a struct compared field by field, and a class that only says how it
    /// is ordered, which is equal where `CompareTo` says 0
    member private this.GeneratedSlot(tcref: TyconRef, args: TType list, slot: Slot) : Implementation option =
        let ofObj = slot.Owner = this.ToStringSlot.Owner

        if not (ofObj && (slot.Name = "Equals" || slot.Name = "GetHashCode")) then
            None
        elif this.IsFieldwise(tcref, slot.Name) then
            let apply = this.Fieldwise(tcref, args, slot.Name)
            let key = layout.Key(TType_app(tcref, args, g.knownWithoutNull))

            Some(fun self arguments ->
                match arguments with
                | [ other ] when slot.Name = "Equals" ->
                    WExpr.If(objects.Is(key, other), apply self other, i32 0, WType.I32)
                | _ -> apply self self)
        else
            match this.Comparable(tcref, args) with
            | Some comparable when
                slot.Name = "Equals"
                && tcref.GeneratedCompareToValues.IsNone
                && tcref.GeneratedHashAndEqualsValues.IsNone
                ->
                let order = this.CompareToSlot comparable
                Some(fun self arguments -> equalsI32 (objects.Dispatch(order, self, arguments, false)) (i32 0))
            | _ -> None

    member private this.CompareToSlot(comparable: TType) =
        this.ObjectSlot(layout.Key comparable, "CompareTo", [ WType.AnyRef ], WType.I32)

    // ── obj ──────────────────────────────────────────────────────────────────

    member private _.ObjectSlot(owner: string, name: string, parameters: WType list, result: WType) : Slot =
        { Owner = owner; Name = name; MethodArgs = []; Parameters = parameters; Result = result }

    member private this.ToStringSlot =
        this.ObjectSlot(layout.Key g.obj_ty_ambivalent, "ToString", [ WType.I32 ], stringType)

    member private this.EqualsSlot =
        this.ObjectSlot(layout.Key g.obj_ty_ambivalent, "Equals", [ WType.AnyRef ], WType.I32)

    member private this.HashSlot =
        this.ObjectSlot(layout.Key g.obj_ty_ambivalent, "GetHashCode", [ WType.I32 ], WType.I32)

    /// not a method of .NET: what `%A` shows of a value whose type only the value knows
    member private this.PrettySlot = this.ObjectSlot("%A", "Pretty", [], stringType)

    /// A value that is not an object already, as one: its number and itself. `(type number, struct)`
    member private this.BoxType(ty: TType) : int * int =
        let shape = layout.ExpressionType(layout.ObjectType, [ "value", layout.WType ty, false ])
        let key = "box:" + layout.Key ty

        match classNumbers.TryGetValue key with
        | true, number -> number, shape
        | _ ->
            let declared =
                match stripTyEqns g ty with
                | TType_app(tcref, args, _) ->
                    // what a type of the library stands for answers to what that one implements
                    let own =
                        match redirected.TryGetValue(fullName tcref) with
                        | true, own -> own
                        | _ -> tcref

                    if own.IsRecordTycon || own.IsUnionTycon then Some(own, args) else None
                | _ -> None

            let kinds =
                layout.Key ty
                :: [
                    match declared with
                    | Some(tcref, args) ->
                        for implemented in tcref.ImmediateInterfaceTypesOfFSharpTycon do
                            yield! this.InterfaceKinds(instType (mkTyparInst tcref.Typars args) implemented)
                    | None -> ()
                ]

            let unbox self =
                WExpr.StructGet(WExpr.Cast(self, WType.Ref(shape, true)), objectFields, layout.WType ty)

            // what every value answers to, unless its type says otherwise
            let universal (slot: Slot) : Implementation option =
                match slot.Owner = this.ToStringSlot.Owner, slot.Name with
                | true, "ToString" -> Some(fun self _ -> printer.Text(noRange, ty, unbox self))
                | true, "GetHashCode" -> Some(fun self _ -> ops.Hash(noRange, ty, unbox self))
                | true, "Equals" ->
                    Some(fun self arguments ->
                        let other = arguments.Head

                        WExpr.If(
                            objects.Is(layout.Key ty, other),
                            ops.Equal(noRange, ty, unbox self, unbox other),
                            i32 0,
                            WType.I32
                        ))
                | _ when slot.Owner = "%A" -> Some(fun self _ -> printer.Pretty(noRange, ty, unbox self))
                | _ -> None

            let implement (slot: Slot) : Implementation option =
                match declared with
                | Some(tcref, args) -> this.MemberFor([ tcref, args ], slot)
                | None -> None
                |> Option.map (fun call -> fun self arguments -> call (unbox self) arguments)
                |> Option.orElseWith (fun () -> universal slot)

            let number = objects.Register(kinds, implement)
            classNumbers[key] <- number
            number, shape

    /// `box`, and any conversion to `obj` or to an interface
    member private this.Box(ty: TType, value: WExpr) : WExpr =
        match layout.Shape ty with
        | Shape.Object _
        | Shape.Opaque -> value
        | shape ->
            let number, boxType = this.BoxType ty
            let reference = WType.Ref(layout.ObjectType, true)
            let boxed value = WExpr.StructNew(boxType, header number @ [ value ], reference)

            // what is null in .NET stays null
            let isNull (value: WExpr) =
                match shape with
                | Shape.String
                | Shape.Array _ -> Some(WExpr.RefIsNull value)
                | Shape.Union(tcref, _) when tyconRefEq g tcref g.option_tcr_canon ->
                    Some(equalsI32 (WExpr.StructGet(value, 0, WType.I32)) (i32 0))
                | _ -> None

            ir.Bind(
                value,
                fun value ->
                    match isNull value with
                    | Some test -> WExpr.If(test, defaultOf reference, boxed value, reference)
                    | None -> boxed value
            )

    /// the value in an `obj`, if it is of the type
    member private this.Unbox(ty: TType, value: WExpr) : WExpr =
        let _, boxType = this.BoxType ty
        let wanted = layout.WType ty
        let message = ir.Literal "Specified cast is not valid."

        ir.Bind(
            value,
            fun value ->
                WExpr.If(
                    objects.Is(layout.Key ty, value),
                    WExpr.StructGet(WExpr.Cast(value, WType.Ref(boxType, true)), objectFields, wanted),
                    ops.Raise(Kind.InvalidCast, message),
                    wanted
                )
        )

    member private _.IsOpaque(ty: TType) =
        match layout.Shape ty with
        | Shape.Opaque -> true
        | _ -> false

    /// the type number of `obj()`: nothing but its identity
    member private this.BareObject() : int =
        match classNumbers.TryGetValue "System.Object" with
        | true, number -> number
        | _ ->
            let number =
                objects.Register([], fun slot -> this.Default("System.Object", slot))

            classNumbers["System.Object"] <- number
            number

    /// The identity of an object: a number of its own, handed out when first asked for.  0 for null and for what is
    /// not an object
    member private _.Identity(value: WExpr) : WExpr =
        let name =
            ir.Generated(
                "identity",
                [ "value", WType.AnyRef ],
                WType.I32,
                fun _ ->
                    let last = ir.Fresh "identities"
                    ir.AddGlobal(last, WType.I32)

                    let value = WExpr.LocalGet("value", WType.AnyRef)
                    let self = WExpr.Cast(value, WType.Ref(layout.ObjectType, true))
                    let identity = WExpr.StructGet(self, 1, WType.I32)
                    let next = WExpr.GlobalGet(last, WType.I32)

                    let give =
                        andThen
                            [
                                WExpr.GlobalSet(last, add next (i32 1))
                                WExpr.StructSet(self, 1, next)
                            ]
                            unitValue

                    WExpr.If(
                        WExpr.RefTest(value, WType.Ref(layout.ObjectType, false)),
                        andThen [ WExpr.If(equalsI32 identity (i32 0), give, unitValue, WType.I32) ] identity,
                        i32 0,
                        WType.I32
                    )
            )

        WExpr.Call(name, [ value ], WType.I32)

    /// A hash that goes with reference equality: an object's identity; of a value without one, a hash of what cannot
    /// change in it
    member private this.IdentityHash(m: range, ty: TType, value: WExpr) : WExpr =
        match layout.Shape ty with
        | Shape.Object _
        | Shape.Opaque -> this.Identity value
        | Shape.Record(tcref, args) ->
            let fixed' =
                [
                    for i, (f, t) in List.indexed (List.zip tcref.AllInstanceFieldsAsList (layout.FieldTypes(tcref, args))) do
                        if not f.IsMutable then
                            t, WExpr.StructGet(value, i, layout.WType t)
                ]

            (i32 0, fixed') ||> List.fold (fun hash (t, part) -> add (binary WBinaryOp.Mul WType.I32 hash (i32 31)) (ops.Hash(m, t, part)))
        | Shape.Array _ -> WExpr.If(WExpr.RefIsNull value, i32 0, WExpr.ArrayLen value, WType.I32)
        | Shape.Function _ -> i32 0
        | _ -> ops.Hash(m, ty, value)

    /// whether a value of this type is held as `obj` or as an object
    member private this.IsReferenceToObject(value: WExpr) =
        exprWType value = WType.AnyRef || exprWType value = WType.Ref(layout.ObjectType, true)

    member private this.ToString(value: WExpr, tail: bool) : WExpr =
        ir.Bind(
            value,
            fun value ->
                WExpr.If(
                    WExpr.RefIsNull value,
                    ir.Literal "",
                    objects.Dispatch(this.ToStringSlot, value, [ unitValue ], tail),
                    stringType
                )
        )

    member private this.PrettyObject(value: WExpr) : WExpr =
        ir.Bind(
            value,
            fun value ->
                WExpr.If(
                    WExpr.RefIsNull value,
                    ir.Literal "<null>",
                    objects.Dispatch(this.PrettySlot, value, [], false),
                    stringType
                )
        )

    /// A slot as an implementation names it; `inst` instantiates the implementing type
    member private _.SlotOf
        (inst: TyparInstantiation, methodArgs: TType list, TSlotSig(name, declaring, classTypars, methodTypars, parameters, result))
        : Slot =
        let declaring = instType inst declaring

        let declaringArgs =
            match stripTyEqns g declaring with
            | TType_app(_, args, _) -> args
            | _ -> []

        let own = mkTyparInst classTypars declaringArgs @ mkTyparInst methodTypars methodArgs

        {
            Owner = layout.Key declaring
            Name = name
            MethodArgs = methodArgs
            Parameters =
                [
                    // unit is a parameter like any other
                    for group in parameters do
                        match group with
                        | [] -> yield WType.I32
                        | _ -> yield! [ for TSlotParam(_, ty, _, _, _, _) in group -> layout.WType(instType own ty) ]
                ]
            Result =
                match result with
                | Some ty -> layout.WType(instType own ty)
                | None -> WType.I32
        }

    member private this.Implements(inst: TyparInstantiation, signature: SlotSig, slot: Slot) =
        let (TSlotSig(name, _, _, methodTypars, _, _)) = signature

        name = slot.Name
        && methodTypars.Length = slot.MethodArgs.Length
        && (let own = this.SlotOf(inst, slot.MethodArgs, signature)
            own.Owner = slot.Owner && own.Parameters = slot.Parameters && own.Result = slot.Result)

    /// A call through a slot: the callee takes `this`, then the parameters of the slot
    member private this.Virtual(vref: ValRef, typeArguments: TType list) : Callee =
        let (ValReprInfo(_, arities, _)) = arityOfVal vref.Deref
        let typars, tau = tryDestForallTy g vref.Type

        let tau =
            if typars.Length = typeArguments.Length then
                instType (List.zip typars typeArguments) tau
            else
                tau

        let domains, final = stripFunTy g tau
        let own, rest = List.splitAt arities.Length domains
        let result = List.foldBack (mkFunTy g) rest final
        let self = own.Head

        let groups =
            [
                for arity, domain in List.zip arities.Tail own.Tail ->
                    match arity.Length with
                    | 0 -> [ g.unit_ty ]
                    | 1 -> [ domain ]
                    | _ -> destRefTupleTy g domain
            ]

        let tycon = vref.MemberApparentEntity
        let methodArgs = List.skip (min tycon.Typars.Length typeArguments.Length) typeArguments
        let info = vref.MemberInfo.Value

        let slot =
            match info.ImplementedSlotSigs with
            // an override stands for the slot it overrides
            | signature :: _ when not info.MemberFlags.IsDispatchSlot ->
                let selfArgs =
                    match stripTyEqns g self with
                    | TType_app(_, args, _) -> args
                    | _ -> []

                this.SlotOf(mkTyparInst tycon.Typars selfArgs, methodArgs, signature)
            | _ ->
                {
                    Owner = layout.Key self
                    Name = vref.LogicalName
                    MethodArgs = methodArgs
                    Parameters = [ for group in groups do
                                       for ty in group -> layout.WType ty ]
                    Result = layout.WType result
                }

        {
            Prefix = []
            Groups = [ self ] :: groups
            Result = result
            Invoke = fun tail values -> objects.Dispatch(slot, values.Head, values.Tail, tail)
        }

    member private this.ClassChain(tcref: TyconRef, args: TType list) : (TyconRef * TType list) list =
        (tcref, args)
        :: match layout.BaseClass(tcref, args) with
           | Some(super, superArgs) -> this.ClassChain(super, superArgs)
           | None -> []

    /// the keys of an interface and of those it extends
    member private this.InterfaceKinds(ty: TType) : string list =
        layout.Key ty
        :: match stripTyEqns g ty with
           | TType_app(tcref, args, _) when tcref.IsFSharpInterfaceTycon ->
               [
                   for parent in tcref.ImmediateInterfaceTypesOfFSharpTycon do
                       yield! this.InterfaceKinds(instType (mkTyparInst tcref.Typars args) parent)
               ]
           | _ -> []

    member private this.ClassKinds(chain: (TyconRef * TType list) list) : string list =
        [
            for tcref, args in chain do
                yield layout.Key(TType_app(tcref, args, g.knownWithoutNull))

                for implemented in tcref.ImmediateInterfaceTypesOfFSharpTycon do
                    yield! this.InterfaceKinds(instType (mkTyparInst tcref.Typars args) implemented)
        ]

    /// the member that implements the slot, the most derived class first
    member private this.MemberFor(chain: (TyconRef * TType list) list, slot: Slot) : Implementation option =
        chain
        |> List.tryPick (fun (tcref, args) ->
            tcref.MembersOfFSharpTyconSorted
            |> List.tryPick (fun vref ->
                // a member's signature speaks of its own copies of the type's parameters
                let copies = tryDestForallTy g vref.Type |> fst |> List.truncate args.Length
                let inst = mkTyparInst tcref.Typars args @ mkTyparInst copies (List.truncate copies.Length args)

                match vref.MemberInfo, functions.TryGetValue(identity g vref.Deref) with
                | Some info, (true, fn) when
                    info.MemberFlags.IsOverrideOrExplicitImpl
                    && not info.MemberFlags.IsDispatchSlot
                    && info.ImplementedSlotSigs |> List.exists (fun s -> this.Implements(inst, s, slot))
                    ->
                    // the instance is asked for now, so that it is compiled
                    let callee = this.CalleeOf(this.EmptyEnv, fn, args @ slot.MethodArgs)
                    Some(fun self arguments -> callee.Invoke false (self :: arguments))
                | _ -> None))

    /// what every object answers to unless it says otherwise
    member private this.Default(name: string, slot: Slot) : Implementation option =
        match slot.Owner = this.ToStringSlot.Owner, slot.Name with
        | true, "ToString" ->
            let text = ir.Literal name
            Some(fun _ _ -> text)
        | true, "Equals" ->
            let root = WType.Ref(layout.ObjectType, true)
            Some(fun self arguments -> compare WCompareOp.RefEq self (WExpr.Cast(arguments.Head, root)))
        | true, "GetHashCode" -> Some(fun self _ -> this.Identity self)
        | _ when slot.Owner = "%A" -> Some(fun self _ -> this.ToString(self, false))
        | _ -> None

    member private this.ClassNumber(tcref: TyconRef, args: TType list) : int =
        let key = layout.Key(TType_app(tcref, args, g.knownWithoutNull))

        match classNumbers.TryGetValue key with
        | true, number -> number
        | _ ->
            let chain = this.ClassChain(tcref, args)

            let number =
                objects.Register(
                    this.ClassKinds chain,
                    fun slot ->
                        this.MemberFor(chain, slot)
                        |> Option.orElseWith (fun () -> this.GeneratedSlot(tcref, args, slot))
                        |> Option.orElseWith (fun () -> this.Default(reflectionName tcref, slot))
                )

            classNumbers[key] <- number
            number

    /// A constructor run on an existing object: what `inherit` does, and `new` after allocating
    member private this.Initialise(fn: Function, typeArguments: TType list, self: WExpr) : Callee =
        let init = this.CalleeOf(this.EmptyEnv, fn, typeArguments)

        // a `new` written out gives the object back, which nobody here asks for
        let invoke =
            if isUnitTy g init.Result then
                init.Invoke
            else
                fun _ values -> effect (init.Invoke false values)

        { init with
            Prefix = [ self ]
            Groups = init.Groups.Tail
            Result = g.unit_ty
            Invoke = invoke
        }

    /// `new`: allocates the object with its fields unset, then runs the constructor
    member private this.Construct(fn: Function, typeArguments: TType list) : Callee =
        let init = this.CalleeOf(this.EmptyEnv, fn, typeArguments)
        let self = List.exactlyOne init.Groups.Head
        let reference = WType.Ref(layout.ObjectType, true)
        let key = $"{fn.Val.Stamp}<{layout.Keys typeArguments}>"

        let name =
            match allocators.TryGetValue key with
            | true, name -> name
            | _ ->
                let name = ir.Fresh "new"
                allocators[key] <- name

                let tcref, args =
                    // the constructor of a struct takes `this` by address
                    match stripTyEqns g (if isByrefTy g self then destByrefTy g self else self) with
                    | TType_app(tcref, args, _) -> tcref, args
                    | _ -> unsupported fn.Val.Range "a constructor of this type"

                let parameters =
                    [ for i, ty in List.indexed (List.concat init.Groups.Tail) -> $"a{i}", layout.WType ty ]

                let fields =
                    header (this.ClassNumber(tcref, args))
                    @ [ for _, ty in layout.ClassFields(tcref, args) -> this.ZeroOf ty ]

                let object' = WExpr.LocalGet("self", reference)

                let body =
                    WExpr.Let(
                        "self",
                        WExpr.StructNew(layout.ClassType(tcref, args), fields, reference),
                        WExpr.Sequence
                            [
                                init.Invoke false (object' :: [ for n, ty in parameters -> WExpr.LocalGet(n, ty) ])
                                object'
                            ]
                    )

                ir.AddFunction(name, parameters, reference, body)
                name

        {
            Prefix = []
            Groups = init.Groups.Tail
            Result = self
            Invoke =
                fun tail values ->
                    if tail then
                        WExpr.TailCall(name, values, reference)
                    else
                        WExpr.Call(name, values, reference)
        }

    /// An object expression: a struct of what its methods capture, and one function per method
    member private this.ObjectExpression
        (
            env: Env,
            objTy: TType,
            baseVal: Val option,
            ctorCall: Expr,
            overrides: ObjExprMethod list,
            interfaces: (TType * ObjExprMethod list) list,
            m: range
        ) : WExpr =
        let methods = overrides @ List.collect snd interfaces
        let bodies = [ for TObjExprMethod(_, _, _, _, body, _) in methods -> body ]

        let baseClass =
            match stripTyEqns g objTy with
            | TType_app(tcref, args, _) when isClass tcref -> Some(tcref, args)
            | _ -> None

        let chain =
            match baseClass with
            | Some(tcref, args) -> this.ClassChain(tcref, args)
            | None -> []

        let inherited =
            match baseClass with
            | Some(tcref, args) -> [ for n, ty in layout.ClassFields(tcref, args) -> n, layout.WType ty, true ]
            | None -> []

        let captured = this.Captured(env, Option.toList baseVal, bodies)
        let capturedTypes = [ for v in captured -> layout.WType(this.Instantiate(env, v.Type)) ]

        let shape =
            let super =
                match baseClass with
                | Some(tcref, args) -> layout.ClassType(tcref, args)
                | None -> layout.ObjectType

            layout.ExpressionType(super, inherited @ [ for i, ty in List.indexed capturedTypes -> $"c{i}", ty, false ])

        let reference = WType.Ref(layout.ObjectType, true)
        let key = $"{m}<{layout.Keys(List.map snd env.Types)}>"

        let number =
            match classNumbers.TryGetValue key with
            | true, number -> number
            | _ ->
                let compiled = Dictionary<string, string>()

                let implement (slot: Slot) : Implementation option =
                    methods
                    |> List.tryFind (fun (TObjExprMethod(signature, _, _, _, _, _)) ->
                        this.Implements(env.Types, signature, slot))
                    |> Option.map (fun (TObjExprMethod(_, _, typars, groups, body, _)) ->
                        let slotKey = $"{slot.Owner}.{slot.Name}<{layout.Keys slot.MethodArgs}>"

                        let name =
                            match compiled.TryGetValue slotKey with
                            | true, name -> name
                            | _ ->
                                let name = ir.Fresh slot.Name
                                compiled[slotKey] <- name

                                pending.Enqueue(fun () ->
                                    this.CompileMethod(
                                        name,
                                        env.Types @ List.zip typars slot.MethodArgs,
                                        (shape, objectFields + inherited.Length, captured),
                                        baseVal,
                                        List.concat groups,
                                        slot.Result,
                                        body
                                    ))

                                name

                        fun self arguments -> WExpr.Call(name, self :: arguments, slot.Result))
                    |> Option.orElseWith (fun () -> this.MemberFor(chain, slot))
                    |> Option.orElseWith (fun () -> this.Default("object expression", slot))

                let kinds =
                    this.ClassKinds chain
                    @ this.InterfaceKinds objTy
                    @ (interfaces |> List.collect (fun (ty, _) -> this.InterfaceKinds(this.Instantiate(env, ty))))

                let number = objects.Register(kinds, implement)
                classNumbers[key] <- number
                number

        let fields =
            header number
            @ [ for _, ty, _ in inherited -> defaultOf ty ]
            @ [ for v in captured -> this.Local(env, v) ]

        let allocation = WExpr.StructNew(shape, fields, reference)

        match strip ctorCall with
        | Expr.App(f, _, typeArguments, arguments, _) ->
            match strip f with
            | Expr.Val(vref, _, _) when constructors.ContainsKey(identity g vref.Deref) ->
                ir.Bind(
                    allocation,
                    fun self ->
                        let init =
                            this.Initialise(constructors[identity g vref.Deref], instTypes env.Types typeArguments, self)

                        andThen [ this.Apply(notTail env, init, arguments) ] self
                )
            | _ -> allocation
        | _ -> allocation

    member private this.CompileMethod
        (
            name: string,
            types: TyparInstantiation,
            (shape: int, firstCapture: int, captured: Val list),
            baseVal: Val option,
            parameters: Val list,
            result: WType,
            body: Expr
        ) =
        let reference = WType.Ref(layout.ObjectType, true)
        let self = WExpr.LocalGet("self", reference)

        // the first parameter is `this`, which is the object itself
        let others =
            [ for v in parameters.Tail -> v, (localName v, layout.WType(instType types v.Type)) ]

        let receivers =
            parameters.Head :: Option.toList baseVal
            |> List.map (fun v -> v.Stamp, ("self", reference))

        let bindings =
            [ for v in captured -> v, localName v, layout.WType(instType types v.Type) ]

        let env =
            {
                Types = types
                Names =
                    Map.ofList (
                        receivers
                        @ [ for v, p in others -> v.Stamp, p ]
                        @ [ for v, n, ty in bindings -> v.Stamp, (n, ty) ]
                    )
                Tail = true
                Caught = None
                Self = None
                Places = Map.empty
            }

        let inner = this.Expr(env, body)

        let inner =
            match bindings with
            | [] -> inner
            | _ ->
                let typed = WExpr.Cast(self, WType.Ref(shape, true))

                List.foldBack
                    (fun (i, (_, n, ty)) rest -> WExpr.Let(n, WExpr.StructGet(typed, firstCapture + i, ty), rest))
                    (List.indexed bindings)
                    inner

        ir.AddFunction(name, ("self", reference) :: List.map (snd >> id) others, result, inner)

    // ── .NET methods ─────────────────────────────────────────────────────────

    /// the library's module of methods for the type of the receiver, or for the declaring type of a static method
    member private _.MethodModule(method: ILMethodRef, types: TType list) : string option =
        let ofName (name: string) =
            match methodModules.TryGetValue name with
            | true, methods -> Some methods
            | _ -> None

        let receiver =
            match types with
            | self :: _ when method.CallingConv.IsInstance && method.Name <> ".ctor" ->
                match stripTyEqns g self with
                | TType_app(tcref, _, _) ->
                    let name = fullName tcref

                    // the module of the type itself, then those of its relatives that are the same type here
                    libraryTypes
                    |> List.tryFind (fun (dotnet, own, _) -> name = dotnet || name = "FSharp.Zero.Prelude." + own)
                    |> Option.map (fun (_, own, methods) ->
                        methods :: [ for _, other, relative in libraryTypes do if other = own then relative ])
                | _ -> None
            | _ -> None

        let prefix = (if method.Name = ".ctor" then "New" else method.Name) + "_"

        let has methods =
            library.Keys
            |> Seq.exists (fun (struct (container, name)) ->
                container = methods && name.StartsWith(prefix, StringComparison.Ordinal))

        // a method the receiver's type inherits is in the module of the type that declares it
        defaultArg receiver []
        |> List.tryFind has
        |> Option.orElseWith (fun () -> ofName method.DeclaringTypeRef.FullName |> Option.filter has)

    /// A .NET method as the library's function `Name_signature`; the signature is .NET's declared one, so that the
    /// overload is the one the front end chose, and a function of the element type stands for any other
    member private this.LibraryMethod
        (methods: string, method: ILMethodRef, types: TType list, result: TType, values: WExpr list, m: range)
        : WExpr =
        let rec code (ty: ILType) =
            match ty with
            | ILType.Byref element -> code element
            | ILType.TypeVar _ -> "x"
            | ILType.Array(_, element) ->
                match code element with
                | "c" -> "a"
                | "s" -> "S"
                | _ -> "x"
            | _ ->
                match ty.TypeRef.FullName with
                | "System.Char" -> "c"
                | "System.String" -> "s"
                | "System.Int32"
                | "System.StringSplitOptions" -> "i"
                | "System.Collections.Generic.IEnumerable`1" -> "q"
                | "System.ReadOnlySpan`1" -> "p"
                | "System.Collections.Generic.LinkedListNode`1" -> "n"
                | "System.Collections.Generic.IEqualityComparer`1" -> "e"
                | "System.Collections.Generic.IComparer`1" -> "o"
                | "System.Comparison`1"
                | "System.Predicate`1"
                | "System.Converter`2" -> "f"
                | name when name.StartsWith "System.Action`" || name.StartsWith "System.Func`" -> "f"
                | _ -> "x"

        let name = if method.Name = ".ctor" then "New" else method.Name
        let codes = method.ArgTypes |> List.map code
        let exact = $"""{name}_{String.concat "" codes}"""
        let general = $"""{name}_{String.replicate codes.Length "x"}"""

        let fn =
            [ exact; general ]
            |> List.tryPick (fun name ->
                match library.TryGetValue(struct (methods, name)) with
                | true, fn -> Some fn
                | _ -> None)
            |> Option.defaultWith (fun () ->
                unsupported m "the .NET method %s.%s (%s)" method.DeclaringTypeRef.FullName method.Name exact)

        // the type arguments follow from the arguments and, for a constructor, from the result
        let found = Dictionary<Stamp, TType>()
        let parameters = List.concat fn.Groups

        if parameters.Length = types.Length then
            for parameter, actual in List.zip parameters types do
                this.Match(parameter.Type, actual, found)

        this.Match(tyOfExpr g fn.Body, result, found)

        let typeArguments =
            [
                for typar in fn.Typars ->
                    match found.TryGetValue typar.Stamp with
                    | true, ty -> ty
                    | _ -> g.obj_ty_ambivalent
            ]

        let callee = this.CalleeOf(this.EmptyEnv, fn, typeArguments)

        // constructors and methods without parameters take a unit here
        let values =
            if values.IsEmpty then
                [ unitValue ]
            else
                let formal = List.concat callee.Groups

                if formal.Length = values.Length then
                    List.map3 (fun value actual formal -> this.Adapt(value, actual, formal)) values types formal
                else
                    values

        let values =
            if callee.Groups.Length = values.Length + 1 then values @ [ unitValue ] else values

        callee.Invoke false values

    member private _.HasLibrary(container: string, name: string) =
        library.ContainsKey(struct (container, name))

    /// A function of one module of the library
    member private this.Library(container: string, name: string, types: TType list, values: WExpr list) : WExpr =
        match library.TryGetValue(struct (container, name)) with
        | true, fn -> (this.CalleeOf(this.EmptyEnv, fn, types)).Invoke false values
        | _ -> unsupported noRange "the runtime library has no function %s.%s" container name

    // ── sequences ────────────────────────────────────────────────────────────

    /// `seq<'T>`, by its F# name or as the library's type that stands for it
    member private _.IsSequence(ty: TType) =
        layout.IsSeq ty
        || match stripTyEqns g ty, redirected.TryGetValue "System.Collections.Generic.IEnumerable`1" with
           | TType_app(tcref, _, _), (true, own) -> fullName tcref = fullName own
           | _ -> false

    /// Map and Set are trees; comparing them goes through their entries as a list
    member private this.Collection(ty: TType) : (TType * (WExpr -> WExpr)) option =
        match stripTyEqns g ty with
        | TType_app(tcref, args, _) ->
            let view element name =
                Some(mkListTy g element, fun value -> this.Runtime(name, args, [ value ]))

            match fullName tcref with
            | "Microsoft.FSharp.Collections.FSharpMap`2"
            | "FSharp.Wasm.Core.MapModule.MapHandle`2" -> view (this.PairType args) "mapEntries"
            | "Microsoft.FSharp.Collections.FSharpSet`1"
            | "FSharp.Wasm.Core.SetModule.SetHandle`1" -> view args.Head "setItems"
            | _ -> None
        | _ -> None

    member private _.PairType(args: TType list) =
        TType_app(redirected["System.Collections.Generic.KeyValuePair`2"], args, g.knownWithoutNull)

    /// a class of .NET that the library implements: its module of methods and its type arguments
    member private _.DotNetClass(ty: TType) : (string * TType list) option =
        match stripTyEqns g ty with
        | TType_app(tcref, args, _) ->
            let name = fullName tcref

            libraryTypes
            |> List.tryPick (fun (dotnet, own, methods) ->
                if name = dotnet || name = "FSharp.Zero.Prelude." + own then Some(methods, args) else None)
        | _ -> None

    member private this.Mutable(ty: TType) : (string * TType list) option =
        this.DotNetClass ty
        |> Option.filter (fun (methods, args) -> not args.IsEmpty && methods <> "Deferreds" && methods <> "ThreadLocals" && methods <> "AsyncLocals")

    /// what `for … in` walks, and what a sequence of a collection yields
    member private this.Entries(ty: TType) : (TType * (WExpr -> WExpr)) option =
        match this.Mutable ty with
        | Some(methods, args) ->
            let element =
                if methods = "Dictionaries" then this.PairType args else args.Head

            Some(mkListTy g element, fun value -> this.Library(methods, "items", args, [ value ]))
        | None -> this.Collection ty

    /// `IEnumerable<'T>` and its element, if `ty` is a class of the program that implements it
    member private _.EnumeratedBy(ty: TType) : (TType * TType) option =
        match stripTyEqns g ty with
        // FSharp.Core's own classes are sequences too, and `Entries` knows how.  A class behind a signature file says
        // no more than its interfaces
        | TType_app(tcref, args, _) when
            tcref.IsLocalRef && not (tcref.IsRecordTycon || tcref.IsUnionTycon || tcref.IsFSharpInterfaceTycon)
            ->
            tcref.ImmediateInterfaceTypesOfFSharpTycon
            |> List.tryPick (fun implemented ->
                let implemented = instType (mkTyparInst tcref.Typars args) implemented

                match stripTyEqns g implemented with
                | TType_app(iface, [ element ], _) when fullName iface = "System.Collections.Generic.IEnumerable`1" ->
                    Some(implemented, element)
                | _ -> None)
        | _ -> None

    /// such an object as the library's sequence, which asks it for an enumerator each time it is run through
    member private this.OwnSequence(value: WExpr, actual: TType, (enumerable: TType, element: TType)) : WExpr =
        let enumerator =
            TType_app(redirected["System.Collections.Generic.IEnumerator`1"], [ element ], g.knownWithoutNull)

        // a method that takes unit has no argument in .NET, and one here
        let slot =
            this.ObjectSlot(layout.Key enumerable, "GetEnumerator", [ WType.I32 ], layout.WType enumerator)

        let start =
            this.Closure(actual, enumerator, [], fun _ source -> objects.Dispatch(slot, source, [ unitValue ], false))

        this.Library("Sequences", "ofOwn", [ actual; element ], [ start; value ])

    /// what a value of this type yields as a sequence, if it is one or can stand for one
    member private this.ElementOf(ty: TType) : TType option =
        if this.IsSequence ty then
            argsOfAppTy g (stripTyEqns g ty) |> List.tryHead
        elif isListTy g ty then
            Some(destListTy g ty)
        elif isArray1DTy g ty then
            Some(destArrayTy g ty)
        elif isStringTy g ty then
            Some g.char_ty
        else
            match this.Entries ty with
            | Some(items, _) -> Some(destListTy g items)
            | None -> this.EnumeratedBy ty |> Option.map snd

    /// whether a value of type `actual` must be rebuilt to serve as `formal`: somewhere in it a sequence is expected
    /// where there is a collection
    member private this.Rebuilds(actual: TType, formal: TType) : bool =
        if this.IsSequence formal then
            match this.ElementOf actual, this.ElementOf formal with
            | Some has, Some wants -> not (this.IsSequence actual) || this.Rebuilds(has, wants)
            | _ -> false
        elif isAnyTupleTy g actual && isAnyTupleTy g formal then
            List.exists2 (fun has wants -> this.Rebuilds(has, wants)) (snd (destAnyTupleTy g actual)) (snd (destAnyTupleTy g formal))
        else
            isFunTy g actual && isFunTy g formal && this.Rebuilds(rangeOfFunTy g actual, rangeOfFunTy g formal)

    /// F# passes a list, an array or a string where a sequence is expected, often without saying so in the tree: as
    /// the value itself, as the elements of a sequence, or as what a function returns
    member private this.Adapt(value: WExpr, actual: TType, formal: TType) : WExpr =
        let actual = if isByrefTy g actual then destByrefTy g actual else actual

        if not (this.IsSequence formal) then
            if isAnyTupleTy g actual && this.Rebuilds(actual, formal) then
                // `string array * int` where `seq<string> * int` is wanted: a new tuple of what each part becomes
                let has = snd (destAnyTupleTy g actual)
                let wants = snd (destAnyTupleTy g formal)

                ir.Bind(
                    value,
                    fun tuple ->
                        let parts =
                            List.zip has wants
                            |> List.mapi (fun i (has, wants) -> this.Adapt(WExpr.StructGet(tuple, i, layout.WType has), has, wants))

                        let index = layout.TupleType(wants |> List.map layout.WType)
                        WExpr.StructNew(index, parts, WType.Ref(index, true))
                )
            elif this.Rebuilds(actual, formal) then
                let domain, has = destFunTy g actual
                let wants = rangeOfFunTy g formal
                let signature = layout.Signature(layout.WType domain, layout.WType has)

                ir.Bind(
                    value,
                    fun inner ->
                        let after (captured: WExpr list) (argument: WExpr) =
                            let returned =
                                WExpr.ClosureApply(
                                    captured.Head,
                                    [ argument ],
                                    signature.FuncType,
                                    signature.Base,
                                    0,
                                    signature.Result
                                )

                            this.Adapt(returned, has, wants)

                        this.Closure(domain, wants, [ inner ], after)
                )
            // a call through a constraint (`#IShow`) passes the value itself
            elif (layout.Shape formal).IsObject && not (layout.Shape actual).IsObject then
                this.Box(actual, value)
            else
                value
        else
            let sequence = this.AsSequence(value, actual)

            match this.ElementOf actual, this.ElementOf formal with
            | Some has, Some wants when this.Rebuilds(has, wants) ->
                let convert = this.Closure(has, wants, [], fun _ item -> this.Adapt(item, has, wants))
                this.Library("SeqModule", "map", [ has; wants ], [ convert; sequence ])
            | _ -> sequence

    /// a collection as the library's sequence, with the elements it has
    member private this.AsSequence(value: WExpr, actual: TType) : WExpr =
        if this.IsSequence actual then
            value
        elif (this.EnumeratedBy actual).IsSome then
            this.OwnSequence(value, actual, (this.EnumeratedBy actual).Value)
        else
            let value, actual =
                match this.Entries actual with
                | Some(items, convert) -> convert value, items
                | None -> value, actual

            if isListTy g actual then
                this.Runtime("ofList", [ destListTy g actual ], [ value ])
            elif isArray1DTy g actual then
                this.Runtime("ofArray", [ destArrayTy g actual ], [ value ])
            elif isStringTy g actual then
                this.Runtime("ofString", [ value ])
            else
                // a sequence under another name, as `Keys` of a dictionary
                value

    // ── FSharp.Core ──────────────────────────────────────────────────────────

    /// What the back end itself knows of FSharp.Core, as a callee so that it can also be passed around
    member private this.Intrinsic
        (env: Env, container: string, name: string, vref: ValRef, typeArguments: TType list, arguments: Expr list, m: range)
        : WExpr =
        let ty = this.ValType(vref, typeArguments)

        let infos =
            let (ValReprInfo(_, args, _)) = arityOfVal vref.Deref
            args

        let rec peel (infos: ArgReprInfo list list) (ty: TType) =
            match infos with
            | info :: rest when isFunTy g ty ->
                let domain, range = destFunTy g ty

                let group =
                    if info.Length > 1 && isRefTupleTy g domain then
                        destRefTupleTy g domain
                    else
                        [ domain ]

                let groups, result = peel rest range
                group :: groups, result
            | _ -> [], ty

        let groups, result = peel infos ty
        let parameters = List.concat groups

        let callee =
            {
                Prefix = []
                Groups = groups
                Result = result
                Invoke = fun _ values -> this.Primitive(env, container, name, typeArguments, parameters, result, values, m)
            }

        this.Apply(env, callee, arguments)

    member private this.Primitive
        (env: Env, container: string, name: string, typeArguments: TType list, types: TType list, result: TType, values: WExpr list, m: range)
        : WExpr =
        let shape i = layout.Shape types[i]
        let resultShape () = layout.Shape result
        let resultType () = layout.WType result

        let exceptionWith kind message = ops.Raise(kind, message)

        match container, name, values with
        | "Wasm", "store8", [ address; value ] -> effect (WExpr.MemStore(WMemKind.Byte, 0, address, value))
        | "Wasm", "store32", [ address; value ] -> effect (WExpr.MemStore(WMemKind.I32, 0, address, value))
        | "Wasm", "load32", [ address ] -> WExpr.MemLoad(WMemKind.I32, 0, address)
        | "Wasm", "load8", [ address ] -> WExpr.MemLoad(WMemKind.Byte, 0, address)
        // a mark for the debugger in code that may become a state machine
        | "StateMachineHelpers", "__debugPoint", _ -> WExpr.Nop
        | "Wasm", "memorySize", _ -> WExpr.MemorySize
        | "Wasm", "memoryGrow", [ pages ] -> WExpr.MemoryGrow pages
        | "Operators", "stdin", _ -> this.Library("Consoles", "get_In_", [], [ unitValue ])
        | "Operators", "stdout", _ -> this.Library("Consoles", "get_Out_", [], [ unitValue ])
        | "Operators", "stderr", _ -> this.Library("Consoles", "get_Error_", [], [ unitValue ])
        | "Wasm", "procExit", _ -> effect (WExpr.Call("proc_exit", values, WType.Void))
        | "Wasm", call, _ when hostCalls.ContainsKey call ->
            calledHost.Add call |> ignore
            WExpr.Call(fst hostCalls[call], values, WType.I32)
        // the IR has no `unreachable`: a cast of null to a non-null type traps the same way
        | "Wasm", "abort", _ ->
            let never = layout.ExceptionType
            effect (WExpr.Cast(defaultOf (WType.Ref(never, true)), WType.Ref(never, false)))
        | "Wasm", ("asString" | "asChars"), [ value ] -> value
        | "Wasm", "identityHash", [ value ] -> ir.Bind(value, fun value -> this.IdentityHash(m, types[0], value))
        | "Wasm", "copyChars", _ ->
            ir.BindAll(
                values,
                fun values ->
                    match values with
                    | [ source; sourceIndex; target; targetIndex; count ] ->
                        effect (WExpr.ArrayCopy(target, targetIndex, source, sourceIndex, count))
                    | _ -> unsupported m "copyChars"
            )
        | "Wasm", "float64Bits", [ value ] -> WExpr.Unary(WUnaryOp.ReinterpretF64ToI64, value, WType.I64)
        | "Wasm", "float64OfBits", [ value ] -> WExpr.Unary(WUnaryOp.ReinterpretI64ToF64, value, WType.F64)
        | "Wasm", "nearest", [ value ] -> WExpr.Unary(WUnaryOp.Nearest, value, WType.F64)
        | "Wasm", "zero", _ ->
            match this.OwnMember(result, "get_Zero") with
            | Some(fn, typeArguments) -> (this.CalleeOf(this.EmptyEnv, fn, typeArguments)).Invoke false []
            | None -> this.ZeroOf result
        | "Wasm", "setTail", [ cell; tail ] ->
            let union = layout.Union(g.list_tcr_canon, typeArguments)
            let index, _ = union.Cases[g.cons_ucref.Index]
            growsOnly.Add index |> ignore
            effect (WExpr.StructSet(WExpr.Cast(cell, WType.Ref(index, true)), 2, tail))
        | "Wasm", "successor", [ value ] ->
            let one =
                match resultShape () with
                | Shape.Int64 _ -> i64 1L
                | _ -> i32 1

            ops.Arithmetic(m, "op_Addition", resultShape (), value, one)
        | "Wasm", "divideByInt", [ value; count ] ->
            ops.Arithmetic(m, "op_Division", shape 0, value, ops.Convert(m, shape 0, Shape.Int32(32, true), count))
        | "Wasm", "exceptionKind", [ exn ] -> WExpr.StructGet(exn, 0, WType.I32)
        | "Wasm", "keyNotFound", [ message ] -> ops.Raise(Kind.KeyNotFound, message)

        // operators a type defines itself
        | _, _, _ when name.StartsWith "op_" && (this.OwnMember(types.Head, name)).IsSome ->
            let fn, typeArguments = (this.OwnMember(types.Head, name)).Value
            let callee = this.CalleeOf(this.EmptyEnv, fn, typeArguments)

            // the parameters of a static member come as one tupled group or curried
            callee.Invoke false values

        | "Checked", ("op_Addition" | "op_Subtraction" | "op_Multiply"), [ a; b ] when (shape 0).IsIntegral ->
            this.CheckedArithmetic(m, name, shape 0, a, b)
        | "Checked", "op_UnaryNegation", [ a ] when (shape 0).IsIntegral ->
            let zero = ops.Convert(m, shape 0, Shape.Int32(32, true), i32 0)
            this.CheckedArithmetic(m, "op_Subtraction", shape 0, zero, a)
        | "Checked", _, [ a ] when (resultShape ()).IsIntegral && not (shape 0).IsString ->
            this.CheckedConvert(m, resultShape (), shape 0, a)

        // operators of FSharp.Core's types that the library stands for: `+` and `-` of sets
        | _, ("op_Addition" | "op_Subtraction"), [ _; _ ] when (this.Collection types.Head).IsSome ->
            match stripTyEqns g types.Head with
            | TType_app(_, args, _) -> this.Runtime(name, args, values)
            | _ -> unsupported m "%s of this type" name

        | _,
          ("op_Addition" | "op_Subtraction" | "op_Multiply" | "op_Division" | "op_Modulus" | "op_BitwiseAnd" | "op_BitwiseOr" | "op_ExclusiveOr"),
          [ a; b ] -> ops.Arithmetic(m, name, shape 0, a, b)
        | _, ("op_LeftShift" | "op_RightShift"), [ a; b ] -> ops.Shift(m, (name = "op_LeftShift"), shape 0, a, b)
        | _, "op_LogicalNot", [ a ] ->
            match shape 0 with
            | Shape.Int32(bits, signed) -> normalize bits signed (binary WBinaryOp.Xor WType.I32 a (i32 -1))
            | Shape.Int64 _ -> binary WBinaryOp.Xor WType.I64 a (i64 -1L)
            | _ -> unsupported m "~~~ of this type"
        | _, "op_UnaryNegation", [ a ] -> ops.Negate(m, shape 0, a)
        | _, ("op_UnaryPlus" | "op_Identity"), [ a ] -> a
        | _, "not", [ a ] -> isZero a
        | _, "op_Append", [ a; b ] -> this.Library("ListModule", "append", [ destListTy g types[0] ], [ a; b ])
        | _, "op_Equality", [ a; b ] -> ops.Equal(m, types[0], a, b)
        | _, "op_Inequality", [ a; b ] -> isZero (ops.Equal(m, types[0], a, b))
        | _, ("op_LessThan" | "op_GreaterThan" | "op_LessThanOrEqual" | "op_GreaterThanOrEqual"), [ a; b ] ->
            ops.Relation(m, name, types[0], a, b)
        | _, "compare", [ a; b ] -> ops.Order(m, types[0], a, b)
        | _, ("min" | "max"), [ a; b ] ->
            ir.BindAll(
                values,
                fun values ->
                    let a, b = values[0], values[1]
                    let less = ops.Relation(m, "op_LessThan", types[0], a, b)
                    let x, y = if name = "min" then a, b else b, a
                    WExpr.If(less, x, y, resultType ())
            )
        | _, "abs", [ a ] ->
            match shape 0 with
            | Shape.Float32
            | Shape.Float64 -> WExpr.Unary(WUnaryOp.Abs, a, resultType ())
            | Shape.Int32 _ ->
                ir.Bind(a, fun a -> WExpr.If(compare WCompareOp.LtS a (i32 0), ops.Negate(m, shape 0, a), a, WType.I32))
            | Shape.Int64 _ ->
                ir.Bind(a, fun a -> WExpr.If(compare WCompareOp.LtS a (i64 0L), ops.Negate(m, shape 0, a), a, WType.I64))
            | _ -> unsupported m "abs of this type"
        // the elementary functions of the library, computed in double precision
        | _, ("sin" | "cos" | "tan" | "asin" | "acos" | "atan" | "sinh" | "cosh" | "tanh" | "exp" | "log" | "log10"), [ a ] ->
            this.Elementary(m, name.Substring(0, 1).ToUpperInvariant() + name.Substring 1, [ types[0], a ], result)
        | _, "atan2", [ y; x ] -> this.Elementary(m, "Atan2", [ types[0], y; types[1], x ], result)
        | _, "op_Exponentiation", [ a; b ] -> this.Elementary(m, "Pow", [ types[0], a; types[1], b ], result)
        | _, "sign", [ a ] -> this.Sign(m, types[0], a)
        | _, ("sqrt" | "floor" | "ceil" | "truncate" | "round"), [ a ] ->
            match shape 0 with
            | Shape.Float32
            | Shape.Float64 ->
                let op =
                    match name with
                    | "sqrt" -> WUnaryOp.Sqrt
                    | "floor" -> WUnaryOp.Floor
                    | "ceil" -> WUnaryOp.Ceil
                    | "truncate" -> WUnaryOp.Trunc
                    | _ -> WUnaryOp.Nearest

                WExpr.Unary(op, a, resultType ())
            | _ -> unsupported m "%s of this type" name
        | _,
          ("int" | "int32" | "int64" | "uint32" | "uint64" | "byte" | "sbyte" | "int16" | "uint16" | "char" | "float" | "double" | "float32" | "single" | "nativeint" | "unativeint" | "uint8" | "int8" | "uint"),
          [ a ] ->
            match shape 0, resultShape () with
            | Shape.String, Shape.Int32(32, true) -> this.Runtime("parseInt32", [ a ])
            | Shape.String, Shape.Int64 true -> this.Runtime("parseInt64", [ a ])
            | Shape.String, (Shape.Float64 | Shape.Float32 as target) ->
                ops.Convert(m, target, Shape.Float64, this.Runtime("parseFloat", [ a ]))
            | source, target -> ops.Convert(m, target, source, a)
        | _, "string", [ a ] -> printer.Text(m, types[0], a)
        | "IntrinsicFunctions", ("TypeTestGeneric" | "TypeTestFast"), [ a ] -> this.TypeTest(a, typeArguments.Head, m)
        | _, ("UnboxGeneric" | "UnboxFast" | "unbox"), [ a ] when (layout.Shape typeArguments.Head).IsObject ->
            let target = typeArguments.Head
            let wanted = layout.WType target

            ir.Bind(
                a,
                fun a ->
                    let cast = if exprWType a = wanted then a else WExpr.Cast(a, wanted)
                    let message = ir.Literal "Specified cast is not valid."

                    WExpr.If(this.TypeTest(a, target, m), cast, ops.Raise(Kind.InvalidCast, message), wanted)
            )
        | _, ("UnboxGeneric" | "UnboxFast" | "unbox"), [ a ] when exprWType a = resultType () -> a
        | _, "ignore", [ a ] -> effect a
        | _, "id", [ a ] -> a
        | _, "fst", [ a ] -> WExpr.StructGet(a, 0, resultType ())
        | _, "snd", [ a ] -> WExpr.StructGet(a, 1, resultType ())
        | _, "box", [ a ] -> this.Box(types[0], a)
        | _, "hash", [ a ] -> ops.Hash(m, types[0], a)
        | _, ("UnboxGeneric" | "UnboxFast" | "unbox"), [ a ] when
            this.IsReferenceToObject a && not (layout.Shape typeArguments.Head).IsObject && not (this.IsOpaque typeArguments.Head)
            ->
            this.Unbox(typeArguments.Head, a)
        | _, "isNull", [ a ] -> WExpr.RefIsNull a
        | _, "op_Dereference", [ cell ] -> WExpr.StructGet(cell, 0, resultType ())
        | _, "op_ColonEquals", [ cell; value ] -> effect (WExpr.StructSet(cell, 0, value))
        // an enum is its number, and a measure is nothing at run time
        | _, ("enum" | "EnumOfValue" | "EnumToValue"), [ value ] -> value
        | "LanguagePrimitives", _, [ value ] when name.EndsWith("WithMeasure", StringComparison.Ordinal) -> value
        // the bytes of a primitive; a reference has the size of a pointer
        | _, "sizeof", _ ->
            let ty = typeArguments.Head

            match layout.Shape ty with
            | Shape.Int32(bits, _) -> i32 (max 1 (bits / 8))
            | Shape.Int64 _
            | Shape.Float64 -> i32 8
            | Shape.Float32 -> i32 4
            | _ when not (isStructTy g ty) -> i32 4
            | _ -> unsupported m "the size of a struct"
        | _, "ref", [ value ] -> WExpr.StructNew(layout.RecordType(this.RefCell(result, m)), [ value ], resultType ())
        | _, ("incr" | "decr"), [ cell ] ->
            ir.Bind(
                cell,
                fun cell ->
                    let step = if name = "incr" then 1 else -1
                    effect (WExpr.StructSet(cell, 0, add (WExpr.StructGet(cell, 0, WType.I32)) (i32 step)))
            )
        | _, "failwith", [ message ] -> exceptionWith Kind.Failure message
        | _, "invalidOp", [ message ] -> exceptionWith Kind.InvalidOperation message
        | _, "invalidArg", [ parameter; message ] ->
            exceptionWith Kind.Argument (this.AboutParameter(message, parameter))
        | _, "nullArg", [ parameter ] ->
            exceptionWith Kind.ArgumentNull (this.AboutParameter(ir.Literal "Value cannot be null.", parameter))
        | _, "raise", [ exn ] -> WExpr.Throw exn
        | _, "reraise", _ ->
            match env.Caught with
            | Some exn -> WExpr.Throw exn
            | None -> unsupported m "reraise outside a handler"
        | _, "defaultof", _ -> this.ZeroOf result
        | _, "infinity", _ -> WExpr.Const(WConst.F64 System.Double.PositiveInfinity)
        | _, "nan", _ -> WExpr.Const(WConst.F64 System.Double.NaN)
        | _, "infinityf", _ -> WExpr.Const(WConst.F32 System.Single.PositiveInfinity)
        | _, "nanf", _ -> WExpr.Const(WConst.F32 System.Single.NaN)
        | "IntrinsicFunctions", ("GetString" | "GetArray"), [ array; index ] ->
            WExpr.ArrayGet(array, this.Position(index, m), resultType ())
        | "IntrinsicFunctions", "SetArray", [ array; index; value ] ->
            effect (WExpr.ArraySet(array, this.Position(index, m), value))
        | "ArrayModule", "zeroCreate", [ count ] ->
            let element = destArrayTy g result
            let ty = layout.ArrayType element
            WExpr.ArrayNew(ty, count, this.ZeroOf element, WType.Ref(ty, true))
        | "ArrayModule", "length", [ array ] -> WExpr.ArrayLen array
        | "ArrayModule", "get", [ array; index ] -> WExpr.ArrayGet(array, this.Position(index, m), resultType ())
        | "ArrayModule", "set", [ array; index; value ] -> effect (WExpr.ArraySet(array, this.Position(index, m), value))
        | _ -> unsupported m "FSharp.Core's %s.%s" container name

    member private _.RefCell(ty: TType, m: range) =
        match layout.Shape ty with
        | Shape.Record(tcref, args) -> tcref, args
        | _ -> unsupported m "a reference cell of this type"

    /// whether the value (an exception) is of the type
    member private this.TypeTest(value: WExpr, target: TType, m: range) : WExpr =
        match layout.Shape target, stripTyEqns g target with
        // several types of .NET that one type of the library stands for cannot be told apart
        | _, TType_app(tcref, _, _) when indistinct.Contains(fullName tcref) ->
            unsupported m "a type test for %s" (fullName tcref)
        // a value in an `obj` is known by the box it is in
        | shape, _ when this.IsReferenceToObject value && not shape.IsObject && not (this.IsOpaque target) ->
            this.BoxType target |> ignore
            objects.Is(layout.Key target, value)
        | Shape.Exception, TType_app(tcref, _, _) when tcref.IsFSharpException ->
            equalsI32 (WExpr.StructGet(value, 0, WType.I32)) (i32 (layout.ExceptionKind tcref))
        | Shape.Exception, TType_app(tcref, _, _) ->
            match Kind.ofType (fullName tcref) with
            | None -> isZero (WExpr.RefIsNull value)
            | Some kinds ->
                ir.Bind(
                    value,
                    fun value ->
                        let kind = WExpr.StructGet(value, 0, WType.I32)
                        (i32 0, kinds) ||> List.fold (fun any k -> orElse (equalsI32 kind (i32 k)) any)
                )
        | Shape.Object _, _ -> objects.Is(layout.Key target, value)
        | _ -> unsupported m "a type test of this kind"

    // ── printf ───────────────────────────────────────────────────────────────

    member private this.Print(env: Env, name: string, arguments: Expr list, m: range) : WExpr =
        // ahead of the format: where the line goes
        let ahead =
            match name with
            | "kfprintf"
            | "kbprintf" -> 2
            | "ksprintf"
            | "kprintf"
            | "bprintf"
            | "fprintf"
            | "fprintfn" -> 1
            | _ -> 0

        if arguments.Length <= ahead then
            unsupported m "a printer without a format"

        let targets, arguments = List.splitAt ahead arguments
        let format, arguments = arguments.Head, arguments.Tail
        let targetTypes = targets |> List.map (fun e -> this.TypeOf(env, e))

        let consume (targets: WExpr list) (line: WExpr) : WExpr =
            let write (descriptor: int) (verb: string) = this.Runtime(verb, [ i32 descriptor; line ])

            let append (writer: WExpr) (line: WExpr) =
                this.Library("TextWriters", "append", [], [ writer; line ])

            let add (builder: WExpr) =
                this.Library("StringBuilders", "Append_s", [], [ builder; line ])

            let proceed (value: WExpr) =
                this.Invoked(targets.Head, targetTypes.Head, value)

            match name, targets with
            | "sprintf", _ -> line
            | "failwithf", _ -> ops.Raise(Kind.Failure, line)
            | "printfn", _ -> write 1 "writeLine"
            | "printf", _ -> write 1 "write"
            | "eprintfn", _ -> write 2 "writeLine"
            | "eprintf", _ -> write 2 "write"
            | "bprintf", [ builder ] -> andThen [ add builder ] unitValue
            | "fprintf", [ writer ] -> append writer line
            | "fprintfn", [ writer ] -> append writer (this.Joined [ line; ir.Literal "\n" ])
            | "kfprintf", [ _; writer ] -> andThen [ append writer line ] (proceed unitValue)
            | "kbprintf", [ _; builder ] -> andThen [ add builder ] (proceed unitValue)
            | _ -> proceed line

        ir.BindAll(
            [ for e in targets -> this.Expr(notTail env, e) ],
            fun kept ->
                let rec literal (e: Expr) =
                    match strip e with
                    | Expr.Op(TOp.Coerce, _, [ inner ], _) -> literal inner
                    | NewFormat parts
                    | Expr.Op(TOp.ILCall _, _, parts, _) -> this.FormatParts parts
                    | _ -> None

                match literal format with
                | Some(text, values) -> this.Printer(env, text, values, kept, [], this.TypeOf(env, format), consume, arguments, m)
                // a format kept as a value: its printer is given what takes the line
                | None ->
                    let printer, result = formatTypes g (this.TypeOf(env, format))
                    let consumer = mkFunTy g g.string_ty result

                    ir.Bind(
                        this.Expr(notTail env, format),
                        fun value ->
                            let make = mkFunTy g consumer printer
                            let takes = this.Closure(g.string_ty, result, kept, consume)
                            let made = this.Invoked(WExpr.StructGet(value, 1, layout.WType make), make, takes)
                            this.ApplyClosure(env, made, printer, arguments)
                    )
        )

    /// one call of a function value with an argument already computed
    member private _.Invoked(closure: WExpr, ty: TType, argument: WExpr) : WExpr =
        let domain, range = destFunTy g ty
        let signature = layout.Signature(layout.WType domain, layout.WType range)
        WExpr.ClosureApply(closure, [ argument ], signature.FuncType, signature.Base, 0, signature.Result)

    /// the text of a literal format, and the values an interpolated string carries for its holes
    member private this.FormatParts(parts: Expr list) : (string * Expr list) option =
        match parts with
        | [ Expr.Op(TOp.Tuple _, _, Expr.Const(Const.String text, _, _) :: rest, _) ]
        | Expr.Const(Const.String text, _, _) :: rest ->
            match List.map stripDebugPoints rest with
            | Expr.Op(TOp.Array, _, values, _) :: _ -> Some(text, List.map this.Unboxed values)
            | _ -> Some(text, [])
        | _ -> None

    /// The printer of a format: it takes `leading` values, then one for each hole, and hands the text to `consume`
    /// with what is `kept` and the leading values.  `format` is the format's type
    member private this.Printer
        (
            env: Env,
            text: string,
            interpolated: Expr list,
            kept: WExpr list,
            leading: TType list,
            format: TType,
            consume: WExpr list -> WExpr -> WExpr,
            arguments: Expr list,
            m: range
        ) : WExpr =
        let segments =
            match Format.parse text with
            | Some segments -> segments
            | None -> unsupported m "the format \"%s\"" text

        let printer = fst (formatTypes g format)
        let given = interpolated |> List.map (fun e -> this.TypeOf(env, e))

        ir.BindAll(
            [ for e in interpolated -> this.Expr(notTail env, e) ],
            fun values ->
                let holes, result =
                    if interpolated.IsEmpty then
                        Format.taken segments |> List.mapFold (fun ty _ -> destFunTy g ty) printer
                    else
                        [], printer

                let callee =
                    {
                        Prefix = kept @ values
                        Groups = [ for ty in leading @ holes -> [ ty ] ]
                        Result = result
                        Invoke =
                            fun _ all ->
                                let kept, rest = List.splitAt kept.Length all
                                let values, rest = List.splitAt given.Length rest
                                let led, taken = List.splitAt leading.Length rest
                                let values = List.zip (given @ holes) (values @ taken)
                                consume (kept @ led) (this.Rendered(segments, values, m))
                    }

                this.Apply(env, callee, arguments)
        )

    /// A format that is not written where it is used: its text, and the printer it makes of what takes the line
    member private this.FormatValue(env: Env, types: TType list, arguments: Expr list, m: range) : WExpr =
        match this.FormatParts arguments with
        | None -> unsupported m "a format that is not a literal"
        | Some(text, values) ->
            let format = TType_app(g.format_tcr, types, g.knownWithoutNull)
            let printer, result = formatTypes g format
            let consumer = mkFunTy g g.string_ty result

            let make =
                this.Printer(
                    env,
                    text,
                    values,
                    [],
                    [ consumer ],
                    format,
                    (fun led line -> this.Invoked(led.Head, consumer, line)),
                    [],
                    m
                )

            ir.BindAll(
                [ ir.Literal text; make ],
                fun parts ->
                    let ty = layout.TupleType(parts |> List.map exprWType)
                    WExpr.StructNew(ty, parts, WType.Ref(ty, true))
            )

    /// the bytes of a number, as `BitConverter.GetBytes` gives them on the little-endian machines .NET runs on
    member private this.BytesOf(m: range, ty: TType, value: WExpr) : WExpr =
        let shape = layout.Shape ty

        let width, bits =
            match shape with
            | Shape.Int32(bits, _) -> max 1 (bits / 8), ops.Convert(m, Shape.Int64 false, shape, value)
            | Shape.Int64 _ -> 8, value
            | Shape.Float32 ->
                let raw = WExpr.Unary(WUnaryOp.ReinterpretF32ToI32, value, WType.I32)
                4, ops.Convert(m, Shape.Int64 false, Shape.Int32(32, false), raw)
            | Shape.Float64 -> 8, WExpr.Unary(WUnaryOp.ReinterpretF64ToI64, value, WType.I64)
            | _ -> unsupported m "the bytes of this type"

        this.Runtime("bytesOf", [ bits; i32 width ])

    /// and back: the number of the type `ty` that starts at `at`
    member private this.OfBytes(m: range, ty: TType, bytes: WExpr, at: WExpr) : WExpr =
        let shape = layout.Shape ty
        let number width = this.Runtime("numberAt", [ bytes; at; i32 width ])
        let narrow target value = ops.Convert(m, target, Shape.Int64 false, value)

        match shape with
        | Shape.Int32(bits, _) -> narrow shape (number (max 1 (bits / 8)))
        | Shape.Int64 _ -> number 8
        | Shape.Float32 ->
            WExpr.Unary(WUnaryOp.ReinterpretI32ToF32, narrow (Shape.Int32(32, true)) (number 4), WType.F32)
        | Shape.Float64 -> WExpr.Unary(WUnaryOp.ReinterpretI64ToF64, number 8, WType.F64)
        | _ -> unsupported m "a value of this type from bytes"

    /// `System.Convert.ToXxx`, by the type of the argument: a number is converted as the checked operators do it, but a
    /// fraction rounds to the even neighbour; a text is parsed, in `radix` if given, and null is 0
    member private this.Converted(m: range, sourceTy: TType, targetTy: TType, value: WExpr, radix: WExpr option) : WExpr =
        let source, target = layout.Shape sourceTy, layout.Shape targetTy

        match source, target with
        | Shape.String, (Shape.Float32 | Shape.Float64) ->
            ops.Convert(m, target, Shape.Float64, this.Runtime("convertedFloat", [ value ]))
        | Shape.String, (Shape.Int32 _ | Shape.Int64 _) ->
            let bits, signed =
                match target with
                | Shape.Int32(bits, signed) when bits > 1 -> bits, signed
                | Shape.Int64 signed -> 64, signed
                | _ -> unsupported m "this conversion"

            let arguments = [ i32 (if signed then 0 else 1); i32 bits ]

            let parsed =
                match radix with
                | Some radix -> this.Runtime("ofBase", value :: radix :: arguments)
                | None -> this.Runtime("converted", value :: arguments)

            ops.Convert(m, target, Shape.Int64 signed, parsed)
        | Shape.Int32 _, Shape.Int32(1, _) -> compare WCompareOp.Ne value (i32 0)
        | Shape.Int64 _, Shape.Int32(1, _) -> compare WCompareOp.Ne value (i64 0L)
        | _, Shape.Int32(1, _) -> unsupported m "this conversion"
        | (Shape.Int32 _ | Shape.Int64 _ | Shape.Float32 | Shape.Float64), (Shape.Float32 | Shape.Float64) ->
            ops.Convert(m, target, source, value)
        | (Shape.Float32 | Shape.Float64), _ when not (typeEquiv g targetTy g.char_ty) ->
            let rounded = WExpr.Unary(WUnaryOp.Nearest, ops.Convert(m, Shape.Float64, source, value), WType.F64)
            this.CheckedConvert(m, target, Shape.Float64, rounded)
        | (Shape.Int32 _ | Shape.Int64 _), _ -> this.CheckedConvert(m, target, source, value)
        | _ -> unsupported m "this conversion"

    /// `open Checked`: what does not fit the type raises, as under .NET
    member private this.CheckedArithmetic(m: range, operator: string, shape: Shape, a: WExpr, b: WExpr) : WExpr =
        let signed, bits =
            match shape with
            | Shape.Int32(bits, signed) -> signed, bits
            | Shape.Int64 signed -> signed, 64
            | _ -> unsupported m "checked arithmetic on this type"

        let verb =
            match operator with
            | "op_Addition" -> "Add"
            | "op_Subtraction" -> "Subtract"
            | _ -> "Multiply"

        if bits = 64 then
            let name = if signed then $"checked{verb}" else $"checked{verb}Unsigned"
            this.Runtime(name, [ a; b ])
        else
            // exact in 64 bits, then held against the bounds of the type
            let wide = Shape.Int64 true
            let widen e = ops.Convert(m, wide, shape, e)
            let exact = ops.Arithmetic(m, operator, wide, widen a, widen b)
            this.CheckedConvert(m, shape, (if signed then wide else Shape.Int64 false), exact)

    member private this.CheckedConvert(m: range, target: Shape, source: Shape, value: WExpr) : WExpr =
        let signed, bits =
            match target with
            | Shape.Int32(bits, signed) -> signed, bits
            | Shape.Int64 signed -> signed, 64
            | _ -> unsupported m "a checked conversion to this type"

        let low = if signed then System.Int64.MinValue >>> 0 else 0L
        let low = if signed && bits < 64 then -(1L <<< (bits - 1)) else low
        let high = System.UInt64.MaxValue >>> (64 - bits + (if signed then 1 else 0))

        let narrow (from: Shape) (checkedValue: WExpr) =
            ops.Convert(m, target, from, checkedValue)

        match source with
        | Shape.Int32(_, true)
        | Shape.Int64 true ->
            let wide = ops.Convert(m, Shape.Int64 true, source, value)
            let high = if not signed && bits = 64 then System.Int64.MaxValue else int64 high
            narrow (Shape.Int64 true) (this.Runtime("checkedRange", [ wide; i64 low; i64 high ]))
        | Shape.Int32(_, false)
        | Shape.Int64 false ->
            let wide = ops.Convert(m, Shape.Int64 false, source, value)
            narrow (Shape.Int64 false) (this.Runtime("checkedMax", [ wide; i64 (int64 high) ]))
        | Shape.Float32
        | Shape.Float64 ->
            let wide = ops.Convert(m, Shape.Float64, source, value)

            // the next numbers beyond the bounds that a double can hold
            let above =
                if signed && bits = 64 then -9223372036854777856.0
                else float low - 1.0

            let below = if bits = 64 then (if signed then 9223372036854775808.0 else 18446744073709551616.0) else float high + 1.0
            let number = WExpr.Const << WConst.F64
            narrow Shape.Float64 (this.Runtime("checkedFloat", [ wide; number above; number below ]))
        | _ -> unsupported m "a checked conversion from this type"

    /// reads the format, takes a value for each hole, and hands the text to `consume`
    member private this.Formatted
        (env: Env, consume: WExpr -> WExpr, printer: TType, arguments: Expr list, m: range)
        : WExpr =
        // the `PrintfFormat` constructor takes the text, and for an interpolated string the values of its holes
        let rec formatOf (e: Expr) =
            let taken (parts: Expr list) =
                match parts with
                | [ Expr.Op(TOp.Tuple _, _, Expr.Const(Const.String text, _, _) :: rest, _) ]
                | Expr.Const(Const.String text, _, _) :: rest -> text, rest
                | _ -> unsupported m "a format that is not a literal"

            match strip e with
            | Expr.Op(TOp.Coerce, _, [ inner ], _) -> formatOf inner
            | Expr.App(_, _, _, parts, _)
            | Expr.Op(TOp.ILCall _, _, parts, _) -> taken parts
            | _ -> unsupported m "a format that is not a literal"

        match arguments with
        | format :: arguments ->
            let text, extra = formatOf format

            let segments =
                match Format.parse text with
                | Some segments -> segments
                | None -> unsupported m "the format \"%s\"" text

            // an interpolated string carries the values of its holes with it
            let interpolated =
                match extra with
                | first :: _ ->
                    match strip first with
                    | Expr.Op(TOp.Array, _, items, _) -> items |> List.map (this.Unboxed)
                    | _ -> []
                | [] -> []

            let render (values: (TType * WExpr) list) =
                consume (this.Rendered(segments, values, m))

            if not interpolated.IsEmpty then
                // the values in order, then the text
                let env = notTail env
                let types = interpolated |> List.map (fun e -> this.TypeOf(env, e))

                ir.BindAll(
                    interpolated |> List.map (fun e -> this.Expr(env, e)),
                    fun values -> render (List.zip types values)
                )
            else
                let types, result =
                    Format.taken segments
                    |> List.mapFold
                        (fun ty _ ->
                            let domain, range = destFunTy g ty
                            domain, range)
                        printer

                let callee =
                    {
                        Prefix = []
                        Groups = [ for ty in types -> [ ty ] ]
                        Result = result
                        Invoke = fun _ values -> render (List.zip types values)
                    }

                this.Apply(env, callee, arguments)
        | _ -> unsupported m "a printer without a format"

    /// the text a function of `%a` makes of a value: what it returns where it is given nothing to write to, else
    /// what it writes into a writer or a builder of its own
    member private this.Appended(ty: TType, writes: WExpr, value: WExpr) : WExpr =
        let state, rest = destFunTy g ty
        let call (given: WExpr) = this.Invoked(this.Invoked(writes, ty, given), rest, value)

        let into (methods: string) =
            ir.Bind(
                this.Library(methods, "New_", [], [ unitValue ]),
                fun target -> andThen [ call target ] (this.Library(methods, "ToString_", [], [ target ]))
            )

        if isUnitTy g state then call unitValue
        elif isAppTy g state && fullName (tcrefOfAppTy g state) = "System.Text.StringBuilder" then into "StringBuilders"
        else into "StringWriters"

    member private this.Joined(parts: WExpr list) : WExpr =
        match parts with
        | [] -> ir.Literal ""
        | [ part ] -> part
        | _ ->
            let strings = layout.ArrayTypeOf stringType
            this.Runtime("concatAll", [ WExpr.ArrayNewFixed(strings, parts, WType.Ref(strings, true)) ])

    /// the text of a format: its own pieces, and a value for each of its holes, in the order of the holes
    member private this.Rendered(segments: Format.Segment list, values: (TType * WExpr) list, m: range) : WExpr =
        let rec each (segments: Format.Segment list) (values: (TType * WExpr) list) =
            match segments, values with
            | [], _ -> []
            | Format.Text t :: rest, _ -> ir.Literal t :: each rest values
            | Format.Hole hole :: rest, (ty, writes) :: (_, value) :: values when hole.Kind = 'a' ->
                this.Appended(ty, writes, value) :: each rest values
            | Format.Hole hole :: rest, (ty, value) :: values -> this.Hole(hole, ty, value, m) :: each rest values
            | _ -> unsupported m "a format with fewer values than holes"

        this.Joined(each segments values)

    /// What `String.Format`, `Console.Write` and a writer's `Write` make of their arguments, handed to `consume`: a
    /// value's own text, or a composite format filled in.  The format has to be a literal
    member private this.Written
        (env: Env, parameters: ILType list, arguments: Expr list, consume: WExpr -> WExpr, m: range)
        : WExpr =
        let env = notTail env

        let isString (ty: ILType) =
            match ty with
            | ILType.Boxed spec -> spec.TypeRef.FullName = "System.String"
            | _ -> false

        let plain: Format.Hole =
            { Flags = 0; Width = 0; Precision = None; Kind = 'P'; Net = "" }

        match arguments with
        | [] -> consume (ir.Literal "")
        | [ value ] ->
            let value = this.Unboxed value
            let ty = this.TypeOf(env, value)
            let compiled = this.Expr(env, value)

            if isArray1DTy g ty && typeEquiv g (destArrayTy g ty) g.char_ty then
                ir.Bind(
                    compiled,
                    fun chars -> consume (this.Runtime("ofChars", [ chars; i32 0; WExpr.ArrayLen chars ]))
                )
            else
                consume (this.Hole(plain, ty, compiled, m))
        | format :: values when isString parameters.Head ->
            let text =
                match literalString format with
                | Some text -> text
                | None -> unsupported m "a format that is not a literal"

            let segments, indices =
                match Format.parseComposite text with
                | Some parsed -> parsed
                | None -> unsupported m "the format \"%s\"" text

            // four and more values come as one array
            let values =
                match List.map stripDebugPoints values, parameters with
                | [ Expr.Op(TOp.Array, _, items, _) ], [ _; ILType.Array _ ] -> items
                | _, [ _; ILType.Array _ ] -> unsupported m "the arguments of a format as an array"
                | values, _ -> values

            let values = List.map this.Unboxed values
            let types = values |> List.map (fun e -> this.TypeOf(env, e))

            if indices |> List.exists (fun i -> i >= values.Length) then
                unsupported m "a format that names an argument it is not given"

            ir.BindAll(
                values |> List.map (fun e -> this.Expr(env, e)),
                fun values ->
                    let values = Array.ofList (List.zip types values)
                    consume (this.Rendered(segments, [ for i in indices -> values[i] ], m))
            )
        | _ -> unsupported m "writing with these arguments"

    member private _.Unboxed(e: Expr) : Expr =
        match strip e with
        | Expr.App(f, _, _, [ inner ], _) when
            (match strip f with
             | Expr.Val(vref, _, _) -> vref.LogicalName = "box"
             | _ -> false)
            ->
            inner
        | Expr.Op(TOp.Coerce, _, [ inner ], _) -> inner
        | _ -> e

    member private this.Hole(hole: Format.Hole, ty: TType, value: WExpr, m: range) : WExpr =
        let shape = layout.Shape ty
        let flags = i32 hole.Flags
        let width = i32 hole.Width
        let text (s: WExpr) = this.Runtime("formatText", [ s; flags; width ])

        let signed64 () =
            ops.Convert(m, Shape.Int64 true, shape, value)

        // the bits of the value at its own width, as hexadecimal shows them
        let unsigned64 () =
            match shape with
            | Shape.Int32(bits, _) when bits < 32 ->
                WExpr.Unary(WUnaryOp.ExtendI32U, binary WBinaryOp.And WType.I32 value (i32 ((1 <<< bits) - 1)), WType.I64)
            | Shape.Int32 _ -> WExpr.Unary(WUnaryOp.ExtendI32U, value, WType.I64)
            | _ -> value

        let radix (radix: int) (upper: bool) =
            this.Runtime("formatRadix", [ unsigned64 (); i32 radix; i32 (if upper then 1 else 0); flags; width ])

        match hole.Kind with
        | 'd'
        | 'i' ->
            match shape with
            | Shape.Int32(_, false)
            | Shape.Int64 false -> this.Runtime("formatUnsigned", [ unsigned64 (); flags; width ])
            | _ -> this.Runtime("formatSigned", [ signed64 (); flags; width ])
        | 'u' -> this.Runtime("formatUnsigned", [ unsigned64 (); flags; width ])
        | 'x' -> radix 16 false
        | 'X' -> radix 16 true
        | 'o' -> radix 8 false
        | 'B' -> radix 2 false
        | 's' -> text value
        | 'c' -> text (this.Runtime("charToString", [ value ]))
        | 'b' -> text (WExpr.If(value, ir.Literal "true", ir.Literal "false", stringType))
        | 'f'
        | 'F' when shape.IsFloat ->
            let value = ops.Convert(m, Shape.Float64, shape, value)
            let fixed' = this.Runtime("floatToFixed", [ value; i32 (defaultArg hole.Precision 6) ])
            this.Runtime("formatNumber", [ fixed'; flags; width ])
        | 'e'
        | 'E' when shape.IsFloat ->
            let value = ops.Convert(m, Shape.Float64, shape, value)
            let upper = if hole.Kind = 'E' then 1 else 0

            let written =
                this.Runtime("floatToExponent", [ value; i32 (defaultArg hole.Precision 6); i32 upper ])

            this.Runtime("formatNumber", [ written; flags; width ])
        | 'g'
        | 'G' when shape.IsFloat ->
            let value = ops.Convert(m, Shape.Float64, shape, value)
            let upper = if hole.Kind = 'G' then 1 else 0

            let written =
                this.Runtime("floatToPrecision", [ value; i32 (defaultArg hole.Precision 6); i32 upper ])

            this.Runtime("formatNumber", [ written; flags; width ])
        // `0000`: as many digits at least, which `D4` says of an integer
        | 'P' when not shape.IsFloat && hole.Net <> "" && hole.Net |> Seq.forall ((=) '0') ->
            text (this.Runtime("formatDigits", [ signed64 (); i32 hole.Net.Length ]))
        | 'P' when hole.Net <> "" ->
            let precision = hole.Net.Substring 1
            let digits = if precision = "" then None else Some(Int32.Parse precision)

            match hole.Net[0] with
            | 'F'
            | 'f' ->
                let value = ops.Convert(m, Shape.Float64, shape, value)
                text (this.Runtime("floatToFixed", [ value; i32 (defaultArg digits 2) ]))
            | 'D'
            | 'd' when not shape.IsFloat ->
                text (this.Runtime("formatDigits", [ signed64 (); i32 (defaultArg digits 1) ]))
            | 'X'
            | 'x' when not shape.IsFloat ->
                let upper = if hole.Net[0] = 'X' then 1 else 0

                text (
                    this.Runtime(
                        "formatRadix",
                        [ unsigned64 (); i32 16; i32 upper; i32 2; i32 (defaultArg digits 1) ]
                    )
                )
            | _ -> unsupported m "the .NET format \"%s\"" hole.Net
        | 'O'
        | 'P' -> text (printer.Text(m, ty, value))
        | 'A' -> text (printer.Pretty(m, ty, value))
        | kind -> unsupported m "%%%c for this type: %A" kind shape

    // ── expressions ──────────────────────────────────────────────────────────

    member this.Expr(env: Env, e: Expr) : WExpr =
        match sites with
        | Some sites -> sites.Mark(e.Range, this.Translate(env, e))
        | None -> this.Translate(env, e)

    member private this.Translate(env: Env, e: Expr) : WExpr =
        match e with
        | Expr.Link r -> this.Expr(env, r.Value)
        | Expr.DebugPoint(_, inner) -> this.Expr(env, inner)
        | Expr.TyChoose(_, body, _) -> this.Expr(env, body)
        | Expr.StaticOptimization(_, _, generic, _) -> this.Expr(env, generic)
        | Expr.TyLambda(_, _, body, _, _) -> this.Expr(env, body)
        | Expr.Const(c, m, ty) -> this.Constant(c, this.Instantiate(env, ty), m)
        | Expr.Val(vref, _, m) -> this.Reference(env, vref, [], [], m)
        | Expr.App(f, _, typeArguments, arguments, m) -> this.Application(env, f, typeArguments, arguments, m)
        | Expr.Sequential(first, second, NormalSeq, _) ->
            let first = this.Expr(notTail env, first)
            andThen [ first ] (this.Expr(env, second))
        | Expr.Sequential(first, second, ThenDoSeq, _) ->
            let env = notTail env

            // a constructor that goes on after it has its object from another one: what follows calls it `this`
            ir.Bind(
                this.Expr(env, first),
                fun value ->
                    let env = { env with Self = env.Self |> Option.orElse (Some value) }
                    andThen [ this.Expr(env, second) ] value
            )
        | Expr.Lambda(_, _, _, vals, body, _, _) -> this.Lambda(env, vals, body)
        | CompiledForEachExpr g (sourceType, source, x, body, _) ->
            this.ForEach(env, this.Instantiate(env, sourceType), source, x, body)
        | Expr.Let(TBind(v, value, _), body, _, _) -> this.Let(env, v, value, fun env -> this.Expr(env, body))
        | Expr.LetRec(bindings, body, _, _) -> this.LetRec(env, bindings, body)
        | Expr.Match(_, m, tree, targets, _, ty) -> this.Decide(env, tree, targets, this.Instantiate(env, ty), m)
        | Expr.Op(op, typeArguments, arguments, m) ->
            this.Operation(env, e, op, instTypes env.Types typeArguments, arguments, m)
        // a delegate is written as an object with one method `Invoke`: here it is that function
        | Expr.Obj(objTy = objTy; overrides = [ TObjExprMethod(_, _, _, groups, body, _) ]) when
            (layout.DelegateTy objTy).IsSome
            ->
            let lambda =
                match List.concat groups with
                | [] -> mkUnitDelayLambda g body.Range body
                | parameters -> mkLambdas g body.Range [] parameters (body, tyOfExpr g body)

            this.Expr(env, lambda)
        | Expr.Obj(_, objTy, baseVal, ctorCall, overrides, interfaces, m) ->
            this.ObjectExpression(env, this.Instantiate(env, objTy), baseVal, ctorCall, overrides, interfaces, m)
        | Expr.Quote(range = m) -> unsupported m "quotations"
        | Expr.WitnessArg(range = m) -> unsupported m "witness arguments"

    member private this.Application(env: Env, f: Expr, typeArguments: TType list, arguments: Expr list, m: range) : WExpr =
        match strip f with
        // a generic function value instantiated and coerced to its type: `printfn` comes this way
        | Expr.Op(TOp.Coerce, [ toType; fromType ], [ inner ], _) when typeArguments.IsEmpty ->
            match widened g m toType fromType arguments with
            // a partial application is a function that takes other things still: coerced in its turn
            | arguments, toLeft, fromLeft when takesOther g toLeft fromLeft ->
                let applied = mkApps g ((inner, tyOfExpr g inner), [], arguments, m)
                this.Expr(env, mkCoerceExpr (applied, toLeft, m, fromLeft))
            | arguments, _, _ -> this.Application(env, inner, [], arguments, m)
        | Expr.App(inner, _, innerTypes, innerArguments, _) when typeArguments.IsEmpty ->
            this.Application(env, inner, innerTypes, innerArguments @ arguments, m)
        | Expr.Val(vref, flags, _) ->
            match vref.LogicalName, arguments with
            // a refinement is proven before this: nothing of it runs, and what it wraps stays in tail position
            | "requires", [ _ ] when Contracts.isErased trusted.IsSome vref.Deref -> unitValue
            | "ensures", [ _; result ] when Contracts.isErased trusted.IsSome vref.Deref -> this.Expr(env, result)
            // `OptimizedClosures`: the function itself, with all its arguments
            | "Invoke", target :: rest when (layout.DelegateTy(this.TypeOf(env, target))).IsSome ->
                let parts =
                    rest
                    |> List.collect (fun argument ->
                        match stripDebugPoints argument with
                        | Expr.Op(TOp.Tuple tupInfo, _, parts, _) when not (evalTupInfoIsStruct tupInfo) -> parts
                        | _ -> [ argument ])

                let ty = (layout.DelegateTy(this.TypeOf(env, target))).Value
                this.InvokeDelegate(env, this.Expr(notTail env, target), ty, parts, m)
            | "op_PipeRight", value :: f :: rest when not vref.IsLocalRef -> this.Piped(env, value, f, rest, m)
            | "op_PipeLeft", f :: value :: rest when not vref.IsLocalRef ->
                this.Application(env, f, [], value :: rest, m)
            | _ ->
                let typeArguments = instTypes env.Types typeArguments

                match flags with
                // `inherit`, and a `new` that leaves the object to another: run on this object, which is then the value
                | CtorValUsedAsSuperInit
                | CtorValUsedAsSelfInit when constructors.ContainsKey(identity g vref.Deref) ->
                    let self = env.Self.Value
                    let init = this.Initialise(constructors[identity g vref.Deref], typeArguments, self)
                    andThen [ this.Apply(notTail env, init, arguments) ] self
                | VSlotDirectCall -> this.Reference(env, vref, typeArguments, arguments, m)
                | _ when isVirtual vref -> this.Apply(env, this.Virtual(vref, typeArguments), arguments)
                | _ -> this.Reference(env, vref, typeArguments, arguments, m)
        | head ->
            let ty = this.TypeOf(env, head)
            let typars, tau = tryDestForallTy g ty

            let ty =
                if typars.Length = typeArguments.Length && not typars.IsEmpty then
                    instType (List.zip typars (instTypes env.Types typeArguments)) tau
                else
                    ty

            ir.Bind(this.Expr(notTail env, head), fun closure -> this.ApplyClosure(env, closure, ty, arguments))

    /// `value |> f`: a direct application, the value still first
    member private this.Piped(env: Env, value: Expr, f: Expr, rest: Expr list, m: range) : WExpr =
        match strip value with
        | Expr.Const _
        | Expr.Val _ -> this.Application(env, f, [], value :: rest, m)
        | _ ->
            let v, reference = mkCompGenLocal m "piped" (tyOfExpr g value)
            this.Let(env, v, value, fun env -> this.Application(env, f, [], reference :: rest, m))

    member private this.Lambda(env: Env, vals: Val list, body: Expr) : WExpr =
        let types (vals: Val list) = [ for v in vals -> this.Instantiate(env, v.Type) ]

        // `fun a -> fun b -> …` is one closure with both entries
        let next, body =
            match stripDebugPoints body with
            | Expr.Lambda(_, None, None, next, inner, _, _) -> Some next, inner
            | _ -> None, body

        let parameters = vals :: Option.toList next
        let captured = this.Captured(env, List.concat parameters, [ body ])
        let result = this.TypeOf(env, body)
        let captures = [ for v in captured -> this.Local(env, v) ]

        // the body inside the new function: what it captured, then each parameter taken apart
        let compile (bound: WExpr list) (arguments: WExpr list) =
            let names =
                [
                    for v, value in List.zip captured bound do
                        match value with
                        | WExpr.LocalGet(name, ty) -> v.Stamp, (name, ty)
                        | _ -> ()
                ]

            let scope =
                {
                    Types = env.Types
                    Names = Map.ofList names
                    Tail = true
                    Caught = None
                    Self = None
                    Places = Map.empty
                }

            // for every val: the local it becomes and where its value comes from
            let items =
                [
                    for vals, argument in List.zip parameters arguments do
                        match vals, types vals with
                        | [ v ], [ ty ] -> v, layout.WType ty, argument
                        | vals, types ->
                            for i, (v, ty) in List.indexed (List.zip vals types) do
                                let ty = layout.WType ty
                                v, ty, WExpr.StructGet(argument, i, ty)
                ]

            let scope =
                { scope with
                    Names =
                        (scope.Names, items)
                        ||> List.fold (fun names (v, ty, _) -> names.Add(v.Stamp, (localName v, ty)))
                }

            List.foldBack
                (fun (v: Val, _, value) rest -> WExpr.Let(localName v, value, rest))
                items
                (this.Expr(scope, body))

        match next with
        | None -> this.Closure(this.TupleOf(types vals), result, captures, fun bound a -> compile bound [ a ])
        | Some next ->
            this.Closure2(
                this.TupleOf(types vals),
                this.TupleOf(types next),
                result,
                captures,
                fun bound a b -> compile bound [ a; b ]
            )

    member this.Let(env: Env, v: Val, value: Expr, body: Env -> WExpr) : WExpr =
        let typars, (groups, inner) = parts value

        if not v.IsMutable && (not groups.IsEmpty || not typars.IsEmpty) then
            functions[identity g v] <-
                {
                    Val = v
                    Typars = typars
                    Groups = groups
                    Body = inner
                    Captures = this.Captured(env, [ v ], [ value ])
                    IsLocal = true
                    Enclosing = enclosing env
                    Base = None
                }

            body env
        // `let x = &a.field`: another name for the place, whose object, array and index are found once
        elif isByrefTy g v.Type && this.IsPlace(env, value) then
            this.Place(env, value, fun (read, _) -> body { env with Places = env.Places.Add(v.Stamp, read) })
        else
            // the address of a value that nothing writes (a struct whose fields are read) is the value
            let declared =
                match stripDebugPoints value with
                | Expr.Op(TOp.LValueOp(LAddrOf _, vref), _, [], _) when isByrefTy g v.Type && not vref.IsMutable ->
                    destByrefTy g v.Type
                // what a read-only span hands out by reference is the element: nothing is written through it
                | Expr.Op(TOp.ILCall _, _, _, _) when isInByrefTy g v.Type -> destByrefTy g v.Type
                | _ -> v.Type

            let compiled, declared =
                match value with
                // `let r = &x` of a local in a cell: the cell
                | AddressOfLocal x when boxed.Contains x.Stamp && byAddress g v.Type ->
                    this.Local(env, x), mkRefCellTy g (destByrefTy g v.Type)
                // a `let mutable` whose address is passed on starts as its cell
                | _ when boxed.Contains v.Stamp ->
                    let cellTy = mkRefCellTy g v.Type
                    let instantiated = this.Instantiate(env, cellTy)

                    WExpr.StructNew(
                        layout.RecordType(this.RefCell(instantiated, v.Range)),
                        [ this.Expr(notTail env, value) ],
                        layout.WType instantiated
                    ),
                    cellTy
                | _ -> this.Expr(notTail env, value), declared

            let name = localName v
            let ty = this.WType(env, declared)
            let env = { env with Names = env.Names.Add(v.Stamp, (name, ty)) }

            if v.IsMutable && not (boxed.Contains v.Stamp) then
                WExpr.LetMut(name, compiled, body env)
            else
                WExpr.Let(name, compiled, body env)

    member private this.LetRec(env: Env, bindings: Binding list, body: Expr) : WExpr =
        let values, lambdas =
            bindings |> List.partition (fun (TBind(_, value, _)) -> (snd (parts value) |> fst).IsEmpty)

        if not values.IsEmpty then
            this.Expr(env, this.InCells(values, lambdas, body))
        else
            let group = [ for TBind(v, _, _) in lambdas -> v ]
            let captured = this.Captured(env, group, [ for TBind(_, value, _) in lambdas -> value ])

            for TBind(v, value, _) in lambdas do
                let typars, (groups, inner) = parts value

                functions[identity g v] <-
                    {
                        Val = v
                        Typars = typars
                        Groups = groups
                        Body = inner
                        Captures = captured
                        IsLocal = true
                        Enclosing = enclosing env
                        Base = None
                    }

            this.Expr(env, body)

    /// A recursive group with values in it, written so that each value lives in a cell: the functions of the group are
    /// made first, then the cells are filled in the order of the source.  F# has already seen to it that none is read
    /// before it is filled
    member private _.InCells(values: Binding list, lambdas: Binding list, body: Expr) : Expr =
        let cells =
            dict
                [
                    for TBind(v, _, _) in values ->
                        let cell, read = mkCompGenLocal v.Range v.LogicalName (mkRefCellTy g v.Type)
                        v.Stamp, (cell, read)
                ]

        let rewrite =
            RewriteExpr
                {
                    PreIntercept =
                        Some(fun _ e ->
                            match e with
                            | Expr.Val(vref, _, m) ->
                                match cells.TryGetValue vref.Deref.Stamp with
                                | true, (_, read) -> Some(mkRefCellGet g m vref.Deref.Type read)
                                | _ -> None
                            | _ -> None)
                    PostTransform = fun _ -> None
                    PreInterceptBinding = None
                    RewriteQuotations = false
                    StackGuard = StackGuard "FszRecursiveValues"
                }

        let filled =
            List.foldBack
                (fun (TBind(v, value, _)) rest ->
                    let _, read = cells[v.Stamp]
                    mkCompGenSequential v.Range (mkRefCellSet g v.Range v.Type read (rewrite value)) rest)
                values
                (rewrite body)

        let functions' = [ for TBind(v, value, point) in lambdas -> TBind(v, rewrite value, point) ]

        (values, mkLetRecBinds body.Range functions' filled)
        ||> List.foldBack (fun (TBind(v, _, _)) rest ->
            let empty = Expr.Const(Const.Zero, v.Range, v.Type)
            mkCompGenLet v.Range (fst cells[v.Stamp]) (mkRefCell g v.Range v.Type empty) rest)

    member private this.Constant(c: Const, ty: TType, m: range) : WExpr =
        match c with
        | Const.Bool b -> i32 (if b then 1 else 0)
        | Const.SByte x -> i32 (int x)
        | Const.Byte x -> i32 (int x)
        | Const.Int16 x -> i32 (int x)
        | Const.UInt16 x -> i32 (int x)
        | Const.Int32 x -> i32 x
        | Const.UInt32 x -> i32 (int x)
        | Const.Int64 x -> i64 x
        | Const.UInt64 x -> i64 (int64 x)
        | Const.IntPtr x -> i64 x
        | Const.UIntPtr x -> i64 (int64 x)
        | Const.Single x -> WExpr.Const(WConst.F32 x)
        | Const.Double x -> WExpr.Const(WConst.F64 x)
        | Const.Char c -> i32 (int c)
        | Const.String s -> ir.Literal s
        | Const.Unit -> unitValue
        | Const.Zero -> this.ZeroOf ty
        | Const.Decimal _ -> unsupported m "decimal"

    /// The decision tree of a match.  A target reached from several places is compiled once, behind a join point.
    member private this.Decide(env: Env, tree: DecisionTree, targets: DecisionTreeTarget array, ty: TType, m: range) : WExpr =
        let result = layout.WType ty
        let uses = Array.zeroCreate<int> targets.Length

        let rec count tree =
            match tree with
            | TDSuccess(_, n) -> uses[n] <- uses[n] + 1
            | TDBind(_, rest) -> count rest
            | TDSwitch(_, cases, fallback, _) ->
                for TCase(_, subtree) in cases do
                    count subtree

                Option.iter count fallback

        count tree
        let label = ir.Fresh "match"

        let bindTarget (env: Env) (bound: Val list) =
            let names = [ for v in bound -> v, localName v, this.WType(env, v.Type) ]

            let env =
                { env with
                    Names = (env.Names, names) ||> List.fold (fun all (v, name, ty) -> all.Add(v.Stamp, (name, ty)))
                }

            env, [ for _, name, ty in names -> name, ty ]

        let rec walk (env: Env) tree : WExpr =
            match tree with
            | TDBind(TBind(v, value, _), rest) -> this.Let(env, v, value, fun env -> walk env rest)
            | TDSwitch(input, cases, fallback, m) -> this.Switch(env, input, cases, fallback, walk env, result, m)
            | TDSuccess(results, n) ->
                let (TTarget(bound, body, _)) = targets[n]
                let values = results |> List.map (fun e -> this.Expr(notTail env, e))

                if uses[n] = 1 then
                    let inner, names = bindTarget env bound

                    List.foldBack
                        (fun ((name, _), value) rest -> WExpr.Let(name, value, rest))
                        (List.zip names values)
                        (this.Expr(inner, body))
                else
                    WExpr.JoinApply($"{label}_{n}", values, result)

        let decided = walk env tree

        (decided, List.indexed (List.ofArray targets))
        ||> List.fold (fun continuation (n, TTarget(bound, body, _)) ->
            if uses[n] < 2 then
                continuation
            else
                let inner, names = bindTarget env bound
                WExpr.JoinPoint($"{label}_{n}", names, this.Expr(inner, body), continuation, result))

    member private this.Switch
        (env: Env, input: Expr, cases: DecisionTreeCase list, fallback: DecisionTree option, walk: DecisionTree -> WExpr, result: WType, m: range)
        : WExpr =
        let inputType = this.TypeOf(env, input)

        ir.Bind(
            this.Expr(notTail env, input),
            fun scrutinee ->
                let chain (test: DecisionTreeTest -> WExpr) =
                    let rec each cases =
                        match cases with
                        | [ TCase(_, subtree) ] when fallback.IsNone -> walk subtree
                        | TCase(discriminator, subtree) :: rest ->
                            let condition = test discriminator
                            let matched = walk subtree
                            WExpr.If(condition, matched, each rest, result)
                        | [] ->
                            match fallback with
                            | Some tree -> walk tree
                            | None -> unsupported m "a match without cases"

                    each cases

                match cases with
                | TCase(DecisionTreeTest.UnionCase(ucref, typeArguments), _) :: _ ->
                    let union = layout.Union(ucref.TyconRef, instTypes env.Types typeArguments)

                    let tag () =
                        let reference =
                            match exprWType scrutinee with
                            | WType.Ref(i, _) when i = union.Base -> scrutinee
                            | _ -> WExpr.Cast(scrutinee, WType.Ref(union.Base, true))

                        WExpr.StructGet(reference, 0, WType.I32)

                    chain (fun test ->
                        match test with
                        | DecisionTreeTest.UnionCase(case, _) -> equalsI32 (tag ()) (i32 case.Index)
                        | _ -> unsupported m "a union match mixed with another test")
                | _ ->
                    chain (fun test ->
                        match test with
                        | DecisionTreeTest.Const(Const.String text) ->
                            this.Runtime("equalStrings", [ scrutinee; ir.Literal text ])
                        | DecisionTreeTest.Const(Const.Bool true) -> scrutinee
                        | DecisionTreeTest.Const(Const.Bool false) -> isZero scrutinee
                        | DecisionTreeTest.Const c -> compare WCompareOp.Eq scrutinee (this.Constant(c, inputType, m))
                        | DecisionTreeTest.IsNull -> WExpr.RefIsNull scrutinee
                        | DecisionTreeTest.IsInst(_, target) ->
                            this.TypeTest(scrutinee, this.Instantiate(env, target), m)
                        | DecisionTreeTest.ArrayLength(length, _) ->
                            WExpr.If(
                                WExpr.RefIsNull scrutinee,
                                i32 0,
                                equalsI32 (WExpr.ArrayLen scrutinee) (i32 length),
                                WType.I32
                            )
                        | _ -> unsupported m "this pattern")
        )

    member private this.Loop(condition: unit -> WExpr, body: WExpr list) : WExpr =
        let label = ir.Fresh "loop"

        effect (
            WExpr.Loop(
                label,
                WExpr.If(condition (), WExpr.Sequence(body @ [ WExpr.Continue(label, []) ]), WExpr.Nop, WType.Void),
                WType.Void
            )
        )

    /// `for i = start to finish`, without overflowing at the last step
    member private this.Count(name: string, start: WExpr, finish: WExpr, step: int, up: bool, body: WExpr) : WExpr =
        let i = WExpr.LocalGet(name, WType.I32)
        let limit = ir.Fresh "limit"
        let last = WExpr.LocalGet(limit, WType.I32)
        let within = if up then WCompareOp.LeS else WCompareOp.GeS
        let label = ir.Fresh "for"

        // the last value the steps reach, so that the loop ends on equality
        let finalValue =
            if step = 1 || step = -1 then
                finish
            else
                let distance = binary WBinaryOp.Sub WType.I32 finish (WExpr.LocalGet(name, WType.I32))
                binary WBinaryOp.Sub WType.I32 finish (binary WBinaryOp.RemS WType.I32 distance (i32 step))

        let loop =
            WExpr.Loop(
                label,
                WExpr.Sequence
                    [
                        body
                        WExpr.If(
                            compare WCompareOp.Ne i last,
                            WExpr.Sequence [ WExpr.Assign(name, add i (i32 step)); WExpr.Continue(label, []) ],
                            WExpr.Nop,
                            WType.Void
                        )
                    ],
                WType.Void
            )

        WExpr.LetMut(
            name,
            start,
            ir.Bind(
                finish,
                fun finish ->
                    let finalValue =
                        if step = 1 || step = -1 then
                            finish
                        else
                            let distance = binary WBinaryOp.Sub WType.I32 finish i
                            binary WBinaryOp.Sub WType.I32 finish (binary WBinaryOp.RemS WType.I32 distance (i32 step))

                    WExpr.Let(
                        limit,
                        finalValue,
                        effect (
                            WExpr.If(
                                compare within i finish,
                                loop,
                                WExpr.Nop,
                                WType.Void
                            )
                        )
                    )
            )
        )

    member private this.ForEach(env: Env, sourceType: TType, source: Expr, x: Val, body: Expr) : WExpr =
        let env = notTail env
        let name = localName x
        let elementType = this.WType(env, x.Type)
        let inner = { env with Names = env.Names.Add(x.Stamp, (name, elementType)) }

        let sourceType, compiled =
            match this.Entries sourceType with
            | Some(items, convert) -> items, (fun () -> convert (this.Expr(env, source)))
            | None ->
                match this.EnumeratedBy sourceType with
                | Some(_, element as enumerable) ->
                    mkSeqTy g element,
                    (fun () -> this.OwnSequence(this.Expr(env, source), sourceType, enumerable))
                | None -> sourceType, (fun () -> this.Expr(env, source))

        // a range of int32 with a step known to be non-zero is a counting loop; any other is a sequence
        let constantStep (bounds: Expr list) =
            match bounds with
            | [ _; _ ] -> ValueSome 1
            | [ _; step; _ ] ->
                match strip step with
                | Expr.Const(Const.Int32 step, _, _) when step <> 0 -> ValueSome step
                | _ -> ValueNone
            | _ -> ValueNone

        match stripCoerce source with
        | Expr.App(f, _, _, bounds, _) when
            (match strip f with
             | Expr.Val(vref, _, _) -> vref.LogicalName = "op_Range" || vref.LogicalName = "op_RangeStep"
             | _ -> false)
            && typeEquiv g x.Type g.int32_ty
            && (constantStep bounds).IsSome
            ->
            let step = (constantStep bounds).Value
            let start = this.Expr(env, List.head bounds)
            let finish = this.Expr(env, List.last bounds)
            this.Count(name, start, finish, step, step > 0, this.Expr(inner, body))
        | _ when isListTy g sourceType ->
            let union =
                match layout.Shape sourceType with
                | Shape.Union(tcref, args) -> layout.Union(tcref, args)
                | _ -> unsupported x.Range "a list of this shape"

            let listType = WType.Ref(union.Base, true)
            let cons, _ = union.Cases[1]
            let cursorName = ir.Fresh "cursor"
            let cursor = WExpr.LocalGet(cursorName, listType)
            let cell = WExpr.Cast(cursor, WType.Ref(cons, true))

            WExpr.LetMut(
                cursorName,
                compiled (),
                this.Loop(
                    (fun () -> equalsI32 (WExpr.StructGet(cursor, 0, WType.I32)) (i32 1)),
                    [
                        WExpr.Let(name, WExpr.StructGet(cell, 1, elementType), this.Expr(inner, body))
                        WExpr.Assign(cursorName, WExpr.StructGet(cell, 2, listType))
                    ]
                )
            )
        | _ when isArray1DTy g sourceType || isStringTy g sourceType ->
            let indexName = ir.Fresh "index"
            let index = WExpr.LocalGet(indexName, WType.I32)

            ir.Bind(
                compiled (),
                fun array ->
                    WExpr.LetMut(
                        indexName,
                        i32 0,
                        this.Loop(
                            (fun () -> compare WCompareOp.LtS index (WExpr.ArrayLen array)),
                            [
                                WExpr.Let(name, WExpr.ArrayGet(array, index, elementType), this.Expr(inner, body))
                                WExpr.Assign(indexName, add index (i32 1))
                            ]
                        )
                    )
            )
        | _ when layout.IsSeq sourceType ->
            // the body stays where it is: it may assign the locals around the loop
            let element = this.Instantiate(env, x.Type)
            let produce = mkFunTy g g.unit_ty (mkOptionTy g element)

            let next =
                match layout.Shape sourceType with
                | Shape.Record(tcref, args) ->
                    let record = layout.RecordType(tcref, args)
                    let start = WExpr.StructGet(compiled (), 0, layout.WType(mkFunTy g g.unit_ty produce))
                    ignore record
                    let signature = layout.Signature(WType.I32, layout.WType produce)
                    WExpr.ClosureApply(start, [ unitValue ], signature.FuncType, signature.Base, 0, signature.Result)
                | _ -> unsupported x.Range "a sequence of this shape"

            let option = layout.Union(g.option_tcr_canon, [ element ])
            let some, _ = option.Cases[1]
            let optionType = WType.Ref(option.Base, true)
            let nextName = ir.Fresh "next"
            let itemName = ir.Fresh "item"
            let item = WExpr.LocalGet(itemName, optionType)
            let signature = layout.Signature(WType.I32, optionType)

            let pull =
                WExpr.ClosureApply(
                    WExpr.LocalGet(nextName, exprWType next),
                    [ unitValue ],
                    signature.FuncType,
                    signature.Base,
                    0,
                    signature.Result
                )

            WExpr.Let(
                nextName,
                next,
                WExpr.LetMut(
                    itemName,
                    pull,
                    this.Loop(
                        (fun () -> equalsI32 (WExpr.StructGet(item, 0, WType.I32)) (i32 1)),
                        [
                            WExpr.Let(
                                name,
                                WExpr.StructGet(WExpr.Cast(item, WType.Ref(some, true)), 1, elementType),
                                this.Expr(inner, body)
                            )
                            WExpr.Assign(itemName, pull)
                        ]
                    )
                )
            )
        | _ -> unsupported x.Range "for over this kind of sequence"

    // ── operations ───────────────────────────────────────────────────────────

    member private this.Operation
        (env: Env, whole: Expr, op: TOp, types: TType list, arguments: Expr list, m: range)
        : WExpr =
        let inner = notTail env
        let value e = this.Expr(inner, e)
        let values () = List.map value arguments
        let resultType () = layout.WType(this.TypeOf(env, whole))

        let field (tcref: TyconRef) (name: string) =
            let fields = tcref.TrueInstanceFieldsAsList
            fields |> List.findIndex (fun f -> f.LogicalName = name)

        let unionOf (ucref: UnionCaseRef) = layout.Union(ucref.TyconRef, types)

        match op, arguments with
        | TOp.Tuple _, _
        | TOp.AnonRecd _, _ ->
            let values = values ()
            let ty = layout.TupleType(List.map layout.WType types)
            WExpr.StructNew(ty, values, WType.Ref(ty, true))
        | TOp.ExnConstr tcref, _ ->
            let index, _ = layout.ExceptionCase tcref
            let fieldTypes = [ for f in tcref.TrueInstanceFieldsAsList -> f.FormalType ]

            ir.BindAll(
                values (),
                fun values ->
                    let message = printer.Applied(m, tcref.LogicalName, List.zip fieldTypes values)

                    WExpr.StructNew(
                        index,
                        i32 (layout.ExceptionKind tcref) :: message :: values,
                        WType.Ref(layout.ExceptionType, true)
                    )
            )
        | TOp.ExnFieldGet(tcref, i), [ exn ] ->
            let index, fields = layout.ExceptionCase tcref
            WExpr.StructGet(WExpr.Cast(value exn, WType.Ref(index, true)), i + 2, fields[i])
        | TOp.UnionCase ucref, _ ->
            let union = unionOf ucref
            let index, _ = union.Cases[ucref.Index]
            let ty = WType.Ref(union.Base, true)

            if arguments.IsEmpty then
                ir.Case(index, ucref.Index, ty)
            else
                WExpr.StructNew(index, i32 ucref.Index :: values (), ty)
        // the end of a `new`: the fields of the object it was given, but for those that start at their default
        | TOp.Recd(_, tcref), _ when isClass tcref && env.Self.IsSome ->
            let self = WExpr.Cast(env.Self.Value, WType.Ref(layout.ClassType(tcref, types), true))
            // what the checker adds (`init@`, for `as this`) is not written here either
            let set =
                [ for f in tcref.AllInstanceFieldsAsList do
                      if not (f.IsZeroInit || f.IsCompilerGenerated) then
                          f.LogicalName ]

            andThen
                [ for name, value in List.zip set (values ()) -> WExpr.StructSet(self, layout.ClassField(tcref, types, name), value) ]
                (WExpr.Cast(env.Self.Value, resultType ()))
        | TOp.Recd(_, tcref), _ ->
            let ty = layout.RecordType(tcref, types)
            WExpr.StructNew(ty, values (), WType.Ref(ty, true))
        | TOp.ValFieldGetAddr(rfref, _), _ when this.ReadsStruct(env, whole) ->
            this.Operation(env, whole, TOp.ValFieldGet rfref, types, arguments, m)
        | TOp.UnionCaseFieldGetAddr(ucref, i, _), _ when this.ReadsStruct(env, whole) ->
            this.Operation(env, whole, TOp.UnionCaseFieldGet(ucref, i), types, arguments, m)
        | TOp.ValFieldGet rfref, [ target ] when isClass rfref.TyconRef ->
            let cast = WType.Ref(layout.ClassType(rfref.TyconRef, types), true)
            let index = layout.ClassField(rfref.TyconRef, types, rfref.FieldName)
            WExpr.StructGet(WExpr.Cast(value target, cast), index, resultType ())
        | TOp.ValFieldSet rfref, [ target; assigned ] when isClass rfref.TyconRef ->
            let cast = WType.Ref(layout.ClassType(rfref.TyconRef, types), true)
            let index = layout.ClassField(rfref.TyconRef, types, rfref.FieldName)
            let target = WExpr.Cast(value target, cast)
            effect (WExpr.StructSet(target, index, value assigned))
        // a static field
        | TOp.ValFieldGet rfref, [] -> this.StaticField(rfref, types, resultType ())
        | TOp.ValFieldSet rfref, [ assigned ] ->
            let assigned = value assigned
            effect (WExpr.GlobalSet(this.StaticGlobal(rfref, types, exprWType assigned), assigned))
        | TOp.ValFieldGet rfref, [ record ] ->
            WExpr.StructGet(value record, field rfref.TyconRef rfref.FieldName, resultType ())
        | TOp.ValFieldSet rfref, [ record; assigned ] ->
            let record = value record
            effect (WExpr.StructSet(record, field rfref.TyconRef rfref.FieldName, value assigned))
        | TOp.UnionCaseTagGet _, [ union ] -> WExpr.StructGet(value union, 0, WType.I32)
        | TOp.UnionCaseProof _, [ union ] -> value union
        | TOp.UnionCaseFieldGet(ucref, i), [ union ] ->
            let layout' = unionOf ucref
            let index, fields = layout'.Cases[ucref.Index]
            WExpr.StructGet(WExpr.Cast(value union, WType.Ref(index, true)), i + 1, fields[i])
        | TOp.TupleFieldGet(_, i), [ tuple ]
        | TOp.AnonRecdGet(_, i), [ tuple ] -> WExpr.StructGet(value tuple, i, layout.WType types[i])
        | TOp.Array, _ ->
            let ty = layout.ArrayType types[0]

            if arguments.Length > 10000 then
                unsupported m "an array literal longer than 10000 elements"

            WExpr.ArrayNewFixed(ty, values (), WType.Ref(ty, true))
        | (TOp.Bytes _ | TOp.UInt16s _), [] ->
            let element, items =
                match op with
                | TOp.Bytes bytes -> g.byte_ty, [ for b in bytes -> i32 (int b) ]
                | TOp.UInt16s units -> g.uint16_ty, [ for u in units -> i32 (int u) ]
                | _ -> failwith "unreachable"

            let ty = layout.ArrayType element
            WExpr.ArrayNewFixed(ty, items, WType.Ref(ty, true))
        | TOp.While _, [ Thunk(_, condition); Thunk(_, body) ] ->
            this.Loop((fun () -> value condition), [ value body ])
        | TOp.IntegerForLoop(_, _, style), [ Thunk(_, start); Thunk(_, finish); Thunk(i, body) ] ->
            let name = localName i
            let inner' = { inner with Names = inner.Names.Add(i.Stamp, (name, WType.I32)) }
            let start = value start
            let finish = value finish

            match style with
            | ForLoopStyle.FSharpForLoopUp -> this.Count(name, start, finish, 1, true, this.Expr(inner', body))
            | ForLoopStyle.FSharpForLoopDown -> this.Count(name, start, finish, -1, false, this.Expr(inner', body))
            | ForLoopStyle.CSharpForLoopUp ->
                let index = WExpr.LocalGet(name, WType.I32)

                WExpr.LetMut(
                    name,
                    start,
                    ir.Bind(
                        finish,
                        fun finish ->
                            this.Loop(
                                (fun () -> compare WCompareOp.LtS index finish),
                                [ this.Expr(inner', body); WExpr.Assign(name, add index (i32 1)) ]
                            )
                    )
                )
        | TOp.TryWith _, [ Thunk(_, body); Thunk _; Thunk(caught, handler) ] ->
            let exnType = WType.Ref(layout.ExceptionType, true)
            let name = localName caught
            let carried = WExpr.GlobalGet("$fsharp_exn_carrier", WType.AnyRef)

            let handlerEnv =
                { inner with
                    Names = inner.Names.Add(caught.Stamp, (name, exnType))
                    Caught = Some(WExpr.LocalGet(name, exnType))
                }

            let handled =
                WExpr.Let(name, WExpr.Cast(carried, exnType), this.Expr(handlerEnv, handler))

            WExpr.TryCatch(value body, Some(ir.Fresh "exn", handled), None, resultType ())
        | TOp.TryFinally _, [ Thunk(_, body); Thunk(_, final) ] ->
            let body = value body
            WExpr.TryCatch(body, None, Some(value final), resultType ())
        // the same as a value: `let f' = f in fun x -> f' (x :> obj)`
        | TOp.Coerce, [ source ] when takesOther g types[0] types[1] ->
            let toDomain, toRange = destFunTy g types[0]
            let fromDomain, fromRange = destFunTy g types[1]
            let f, fe = mkCompGenLocal m "coerced" types[1]
            let x, xe = mkCompGenLocal m "given" toDomain
            let given =
                if typeEquiv g toDomain fromDomain then xe
                else mkCoerceExpr (xe, fromDomain, m, toDomain)

            let applied = mkApps g ((fe, types[1]), [], [ given ], m)

            let body =
                if typeEquiv g toRange fromRange then applied
                else mkCoerceExpr (applied, toRange, m, fromRange)

            this.Expr(env, mkCompGenLet m f source (mkLambda m x (body, toRange)))
        | TOp.Coerce, [ source ] ->
            let sourceType = this.TypeOf(env, source)
            let target = types[0]
            match layout.Shape target with
            | _ when this.IsSequence target || this.Rebuilds(sourceType, target) -> this.Adapt(value source, sourceType, target)
            | Shape.Opaque
            | Shape.Object _ -> this.Box(sourceType, value source)
            | _ when layout.WType target = layout.WType sourceType -> value source
            | _ -> unsupported m "this conversion between types"
        | TOp.Reraise, _ ->
            match env.Caught with
            | Some exn -> WExpr.Throw exn
            | None -> unsupported m "reraise outside a handler"
        // a method on a value of a type parameter takes the address of a copy: the values here are not changed by it
        | TOp.LValueOp(LAddrOf _, vref), [] when
            not vref.IsMutable
            || vref.LogicalName = "copyOfStruct"
            || boxed.Contains vref.Deref.Stamp
            || this.IsEnumeratorStruct vref.Type
            || this.ReadsStruct(env, whole)
            ->
            this.Expr(env, exprForValRef m vref)
        | TOp.LValueOp(LByrefGet, vref), [] when env.Places.ContainsKey vref.Deref.Stamp -> env.Places[vref.Deref.Stamp]
        | TOp.LValueOp(LByrefSet, vref), [ assigned ] when env.Places.ContainsKey vref.Deref.Stamp ->
            effect (write env.Places[vref.Deref.Stamp] (value assigned))
        | TOp.LValueOp(LByrefGet, vref), [] ->
            match this.Cell(env, vref) with
            | ValueSome(cell, element) -> WExpr.StructGet(cell, 0, element)
            | ValueNone -> this.Expr(env, exprForValRef m vref)
        | TOp.LValueOp(LByrefSet, vref), [ assigned ] ->
            match this.Cell(env, vref) with
            | ValueSome(cell, _) -> effect (WExpr.StructSet(cell, 0, value assigned))
            | ValueNone -> unsupported m "writing through this address"
        | TOp.LValueOp(LSet, vref), [ assigned ] ->
            effect (this.Store(env, vref, value assigned))
        | TOp.ILAsm(instructions, returns), _ -> this.Assembly(env, instructions, arguments, instTypes env.Types returns, m)
        | TOp.ILCall(valUseFlag = NormalValUse; ilMethRef = method), [] when
            method.Name = ".ctor" && method.DeclaringTypeRef.FullName = "System.Object"
            ->
            let number = this.BareObject()
            let reference = WType.Ref(layout.ObjectType, true)
            WExpr.StructNew(layout.ObjectType, header number, reference)
        // `this.count.ToString()`: a method of a number takes the address of the field, and cannot change what is there
        | TOp.ILCall(ilMethRef = method), Expr.Op(TOp.ValFieldGetAddr(field, _), types, target, at) :: rest when
            method.CallingConv.IsInstance && this.IsNumber(this.TypeOf(env, arguments.Head))
            ->
            let value = Expr.Op(TOp.ValFieldGet field, types, target, at)
            this.Method(env, method, value :: rest, this.TypeOf(env, whole), m)
        | TOp.ILCall(ilMethRef = method), _ -> this.Method(env, method, arguments, this.TypeOf(env, whole), m)
        | TOp.TraitCall info, _ ->
            // after instantiation the types are known: what the primitives do, FSharp.Core's operators do
            let types = [ for e in arguments -> this.TypeOf(env, e) ]
            let result = this.TypeOf(env, whole)

            ir.BindAll(
                values (),
                fun values -> this.Primitive(env, "Operators", info.MemberLogicalName, [], types, result, values, m)
            )
        | _ -> unsupported m "%s" (op.ToString())

    /// The inline IL of FSharp.Core, run as the stack machine it is
    /// the address `e` takes is of an immutable struct
    member private this.ReadsStruct(env: Env, e: Expr) =
        let ty = this.TypeOf(env, e)
        isByrefTy g ty && this.IsUnchanging(destByrefTy g ty)

    /// a struct that nothing can write through its address, so that the value serves for the address
    member private _.IsUnchanging(ty: TType) =
        isImmutableStruct g ty
        || match stripTyEqns g ty with
           | TType_app(tcref, _, _) ->
               match fullName tcref with
               | "System.Collections.Generic.KeyValuePair`2"
               | "System.Collections.Immutable.ImmutableArray`1" -> true
               | _ -> false
           | _ -> false

    /// is the address `ty` that of a number?
    member private _.IsNumber(ty: TType) =
        isByrefTy g ty
        && let element = destByrefTy g ty in
           isIntegerTy g element || isFpTy g element

    member private this.Assembly(env: Env, instructions: ILInstr list, arguments: Expr list, returns: TType list, m: range) =
        let inner = notTail env
        let resultType () =
            match returns with
            | [ ty ] -> layout.WType ty
            | _ -> WType.I32

        let pushed =
            [ for e in arguments -> this.Expr(inner, e), this.TypeOf(env, e) ] |> List.rev

        // `ldnull` is pushed as a marker: only comparisons take it
        let isNullMarker (e: WExpr) =
            match e with
            | WExpr.Const(WConst.Null WType.AnyRef) -> true
            | _ -> false

        let step (stack: (WExpr * TType) list) (instruction: ILInstr) =
            let numeric op =
                match stack with
                | (b, _) :: (a, ty) :: rest -> (binary op (exprWType a) a b, ty) :: rest
                | _ -> unsupported m "inline IL"

            let comparison op =
                match stack with
                | (b, _) :: (a, _) :: rest when isNullMarker b -> (isZero (WExpr.RefIsNull a), g.bool_ty) :: rest
                | (b, _) :: (a, _) :: rest -> (compare op a b, g.bool_ty) :: rest
                | _ -> unsupported m "inline IL"

            match instruction, stack with
            // `this`, as F#'s constructors with `as this` ask for it
            | I_ldarg 0us, _ when env.Self.IsSome -> (env.Self.Value, returns.Head) :: stack
            | I_ldelema _, (index, _) :: (array, _) :: rest when
                (match returns with
                 | [ address ] -> isByrefTy g address && this.IsUnchanging(destByrefTy g address)
                 | _ -> false)
                ->
                let element = destByrefTy g returns.Head
                (WExpr.ArrayGet(array, index, layout.WType element), element) :: rest
            | I_ldsfld(_, field), _ when field.DeclaringTypeRef.FullName = "System.IO.Path" ->
                let value =
                    match field.Name with
                    | "PathSeparator" -> ':'
                    | _ -> '/' // the directory separators, and the one after a volume

                (i32 (int value), returns.Head) :: stack
            | I_ldsfld(_, field), _ when field.DeclaringTypeRef.FullName = "System.IO.TextWriter" && field.Name = "Null" ->
                (this.Library("TextWriters", "Null_", [], [ unitValue ]), returns.Head) :: stack
            | I_ldsfld(_, field), _ when field.DeclaringTypeRef.FullName = "System.Diagnostics.Stopwatch" && field.Name = "Frequency" ->
                (WExpr.Const(WConst.I64 1_000_000_000L), returns.Head) :: stack
            | I_ldsfld(_, field), _ when field.DeclaringTypeRef.FullName = "System.String" && field.Name = "Empty" ->
                (ir.Literal "", returns.Head) :: stack
            | I_ldsfld(_, field), _ when field.DeclaringTypeRef.FullName = "System.Boolean" ->
                (ir.Literal(if field.Name = "TrueString" then "True" else "False"), returns.Head) :: stack
            | AI_nop, _ -> stack
            | AI_add, _ -> numeric WBinaryOp.Add
            | AI_sub, _ -> numeric WBinaryOp.Sub
            | AI_mul, _ -> numeric WBinaryOp.Mul
            | AI_and, _ -> numeric WBinaryOp.And
            | AI_or, _ -> numeric WBinaryOp.Or
            | AI_xor, _ -> numeric WBinaryOp.Xor
            | AI_shl, _ -> numeric WBinaryOp.Shl
            | AI_shr, _ -> numeric WBinaryOp.ShrS
            | AI_shr_un, _ -> numeric WBinaryOp.ShrU
            | AI_ceq, _ -> comparison WCompareOp.Eq
            | AI_clt, _ -> comparison WCompareOp.LtS
            | AI_clt_un, _ -> comparison WCompareOp.LtU
            | AI_cgt, _ -> comparison WCompareOp.GtS
            | AI_cgt_un, _ -> comparison WCompareOp.GtU
            | AI_ldnull, _ -> (WExpr.Const(WConst.Null WType.AnyRef), g.obj_ty_ambivalent) :: stack
            | I_ldlen, (array, _) :: rest -> (WExpr.ArrayLen array, g.int32_ty) :: rest
            | AI_conv _, (value, ty) :: rest ->
                match returns with
                | [ target ] -> (ops.Convert(m, layout.Shape target, layout.Shape ty, value), target) :: rest
                | _ -> stack
            | I_ldelem_any _, (index, _) :: (array, ty) :: rest ->
                let element = destArrayTy g ty
                (WExpr.ArrayGet(array, index, layout.WType element), element) :: rest
            | I_stelem_any _, (value, _) :: (index, _) :: (array, _) :: rest ->
                (effect (WExpr.ArraySet(array, index, value)), g.unit_ty) :: rest
            | I_throw, (exn, _) :: rest -> (WExpr.Throw exn, g.unit_ty) :: rest
            | I_isinst _, (value, _) :: rest ->
                let target = returns.Head

                let cast =
                    ir.Bind(
                        value,
                        fun value ->
                            let wanted = layout.WType target

                            let cast =
                                if this.IsReferenceToObject value && not (layout.Shape target).IsObject then
                                    this.Unbox(target, value)
                                elif exprWType value = wanted then
                                    value
                                else
                                    WExpr.Cast(value, wanted)

                            WExpr.If(this.TypeTest(value, target, m), cast, defaultOf wanted, wanted)
                    )

                (cast, target) :: rest
            | _ -> unsupported m "the IL instruction %A" instruction

        match List.fold step pushed instructions with
        | (value, _) :: _ -> value
        | [] ->
            ignore resultType
            unitValue

    /// The place an address points to: what reads it, and how it is written.  The address is rewritten to the expression
    /// that reads the variable; the shape of what that compiles to says where a value is stored.  What a place is made of
    /// (an object, an array and an index) is computed once
    member private this.Place(env: Env, address: Expr, use': WExpr * (WExpr -> WExpr) -> WExpr) : WExpr =
        let inner = notTail env

        let rec writable (read: WExpr) =
            match read with
            // what runs before the place is reached, as the initialiser of a static field
            | WExpr.Sequence items -> andThen (List.take (items.Length - 1) items) (writable (List.last items))
            | Operands(operands, rebuild) ->
                ir.BindAll(
                    operands,
                    fun operands ->
                        let read = rebuild operands
                        use' (read, write read)
                )
            | _ -> unsupported address.Range "this address"

        let read (e: Expr) = writable (this.Expr(inner, e))

        match stripDebugPoints address with
        // the check that a type is initialised, ahead of its static field
        | Expr.Sequential(first, rest, NormalSeq, _) ->
            andThen [ this.Expr(inner, first) ] (this.Place(env, rest, use'))
        | Expr.Op(TOp.LValueOp(LAddrOf _, vref), _, [], m) -> read (exprForValRef m vref)
        | Expr.Op(TOp.ValFieldGetAddr(field, _), types, target, m) ->
            read (Expr.Op(TOp.ValFieldGet field, types, target, m))
        | Expr.Op(TOp.RefAddrGet _, [ element ], [ cell ], m) -> read (mkRefCellGet g m element cell)
        | Expr.Op(TOp.ILAsm([ I_ldelema _ ], [ element ]), _, [ array; index ], _) ->
            let element = layout.WType(instType env.Types (destByrefTy g element))
            writable (WExpr.ArrayGet(this.Expr(inner, array), this.Expr(inner, index), element))
        | Expr.Val(vref, _, m) when isByrefTy g vref.Type ->
            read (Expr.Op(TOp.LValueOp(LByrefGet, vref), [], [], m))
        | _ -> unsupported address.Range "this address"

    /// `Interlocked` and `Volatile`.  There is one thread, so each reads and writes one place with nothing in between
    member private this.Atomic(env: Env, name: string, address: Expr, operands: Expr list, m: range) : WExpr =
        this.Place(
            env,
            address,
            fun (read, write) ->
                let ty = exprWType read

                ir.BindAll(
                    [ for e in operands -> this.Expr(notTail env, e) ],
                    fun operands ->
                        ir.Bind(
                            read,
                            fun previous ->
                                // the new value is stored and returned
                                let advance op (by: WExpr) =
                                    ir.Bind(binary op ty previous by, fun next -> andThen [ write next ] next)

                                // the value is stored and the old one returned
                                let replace value = andThen [ write value ] previous

                                let one = if ty = WType.I64 then i64 1L else i32 1

                                // .NET compares floating point numbers by their bits and references by identity
                                let same (a: WExpr) (b: WExpr) =
                                    let bits op ty x = WExpr.Unary(op, x, ty)

                                    match ty with
                                    | WType.F64 ->
                                        let bits = bits WUnaryOp.ReinterpretF64ToI64 WType.I64
                                        compare WCompareOp.Eq (bits a) (bits b)
                                    | WType.F32 ->
                                        let bits = bits WUnaryOp.ReinterpretF32ToI32 WType.I32
                                        compare WCompareOp.Eq (bits a) (bits b)
                                    | WType.Ref _ -> compare WCompareOp.RefEq a b
                                    | _ -> compare WCompareOp.Eq a b

                                match name, operands with
                                | "Read", [] -> previous
                                | "Write", [ value ] -> effect (write value)
                                | "Increment", [] -> advance WBinaryOp.Add one
                                | "Decrement", [] -> advance WBinaryOp.Sub one
                                | "Add", [ value ] -> advance WBinaryOp.Add value
                                | "Exchange", [ value ] -> replace value
                                | "And", [ value ] -> replace (binary WBinaryOp.And ty previous value)
                                | "Or", [ value ] -> replace (binary WBinaryOp.Or ty previous value)
                                | "CompareExchange", [ value; comparand ] ->
                                    let store =
                                        WExpr.If(same previous comparand, write value, WExpr.Nop, WType.Void)

                                    andThen [ store ] previous
                                | _ -> unsupported m "%s with these arguments" name
                        )
                )
        )

    /// The .NET methods that F# code reaches directly
    member private this.Method(env: Env, method: ILMethodRef, arguments: Expr list, result: TType, m: range) : WExpr =
        let inner = notTail env
        let method, arguments = withoutCulture g method arguments
        let written arguments consume = this.Written(env, method.ArgTypes, arguments, consume, m)

        let ended (text: WExpr) =
            if method.Name = "WriteLine" then
                this.Joined [ text; ir.Literal "\n" ]
            else
                text

        match method.DeclaringTypeRef.FullName, method.Name, arguments with
        | "System.Console", ("Write" | "WriteLine"), values ->
            written values (fun text -> this.Runtime("write", [ i32 1; ended text ]))
        | ("System.IO.TextWriter" | "System.IO.StringWriter" | "System.IO.StreamWriter"),
          ("Write" | "WriteLine"),
          writer :: values ->
            ir.Bind(
                this.Expr(inner, writer),
                fun writer ->
                    written values (fun text -> this.Library("TextWriters", "append", [], [ writer; ended text ]))
            )
        | ("System.Threading.Interlocked" | "System.Threading.Volatile"), name, address :: operands ->
            this.Atomic(env, name, address, operands, m)
        | "System.Threading.Interlocked", ("MemoryBarrier" | "MemoryBarrierProcessWide"), [] -> unitValue
        | "System.String", "Format", values -> written values id
        | "System.Text.StringBuilder", "AppendFormat", builder :: values ->
            ir.Bind(
                this.Expr(inner, builder),
                fun builder ->
                    written values (fun text -> this.Library("StringBuilders", "Append_s", [], [ builder; text ]))
            )
        | _ -> this.PlainMethod(env, method, arguments, result, m)

    member private this.PlainMethod
        (env: Env, method: ILMethodRef, arguments: Expr list, result: TType, m: range)
        : WExpr =
        let inner = notTail env
        // `System.Array`'s methods take any array as their base class; here each keeps its own type
        let arguments =
            if method.DeclaringTypeRef.FullName = "System.Array" then
                List.map stripCoerce arguments
            else
                arguments

        // out parameters: the variable whose address is passed gets a reference cell for the call
        let outs =
            [
                let receivers = arguments.Length - method.ArgTypes.Length

                for i, e in List.indexed arguments do
                    match stripDebugPoints e with
                    | Expr.Op(TOp.LValueOp(LAddrOf _, vref), _, [], _) when i >= receivers ->
                        match method.ArgTypes[i - receivers] with
                        | ILType.Byref _ -> yield i, vref
                        | _ -> ()
                    | _ -> ()
            ]

        match outs with
        | (at, vref) :: _ when not (isRefCellTy g (this.TypeOf(env, arguments[at]))) ->
            let cellType = mkRefCellTy g (this.Instantiate(env, vref.Type))
            let wcell = layout.WType cellType
            let cellName = ir.Fresh "out"
            let cell = WExpr.LocalGet(cellName, wcell)
            let element = layout.WType(this.Instantiate(env, vref.Type))
            let current = this.Expr(inner, exprForValRef m vref)
            let call = this.Call(env, method, arguments, Some(at, cellType, cell), result, m)

            WExpr.Let(
                cellName,
                WExpr.StructNew(layout.RecordType(this.RefCell(cellType, m)), [ current ], wcell),
                ir.Bind(
                    call,
                    fun returned -> andThen [ this.Store(env, vref, WExpr.StructGet(cell, 0, element)) ] returned
                )
            )
        | _ -> this.Call(env, method, arguments, None, result, m)

    /// `replaced`: an argument that stands for another, with its type and value
    member private this.Call
        (env: Env, method: ILMethodRef, arguments: Expr list, replaced: (int * TType * WExpr) option, result: TType, m: range)
        : WExpr =
        let inner = notTail env

        // the receiver of a method of a struct, or of a type parameter, is passed by address: the value is meant.  A
        // `byref` handed on to an argument is its cell, as an `out` parameter of the library takes one
        let receivers = arguments.Length - method.ArgTypes.Length

        let types =
            [
                for i, e in List.indexed arguments ->
                    let ty = this.TypeOf(env, e)

                    if not (isByrefTy g ty) then ty
                    elif i >= receivers && (this.CellOfExpr(env, e)).IsSome then mkRefCellTy g (destByrefTy g ty)
                    else destByrefTy g ty
            ]

        let values =
            arguments
            |> List.mapi (fun i e ->
                match replaced with
                | Some(at, _, value) when at = i -> value
                | _ ->
                    match this.CellOfExpr(env, e) with
                    | ValueSome(cell, element) when i < receivers -> WExpr.StructGet(cell, 0, element)
                    | _ -> this.Expr(inner, e))

        let types =
            match replaced with
            | Some(at, ty, _) -> types |> List.updateAt at ty
            | None -> types

        let owner = method.DeclaringTypeRef.FullName

        let newException kind (message: WExpr) =
            let exn = layout.ExceptionType
            WExpr.StructNew(exn, [ i32 kind; message ], WType.Ref(exn, true))

        match owner, method.Name, values with
        | "System.Object", ".ctor", [] -> unitValue
        | "System.Object", "GetHashCode", [ value ] -> ops.Hash(m, types.Head, value)
        | "System.String", "Concat", _ when types |> List.forall (isStringTy g) ->
            let strings = layout.ArrayTypeOf stringType

            this.Runtime("concatAll", [ WExpr.ArrayNewFixed(strings, values, WType.Ref(strings, true)) ])
        | "System.String", "Concat", [ parts ] when isArray1DTy g types[0] && isStringTy g (destArrayTy g types[0]) ->
            this.Runtime("concatAll", [ parts ])
        // a number's own `ToString()`: asked with the invariant culture, it comes here without it
        | ("System.SByte" | "System.Byte" | "System.Int16" | "System.UInt16" | "System.Int32" | "System.UInt32" | "System.Int64" | "System.UInt64" | "System.Single" | "System.Double" | "System.Char" | "System.Boolean"),
          "ToString",
          [ value ] when method.ArgTypes.IsEmpty -> printer.Text(m, types.Head, value)
        // `n.ToString "D5"`: what the hole `{n:D5}` of an interpolated string writes
        | ("System.SByte" | "System.Byte" | "System.Int16" | "System.UInt16" | "System.Int32" | "System.Int64" | "System.UInt32" | "System.UInt64" | "System.Double" | "System.Single"),
          "ToString",
          [ value; _ ] when (literalString arguments.Tail.Head).IsSome ->
            let hole: Format.Hole =
                {
                    Kind = 'P'
                    Flags = 0
                    Width = 0
                    Precision = None
                    Net = (literalString arguments.Tail.Head).Value
                }

            this.Hole(hole, types.Head, value, m)
        | _ when (this.MethodModule(method, types)).IsSome ->
            this.LibraryMethod((this.MethodModule(method, types)).Value, method, types, result, values, m)
        // a read-only span of characters is its text, asked through `Object.ToString` too
        | ("System.Object" | "System.ValueType"), "ToString", [ value ] when
            (match stripTyEqns g types.Head with
             | TType_app(tcref, [ element ], _) -> fullName tcref = "System.ReadOnlySpan`1" && typeEquiv g element g.char_ty
             | _ -> false)
            ->
            this.Library("Spans", "ToString_", [], [ value ])
        | ("System.Object" | "System.ValueType"), "ToString", [ value ] -> printer.Text(m, types.Head, value)
        // `x.CompareTo y` of a number or a string is `compare x y`
        | ("System.SByte" | "System.Byte" | "System.Int16" | "System.UInt16" | "System.Int32" | "System.UInt32" | "System.Int64" | "System.UInt64" | "System.Char" | "System.Boolean" | "System.String"),
          "CompareTo",
          [ value; other ] ->
            let ty = if isByrefTy g types.Head then destByrefTy g types.Head else types.Head
            ops.Order(m, ty, value, other)
        | _, "Invoke", _ when (layout.DelegateTy types.Head).IsSome ->
            this.InvokeDelegate(env, values.Head, (layout.DelegateTy types.Head).Value, arguments.Tail, m)
        | "System.Object", "Equals", [ a; b ] -> ops.Equal(m, types.Head, a, b)
        | "System.Object", "ReferenceEquals", [ _; _ ] ->
            // the values themselves, not what their coercion to `obj` would wrap them in
            let values = [ for e in arguments -> this.Expr(inner, this.Unboxed e) ]
            let a, b = values[0], values[1]

            match exprWType a, exprWType b with
            | WType.Ref _, WType.Ref _ -> compare WCompareOp.RefEq a b
            // a number is boxed anew each time, so it is never the same object as anything
            | _ -> andThen [ effect a; effect b ] (i32 0)
        | "System.Numerics.BitOperations", ("LeadingZeroCount" | "TrailingZeroCount" | "PopCount"), [ x ] ->
            let count =
                match method.Name with
                | "LeadingZeroCount" -> WUnaryOp.Clz
                | "TrailingZeroCount" -> WUnaryOp.Ctz
                | _ -> WUnaryOp.Popcnt

            match exprWType x with
            | WType.I64 -> WExpr.Unary(WUnaryOp.WrapI64, WExpr.Unary(count, x, WType.I64), WType.I32)
            | _ -> WExpr.Unary(count, x, WType.I32)
        | _, _, instance :: arguments when
            method.CallingConv.IsInstance
            && (isInterfaceTy g types.Head || owner = "System.IDisposable")
            && not (this.IsSequence types.Head)
            ->
            // a value of a type parameter constrained to the interface is not one yet
            let declaring = if isInterfaceTy g types.Head then layout.Key types.Head else owner
            let instance = this.Box(types.Head, instance)
            // the slot is the method's, not the argument's: a class instance given for an `obj` parameter is an `obj`
            let parameters =
                [ for i, value in List.indexed arguments ->
                    match List.tryItem i method.ArgTypes with
                    | Some(ILType.Boxed spec) when spec.TypeRef.FullName = "System.Object" -> WType.AnyRef
                    | _ -> exprWType value ]

            let slot = this.ObjectSlot(declaring, method.Name, parameters, layout.WType result)

            // a method that takes unit has no argument in .NET, and one here
            let slot, arguments =
                if arguments.IsEmpty then
                    { slot with Parameters = [ WType.I32 ] }, [ unitValue ]
                else
                    slot, arguments

            objects.Dispatch(slot, instance, arguments, false)
        // also on what a flexible parameter `#seq<'T>` turned out to be: the instance has the list or the array itself
        | "System.Collections.Generic.IEnumerable`1", "GetEnumerator", [ source ] when (this.ElementOf types.Head).IsSome ->
            let element = (this.ElementOf types.Head).Value
            this.Library("Sequences", "getEnumerator", [ element ], [ this.Adapt(source, types.Head, mkSeqTy g element) ])
        // one thread: there is nothing to lock out or to order, and nothing is finalised
        | "System.Threading.Monitor", ("Enter" | "Exit"), [ gate ]
        | "System.GC", "SuppressFinalize", [ gate ] -> effect gate
        | "System.Threading.Thread", "MemoryBarrier", [] -> unitValue
        | "System.String", "get_Length", [ text ] -> WExpr.ArrayLen text
        | "System.Collections.Generic.KeyValuePair`2", ("get_Key" | "get_Value"), [ pair ] ->
            WExpr.StructGet(pair, (if method.Name = "get_Key" then 0 else 1), layout.WType result)
        | ("System.Math" | "System.MathF"),
          ("Sin" | "Cos" | "Tan" | "Asin" | "Acos" | "Atan" | "Atan2" | "Sinh" | "Cosh" | "Tanh" | "Exp" | "Log10" | "Log2" | "Pow"),
          _ -> this.Elementary(m, method.Name, List.zip types values, result)
        | "System.Math", "Log", [ x ] -> this.Runtime("Log", [ x ])
        | "System.Math", "Log", [ x; b ] -> this.Runtime("LogBase", [ x; b ])
        | ("System.Math" | "System.MathF"), "Round", [ x ] when isFloating x -> WExpr.Unary(WUnaryOp.Nearest, x, exprWType x)
        | "System.Math", "Round", [ x; digits ] when exprWType x = WType.F64 && exprWType digits = WType.I32 ->
            this.Runtime("RoundDigits", [ x; digits ])
        | "System.Math", "Sign", [ x ] -> this.Sign(m, types[0], x)
        | ("System.Math" | "System.MathF"), ("Abs" | "Min" | "Max"), _ ->
            this.Primitive(env, "Operators", method.Name.ToLowerInvariant(), [], types, result, values, m)
        | ("System.Math" | "System.MathF"), "Sqrt", [ x ] when isFloating x -> WExpr.Unary(WUnaryOp.Sqrt, x, exprWType x)
        | ("System.Math" | "System.MathF"), "Floor", [ x ] when isFloating x -> WExpr.Unary(WUnaryOp.Floor, x, exprWType x)
        | ("System.Math" | "System.MathF"), "Ceiling", [ x ] when isFloating x ->
            WExpr.Unary(WUnaryOp.Ceil, x, exprWType x)
        | ("System.Math" | "System.MathF"), "Truncate", [ x ] when isFloating x ->
            WExpr.Unary(WUnaryOp.Trunc, x, exprWType x)
        | "System.Convert",
          ("ToByte" | "ToSByte" | "ToInt16" | "ToUInt16" | "ToInt32" | "ToUInt32" | "ToInt64" | "ToUInt64" | "ToSingle" | "ToDouble" | "ToChar" | "ToBoolean"),
          [ value ] -> this.Converted(m, types.Head, result, value, None)
        | "System.Convert", ("ToByte" | "ToSByte" | "ToInt16" | "ToUInt16" | "ToInt32" | "ToUInt32" | "ToInt64" | "ToUInt64"), [ text; radix ] when
            isStringTy g types.Head
            ->
            this.Converted(m, types.Head, result, text, Some radix)
        | "System.Globalization.CultureInfo", "get_InvariantCulture", [] -> defaultOf WType.AnyRef
        | "System.BitConverter", "SingleToInt32Bits", [ x ] -> WExpr.Unary(WUnaryOp.ReinterpretF32ToI32, x, WType.I32)
        | "System.BitConverter", "Int32BitsToSingle", [ x ] -> WExpr.Unary(WUnaryOp.ReinterpretI32ToF32, x, WType.F32)
        | "System.BitConverter", "DoubleToInt64Bits", [ x ] -> WExpr.Unary(WUnaryOp.ReinterpretF64ToI64, x, WType.I64)
        | "System.BitConverter", "Int64BitsToDouble", [ x ] -> WExpr.Unary(WUnaryOp.ReinterpretI64ToF64, x, WType.F64)
        | "System.BitConverter", "GetBytes", [ x ] -> this.BytesOf(m, types[0], x)
        | "System.BitConverter",
          ("ToBoolean" | "ToChar" | "ToInt16" | "ToUInt16" | "ToInt32" | "ToUInt32" | "ToInt64" | "ToUInt64" | "ToSingle" | "ToDouble"),
          [ bytes; at ] -> this.OfBytes(m, result, bytes, at)
        | "System.BitConverter", "ToString", [ bytes ] -> this.Runtime("hexOfBytes", [ bytes ])
        | "System.String", "get_Chars", [ text; index ] -> WExpr.ArrayGet(text, index, WType.I32)
        | "System.Array", "get_Length", [ array ] -> WExpr.ArrayLen array
        // `list.AddRange array` takes the array as a span since .NET 9
        | "System.ReadOnlySpan`1", "op_Implicit", [ array ] when isArray1DTy g types[0] -> array
        | "System.Collections.Generic.CollectionExtensions", "AddRange", [ list; span ] ->
            let element = List.head (argsOfAppTy g types[1])
            let items = this.Library("ArrayModule", "toSeq", [ element ], [ span ])
            this.Library("ResizeArrays", "AddRange_q", [ element ], [ list; items ])
        // overlapping ranges are copied as if through a buffer, as `array.copy` does
        | "System.Array", "Copy", [ source; target; count ] -> effect (WExpr.ArrayCopy(target, i32 0, source, i32 0, count))
        | "System.Array", "Copy", [ source; sourceIndex; target; targetIndex; count ] ->
            ir.BindAll(
                values,
                fun values ->
                    match values with
                    | [ source; sourceIndex; target; targetIndex; count ] ->
                        effect (WExpr.ArrayCopy(target, targetIndex, source, sourceIndex, count))
                    | _ -> unsupported m "Array.Copy"
            )
        | "System.Array", "Clear", [ array; start; count ] ->
            let element = destArrayTy g types[0]
            this.Library("ArrayModule", "fill", [ element ], [ array; start; count; defaultOf (layout.WType element) ])
        | _, "get_Message", [ exn ] when owner = "System.Exception" || Kind.constructed.ContainsKey owner ->
            WExpr.StructGet(exn, 1, stringType)
        // a cause is computed and not kept: there is no `InnerException` to read it from
        | _, ".ctor", [ message; cause ] when Kind.constructed.ContainsKey owner && not (isStringTy g types[1]) ->
            andThen [ effect cause ] (newException (fst Kind.constructed[owner]) message)
        // of one string, these take the name of what is wrong and not the message
        | "System.ArgumentNullException", ".ctor", [ parameter ] ->
            newException Kind.ArgumentNull (this.AboutParameter(ir.Literal "Value cannot be null.", parameter))
        | "System.ArgumentOutOfRangeException", ".ctor", [ parameter ] ->
            let message = ir.Literal "Specified argument was out of the range of valid values."
            newException Kind.ArgumentOutOfRange (this.AboutParameter(message, parameter))
        | "System.ObjectDisposedException", ".ctor", [ name ] ->
            let text = ir.Literal "Cannot access a disposed object.\nObject name: '"
            let parts = [ text; name; ir.Literal "'." ]
            let strings = layout.ArrayTypeOf stringType
            let message = this.Runtime("concatAll", [ WExpr.ArrayNewFixed(strings, parts, WType.Ref(strings, true)) ])
            newException Kind.ObjectDisposed message
        | "System.ArgumentException", ".ctor", [ message; parameter ] ->
            newException Kind.Argument (this.AboutParameter(message, parameter))
        | "System.ArgumentOutOfRangeException", ".ctor", [ parameter; message ] ->
            newException Kind.ArgumentOutOfRange (this.AboutParameter(message, parameter))
        | _, ".ctor", [] when Kind.constructed.ContainsKey owner ->
            let kind, message = Kind.constructed[owner]
            newException kind (ir.Literal message)
        | _, ".ctor", [ message ] when Kind.constructed.ContainsKey owner ->
            newException (fst Kind.constructed[owner]) message
        | _ ->
            ignore result
            unsupported m "the .NET method %s.%s" owner method.Name

    /// .NET's `message (Parameter 'name')`
    member private this.AboutParameter(message: WExpr, parameter: WExpr) : WExpr =
        let strings = layout.ArrayTypeOf stringType
        let parts = [ message; ir.Literal " (Parameter '"; parameter; ir.Literal "')" ]
        this.Runtime("concatAll", [ WExpr.ArrayNewFixed(strings, parts, WType.Ref(strings, true)) ])

    /// a function of the library's mathematics, on the arguments as doubles
    member private this.Elementary(m: range, name: string, arguments: (TType * WExpr) list, result: TType) : WExpr =
        let doubles =
            [
                for ty, value in arguments -> ops.Convert(m, Shape.Float64, layout.Shape ty, value)
            ]

        ops.Convert(m, layout.Shape result, Shape.Float64, this.Runtime(name, doubles))

    /// -1, 0 or 1
    member private this.Sign(m: range, ty: TType, value: WExpr) : WExpr =
        match layout.Shape ty with
        | Shape.Float32
        | Shape.Float64 as shape -> this.Runtime("Sign", [ ops.Convert(m, Shape.Float64, shape, value) ])
        | shape ->
            ir.Bind(
                value,
                fun value ->
                    let zero = if shape.WFloat = WType.I64 || exprWType value = WType.I64 then i64 0L else i32 0
                    let positive = ops.Relation(m, "op_GreaterThan", ty, value, zero)
                    let negative = ops.Relation(m, "op_LessThan", ty, value, zero)
                    binary WBinaryOp.Sub WType.I32 positive negative
            )

    // ── the program ──────────────────────────────────────────────────────────

    member private this.Declare(contents: ModuleOrNamespaceContents, isLibrary: bool) =
        match contents with
        | TMDefs definitions -> definitions |> List.iter (fun d -> this.Declare(d, isLibrary))
        | TMDefRec(tycons = tycons; bindings = bindings) ->
            // another file sees a type as the signature shows it: without what it hides.  Here it is the type itself
            for tycon in tycons do
                redirected[fullName (mkLocalEntityRef tycon)] <- mkLocalEntityRef tycon

            // types of the library that stand for types of .NET and FSharp.Core
            if isLibrary then
                for tycon in tycons do
                    for own, name in standsFor do
                        if own = tycon.LogicalName then
                            redirected[name] <- mkLocalEntityRef tycon

            for binding in bindings do
                match binding with
                | ModuleOrNamespaceBinding.Binding(TBind(_, value, _) as binding) ->
                    addressed g boxed value
                    this.DeclareBinding(binding, isLibrary)
                | ModuleOrNamespaceBinding.Module(_, contents) -> this.Declare(contents, isLibrary)
        | TMDefLet((TBind(_, value, _) as binding), _) ->
            addressed g boxed value
            this.DeclareBinding(binding, isLibrary)
        | TMDefDo(e, _) ->
            addressed g boxed e

            if not isLibrary then
                initialisers.Add(fun () ->
                    if mode = Start.Evaluate then
                        WExpr.Nop
                    else
                        effect (this.Expr(this.EmptyEnv, e)))
        | TMDefOpens _ -> ()

    member private this.DeclareBinding(TBind(v, value, _), isLibrary: bool) =
        let typars, (groups, body) = parts value

        let self, baseVal = receivers value

        let fn =
            {
                Val = v
                Typars = typars
                Groups = groups
                Body = body
                Captures = []
                IsLocal = false
                Enclosing = []
                Base = baseVal
            }

        // a constructor fills an object it is given: the primary one names it, a `new` written out in a class does not
        let marked (attribute: string) =
            v.Attribs
            |> List.exists (fun (Attrib(tcref, _, _, _, _, _, _)) -> fullName tcref = attribute)

        let constructs =
            match v.MemberInfo with
            | Some info when info.MemberFlags.MemberKind = SynMemberKind.Constructor ->
                self
                |> Option.orElseWith (fun () ->
                    let built = tyOfExpr g body

                    match tryTcrefOfAppTy g built with
                    | ValueSome tcref when isClass tcref -> Some(fst (mkCompGenLocal v.Range "this" built))
                    | _ -> None)
            | _ -> None

        let container =
            match v.TryDeclaringEntity with
            | Parent entity -> shortName (fullName entity)
            | ParentNone -> ""

        if v.LogicalName = ".cctor" && not isLibrary then
            // the static state of a type: set where the type is declared, as for the values of a module
            functions[identity g v] <- fn

            match v.TryDeclaringEntity with
            // a generic type has a state for each of its instances, made when it is first used
            | Parent entity when not typars.IsEmpty -> genericStatics[entity.Deref.Stamp] <- fn
            | _ ->
                initialisers.Add(fun () ->
                    if mode = Start.Evaluate then
                        WExpr.Nop
                    else
                        effect ((this.CalleeOf(this.EmptyEnv, fn, [])).Invoke false [ unitValue ]))
        elif isLibrary && container = "Wasm" then
            machine[identity g v] <- v.LogicalName
        elif constructs.IsSome then
            constructors[identity g v] <- { fn with Groups = [ constructs.Value ] :: groups }
        else
            functions[identity g v] <- fn

            if not isLibrary then
                declared.Add fn

                if marked inPlaceAttribute then
                    let throughSlot =
                        match v.MemberInfo with
                        | Some info -> info.MemberFlags.IsOverrideOrExplicitImpl || info.MemberFlags.IsDispatchSlot
                        | None -> false

                    // anything else would be accepted and never looked at
                    if fn.Groups.IsEmpty || v.ShouldInline || throughSlot then
                        this.Misplaced v
                    else
                        this.Marked v

                if marked guardAttribute then
                    guards.Add fn

                if marked comptimeAttribute then
                    if not groups.IsEmpty || not typars.IsEmpty then
                        unsupported v.Range "[<Comptime>] on a function; it marks a value"

                    hasComptime <- true

            if isLibrary then
                library[struct (container, v.LogicalName)] <- fn

                // `FSharpMap__get_Count` or `FSharpSet_op_Addition` of a module of `fsharp-wasm-core` is that member of
                // the type, as its front end names it; a module for the type here goes first
                let memberOf = typeMember.Match v.LogicalName

                if memberOf.Success then
                    library.TryAdd(struct (memberOf.Groups[1].Value, memberOf.Groups[2].Value), fn) |> ignore

                if groups.IsEmpty && typars.IsEmpty then
                    libraryValues[identity g v] <- fn
            elif ValHasWellKnownAttribute g WellKnownValAttributes.EntryPointAttribute v then
                entryPoint <- Some fn
            elif groups.IsEmpty && typars.IsEmpty then
                let comptime = marked comptimeAttribute

                if not comptime then
                    runtimeValues[identity g v] <- v

                initialisers.Add(fun () -> this.Initialiser(v, body, comptime))

    /// sets a module value of the program; a `Comptime` value is computed, written down or put together
    member private this.Initialiser(v: Val, body: Expr, comptime: bool) : WExpr =
        let ty = tyOfExpr g body
        let fail what = unsupported v.Range "%s: %s" v.DisplayName what

        let set (value: unit -> WExpr) =
            let value = value ()
            WExpr.GlobalSet(this.ValueGlobal(v, layout.WType ty), value)

        let compiled () = this.Expr(this.EmptyEnv, body)

        match mode, computed with
        | Start.Evaluate, _ when comptime ->
            let computation = set compiled
            let value = WExpr.GlobalGet(this.ValueGlobal(v, layout.WType ty), layout.WType ty)
            WExpr.Sequence [ computation; writer.Value.Write(ty, value); WExpr.Nop ]
        | Start.Evaluate, _ -> WExpr.Nop
        | Start.Program, Some _ when comptime -> set (fun () -> reader.Value.Read ty)
        | _ -> set compiled

    member private _.Attempt(work: unit -> 'T, instead: 'T) : 'T =
        match survey with
        | None -> work ()
        | Some report ->
            try
                work ()
            with
            | Unsupported(what, range) as error ->
                report range what
                instead
            | error ->
                report noRange $"internal: {error.GetType().Name}: {error.Message}"
                instead

    member private this.Drain() =
        while pending.Count > 0 do
            this.Attempt(pending.Dequeue(), ())

    /// whether the program declares guards, known once its files are declared
    /// the cons cells whose tail is only written while the list is built, before anything sees it
    member _.GrowsOnly = growsOnly

    /// the compiled functions that are to run in place
    member _.InPlace = List.ofSeq inPlace

    member private _.Marked(v: Val) = marked.Add v.Stamp |> ignore
    member private _.Misplaced(v: Val) = misplaced.Add v

    member _.MisplacedInPlace = List.ofSeq misplaced

    /// the position of an array access, marked where the build proved it inside and the proof is trusted
    member private _.Position(index: WExpr, m: range) =
        match trusted with
        | Some proven when proven.Contains(Contracts.span m) -> WExpr.Call(Contracts.InBounds, [ index ], WType.I32)
        | _ -> index

    member _.HasGuards = guards.Count > 0

    member _.HasComptime = hasComptime

    /// A guard holds for every value of its parameters: they are tried in turn, and the first that fails is named
    member private this.CheckGuard(fn: Function) : WExpr =
        let where = $"{Path.GetFileName fn.Val.Range.FileName}:{fn.Val.Range.StartLine}"
        let parameters = List.concat fn.Groups

        if parameters.IsEmpty || not fn.Typars.IsEmpty || not (isBoolTy g (tyOfExpr g fn.Body)) then
            unsupported fn.Val.Range "a guard that is not a function to bool without type parameters"

        let domains =
            [
                for v in parameters ->
                    match Domain.ofType g layout v.Type with
                    | Ok domain -> domain
                    | Error why -> unsupported v.Range "a guard over %s: %s" v.DisplayName why
            ]

        let cases = domains |> List.fold (fun total d -> min (Domain.Limit + 1L) (total * d.Size)) 1L

        if cases > Domain.Limit then
            unsupported fn.Val.Range "a guard with more than %d cases" Domain.Limit

        let name = ir.Fresh "case"
        let case = WExpr.LocalGet(name, WType.I32)

        // the parameters are the digits of the case number
        let values =
            domains
            |> List.mapFold
                (fun (stride: int64) d ->
                    let shifted = binary WBinaryOp.DivS WType.I32 case (i32 (int stride))
                    d.At(binary WBinaryOp.RemS WType.I32 shifted (i32 (int d.Size))), stride * d.Size)
                1L
            |> fst

        let check (values: WExpr list) =
            let shown =
                [
                    for v, value in List.zip parameters values do
                        if not (isUnitTy g v.Type) then
                            v.Type, value
                ]

            let counterexample = printer.Applied(fn.Val.Range, fn.Val.DisplayName, shown)

            let report =
                this.Runtime(
                    "concatAll",
                    [
                        let strings = layout.ArrayTypeOf stringType

                        WExpr.ArrayNewFixed(
                            strings,
                            [ ir.Literal "guard does not hold: "; counterexample; ir.Literal $" ({where})" ],
                            WType.Ref(strings, true)
                        )
                    ]
                )

            let callee = this.CalleeOf(this.EmptyEnv, fn, [])

            WExpr.If(
                callee.Invoke false values,
                WExpr.Assign(name, add case (i32 1)),
                WExpr.Sequence
                    [
                        this.Runtime("writeLine", [ i32 2; report ])
                        WExpr.Assign("exitCode", i32 1)
                        WExpr.Assign(name, i32 (int cases))
                    ],
                WType.Void
            )

        WExpr.LetMut(
            name,
            i32 0,
            this.Loop(
                (fun () -> compare WCompareOp.LtS case (i32 (int cases))),
                [ ir.BindAll(values, check) ]
            )
        )

    /// The files of the library first, then those of the program, in compilation order
    member this.Program(files: (CheckedImplFile * bool) list, start: Start) : WModule =
        mode <- start

        for CheckedImplFile(contents = contents), isLibrary in files do
            this.Declare(contents, isLibrary)

        let initialised = [ for make in initialisers -> this.Attempt(make, WExpr.Nop) ]

        // generic functions are compiled for `int`
        // and so is what is marked `[<InPlace>]`: it is checked whether the program calls it or not
        for fn in declared do
            if (survey.IsSome || marked.Contains fn.Val.Stamp) && not fn.Groups.IsEmpty && not fn.Val.IsCompilerGenerated then
                // any type will do, except where the parameter says of what it has to be one
                let numbers = [ for typar in fn.Typars -> typar, g.int32_ty ]

                let stands (typar: Typar) =
                    typar.Constraints
                    |> List.tryPick (function
                        | TyparConstraint.CoercesTo(ty, _) -> Some(instType numbers ty)
                        | _ -> None)
                    |> Option.defaultValue g.int32_ty

                let types = [ for typar in fn.Typars -> typar, stands typar ]
                this.Attempt((fun () -> this.Instance(fn, types) |> ignore), ())

        let exitCode = WExpr.LocalGet("exitCode", WType.I32)

        let main =
            match start, entryPoint with
            | Start.Guards, _ -> [ for fn in guards -> this.Attempt((fun () -> this.CheckGuard fn), WExpr.Nop) ]
            | Start.Evaluate, _ -> []
            | Start.Program, None -> []
            | Start.Program, Some fn ->
                let callee = this.CalleeOf(this.EmptyEnv, fn, [])

                let invoke () =
                    let argv = this.Library("Environments", "arguments", [], [ unitValue ])
                    WExpr.Assign("exitCode", callee.Invoke false [ argv ])

                [ this.Attempt(invoke, WExpr.Nop) ]

        let handler =
            let exnType = WType.Ref(layout.ExceptionType, true)
            let exn = WExpr.LocalGet("uncaught", exnType)

            WExpr.Let(
                "uncaught",
                WExpr.Cast(WExpr.GlobalGet("$fsharp_exn_carrier", WType.AnyRef), exnType),
                WExpr.Sequence
                    [
                        this.Runtime(
                            "unhandled",
                            [ WExpr.StructGet(exn, 0, WType.I32); WExpr.StructGet(exn, 1, stringType) ]
                        )
                        WExpr.Nop
                    ]
            )

        objects.Complete(fun () -> this.Drain())

        // what the build computes can only use what exists when the program is built
        if start = Start.Evaluate then
            for KeyValue(key, v) in runtimeValues do
                if values.ContainsKey key then
                    unsupported v.Range "a Comptime value depends on %s, which is computed when the program runs" v.DisplayName

        let run =
            WExpr.TryCatch(
                WExpr.Sequence(List.ofSeq libraryInits @ initialised @ main @ [ WExpr.Nop ]),
                Some("exn", handler),
                None,
                WType.Void
            )

        // `proc_exit` comes after the handler: a host may implement it by throwing, which `catch_all` would catch
        let exit =
            WExpr.If(exitCode, WExpr.Call("proc_exit", [ exitCode ], WType.Void), WExpr.Nop, WType.Void)

        let start =
            WExpr.Sequence(ir.ConstantInits @ [ WExpr.LetMut("exitCode", i32 0, WExpr.Sequence [ run; exit ]) ])

        ir.AddFunction("_start", [], WType.Void, start)

        let import name parameters result =
            {
                ModuleName = "wasi_snapshot_preview1"
                Name = name
                CallName = name
                Desc = ImportFunc(parameters, result)
            }

        let carrier =
            {
                Name = "$fsharp_exn_carrier"
                Type = WType.AnyRef
                Init = WExpr.Const(WConst.Null WType.AnyRef)
                Mutable = true
                Exported = false
            }

        { WModule.Empty with
            Types = layout.Types
            Imports =
                [
                    import "proc_exit" [ WType.I32 ] WType.Void
                    for KeyValue(call, (name, parameters)) in hostCalls do
                        if calledHost.Contains call then
                            import name parameters WType.I32
                ]
            Functions = ir.Functions
            Globals = carrier :: ir.Globals
            // WASI wants the memory exported; the binary encoder exports exactly what is listed here
            Exports =
                [
                    {
                        InternalName = "_start"
                        ExportName = "_start"
                        Kind = ExportFunc
                    }
                    {
                        InternalName = "0"
                        ExportName = "memory"
                        Kind = ExportMemory
                    }
                ]
            Tags = [ { Name = "fsharp"; ParamTypes = [] } ]
            HasLinearMemory = true
        }
