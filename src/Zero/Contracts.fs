/// Refinements: what a function requires of its arguments and promises of its result, written as ordinary F#
/// (`requires`, `ensures` and `check` of `FSharp.Zero.Contracts`) and proven when the program is built.
///
/// A record may promise something of all its values, its invariant: a member whose body is `invariant (condition)`.  It
/// is proven wherever the record is made and known wherever a value of its type is met.
///
/// What is known at a point of a program: the conditions of the branches taken to it, the definitions of the values
/// it names, and the promises of what was called.  Only what cannot change is known: a mutable value or field is
/// anything at each read.  Arithmetic counts as that of the integers only where it is proven not to wrap around.
module internal FSharp.Zero.Wasm.Contracts

open System
open System.Collections.Generic
open FSharp.Compiler.TcGlobals
open FSharp.Compiler.Text
open FSharp.Compiler.TypedTree
open FSharp.Compiler.TypedTreeOps
open FSharp.Zero.Wasm.Layout
open FSharp.Zero.Wasm.Symbols
open FSharp.Zero.Wasm.Prover

[<NoEquality; NoComparison>]
type private Value =
    | Number of Linear
    | Truth of Formula
    /// what cannot change and is not a number: its length and its fields are values of their own
    | Place of int

[<NoEquality; NoComparison>]
type private State =
    {
        /// the newest first
        Facts: Formula list
        Values: Map<Stamp, Value>
    }

[<NoEquality; NoComparison>]
type private Contract =
    {
        Name: string
        /// the parameters of each group
        Groups: Val list list
        Requires: Expr list
        /// the parameter of the promise, and its condition
        Ensures: (Val * Expr) option
        Result: TType
    }

// ── the shapes of the typed tree ─────────────────────────────────────────────

let private strip (e: Expr) = stripDebugPoints (stripExpr e)

let private entityOf (v: Val) =
    match v.TryDeclaringEntity with
    | Parent entity -> fullName entity
    | ParentNone -> ""

/// the functions `when` in a signature stands for, which a proven program does not run
let isRefinement (v: Val) = entityOf v = "FSharp.Zero.Refinements"

let private isContractLibrary (v: Val) =
    isRefinement v || entityOf v = "FSharp.Zero.Contracts"

/// what is proven when the program is built and need not run: the refinements always, the contracts written as
/// calls when the proofs are trusted
let isErased (trusted: bool) (v: Val) =
    isRefinement v || (trusted && entityOf v = "FSharp.Zero.Contracts")

/// marks the index of an array access that is proven to be inside the array
[<Literal>]
let InBounds = "$fsz.inbounds"

/// the whole of a range: two accesses can begin at one place
let span (m: range) =
    $"{m.FileName}:{m.StartLine}:{m.StartColumn}-{m.EndLine}:{m.EndColumn}"

let private isCore (v: Val) =
    (entityOf v).StartsWith("Microsoft.FSharp", StringComparison.Ordinal)

/// does a function of FSharp.Core take an array and a position in it
let private isAccess (entity: string) (name: string) =
    match name with
    | "GetArray"
    | "SetArray"
    | "GetString" -> entity.EndsWith("IntrinsicFunctions", StringComparison.Ordinal)
    | "get"
    | "set" -> entity.EndsWith("ArrayModule", StringComparison.Ordinal)
    | _ -> false

/// `f a b`, `b |> f a` and `f a <| b` are one call of `f`
let rec private call (e: Expr) : (ValRef * range * Expr list) option =
    match strip e with
    | Expr.App(f, _, _, arguments, _) ->
        match strip f, arguments with
        | Expr.Val(pipe, _, _), [ x; g ] when pipe.LogicalName = "op_PipeRight" && isCore pipe.Deref -> applied g [ x ]
        | Expr.Val(pipe, _, _), [ g; x ] when pipe.LogicalName = "op_PipeLeft" && isCore pipe.Deref -> applied g [ x ]
        | Expr.Val(vref, _, m), _ -> Some(vref, m, arguments)
        | Expr.App _, _ -> applied f arguments
        | _ -> None
    | _ -> None

and private applied (f: Expr) (more: Expr list) =
    match strip f with
    | Expr.Val(vref, _, m) -> Some(vref, m, more)
    | _ -> call f |> Option.map (fun (vref, m, first) -> vref, m, first @ more)

/// every expression directly inside `e`
let private children (e: Expr) : Expr list =
    let found = ResizeArray<Expr>()
    let mutable outermost = true

    let folder =
        { ExprFolder0 with
            exprIntercept =
                fun _ walk state x ->
                    if outermost then
                        outermost <- false
                        walk state x
                    else
                        found.Add x
                        state
        }

    FoldExpr folder () e |> ignore
    List.ofSeq found

/// where `e` names a value that `relevant` picks
let private references (relevant: Val -> bool) (e: Expr) : (ValRef * range) list =
    let folder =
        { ExprFolder0 with
            exprIntercept =
                fun _ walk found x ->
                    match x with
                    | Expr.Val(vref, _, m) when relevant vref.Deref -> (vref, m) :: found
                    | _ -> walk found x
        }

    FoldExpr folder [] e

/// the bindings inside an expression
let private locals (e: Expr) : Binding list =
    let folder =
        { ExprFolder0 with
            nonRecBindingsIntercept = fun found binding -> binding :: found
            recBindingsIntercept = fun found bindings -> bindings @ found
        }

    FoldExpr folder [] e

let rec private topLevel (contents: ModuleOrNamespaceContents) : (Val option * Expr) list =
    match contents with
    | TMDefs definitions -> List.collect topLevel definitions
    | TMDefLet(TBind(v, body, _), _) -> [ Some v, body ]
    | TMDefDo(body, _) -> [ None, body ]
    | TMDefRec(bindings = bindings) ->
        bindings
        |> List.collect (fun binding ->
            match binding with
            | ModuleOrNamespaceBinding.Binding(TBind(v, body, _)) -> [ Some v, body ]
            | ModuleOrNamespaceBinding.Module(_, inner) -> topLevel inner)
    | TMDefOpens _ -> []

let rec private peel (groups: Val list list) (e: Expr) =
    match strip e with
    | Expr.TyLambda(_, _, body, _, _) -> peel groups body
    | Expr.Lambda(_, _, _, vals, body, _, _) -> peel (vals :: groups) body
    | body -> List.rev groups, body

let rec private statements (e: Expr) =
    match strip e with
    | Expr.Sequential(first, second, NormalSeq, _) -> statements first @ statements second
    | e -> [ e ]

/// what a body ends in
let rec private ending (e: Expr) =
    match strip e with
    | Expr.Sequential(_, second, NormalSeq, _) -> ending second
    | Expr.Let(_, body, _, _) -> ending body
    | e -> e

/// a call of one of the three functions of the contracts
let private contractCall (name: string) (e: Expr) =
    match call e with
    | Some(vref, _, arguments) when vref.LogicalName = name && isContractLibrary vref.Deref -> Some arguments
    | _ -> None

let private lambda (e: Expr) =
    match strip e with
    | Expr.Lambda(_, _, _, [ parameter ], body, _, _) -> Some(parameter, body)
    | _ -> None

/// The contract of a function, if it has one: the requirements its body starts with and the promise it ends in.  A
/// member that is called through its slot has none, since its caller does not know which body runs
let private contractOf (v: Val) (body: Expr) : (Contract * range list) option =
    let throughSlot =
        match v.MemberInfo with
        | Some info -> info.MemberFlags.IsOverrideOrExplicitImpl || info.MemberFlags.IsDispatchSlot
        | None -> false

    match peel [] body with
    | [], _ -> None
    | _ when throughSlot -> None
    | groups, inner ->
        let leading =
            statements inner |> List.takeWhile (fun e -> (contractCall "requires" e).IsSome)

        let requirements =
            leading |> List.collect (fun e -> (contractCall "requires" e).Value)

        let promise =
            match contractCall "ensures" (ending inner) with
            | Some [ property; _ ] -> lambda property
            | _ -> None

        if requirements.IsEmpty && promise.IsNone then
            None
        else
            let marks =
                leading |> List.choose (fun e -> call e |> Option.map (fun (_, m, _) -> m))

            Some(
                {
                    Name = v.DisplayName
                    Groups = groups
                    Requires = requirements
                    Ensures = promise
                    Result = v.Type
                },
                marks
            )

/// the text of a condition, for the message
let private source (m: range) =
    try
        let lines = IO.File.ReadAllLines m.FileName

        if m.StartLine = m.EndLine then
            lines[m.StartLine - 1].Substring(m.StartColumn, m.EndColumn - m.StartColumn)
        else
            String.concat " " [ for i in m.StartLine - 1 .. m.EndLine - 1 -> lines[i].Trim() ]
    with _ ->
        "the condition"

let private place (m: range) =
    $"{m.FileName}:{m.StartLine}:{m.StartColumn}"

/// what every value of a record type promises: the conditions of its members, each over its own `this`
type private Invariants = Dictionary<string, ResizeArray<Val * Expr>>

/// the type a member promises something of, if it is one of the invariants: its record, `this` and the condition.
/// `Error` where `invariant` stands but cannot be an invariant
let private invariantOf (v: Val) (body: Expr) : Result<TyconRef * Val * Expr, string> option =
    match peel [] body with
    | (this :: _) :: _, inner ->
        match contractCall "invariant" inner with
        | Some [ condition ] when v.MemberInfo.IsSome ->
            let tcref = v.MemberApparentEntity

            if not tcref.IsRecordTycon then
                Some(Error "an invariant is a member of a record")
            elif tcref.IsStructOrEnumTycon then
                // a struct has a value nothing made: all zeros
                Some(Error $"`{tcref.DisplayName}` is a struct, whose default nothing proves: it can have no invariant")
            else
                match tcref.TrueInstanceFieldsAsList |> List.tryFind (fun f -> f.IsMutable) with
                | Some field ->
                    Some(Error $"`{tcref.DisplayName}` has an invariant, so `{field.LogicalName}` cannot be mutable")
                | None -> Some(Ok(tcref, this, condition))
        | _ -> None
    | _ -> None

// ── the checker ──────────────────────────────────────────────────────────────

type private Checker
    (g: TcGlobals, contracts: Dictionary<string, Contract>, invariants: Invariants, definitions: Dictionary<string, Expr>, leading: HashSet<string>)
    =
    /// the types whose invariant is being read, which may speak of another value of the same type
    let assuming = HashSet<string>()
    let mutable names = 0
    /// what holds of a variable wherever it is read: the range of its type
    let mutable axioms: Formula list = []
    let members = Dictionary<struct (int * string), Value>()
    let spoken = Dictionary<Stamp, string>()
    let evaluating = HashSet<string>()

    /// the references to contracts that were checked, and what could not be proven
    member val Checked = HashSet<string>()
    member val Failures = ResizeArray<range * string>()
    /// the array accesses, by whether their position was proven inside on a way that leads to them
    member val Inside = HashSet<string>()
    member val Outside = HashSet<string>()

    member private _.Name() =
        names <- names + 1
        names

    /// the bounds of an integer type whose arithmetic is followed
    member private _.Bounds(ty: TType) : (int64 * int64) option =
        let ty = stripTyEqnsAndMeasureEqns g ty
        let is other = typeEquiv g ty other

        if is g.int_ty || is g.int32_ty then
            Some(int64 Int32.MinValue, int64 Int32.MaxValue)
        elif is g.byte_ty then
            Some(0L, 255L)
        elif is g.sbyte_ty then
            Some(-128L, 127L)
        elif is g.int16_ty then
            Some(-32768L, 32767L)
        elif is g.uint16_ty || is g.char_ty then
            Some(0L, 65535L)
        elif is g.uint32_ty then
            Some(0L, 4294967295L)
        else
            None

    member private _.Within(value: Linear, low: int64, high: int64) =
        All [ atMost (constant low) value; atMost value (constant high) ]

    /// a value nothing but its type is known of
    member private this.Fresh(ty: TType) : Value =
        let measured = stripTyEqnsAndMeasureEqns g ty

        match this.Bounds ty with
        | Some(low, high) ->
            let value = variable (this.Name())
            axioms <- this.Within(value, low, high) :: axioms
            Number value
        | None when typeEquiv g measured g.int64_ty || typeEquiv g measured g.uint64_ty -> Number(variable (this.Name()))
        | None when typeEquiv g measured g.bool_ty -> Truth(atMost (constant 1L) (variable (this.Name())))
        | None ->
            let place = this.Name()

            // whatever made it has proven what its type promises
            match tryTcrefOfAppTy g measured with
            | ValueSome tcref when invariants.ContainsKey(fullName tcref) && assuming.Add(fullName tcref) ->
                for _, definitions, formula in this.Promised(tcref, Place place) do
                    axioms <- formula :: definitions @ axioms

                assuming.Remove(fullName tcref) |> ignore
            | _ -> ()

            Place place

    /// the invariants of `tcref` as they speak of `value`: each condition with what evaluating it defines (the values of
    /// `&&` and the like) and its formula
    member private this.Promised(tcref: TyconRef, value: Value) : (Expr * Formula list * Formula) list =
        [
            for self, condition in invariants[fullName tcref] do
                let state = { Facts = []; Values = Map.ofList [ self.Stamp, value ] }
                let known, formula = this.Holds(false, state, condition)
                condition, known.Facts, formula
        ]

    member private this.Number() = variable (this.Name())

    member private this.Condition() =
        atMost (constant 1L) (variable (this.Name()))

    member private this.Proves(state: State, goal: Formula) = proves (state.Facts @ axioms) goal

    member private _.Know(state: State, fact: Formula) =
        { state with
            Facts = fact :: state.Facts
        }

    member private _.Set(state: State, v: Val, value: Value) =
        if not v.IsCompilerGenerated then
            spoken[v.Stamp] <- v.DisplayName

        { state with
            Values = state.Values.Add(v.Stamp, value)
        }

    member private this.Enter(state: State, vals: Val list) =
        (state, vals)
        ||> List.fold (fun state v -> this.Set(state, v, this.Fresh v.Type))

    member private this.Member(value: Value, name: string, ty: TType) : Value =
        match value with
        | Place p ->
            match members.TryGetValue(struct (p, name)) with
            | true, found -> found
            | _ ->
                let found = this.Fresh ty
                members[struct (p, name)] <- found
                found
        | _ -> this.Fresh ty

    member private this.Length(value: Value) : Linear =
        let found =
            match value with
            | Place p ->
                match members.TryGetValue(struct (p, "Length")) with
                | true, found -> found
                | _ ->
                    let length = this.Number()
                    axioms <- this.Within(length, 0L, int64 Int32.MaxValue) :: axioms
                    members[struct (p, "Length")] <- Number length
                    Number length
            | _ -> this.Fresh g.int_ty

        match found with
        | Number length -> length
        | _ -> this.Number()

    /// an array of `length` elements: making it shows that the length is not negative
    member private this.Array(state: State, length: Linear) : State * Value =
        let made = this.Name()
        members[struct (made, "Length")] <- Number length
        this.Know(state, atMost (constant 0L) length), Place made

    /// `value` as a number of type `ty`, if it is proven to be in its range: it does not wrap around
    member private this.Exact(state: State, ty: TType, value: unit -> Linear) : Value =
        match this.Bounds ty with
        | Some(low, high) ->
            try
                let value = value ()

                if this.Proves(state, this.Within(value, low, high)) then
                    Number value
                else
                    this.Fresh ty
            with :? OverflowException ->
                this.Fresh ty
        | None -> this.Fresh ty

    /// .NET's division and remainder by a positive constant, which round towards zero
    member private this.Divide(state: State, dividend: Linear, divisor: int64) : State * Linear * Linear =
        let quotient = this.Number()
        let remainder = subtract dividend (scale divisor quotient)
        let zero = constant 0L
        let above = constant (divisor - 1L)

        let low =
            if this.Proves(state, atMost zero dividend) then
                zero
            else
                scale -1L above

        let high =
            if this.Proves(state, atMost dividend zero) then
                zero
            else
                above

        this.Know(state, All [ atMost low remainder; atMost remainder high ]), quotient, remainder

    member private this.Read(state: State, vref: ValRef) : State * Value =
        let v = vref.Deref

        // a byref stands for a location that others may write
        if v.IsMutable || isByrefTy g v.Type then
            state, this.Fresh v.Type
        else
            match state.Values.TryFind v.Stamp with
            | Some value -> state, value
            | None ->
                let key = identity g v

                // a value of a module is what its definition says, where that is known
                match definitions.TryGetValue key with
                | true, body when evaluating.Add key ->
                    let state, value = this.Eval(false, state, body)
                    evaluating.Remove key |> ignore
                    this.Set(state, v, value), value
                | _ ->
                    let value = this.Fresh v.Type
                    this.Set(state, v, value), value

    member private this.Each(checking: bool, state: State, expressions: Expr list) : State * Value list =
        let state, values =
            ((state, []), expressions)
            ||> List.fold (fun (state, values) e ->
                let state, value = this.Eval(checking, state, e)
                state, value :: values)

        state, List.rev values

    /// the condition a function or a boolean expression stands for
    member private this.Holds(checking: bool, state: State, condition: Expr) : State * Formula =
        match this.Eval(checking, state, condition) with
        | state, Truth formula -> state, formula
        | state, _ -> state, this.Condition()

    member private this.Fail(m: range, message: string) = this.Failures.Add((m, message))

    /// the names the program gave to what is a variable here, for a counterexample: values, their lengths and fields
    member private _.Names(state: State) : Map<int, string> =
        let variableOf (value: Value) =
            match value with
            | Number n when n.Constant = 0L && n.Terms.Count = 1 ->
                n.Terms |> Map.toSeq |> Seq.head |> fun (x, c) -> if c = 1L then Some x else None
            | _ -> None

        // the oldest binding of a variable names it: an argument keeps its name in the function it is given to
        let values = state.Values |> Map.toList

        let places =
            (Map.empty, values)
            ||> List.fold (fun names (stamp, value) ->
                match value, spoken.TryGetValue stamp with
                | Place p, (true, name) when not (Map.containsKey p names) -> names.Add(p, name)
                | _ -> names)

        // and what a field of something named holds, as deep as it goes
        let places =
            let rec grow (names: Map<int, string>) =
                let more =
                    (names, members)
                    ||> Seq.fold (fun names (KeyValue(struct (p, part), value)) ->
                        match value, Map.tryFind p names with
                        | Place q, Some place when not (names.ContainsKey q) -> names.Add(q, $"{place}.{part}")
                        | _ -> names)

                if more.Count = names.Count then names else grow more

            grow places

        let numbers =
            (Map.empty, values)
            ||> List.fold (fun names (stamp, value) ->
                match variableOf value, spoken.TryGetValue stamp with
                | Some x, (true, name) when not (Map.containsKey x names) -> names.Add(x, name)
                | _ -> names)

        (numbers, members)
        ||> Seq.fold (fun names (KeyValue(struct (p, part), value)) ->
            match variableOf value, places.TryFind p with
            | Some x, Some place when not (names.ContainsKey x) -> names.Add(x, $"{place}.{part}")
            | _ -> names)

    /// `goal` could not be proven: values that what is known allows and the goal does not hold for
    member private this.Example(state: State, goal: Formula) =
        match counterexample (state.Facts @ axioms) goal with
        | Some values ->
            let names = this.Names state

            // the model holds the variables that are connected to the goal
            let shown =
                [
                    for KeyValue(x, value) in values do
                        match names.TryFind x with
                        | Some name -> $"{name} = {value}"
                        | None -> ()
                ]

            if shown.IsEmpty then
                ""
            else
                "; what is known allows " + String.concat ", " (shown |> List.sort |> List.truncate 8)
        | None -> ""

    /// a call of a function with a contract: what it requires has to follow, and what it promises is known after
    member private this.Contracted(checking: bool, state: State, contract: Contract, m: range, arguments: Expr list, ty: TType) =
        let given, rest = List.splitAt contract.Groups.Length arguments

        // each group takes its values: the elements of a tuple, where there are several
        let state, passed =
            ((state, []), List.zip contract.Groups given)
            ||> List.fold (fun (state, passed) (group, argument) ->
                match group, strip argument with
                | [ parameter ], _ ->
                    let state, value = this.Eval(checking, state, argument)
                    state, (parameter, value) :: passed
                | _, Expr.Op(TOp.Tuple _, _, items, _) when items.Length = group.Length ->
                    let state, values = this.Each(checking, state, items)
                    state, List.zip group values @ passed
                | _ ->
                    let state, _ = this.Eval(checking, state, argument)
                    state, [ for parameter in group -> parameter, this.Fresh parameter.Type ] @ passed)

        let state, _ = this.Each(checking, state, rest)

        // the contract speaks of the parameters, and of what surrounds a local function and its caller alike
        let callee =
            (state, passed)
            ||> List.fold (fun state (parameter, value) -> this.Set(state, parameter, value))

        let state =
            (state, contract.Requires)
            ||> List.fold (fun state requirement ->
                let known, condition =
                    this.Holds(false, { callee with Facts = state.Facts }, requirement)

                if checking && not (this.Proves(known, condition)) then
                    this.Fail(
                        m,
                        $"cannot prove `{source requirement.Range}`, which `{contract.Name}` requires{this.Example(known, condition)}"
                    )

                this.Know({ state with Facts = known.Facts }, condition))

        let result = this.Fresh ty

        match contract.Ensures with
        | Some(parameter, promise) when rest.IsEmpty ->
            let inner = this.Set({ callee with Facts = state.Facts }, parameter, result)
            let known, condition = this.Holds(false, inner, promise)
            this.Know({ state with Facts = known.Facts }, condition), result
        | _ -> state, result

    member private this.Call(checking: bool, state: State, whole: Expr, vref: ValRef, m: range, arguments: Expr list) : State * Value =
        let v = vref.Deref
        let name = vref.LogicalName
        let ty = tyOfExpr g whole
        let key = identity g v

        let checked' () =
            if checking then
                this.Checked.Add $"{key}@{place m}" |> ignore

        let ordinary () =
            let state, _ = this.Each(checking, state, arguments)
            state, this.Fresh ty

        match name, arguments with
        | "requires", [ condition ] when isContractLibrary v ->
            // where a function's requirements stand, they are what its body may assume
            if leading.Contains(place m) then
                checked' ()

            let state, formula = this.Holds(checking, state, condition)
            this.Know(state, formula), this.Fresh ty
        | "invariant", [ condition ] when isContractLibrary v ->
            checked' ()
            this.Eval(checking, state, condition)
        | "check", [ condition ] when isContractLibrary v ->
            checked' ()
            let state, formula = this.Holds(checking, state, condition)
            this.Know(state, formula), this.Fresh ty
        | "ensures", [ property; result ] when isContractLibrary v ->
            checked' ()
            let state, value = this.Eval(checking, state, result)

            match lambda property with
            | Some(parameter, condition) ->
                let state, formula =
                    this.Holds(checking, this.Set(state, parameter, value), condition)

                if checking && not (this.Proves(state, formula)) then
                    this.Fail(m, $"cannot prove the promise `{source condition.Range}`{this.Example(state, formula)}")

                this.Know(state, formula), value
            | None ->
                if checking then
                    this.Fail(m, "a promise is written where it is made: `ensures (fun result -> condition)`")

                state, value
        | _ ->
            match contracts.TryGetValue key with
            | true, contract when arguments.Length >= contract.Groups.Length ->
                checked' ()
                this.Contracted(checking, state, contract, m, arguments, ty)
            | _ when isCore v -> this.Core(checking, state, name, entityOf v, arguments, ty, whole.Range)
            | _ -> ordinary ()

    /// what is known of the functions of FSharp.Core
    member private this.Core
        (checking: bool, state: State, name: string, entity: string, arguments: Expr list, ty: TType, at: range)
        : State * Value =
        let within (name: string) =
            entity.EndsWith(name, StringComparison.Ordinal)

        let ofArray = within "ArrayModule"
        let state, values = this.Each(checking, state, arguments)

        let compared: (Linear -> Linear -> Formula) option =
            match name with
            | "op_LessThan" -> Some less
            | "op_LessThanOrEqual" -> Some atMost
            | "op_GreaterThan" -> Some(fun a b -> less b a)
            | "op_GreaterThanOrEqual" -> Some(fun a b -> atMost b a)
            | "op_Equality" -> Some equal
            | "op_Inequality" -> Some(fun a b -> Not(equal a b))
            | _ -> None

        match name, values with
        // what raises does not go on: after it nothing is left to prove
        | ("raise" | "failwith" | "failwithf" | "invalidArg" | "invalidOp" | "nullArg" | "reraise"), _ when not (isFunTy g ty) ->
            (this.Know(state, never), this.Fresh ty)
        | _, [ Number a; Number b ] when compared.IsSome -> (state, Truth(compared.Value a b))
        | "op_Equality", [ Truth a; Truth b ] -> (state, Truth(Any [ All [ a; b ]; All [ Not a; Not b ] ]))
        | "op_Addition", [ Number a; Number b ] -> (state, this.Exact(state, ty, fun () -> add a b))
        | "op_Subtraction", [ Number a; Number b ] -> (state, this.Exact(state, ty, fun () -> subtract a b))
        | "op_Multiply", [ Number a; Number b ] when a.Terms.IsEmpty -> (state, this.Exact(state, ty, fun () -> scale a.Constant b))
        | "op_Multiply", [ Number a; Number b ] when b.Terms.IsEmpty -> (state, this.Exact(state, ty, fun () -> scale b.Constant a))
        | "op_UnaryNegation", [ Number a ] -> (state, this.Exact(state, ty, fun () -> scale -1L a))
        | ("op_Division" | "op_Modulus"), [ Number a; Number b ] when b.Terms.IsEmpty && b.Constant > 0L && (this.Bounds ty).IsSome ->
            let state, quotient, remainder = this.Divide(state, a, b.Constant)
            (state, Number(if name = "op_Division" then quotient else remainder))
        | "not", [ Truth a ] -> (state, Truth(Not a))
        | ("min" | "max"), [ Number a; Number b ] ->
            let chosen = this.Number()

            let below x y =
                if name = "min" then atMost x y else atMost y x

            (this.Know(state, All [ below chosen a; below chosen b; Any [ equal chosen a; equal chosen b ] ]), Number chosen)
        | ("int" | "int32" | "uint32" | "byte" | "sbyte" | "int16" | "uint16" | "char" | "uint8" | "int8" | "uint"), [ Number a ] ->
            (state, this.Exact(state, ty, fun () -> a))
        | ("get_Length" | "Length"), list :: _ -> (state, Number(this.Length list))
        | "length", [ array ] when ofArray || within "ListModule" || within "StringModule" -> (state, Number(this.Length array))
        | _, array :: position :: _ when isAccess entity name ->
            if checking then
                let inside =
                    match position with
                    | Number i -> this.Proves(state, All [ atMost (constant 0L) i; less i (this.Length array) ])
                    | _ -> false

                (if inside then this.Inside else this.Outside).Add(span at) |> ignore

            state, this.Fresh ty
        | ("zeroCreate" | "create" | "init"), Number count :: _ when ofArray -> (this.Array(state, count))
        | ("map" | "mapi" | "copy" | "rev" | "sort" | "sortDescending" | "sortBy" | "sortByDescending" | "sortWith"), _ when
            ofArray && not (isFunTy g ty)
            ->
            (this.Array(state, this.Length(List.last values)))
        | "append", [ first; second ] when ofArray ->
            let total = add (this.Length first) (this.Length second)
            (this.Array(this.Know(state, atMost total (constant (int64 Int32.MaxValue))), total))
        | "sub", [ array; Number start; Number count ] when ofArray ->
            let inside =
                All [ atMost (constant 0L) start; atMost (add start count) (this.Length array) ]

            (this.Array(this.Know(state, inside), count))
        | _ -> state, this.Fresh ty

    /// every way through a decision tree, with what is known at its end and the value it gives
    member private this.Tree(checking: bool, state: State, tree: DecisionTree, targets: DecisionTreeTarget array) : (State * Value) list =
        match tree with
        | TDSuccess(results, number) ->
            let (TTarget(vals, body, _)) = targets[number]
            let state, values = this.Each(checking, state, results)

            let state =
                (state, List.zip vals values)
                ||> List.fold (fun state (v, value) -> this.Set(state, v, value))

            [ this.Eval(checking, state, body) ]
        | TDBind(TBind(v, body, _), rest) -> this.Tree(checking, this.Bind(checking, state, v, body), rest, targets)
        | TDSwitch(input, cases, fallback, _) ->
            let state, value = this.Eval(checking, state, input)

            let conditions =
                [
                    for TCase(test, subtree) in cases ->
                        let condition =
                            match test, value with
                            | DecisionTreeTest.Const(Const.Bool expected), Truth formula -> if expected then formula else Not formula
                            | DecisionTreeTest.Const(Const.Int32 n), Number number -> equal number (constant (int64 n))
                            | DecisionTreeTest.Const(Const.Char c), Number number -> equal number (constant (int64 c))
                            // nothing is known of the other tests but that each is one or the other way
                            | _ -> this.Condition()

                        condition, subtree
                ]

            [
                for condition, subtree in conditions do
                    yield! this.Tree(checking, this.Know(state, condition), subtree, targets)

                match fallback with
                | Some subtree ->
                    let none = All [ for condition, _ in conditions -> Not condition ]
                    yield! this.Tree(checking, this.Know(state, none), subtree, targets)
                | None -> ()
            ]

    /// after branches one of them was taken: what it knew, and that the value is its own
    member private this.Merge(state: State, outcomes: (State * Value) list, ty: TType) : State * Value =
        let depth = state.Facts.Length

        let since (inner: State) =
            List.truncate (inner.Facts.Length - depth) inner.Facts

        let live =
            outcomes
            |> List.filter (fun (inner, _) ->
                since inner
                |> List.exists (fun fact ->
                    match fact with
                    | Any [] -> true
                    | _ -> false)
                |> not)

        match live with
        | [] -> this.Know(state, never), this.Fresh ty
        | [ inner, value ] -> { state with Facts = inner.Facts }, value
        | _ ->
            let result = this.Fresh ty

            let same (value: Value) =
                match result, value with
                | Number a, Number b -> equal a b
                | Truth a, Truth b -> Any [ All [ a; b ]; All [ Not a; Not b ] ]
                | _ -> always

            let taken = Any [ for inner, value in live -> All(same value :: since inner) ]
            this.Know(state, taken), result

    member private this.Bind(checking: bool, state: State, v: Val, body: Expr) : State =
        let state, value = this.Eval(checking, state, body)
        if v.IsMutable then state else this.Set(state, v, value)

    /// walks `e`, and gives what is known after it and the value it has
    member private this.Eval(checking: bool, state: State, e: Expr) : State * Value =
        match call e with
        | Some(vref, m, arguments) -> this.Call(checking, state, e, vref, m, arguments)
        | None ->
            match strip e with
            | Expr.Const(Const.Bool b, _, _) -> state, Truth(if b then always else never)
            | Expr.Const(Const.Int32 n, _, _) -> state, Number(constant (int64 n))
            | Expr.Const(Const.Int64 n, _, _) -> state, Number(constant n)
            | Expr.Const(Const.Byte n, _, _) -> state, Number(constant (int64 n))
            | Expr.Const(Const.UInt32 n, _, _) -> state, Number(constant (int64 n))
            | Expr.Const(Const.Char c, _, _) -> state, Number(constant (int64 c))
            | Expr.Val(vref, _, _) -> this.Read(state, vref)
            | Expr.Sequential(first, second, NormalSeq, _) ->
                let state, _ = this.Eval(checking, state, first)
                this.Eval(checking, state, second)
            | Expr.Let(TBind(v, body, _), rest, _, _) -> this.Eval(checking, this.Bind(checking, state, v, body), rest)
            | Expr.Lambda(_, _, _, vals, body, _, _) ->
                this.Eval(checking, this.Enter(state, vals), body) |> ignore
                state, this.Fresh(tyOfExpr g e)
            | Expr.TyLambda(_, _, body, _, _) -> this.Eval(checking, state, body)
            | Expr.Match(_, _, tree, targets, _, ty) -> this.Merge(state, this.Tree(checking, state, tree, targets), ty)
            | Expr.Op(op, _, arguments, _) -> this.Operation(checking, state, e, op, arguments)
            | _ -> this.Opaque(checking, state, e, children e)

    member private this.Operation(checking: bool, state: State, whole: Expr, op: TOp, arguments: Expr list) : State * Value =
        let ty = tyOfExpr g whole

        /// an immutable thing whose parts are known by name
        let made (state: State) (parts: (string * Value) list) =
            let name = this.Name()

            for part, value in parts do
                members[struct (name, part)] <- value

            state, Place name

        let length () =
            let state, values = this.Each(checking, state, arguments)
            state, Number(this.Length values.Head)

        match op, arguments with
        // seen as another type it is the same thing
        | TOp.Coerce, [ inner ] -> this.Eval(checking, state, inner)
        // the length of an array or a string; that of a `StringBuilder` changes
        | TOp.ILCall(ilMethRef = method), [ _ ] when
            method.Name = "get_Length"
            && (method.DeclaringTypeRef.FullName = "System.Array"
                || method.DeclaringTypeRef.FullName = "System.String")
            ->
            length ()
        | TOp.ILAsm(instructions, _), [ _ ] when instructions |> List.exists (fun i -> i = FSharp.Compiler.AbstractIL.IL.I_ldlen) ->
            length ()
        | TOp.Array, _ ->
            let state, _ = this.Each(checking, state, arguments)
            this.Array(state, constant (int64 arguments.Length))
        | TOp.Tuple _, _ ->
            let state, values = this.Each(checking, state, arguments)
            made state [ for i, value in List.indexed values -> string i, value ]
        | TOp.Recd(_, tcref), _ ->
            let state, values = this.Each(checking, state, arguments)
            let fields = tcref.TrueInstanceFieldsAsList

            let state, value =
                if fields.Length = values.Length then
                    made
                        state
                        [
                            for field, value in List.zip fields values do
                                if not field.IsMutable then
                                    field.LogicalName, value
                        ]
                else
                    made state []

            if invariants.ContainsKey(fullName tcref) then
                let state =
                    (state, this.Promised(tcref, value))
                    ||> List.fold (fun state (condition, definitions, formula) ->
                        let state =
                            { state with
                                Facts = definitions @ state.Facts
                            }

                        if checking && not (this.Proves(state, formula)) then
                            this.Fail(
                                whole.Range,
                                $"cannot prove `{source condition.Range}`, which every `{tcref.DisplayName}` promises{this.Example(state, formula)}"
                            )

                        this.Know(state, formula))

                state, value
            else
                state, value
        | TOp.TupleFieldGet(_, i), [ tuple ] ->
            let state, value = this.Eval(checking, state, tuple)
            state, this.Member(value, string i, ty)
        | TOp.ValFieldGet field, [ target ] when not field.RecdField.IsMutable ->
            let state, value = this.Eval(checking, state, target)
            state, this.Member(value, field.FieldName, ty)
        // a union cannot change either: two reads of a case's field are one value
        | TOp.UnionCaseProof _, [ union ] -> this.Eval(checking, state, union)
        // the address of a struct that cannot change stands for the struct (reading a mutable one is anything)
        | TOp.LValueOp(LAddrOf _, vref), [] -> this.Read(state, vref)
        | TOp.UnionCaseFieldGet(case, i), [ union ] ->
            let state, value = this.Eval(checking, state, union)
            state, this.Member(value, $"{case.CaseName}.{i}", ty)
        | TOp.IntegerForLoop(_, _, style), [ start; finish; body ] ->
            match strip start, strip finish, lambda body with
            | Expr.Lambda(_, _, _, _, first, _, _), Expr.Lambda(_, _, _, _, last, _, _), Some(index, body) ->
                let state, first = this.Eval(checking, state, first)
                let state, last = this.Eval(checking, state, last)
                let inner = this.Set(state, index, this.Fresh index.Type)

                let inner =
                    match inner.Values[index.Stamp], first, last with
                    | Number i, Number first, Number last ->
                        let low, high =
                            match style with
                            | FSharpForLoopDown -> last, first
                            | _ -> first, last

                        this.Know(inner, All [ atMost low i; atMost i high ])
                    | _ -> inner

                this.Eval(checking, inner, body) |> ignore
                state, this.Fresh ty
            | _ -> this.Opaque(checking, state, whole, arguments)
        | TOp.While _, [ condition; body ] ->
            match strip condition, strip body with
            | Expr.Lambda(_, _, _, _, condition, _, _), Expr.Lambda(_, _, _, _, body, _, _) ->
                let inner, formula = this.Holds(checking, state, condition)
                this.Eval(checking, this.Know(inner, formula), body) |> ignore
                state, this.Fresh ty
            | _ -> this.Opaque(checking, state, whole, arguments)
        | _ -> this.Opaque(checking, state, whole, arguments)

    /// what is not followed: each part is walked for what it calls, and nothing is learned from it
    member private this.Opaque(checking: bool, state: State, whole: Expr, parts: Expr list) : State * Value =
        for part in parts do
            this.Eval(checking, state, part) |> ignore

        state, this.Fresh(tyOfExpr g whole)

    /// walks one definition of a module
    member this.Definition(body: Expr) =
        axioms <- []
        members.Clear()
        this.Eval(true, { Facts = []; Values = Map.empty }, body) |> ignore

/// Where the program calls a function without what it requires, breaks a promise, or uses a function with a contract
/// in a way that cannot be checked; a program without contracts is not looked at.  With `accesses`, also the array
/// accesses that are proven to stay inside
let verify (g: TcGlobals) (accesses: bool) (files: CheckedImplFile list) : (range * string) list * HashSet<string> =
    let definitionsOf =
        [
            for CheckedImplFile(contents = contents) in files do
                yield! topLevel contents
        ]

    let bindings =
        [
            for v, body in definitionsOf do
                if v.IsSome then
                    yield v.Value, body

                for TBind(local, inner, _) in locals body do
                    yield local, inner
        ]

    let contracts = Dictionary<string, Contract>()
    let leading = HashSet<string>()

    for v, body in bindings do
        match contractOf v body with
        | Some(contract, marks) ->
            contracts[identity g v] <- contract

            for m in marks do
                leading.Add(place m) |> ignore
        | None -> ()

    let invariants = Invariants()
    let refused = ResizeArray<range * string>()

    for v, body in bindings do
        match invariantOf v body with
        | Some(Ok(tcref, self, condition)) ->
            let name = fullName tcref

            if not (invariants.ContainsKey name) then
                invariants[name] <- ResizeArray()

            invariants[name].Add((self, condition))
        | Some(Error message) -> refused.Add((v.Range, message))
        | None -> ()

    let definitions = Dictionary<string, Expr>()

    for v, body in definitionsOf do
        match v with
        | Some v when not v.IsMutable && (fst (peel [] body)).IsEmpty -> definitions[identity g v] <- body
        | _ -> ()

    let contracted (v: Val) =
        isContractLibrary v
        || (contracts.Count > 0 && contracts.ContainsKey(identity g v))

    let relevant (v: Val) =
        contracted v || (accesses && isCore v && isAccess (entityOf v) v.LogicalName)

    let checker = Checker(g, contracts, invariants, definitions, leading)

    let unchecked' =
        [
            for _, body in definitionsOf do
                match references relevant body with
                // a record is made without naming anything: with invariants, every definition is walked
                | [] when invariants.Count = 0 -> ()
                | found ->
                    checker.Definition body

                    for vref, m in found do
                        if contracted vref.Deref && not (checker.Checked.Contains $"{identity g vref.Deref}@{place m}") then
                            if vref.LogicalName = "requires" && isContractLibrary vref.Deref then
                                m, "`requires` stands at the start of the body of a function that is called by name"
                            else
                                m, $"`{vref.DisplayName}` has a contract: call it by name, with all its arguments"
        ]

    checker.Inside.ExceptWith checker.Outside

    // the walk for the contracts passes accesses too, asked for or not
    if not accesses then
        checker.Inside.Clear()

    (List.ofSeq refused @ List.ofSeq checker.Failures @ unchecked')
    |> List.distinctBy (fun (m, message) -> place m, message)
    |> List.sortBy (fun (m, _) -> m.FileName, m.StartLine, m.StartColumn),
    checker.Inside
