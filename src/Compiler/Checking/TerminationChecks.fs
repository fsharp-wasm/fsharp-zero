// fsharp-zero. Licensed under the MIT license, see License.txt in the project root.

/// Size-change termination (Lee, Jones, Ben-Amram, POPL 2001): every infinite chain of calls would have to make a value of an
/// inductive type smaller for ever, which it cannot. A value is smaller when a pattern or an immutable field took it out of a parameter.
///
/// What is proven: a marked function, and all it calls in its own file, has no endless recursion and no `while` loop.
/// Not proven: the calls into other files. Values that `let rec` made cyclic are not finite, and the proof does not hold for them.
module internal FSharp.Compiler.TerminationChecks

open System.Collections.Generic
open FSharp.Compiler.DiagnosticsLogger
open FSharp.Compiler.TcGlobals
open FSharp.Compiler.Text
open FSharp.Compiler.TypedTree
open FSharp.Compiler.TypedTreeOps

/// What is known of a value: it is part of the parameter `Param` of the function under analysis (`Smaller`: a strict part)
[<Struct>]
type private Size = { Param: int; Smaller: bool }

/// An edge (i, j, strict): the callee's parameter j gets a part of the caller's parameter i
type private Graph = Set<int * int * bool>

[<NoEquality; NoComparison>]
type private Call =
    {
        Caller: Stamp
        Callee: Stamp
        Graph: Graph
        Range: range
    }

[<NoEquality; NoComparison>]
type private Function =
    {
        Val: Val
        Params: Val list list
        Body: Expr
    }

[<NoEquality; NoComparison>]
type private Analysis =
    {
        Calls: Call list
        Loops: range list
    }

let private attributeName = "FSharp.Zero.TerminatingAttribute"

let private isMarked (v: Val) =
    v.Attribs
    |> List.exists (fun (Attrib(tcref, _, _, _, _, _, _)) -> tcref.CompiledRepresentationForNamedType.FullName = attributeName)

/// the parameter groups of a lambda and its body
let private peel expr =
    let rec loop groups e =
        match stripDebugPoints (stripExpr e) with
        | Expr.TyLambda(bodyExpr = body) -> loop groups body
        | Expr.Lambda(valParams = group; bodyExpr = body) -> loop (group :: groups) body
        | body -> List.rev groups, body

    loop [] expr

/// every function of the file, module-level and local
let private functionsOf (implFile: CheckedImplFile) =
    let functions = Dictionary<Stamp, Function>()

    let add (TBind(v, expr, _)) =
        match peel expr with
        | [], _ -> ()
        | groups, body -> functions[v.Stamp] <- { Val = v; Params = groups; Body = body }

    let folder =
        { ExprFolder0 with
            nonRecBindingsIntercept = fun () bind -> add bind
            recBindingsIntercept = fun () binds -> List.iter add binds
        }

    FoldImplFile folder () implFile
    functions

let private analyse (g: TcGlobals) (functions: Dictionary<Stamp, Function>) (fn: Function) =
    let sizes = Dictionary<Stamp, Size>()
    // `match a, b with` builds a tuple and projects it: a component keeps what is known of the value it was built from
    let tuples = Dictionary<Stamp, Expr list>()
    let calls = ResizeArray<Call>()
    let loops = ResizeArray<range>()

    fn.Params
    |> List.concat
    |> List.iteri (fun i v -> sizes[v.Stamp] <- { Param = i; Smaller = false })

    let componentsOf expr =
        match stripDebugPoints (stripExpr expr) with
        | Expr.Op(TOp.Tuple _, _, parts, _) -> ValueSome parts
        | Expr.Val(vref, _, _) ->
            match tuples.TryGetValue vref.Stamp with
            | true, parts -> ValueSome parts
            | _ -> ValueNone
        | _ -> ValueNone

    let rec sizeOf expr =
        match stripDebugPoints (stripExpr expr) with
        | Expr.Val(vref, _, _) ->
            match sizes.TryGetValue vref.Stamp with
            | true, size -> ValueSome size
            | _ -> ValueNone
        | Expr.Op((TOp.Coerce | TOp.UnionCaseProof _), _, [ whole ], _) -> sizeOf whole
        | Expr.Op(TOp.TupleFieldGet(_, i), _, [ whole ], _) ->
            match componentsOf whole with
            | ValueSome parts -> sizeOf parts[i]
            | ValueNone -> partOf whole
        | Expr.Op((TOp.UnionCaseFieldGet _ | TOp.ExnFieldGet _ | TOp.AnonRecdGet _), _, [ whole ], _) -> partOf whole
        | Expr.Op(TOp.ValFieldGet field, _, [ whole ], _) when not field.RecdField.IsMutable -> partOf whole
        | _ -> ValueNone

    and partOf whole =
        sizeOf whole |> ValueOption.map (fun size -> { size with Smaller = true })

    let bind (v: Val) size =
        match size with
        | ValueSome size when not v.IsMutable -> sizes[v.Stamp] <- size
        | _ -> ()

    let bindTo (v: Val) rhs =
        bind v (sizeOf rhs)

        match componentsOf rhs with
        | ValueSome parts when not v.IsMutable -> tuples[v.Stamp] <- parts
        | _ -> ()

    /// the edges of a call: the arguments against the parameter groups of the callee
    let graphOf (callee: Function) args : Graph =
        let rec edges offset (groups: Val list list) (args: Expr list) =
            match groups, args with
            | group :: groups, arg :: args ->
                let parts =
                    match group, stripDebugPoints (stripExpr arg) with
                    | [ _ ], _ -> [ arg ]
                    | _, Expr.Op(TOp.Tuple _, _, parts, _) when parts.Length = group.Length -> parts
                    | _ -> []

                let here =
                    parts
                    |> List.mapi (fun j part -> sizeOf part |> ValueOption.map (fun s -> s.Param, offset + j, s.Smaller))
                    |> List.choose ValueOption.toOption

                here @ edges (offset + group.Length) groups args
            | _ -> []

        Set.ofList (edges 0 callee.Params args)

    let call (callee: Function) args m =
        calls.Add
            {
                Caller = fn.Val.Stamp
                Callee = callee.Val.Stamp
                Graph = graphOf callee args
                Range = m
            }

    /// the head of a curried application and all its arguments
    let rec spine expr args =
        match stripDebugPoints (stripExpr expr) with
        | Expr.App(funcExpr = f; args = more) -> spine f (more @ args)
        | head -> head, args

    let (|Known|_|) (vref: ValRef) =
        match functions.TryGetValue vref.Stamp with
        | true, callee -> Some callee
        | _ -> None

    // the body of a local function is not walked where it is bound: it is analysed when it is called
    let isFunction (v: Val) = functions.ContainsKey v.Stamp

    let intercept walk walkInner () expr =
        let binding (TBind(v, rhs, _)) =
            if not (isFunction v) then
                walk () rhs
                bindTo v rhs

        let rec tree (targets: ResizeArray<Size voption list>[]) dtree =
            match dtree with
            | TDSwitch(input, cases, fallback, _) ->
                walk () input

                for TCase(test, sub) in cases do
                    match test with
                    | DecisionTreeTest.ActivePatternCase(activePatExpr = pattern) -> walk () pattern
                    | _ -> ()

                    tree targets sub

                Option.iter (tree targets) fallback
            | TDBind(bound, rest) ->
                binding bound
                tree targets rest
            | TDSuccess(results, target) ->
                List.iter (walk ()) results
                targets[target].Add(List.map sizeOf results)

        match expr with
        // a list, a string or an array ends; what is taken out of an immutable list is a part of it
        | CompiledForEachExpr g (ty, source, element, body, _) when isListTy g ty || isStringTy g ty || isArray1DTy g ty ->
            walk () source

            if isListTy g ty then
                bind element (partOf source)

            walk () body
        | Expr.Let(binding = bound; bodyExpr = body) ->
            binding bound
            walk () body
        | Expr.LetRec(bindings = binds; bodyExpr = body) ->
            List.iter binding binds
            walk () body
        | Expr.Match(decision = dtree; targets = targets) ->
            let reached = Array.init targets.Length (fun _ -> ResizeArray())
            tree reached dtree

            targets
            |> Array.iteri (fun t (TTarget(vals, body, _)) ->
                // a variable of a target has a size only if every path into the target gives it the same parameter
                vals
                |> List.iteri (fun i v ->
                    if reached[t].Count > 0 then
                        reached[t]
                        |> Seq.map (List.item i)
                        |> Seq.reduce (fun a b ->
                            match a, b with
                            | ValueSome a, ValueSome b when a.Param = b.Param -> ValueSome { a with Smaller = a.Smaller && b.Smaller }
                            | _ -> ValueNone)
                        |> bind v)

                walk () body)
        | Expr.App(range = m) ->
            match spine expr [] with
            | Expr.Val(valRef = Known callee), args ->
                call callee args m
                List.iter (walk ()) args
            | _ -> walkInner () expr
        // used as a value: who calls it, and with what, is not known
        | Expr.Val(valRef = Known callee; range = m) -> call callee [] m
        | Expr.Op(op = TOp.While _; range = m) ->
            loops.Add m
            walkInner () expr
        | _ -> walkInner () expr

    FoldExpr { ExprFolder0 with exprIntercept = intercept } () fn.Body

    {
        Calls = List.ofSeq calls
        Loops = List.ofSeq loops
    }

/// of two edges between the same parameters, only the strict one counts
let private compose (first: Graph) (second: Graph) : Graph =
    let edges =
        set
            [
                for i, j, s in first do
                    for j2, k, t in second do
                        if j = j2 then
                            i, k, s || t
            ]

    edges |> Set.filter (fun (i, k, strict) -> strict || not (edges.Contains((i, k, true))))

/// The size-change criterion over the closure of the calls: each way from a function back to itself that can repeat
/// (its graph composed with itself is itself) must make one parameter strictly smaller.
let private endlessRecursion (calls: Call list) =
    let outgoing = calls |> List.groupBy _.Caller |> dict
    let found = Dictionary<struct (Stamp * Stamp * Graph), range>(HashIdentity.Structural)
    let pending = Queue<struct (Stamp * Stamp * Graph)>()

    let add key m =
        if not (found.ContainsKey key) then
            found[key] <- m
            pending.Enqueue key

    for c in calls do
        add (struct (c.Caller, c.Callee, c.Graph)) c.Range

    while pending.Count > 0 do
        let struct (f, g, graph) as key = pending.Dequeue()

        match outgoing.TryGetValue g with
        | true, next ->
            for c in next do
                add (struct (f, c.Callee, compose graph c.Graph)) found[key]
        | _ -> ()

    found
    |> Seq.tryPick (fun (KeyValue(struct (f, g, graph), m)) ->
        if
            f = g
            && compose graph graph = graph
            && not (graph |> Set.exists (fun (i, j, strict) -> strict && i = j))
        then
            Some(f, m)
        else
            None)

let CheckImplFile (g: TcGlobals, implFile: CheckedImplFile) =
    let functions = functionsOf implFile
    let marked = [ for f in functions.Values do if isMarked f.Val then f ]

    if not marked.IsEmpty then
        let analyses = Dictionary<Stamp, Analysis>()

        let analysisOf stamp =
            match analyses.TryGetValue stamp with
            | true, a -> a
            | _ ->
                let a = analyse g functions functions[stamp]
                analyses[stamp] <- a
                a

        for root in marked |> List.sortBy (fun f -> f.Val.Range.StartLine, f.Val.Range.StartColumn) do
            let reached = HashSet<Stamp>()

            let rec visit stamp =
                if reached.Add stamp then
                    for c in (analysisOf stamp).Calls do
                        visit c.Callee

            visit root.Val.Stamp
            let name (stamp: Stamp) = functions[stamp].Val.DisplayName

            for stamp in reached do
                for m in (analysisOf stamp).Loops do
                    errorR (Error(FSComp.SR.tcTerminationLoop (root.Val.DisplayName, name stamp), m))

            match endlessRecursion [ for stamp in reached do yield! (analysisOf stamp).Calls ] with
            | Some(f, m) -> errorR (Error(FSComp.SR.tcTerminationNotProven (root.Val.DisplayName, name f), m))
            | None -> ()
