/// Classes, interfaces and object expressions.
///
/// The whole program is known, so there are no vtables: every object carries the number of its type, and a method
/// slot that is called virtually becomes one function that branches on that number to the implementations.  A type
/// test is such a branch too; `ref.test` cannot serve, because WebAssembly GC identifies types of the same structure.
module internal FSharp.Zero.Wasm.Objects

open System.Collections.Generic
open FSharp.Compiler.TypedTree
open WasmGc.Core.AST
open FSharp.Zero.Wasm.Layout
open FSharp.Zero.Wasm.Ir

/// A method slot as a call site or an implementation names it
[<NoEquality; NoComparison>]
type Slot =
    {
        /// the key of the declaring type
        Owner: string
        Name: string
        MethodArgs: TType list
        /// after `this`
        Parameters: WType list
        Result: WType
    }

/// The call of one implementation with `this` and the arguments
type Implementation = WExpr -> WExpr list -> WExpr

[<NoEquality; NoComparison>]
type private ObjectType =
    {
        /// the keys of the type, its base classes and its interfaces
        Kinds: HashSet<string>
        Implement: Slot -> Implementation option
    }

[<NoEquality; NoComparison>]
type private Dispatcher =
    {
        Name: string
        Slot: Slot
        /// the call per type number; None for a type that does not implement the slot
        Targets: Dictionary<int, WExpr option>
    }

/// a balanced tree of comparisons over entries sorted by type number
let rec private branch (id: WExpr) (entries: (int * WExpr)[]) (ty: WType) : WExpr =
    if entries.Length = 1 then
        snd entries[0]
    else
        let half = entries.Length / 2
        let left, right = Array.splitAt half entries
        WExpr.If(compare WCompareOp.LtS id (i32 (fst right[0])), branch id left ty, branch id right ty, ty)

type Objects(layout: Layout, ir: ModuleBuilder) =
    let types = ResizeArray<ObjectType>()
    let dispatchers = Dictionary<string, Dispatcher>()
    let tests = Dictionary<string, string>()

    let typeNumber (value: WExpr) =
        WExpr.StructGet(WExpr.Cast(value, WType.Ref(layout.ObjectType, true)), 0, WType.I32)

    let self = WType.Ref(layout.ObjectType, true)

    /// Takes a new concrete type; its number is stored in every object of it
    member _.Register(kinds: string seq, implement: Slot -> Implementation option) : int =
        types.Add { Kinds = HashSet<string>(kinds); Implement = implement }
        types.Count - 1

    member _.Dispatch(slot: Slot, self: WExpr, arguments: WExpr list, tail: bool) : WExpr =
        let types' = slot.Parameters |> List.map wTypeKey |> String.concat ","
        let key = $"{slot.Owner}.{slot.Name}<{layout.Keys slot.MethodArgs}>({types'}):{wTypeKey slot.Result}"

        let dispatcher =
            match dispatchers.TryGetValue key with
            | true, dispatcher -> dispatcher
            | _ ->
                let dispatcher =
                    {
                        Name = ir.Fresh $"virtual_{slot.Name}"
                        Slot = slot
                        Targets = Dictionary()
                    }

                dispatchers[key] <- dispatcher
                dispatcher

        // an `obj` is any reference to the types of WebAssembly
        let root = WType.Ref(layout.ObjectType, true)
        let self = if exprWType self = root then self else WExpr.Cast(self, root)

        if tail then
            WExpr.TailCall(dispatcher.Name, self :: arguments, slot.Result)
        else
            WExpr.Call(dispatcher.Name, self :: arguments, slot.Result)

    /// whether the value (any reference) is an object of a type with this key among its kinds
    member _.Is(kind: string, value: WExpr) : WExpr =
        let name =
            match tests.TryGetValue kind with
            | true, name -> name
            | _ ->
                let name = ir.Fresh "isa"
                tests[kind] <- name
                name

        WExpr.Call(name, [ value ], WType.I32)

    /// Once nothing else is left to compile: finds the implementations, which may compile more, then writes the
    /// dispatchers and the type tests
    member _.Complete(drain: unit -> unit) =
        let parameters (slot: Slot) =
            [ for i, ty in List.indexed slot.Parameters -> $"a{i}", ty ]

        // the call is written as soon as its target is known: writing it may ask for more to be compiled
        let resolve () =
            let mutable found = false

            for dispatcher in Seq.toArray dispatchers.Values do
                for number in 0 .. types.Count - 1 do
                    if not (dispatcher.Targets.ContainsKey number) then
                        let arguments = [ for name, ty in parameters dispatcher.Slot -> WExpr.LocalGet(name, ty) ]

                        let target =
                            types[number].Implement dispatcher.Slot
                            |> Option.map (fun call -> call (WExpr.LocalGet("self", self)) arguments)

                        dispatcher.Targets[number] <- target
                        found <- found || target.IsSome

            found

        drain ()

        while resolve () do
            drain ()

        for dispatcher in dispatchers.Values do
            let slot = dispatcher.Slot
            let this' = WExpr.LocalGet("self", self)

            let entries =
                [|
                    for KeyValue(number, target) in dispatcher.Targets do
                        match target with
                        | Some call -> number, call
                        | None -> ()
                |]
                |> Array.sortBy fst

            let body =
                if entries.Length = 0 then
                    // a slot no type of the program implements is never reached with a value
                    WExpr.Cast(defaultOf slot.Result, slot.Result)
                else
                    branch (typeNumber this') entries slot.Result

            ir.AddFunction(dispatcher.Name, ("self", self) :: parameters slot, slot.Result, body)

        for KeyValue(kind, name) in tests do
            let value = WExpr.LocalGet("value", WType.AnyRef)
            let id = typeNumber value

            let among =
                (i32 0, [ for number in 0 .. types.Count - 1 -> number ])
                ||> List.fold (fun any number ->
                    if types[number].Kinds.Contains kind then
                        orElse (equalsI32 id (i32 number)) any
                    else
                        any)

            let body =
                WExpr.If(WExpr.RefTest(value, WType.Ref(layout.ObjectType, false)), among, i32 0, WType.I32)

            ir.AddFunction(name, [ "value", WType.AnyRef ], WType.I32, body)
