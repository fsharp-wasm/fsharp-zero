/// Where the cells of a program come from.  For `--explain`, every expression that makes one is wrapped in a call that
/// every pass sees through and the back end emits as what it wraps: the code is the same with and without.
module internal FSharp.Zero.Wasm.Sites

open System
open System.Collections.Generic
open FSharp.Compiler.Text
open WasmGc.Core.AST
open WasmGc.Core.Traverse

[<Literal>]
let private Mark = "$at:"

/// the site a marked allocation has, and the allocation
[<return: Struct>]
let (|Site|_|) (e: WExpr) =
    match e with
    | WExpr.Call(name, [ allocation ], _) when name.StartsWith(Mark, StringComparison.Ordinal) ->
        ValueSome(struct (Int32.Parse(name.AsSpan Mark.Length), allocation))
    | _ -> ValueNone

type Sites() =
    let ranges = List<range>()

    /// marks what `e` allocates and no expression within it did, as made at `range`
    member this.Mark(range: range, e: WExpr) : WExpr =
        match e with
        | Site _ -> e
        | WExpr.StructNew _
        | WExpr.ArrayNew _
        | WExpr.ArrayNewFixed _
        | WExpr.Closure _ ->
            let inner = mapChildren (fun child -> this.Mark(range, child)) e
            ranges.Add range
            WExpr.Call(Mark + string (ranges.Count - 1), [ inner ], exprWType e)
        | _ -> mapChildren (fun child -> this.Mark(range, child)) e

    member _.Range(site: int) = ranges[site]

/// a cell the back end emitted
type Placed =
    {
        Function: string
        /// none for what the compiler makes on its own
        Site: int voption
        Type: int
        /// is it offered the cell of a value taken apart before
        Reused: bool
    }
