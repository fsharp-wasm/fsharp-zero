/// The types a guard can quantify over: those with finitely many values.  A domain knows how many values it has and
/// builds the one at an index, so checking "for all" is one loop.  Domains compose as the types do: a record or a tuple
/// is a product, a union a sum of products.
module internal FSharp.Zero.Wasm.Domain

open FSharp.Compiler.TcGlobals
open FSharp.Compiler.TypedTree
open FSharp.Compiler.TypedTreeOps
open WasmGc.Core.AST
open FSharp.Zero.Wasm.Layout
open FSharp.Zero.Wasm.Ir

/// more than this many cases are not a proof a build should attempt
[<Literal>]
let Limit = 1_000_000L

[<NoEquality; NoComparison>]
type Domain =
    {
        Size: int64
        /// the value at an index below `Size`; the index is cheap to read more than once
        At: WExpr -> WExpr
    }

let private binary op a b = WExpr.Binary(op, a, b, WType.I32)

/// `count` consecutive integers from `first`
let private integers (first: int) (count: int64) =
    {
        Size = count
        At = fun index -> if first = 0 then index else binary WBinaryOp.Add index (i32 first)
    }

/// every combination, the first component changing fastest
let private product (parts: Domain list) (build: WExpr list -> WExpr) =
    let strides = parts |> List.scan (fun stride part -> min (Limit + 1L) (stride * part.Size)) 1L

    {
        Size = List.last strides
        At =
            fun index ->
                build
                    [
                        for part, stride in List.zip parts (List.take parts.Length strides) ->
                            let shifted = if stride = 1L then index else binary WBinaryOp.DivS index (i32 (int stride))
                            part.At(binary WBinaryOp.RemS shifted (i32 (int part.Size)))
                    ]
    }

/// one alternative after the other
let private sum (result: WType) (alternatives: Domain list) =
    let rec pick (index: WExpr) (alternatives: Domain list) =
        match alternatives with
        | [] -> invalidArg (nameof alternatives) "a union has a case"
        | [ last ] -> last.At index
        | first :: rest ->
            let bound = i32 (int first.Size)
            let within = compare WCompareOp.LtS index bound
            WExpr.If(within, first.At index, pick (binary WBinaryOp.Sub index bound) rest, result)

    {
        Size = alternatives |> List.sumBy _.Size
        At = fun index -> pick index alternatives
    }

let private traverse (f: 'a -> Result<'b, string>) (items: 'a list) : Result<'b list, string> =
    (items, Ok [])
    ||> List.foldBack (fun item rest -> Result.bind (fun rest -> f item |> Result.map (fun x -> x :: rest)) rest)

/// the domain of a type, or why it has none
let ofType (g: TcGlobals) (layout: Layout) (ty: TType) : Result<Domain, string> =
    let structure index fields =
        WExpr.StructNew(index, fields, WType.Ref(index, true))

    let rec of' (seen: Set<string>) (ty: TType) : Result<Domain, string> =
        let fields seen (types: TType list) (build: WExpr list -> WExpr) =
            traverse (of' seen) types |> Result.map (fun parts -> product parts build)

        let once (name: string) (build: Set<string> -> Result<Domain, string>) =
            let key = layout.Key ty

            if seen.Contains key then
                Error $"{name} is recursive, so it has no end of values"
            else
                build (seen.Add key)

        let domain =
            match layout.Shape ty with
            | _ when isUnitTy g ty -> Ok(integers 0 1L)
            | _ when typeEquiv g ty g.bool_ty -> Ok(integers 0 2L)
            | Shape.Int32((8 | 16) as bits, signed) ->
                Ok(integers (if signed then -(1 <<< (bits - 1)) else 0) (1L <<< bits))
            | Shape.Tuple elements ->
                fields seen elements (structure (layout.TupleType(List.map layout.WType elements)))
            | Shape.Record(tcref, args) ->
                once tcref.DisplayName (fun seen ->
                    fields seen (layout.FieldTypes(tcref, args)) (structure (layout.RecordType(tcref, args))))
            | Shape.Union(tcref, args) ->
                once tcref.DisplayName (fun seen ->
                    let union = layout.Union(tcref, args)

                    List.indexed tcref.UnionCasesAsList
                    |> traverse (fun (tag, case) ->
                        let index, _ = union.Cases[tag]
                        let types = layout.CaseTypes(tcref, args, case)
                        fields seen types (fun values -> structure index (i32 tag :: values)))
                    |> Result.map (sum (WType.Ref(union.Base, true))))
            | _ -> Error "a type has too many values to try them all"

        match domain with
        | Ok d when d.Size > Limit -> Error $"a guard checks at most {Limit} cases"
        | domain -> domain

    of' Set.empty ty
