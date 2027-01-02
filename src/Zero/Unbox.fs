/// Rung 0 of the ladder (docs/zero-gc.md): a cell that is only ever read through the local that holds it is not made;
/// its fields are locals.  Records, tuples, options and union cases alike, for every target.  The tuple of
/// `match a, b with`, which .NET does not make either, is the common one.
module internal FSharp.Zero.Wasm.Unbox

open WasmGc.Core.AST
open WasmGc.Core.Traverse

let private packed (ty: WType) =
    match ty with
    | WType.I8
    | WType.I16 -> true
    | _ -> false

let private index (ty: WType) =
    match ty with
    | WType.Ref(i, _) -> ValueSome i
    | _ -> ValueNone

/// the cell a value builds, under casts and the marker of `--explain`
let rec private built (e: WExpr) =
    match e with
    | Sites.Site(struct (_, inner))
    | WExpr.Cast(inner, _) -> built inner
    | WExpr.StructNew(ty, fields, _) -> ValueSome(struct (ty, fields))
    | _ -> ValueNone

/// is `e` one of the cell's names, looked at as one of the types a value of the cell's has
let rec private reads (names: Set<string>) (chain: Set<int>) (e: WExpr) =
    let fits () = index (exprWType e) |> ValueOption.exists chain.Contains

    match e with
    | WExpr.LocalGet(local, _) -> names.Contains local && fits ()
    | WExpr.Cast(inner, _) -> fits () && reads names chain inner
    | _ -> false

/// is every use of the cell the reading of one of its first `count` fields, by its name or another one given to it
let rec private onlyRead (names: Set<string>) (chain: Set<int>) (count: int) (e: WExpr) : bool =
    match e with
    | WExpr.Let(alias, value, body) when reads names chain value -> onlyRead (names.Add alias) chain count body
    | WExpr.StructGet(obj, field, _) when reads names chain obj -> field < count
    | WExpr.LocalGet(local, _) -> not (names.Contains local)
    | WExpr.Assign(local, value) -> not (names.Contains local) && onlyRead names chain count value
    | _ -> children e |> List.forall (onlyRead names chain count)

let private unboxed (types: WTypeDeclEntry[]) =
    let rec chain (i: int) =
        match types[i].Def with
        | WTypeDef.Struct(_, Some parent) -> Set.add i (chain parent)
        | _ -> Set.singleton i

    let fieldTypes (i: int) =
        match types[i].Def with
        | WTypeDef.Struct(fields, _) when fields |> List.forall (fun f -> not (packed f.Type)) ->
            ValueSome [| for f in fields -> f.Type |]
        | _ -> ValueNone

    let rec expression (e: WExpr) : WExpr =
        match e with
        | WExpr.Let(name, value, body) -> binding name value body
        | _ -> mapChildren expression e

    and binding (name: string) (value: WExpr) (body: WExpr) : WExpr =
        match value with
        // what is bound or done before the cell is built is done before the name is there
        | WExpr.Let(inner, first, rest) -> binding inner first (WExpr.Let(name, rest, body))
        | WExpr.Sequence items when not items.IsEmpty ->
            let last = List.last items

            if (built last).IsSome then
                expression (WExpr.Sequence(List.take (items.Length - 1) items @ [ WExpr.Let(name, last, body) ]))
            else
                WExpr.Let(name, expression value, expression body)
        | _ ->
            let apart =
                match built value with
                | ValueSome(struct (ty, fields)) ->
                    match fieldTypes ty with
                    | ValueSome declared when onlyRead (Set.singleton name) (chain ty) fields.Length body ->
                        ValueSome(struct (ty, fields, declared))
                    | _ -> ValueNone
                | ValueNone -> ValueNone

            match apart with
            | ValueNone -> WExpr.Let(name, expression value, expression body)
            | ValueSome(struct (ty, fields, declared)) ->
                let types = chain ty
                let local (field: int) = $"{name}.{field}"

                let rec read (names: Set<string>) (e: WExpr) =
                    match e with
                    | WExpr.Let(alias, value, body) when reads names types value -> read (names.Add alias) body
                    | WExpr.StructGet(obj, field, _) when reads names types obj ->
                        WExpr.LocalGet(local field, declared[field])
                    | _ -> mapChildren (read names) e

                // from the last field outwards, so that they are computed in the order written
                let bound =
                    (List.indexed fields, read (Set.singleton name) body)
                    ||> List.foldBack (fun (i, field) rest -> WExpr.Let(local i, field, rest))

                expression bound

    expression

/// every function of a module, without the cells it only reads
let functions (types: WTypeDeclEntry list) : WFuncDecl -> WFuncDecl =
    let unbox = unboxed (Array.ofList types)
    fun f -> { f with Body = unbox f.Body }
