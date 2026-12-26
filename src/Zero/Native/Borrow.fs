/// What does not have to be counted.  A value that something else keeps alive for as long as it is looked at is lent,
/// not given: a parameter a function only reads, and every local that holds what is read out of such a value.  A cell
/// that is taken apart while something of its size is built afterwards is kept for that.
module internal FSharp.Zero.Wasm.Borrow

open System.Collections.Generic
open WasmGc.Core.AST
open WasmGc.Core.Traverse

/// every expression from the outermost in, so that what a name stands for is known before it is read (`fold` goes the
/// other way)
let rec private iter (f: WExpr -> unit) (e: WExpr) =
    f e
    List.iter (iter f) (children e)

/// what the types of the program say about their values
type Shapes(types: WTypeDeclEntry list, growsOnly: HashSet<int>, functions: WFuncDecl list) =
    let defs = [| for t in types -> t.Def |]

    let rec ancestors (i: int) =
        match defs[i] with
        | WTypeDef.Struct(_, Some parent) -> i :: ancestors parent
        | _ -> [ i ]

    /// the fields something writes, under every type whose values have them
    let written =
        let writes =
            [
                for f in functions do
                    yield!
                        fold
                            (fun found e ->
                                match e with
                                | WExpr.StructSet(obj, field, _) ->
                                    match exprWType obj with
                                    | WType.Ref(index, _) when not (field = 2 && growsOnly.Contains index) ->
                                        (index, field) :: found
                                    | _ -> found
                                | _ -> found)
                            []
                            f.Body
            ]

        HashSet<struct (int * int)>(
            seq {
                for index, field in writes do
                    for t in 0 .. defs.Length - 1 do
                        if List.contains index (ancestors t) || List.contains t (ancestors index) then
                            yield struct (t, field)
            }
        )

    let sizes = [| for d in defs ->
                     match d with
                     | WTypeDef.Struct(fields, _) ->
                         // as LLVM lays out `{ i32, i32, fields.. }`: each field aligned, the whole to its widest
                         let at, widest =
                             ((8, 4), fields)
                             ||> List.fold (fun (at, widest) field ->
                                 let size =
                                     match field.Type with
                                     | WType.I8 -> 1
                                     | WType.I16 -> 2
                                     | WType.I32
                                     | WType.F32 -> 4
                                     | _ -> 8

                                 (at + size - 1) / size * size + size, max widest size)

                         (at + widest - 1) / widest * widest
                     | _ -> 0 |]

    /// is a value of the type counted
    member _.Managed(ty: WType) =
        match ty with
        | WType.Ref(i, _) ->
            match defs[i] with
            | WTypeDef.Func _ -> false
            | _ -> true
        | WType.EqRef
        | WType.AnyRef
        | WType.I31ref -> true
        | _ -> false

    /// bytes of a cell of the struct type
    member _.Size(index: int) = sizes[index]

    /// does the field hold what it held when the value became visible, so that reading it needs no count of its own
    member _.Keeps(index: int, field: int) = not (written.Contains(struct (index, field)))

    /// is a cell of the size built somewhere in `e`
    member this.Builds(size: int, e: WExpr) =
        exists
            (fun e ->
                match e with
                | WExpr.StructNew(index, _, _)
                | WExpr.Closure(_, _, WType.Ref(index, _)) -> this.Size index = size
                | _ -> false)
            e

/// the local an expression looks at, through casts and whether or not it is taken there
let rec target (e: WExpr) =
    match e with
    | WExpr.LocalGet(name, _) -> ValueSome name
    | WExpr.Cast(inner, _) -> target inner
    | WExpr.Call(Ownership.Move, [ inner ], _) -> target inner
    | _ -> ValueNone

/// `let a = s.f in let b = s.g in body`: the cell `s` of the struct type, the locals read out of it with their
/// fields, the expression the last of them looks at, and what follows
let destructure (e: WExpr) =
    let rec reads (cell: string) (index: int) found last e =
        match e with
        | WExpr.Let(name, WExpr.StructGet(obj, field, _), body) when
            target obj = ValueSome cell
            && (match exprWType obj with
                | WType.Ref(i, _) -> i = index
                | _ -> false)
            && not (found |> List.exists (fun (_, f) -> f = field))
            ->
            reads cell index ((name, field) :: found) obj body
        | _ -> List.rev found, last, e

    match e with
    | WExpr.Let(_, WExpr.StructGet(obj, _, _), _) ->
        match target obj, exprWType obj with
        | ValueSome cell, WType.Ref(index, _) ->
            let found, last, body = reads cell index [] obj e
            ValueSome(struct (cell, index, found, last, body))
        | _ -> ValueNone
    | _ -> ValueNone

/// a destructuring whose last read is the last use of a cell that is ours, in a body whose ownership is marked
let takesApart (borrowed: HashSet<string>) (e: WExpr) =
    match destructure e with
    | ValueSome(struct (cell, _, _, last, _) as found) when
        not (borrowed.Contains cell)
        && exists
            (fun x ->
                match x with
                | WExpr.Call(Ownership.Move, [ WExpr.LocalGet(name, _) ], _) -> name = cell
                | _ -> false)
            last
        ->
        ValueSome found
    | _ -> ValueNone

/// is `e` a value that something else keeps alive, given the locals that are
let rec lent (shapes: Shapes) (borrowed: HashSet<string>) (e: WExpr) : bool =
    match e with
    | WExpr.LocalGet(name, _) -> borrowed.Contains name
    | WExpr.Const(WConst.Null _) -> true
    | WExpr.Cast(inner, _) -> lent shapes borrowed inner
    | WExpr.StructGet(obj, field, _) ->
        match exprWType obj with
        | WType.Ref(index, _) -> shapes.Keeps(index, field) && lent shapes borrowed obj
        | _ -> false
    | _ -> false

/// an argument that can be lent to a function that takes this one's place: nothing has to be done after the call
let stays (borrowed: HashSet<string>) (e: WExpr) =
    match e with
    | WExpr.LocalGet(name, _) -> borrowed.Contains name
    | WExpr.Const _ -> true
    | _ -> false

/// every value a local is given
let private definitions (body: WExpr) =
    let found = Dictionary<string, WExpr list>()

    let add name value =
        match found.TryGetValue name with
        | true, values -> found[name] <- value :: values
        | _ -> found[name] <- [ value ]

    iter
        (fun e ->
            match e with
            | WExpr.Let(name, value, _) -> add name value
            | WExpr.LetMut(name, value, _) -> add name value
            | WExpr.Assign(name, value) -> add name value
            | _ -> ())
        body

    found

/// the locals of a function that hold what something else keeps alive: the parameters it is lent, and whatever is
/// only ever read out of one of them
let locals (shapes: Shapes) (fn: WFuncDecl) (lentParameters: bool[]) : HashSet<string> =
    let parameters =
        [
            for i, (name, _) in List.indexed fn.Params do
                if lentParameters[i] then
                    name
        ]

    let defined = definitions fn.Body
    let types = dict [ for name, ty in fn.Locals -> name, ty ]

    let found =
        HashSet<string>(
            Seq.append
                parameters
                (defined.Keys
                 |> Seq.filter (fun name ->
                     match types.TryGetValue name with
                     | true, ty -> shapes.Managed ty
                     | _ -> false))
        )

    // the greatest set whose members are only given members' values
    let mutable more = true

    while more do
        more <- false

        for KeyValue(name, values) in defined do
            if found.Contains name && not (List.forall (lent shapes found) values) then
                found.Remove name |> ignore
                more <- true

    found

/// does the function need `parameter` for itself: to give it on, or to build in its cell
let private needs (shapes: Shapes) (lends: string -> bool[] voption) (borrowed: HashSet<string>) (fn: WFuncDecl) (parameter: string) =
    let aliases = HashSet<string>([ parameter ])

    iter
        (fun e ->
            match e with
            | WExpr.Let(name, value, _) ->
                match target value with
                | ValueSome source when aliases.Contains source -> aliases.Add name |> ignore
                | _ -> ()
            | _ -> ())
        fn.Body

    // whether it is used where a reference of one's own is wanted
    let rec consumed (e: WExpr) =
        let looked (e: WExpr) =
            match target e with
            | ValueSome _ -> false
            | _ -> consumed e

        match e with
        | WExpr.LocalGet(name, _) -> aliases.Contains name
        | WExpr.StructGet(obj, _, _)
        | WExpr.TagOf obj
        | WExpr.RefIsNull obj
        | WExpr.RefTest(obj, _)
        | WExpr.ArrayLen obj -> looked obj
        | WExpr.ArrayGet(arr, at, _) -> looked arr || consumed at
        | WExpr.Let(name, value, body) when borrowed.Contains name || aliases.Contains name -> looked value || consumed body
        | WExpr.Call(name, args, _)
        | WExpr.TailCall(name, args, _) ->
            match lends name with
            | ValueSome mask -> args |> List.indexed |> List.exists (fun (i, a) -> if mask[i] then looked a else consumed a)
            | ValueNone -> List.exists consumed args
        | _ -> List.exists consumed (children e)

    let rebuilds =
        exists
            (fun e ->
                match destructure e with
                | ValueSome(struct (cell, index, _, _, body)) -> aliases.Contains cell && shapes.Builds(shapes.Size index, body)
                | ValueNone -> false)
            fn.Body

    rebuilds || consumed fn.Body

/// for each function which of its parameters it is only lent.  A function that is called through a pointer takes all
/// it is given; so does one that another function calls in its place with something it would have to drop afterwards
let parameters (shapes: Shapes) (functions: WFuncDecl list) (roots: string list) =
    let pointed =
        HashSet<string>(
            seq {
                yield! roots

                for f in functions do
                    if f.Exported then
                        yield f.Name

                    yield!
                        fold
                            (fun found e ->
                                match e with
                                | WExpr.FuncRef name
                                | WExpr.Closure(name, _, _) -> name :: found
                                | _ -> found)
                            []
                            f.Body
            }
        )

    let masks = Dictionary<string, bool[]>()

    for f in functions do
        let assigned = Ownership.mutables f.Body

        masks[f.Name] <-
            [|
                for name, ty in f.Params -> not (pointed.Contains f.Name) && shapes.Managed ty && not (assigned.Contains name)
            |]

    let lends (name: string) =
        match masks.TryGetValue name with
        | true, mask -> ValueSome mask
        | _ -> ValueNone

    // parameters only ever turn from lent to taken, so this ends
    let mutable more = true

    while more do
        more <- false

        for f in functions do
            let mask = masks[f.Name]
            let borrowed = locals shapes f mask

            for i, (name, _) in List.indexed f.Params do
                if mask[i] && needs shapes lends borrowed f name then
                    mask[i] <- false
                    more <- true

            let borrowed = locals shapes f mask

            iter
                (fun e ->
                    match e with
                    | WExpr.TailCall(callee, args, _) ->
                        match lends callee with
                        | ValueSome theirs ->
                            for i, argument in List.indexed args do
                                if theirs[i] && not (stays borrowed argument) then
                                    theirs[i] <- false
                                    more <- true
                        | ValueNone -> ()
                    | _ -> ())
                f.Body

    masks
