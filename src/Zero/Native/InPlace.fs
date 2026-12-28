/// `[<InPlace>]`: every cell a function builds is paid for by one it takes apart, on every path, so that with data of its
/// own it allocates nothing.  Checked on the module the code is made from, with the borrowing and the reuse that the
/// native back end places, so that what is accepted here is what happens there.
module internal FSharp.Zero.Wasm.InPlace

open System.Collections.Generic
open WasmGc.Core.AST
open WasmGc.Core.Traverse

/// the cells at hand, by size
type private Cells = Map<int, int>

let private count (size: int) (cells: Cells) =
    defaultArg (cells.TryFind size) 0

let private add (size: int) (by: int) (cells: Cells) = cells.Add(size, count size cells + by)

/// what is there whichever way was taken
let private either (a: Cells) (b: Cells) : Cells =
    a |> Map.map (fun size n -> min n (count size b))

/// the functions that raise whatever they are given, and whether an expression does: what such a path builds is the
/// exception, and needs no cell
let private raising (functions: WFuncDecl list) =
    let found = HashSet<string>()

    let rec raises (e: WExpr) =
        match e with
        | WExpr.Throw _ -> true
        | WExpr.Call(name, args, _)
        | WExpr.TailCall(name, args, _) -> found.Contains name || List.exists raises args
        | WExpr.If(condition, yes, no, _) -> raises condition || (raises yes && raises no)
        | WExpr.Let(_, value, body)
        | WExpr.LetMut(_, value, body) -> raises value || raises body
        | WExpr.Sequence items -> List.exists raises items
        | WExpr.Block(_, body, _) -> raises body
        | _ -> false

    let mutable more = true

    while more do
        more <- false

        for f in functions do
            if raises f.Body && found.Add f.Name then
                more <- true

    raises

/// the functions that may make an object when called.  Those marked are taken to make none: they are checked
let private allocating (marked: string -> bool) (imports: HashSet<string>) (raises: WExpr -> bool) (functions: WFuncDecl list) =
    let found = HashSet<string>()

    let rec makes (e: WExpr) =
        not (raises e)
        && match e with
           | WExpr.StructNew _
           | WExpr.ArrayNew _
           | WExpr.ArrayNewFixed _
           | WExpr.Closure _
           | WExpr.CallVirtual _
           | WExpr.CallRef _
           | WExpr.ReturnCallRef _ -> true
           | WExpr.Call(name, args, _)
           | WExpr.TailCall(name, args, _) -> imports.Contains name || found.Contains name || List.exists makes args
           | _ -> List.exists makes (children e)

    let mutable more = true

    while more do
        more <- false

        for f in functions do
            if not (marked f.Name) && makes f.Body && found.Add f.Name then
                more <- true

    found

/// does the function itself keep a second reference to the cell the local holds?  Then it is shared when it is taken
/// apart, whoever else holds it, and nothing can be built into it
let private shared (lends: string -> bool[] voption) (cell: string) (body: WExpr) =
    let aliases =
        fold
            (fun found e ->
                match e with
                | WExpr.Let(name, value, _) ->
                    match Borrow.target value with
                    | ValueSome source -> (name, source) :: found
                    | ValueNone -> found
                | _ -> found)
            []
            body

    let held = HashSet<string>([ cell ])
    let mutable more = true

    while more do
        more <- false

        for name, source in aliases do
            if held.Contains name <> held.Contains source then
                held.Add name |> ignore
                held.Add source |> ignore
                more <- true

    // a use that wants a reference of its own and is not the last one takes a new reference
    let rec copied (e: WExpr) =
        let looked (e: WExpr) =
            match Borrow.target e with
            | ValueSome _ -> false
            | ValueNone -> copied e

        match e with
        | WExpr.Call(Ownership.Move, _, _) -> false
        | WExpr.LocalGet(name, _) -> held.Contains name
        | WExpr.StructGet(obj, _, _)
        | WExpr.TagOf obj
        | WExpr.RefIsNull obj
        | WExpr.RefTest(obj, _) -> looked obj
        | WExpr.Call(name, args, _)
        | WExpr.TailCall(name, args, _) ->
            match lends name with
            | ValueSome mask -> args |> List.indexed |> List.exists (fun (i, a) -> if mask[i] then looked a else copied a)
            | ValueNone -> List.exists copied args
        | _ -> List.exists copied (children e)

    copied body

/// what keeps a marked function from running in place: `(its name in the module, what it does)`
let check (growsOnly: HashSet<int>) (marked: string list) (wmod: WModule) : (string * string) list =
    if marked.IsEmpty then
        []
    else
        let functions = wmod.Functions
        let marked = HashSet<string>(marked)
        let shapes = Borrow.Shapes(wmod.Types, growsOnly, functions)
        let lent = Borrow.parameters shapes functions [ "_start" ]
        let raises = raising functions
        let types = Array.ofList wmod.Types

        let imports =
            HashSet<string> [
                for i in wmod.Imports -> if i.CallName = "" then i.Name else i.CallName
            ]

        let allocates = allocating marked.Contains imports raises functions

        let lends (name: string) =
            match lent.TryGetValue name with
            | true, mask -> ValueSome mask
            | _ -> ValueNone

        /// `List`1_op_ColonColon` is a list cell to who wrote it
        let shown (index: int) =
            let name = types[index].Name

            if name.Contains "op_ColonColon" then
                "a list cell"
            elif name.StartsWith "env" then
                "a closure"
            else
                $"a `{name.Split([| '`'; '_' |])[0]}`"

        let plain (name: string) = name.Split('$')[0]

        [
            for fn in functions do
                if marked.Contains fn.Name then
                    let borrowed = Borrow.locals shapes fn lent[fn.Name]

                    let found = ResizeArray<string>()
                    let report what = found.Add what
                    let body = Ownership.mark shapes.Managed borrowed lends fn.Body

                    let rec walk (cells: Cells) (e: WExpr) : Cells =
                        let all cells items = List.fold walk cells items

                        if raises e then
                            cells
                        else
                            match e with
                            | WExpr.Let _ when (Borrow.takesApart borrowed e).IsSome ->
                                let struct (cell, index, _, _, rest) = (Borrow.takesApart borrowed e).Value
                                let at = if shared lends cell body then cells else add (shapes.Size index) 1 cells
                                // the cell is there for what follows the match, and no further
                                either cells (walk at rest)
                            | WExpr.StructNew(index, fields, _) ->
                                let cells = all cells fields
                                let size = shapes.Size index

                                if count size cells > 0 then
                                    add size -1 cells
                                else
                                    report
                                        $"builds {shown index} with no cell of that size to build it in: none is taken apart here that is not used again"
                                    cells
                            | WExpr.ArrayNew _
                            | WExpr.ArrayNewFixed _ ->
                                report "makes an array or a string"
                                all cells (children e)
                            | WExpr.Closure _ ->
                                report "makes a closure"
                                all cells (children e)
                            | WExpr.CallVirtual _
                            | WExpr.CallRef _
                            | WExpr.ReturnCallRef _ ->
                                report "calls through a value, which may allocate"
                                all cells (children e)
                            | WExpr.Call(name, args, _)
                            | WExpr.TailCall(name, args, _) ->
                                if imports.Contains name || allocates.Contains name then
                                    report $"calls `{plain name}`, which allocates"

                                all cells args
                            | WExpr.If(condition, yes, no, _) ->
                                let cells = walk cells condition

                                match raises yes, raises no with
                                | true, _ -> walk cells no
                                | _, true -> walk cells yes
                                | _ -> either (walk cells yes) (walk cells no)
                            | WExpr.SwitchInt(scrutinee, cases, fallback, _) ->
                                let cells = walk cells scrutinee

                                (walk cells fallback, cases)
                                ||> List.fold (fun after (_, body) ->
                                    if raises body then after else either after (walk cells body))
                            // a cell taken apart outside pays for one round only, so for none
                            | WExpr.Loop(_, body, _) ->
                                walk Map.empty body |> ignore
                                cells
                            | WExpr.TryCatch(body, handler, _, _) ->
                                let inner = walk cells body

                                match handler with
                                | Some(_, handler) -> either inner (walk Map.empty handler)
                                | None -> inner
                            | _ -> all cells (children e)

                    walk Map.empty body |> ignore

                    for what in Seq.distinct found -> fn.Name, what
        ]
