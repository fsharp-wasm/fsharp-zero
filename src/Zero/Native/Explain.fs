/// `--explain`: every place of a native program that makes a cell, the rung of the ladder it is on (docs/zero-gc.md),
/// and what keeps it from a better one.  The cells are those the back end emitted; the reasons come from the same
/// borrowing and reuse it placed them with.
module internal FSharp.Zero.Wasm.Explain

open System
open System.Collections.Generic
open System.IO
open FSharp.Compiler.Text
open WasmGc.Core.AST
open WasmGc.Core.Traverse

type Format =
    | Text
    | Json

type Cell =
    {
        File: string
        Line: int
        Column: int
        Function: string
        Type: string
        /// none where the size is known as the program runs
        Bytes: int voption
        Rung: int
        Discipline: string
        Because: string list
        /// made by code of the base library, not of the program
        Library: bool
    }

/// as much of JSON as the report needs, written without reflection
type private Value =
    | Number of int
    | String of string
    | Flag of bool
    | Null
    | Items of Value list
    | Members of (string * Value) list

let private quoted (text: string) =
    let escaped (c: char) =
        match c with
        | '"' -> "\\\""
        | '\\' -> "\\\\"
        | '\n' -> "\\n"
        | '\t' -> "\\t"
        | c when c < ' ' -> "\\u" + (int c).ToString "x4"
        | c -> string c

    "\"" + String.collect escaped text + "\""

let rec private written (indent: string) (value: Value) : string =
    let inner = indent + "  "

    let block (opening: string) (closing: string) (parts: string list) =
        if parts.IsEmpty then
            opening + closing
        else
            let lines = parts |> List.map (fun part -> inner + part) |> String.concat ",\n"
            $"{opening}\n{lines}\n{indent}{closing}"

    match value with
    | Number n -> string n
    | String text -> quoted text
    | Flag flag -> if flag then "true" else "false"
    | Null -> "null"
    | Items items -> block "[" "]" (List.map (written inner) items)
    | Members members -> block "{" "}" [ for name, v in members -> quoted name + ": " + written inner v ]

let private json (c: Cell) =
    Members
        [
            "file", String c.File
            "line", Number c.Line
            "column", Number c.Column
            "function", String c.Function
            "type", String c.Type
            "bytes", (match c.Bytes with
                      | ValueSome bytes -> Number bytes
                      | ValueNone -> Null)
            "rung", Number c.Rung
            "discipline", String c.Discipline
            "because", Items(List.map String c.Because)
            "library", Flag c.Library
        ]

/// where a value goes
type private Dest =
    | Looked
    | Leaves of why: string
    | Local of string

/// `items_1` was `items` in the source; what the compiler named itself has no name there
let private spoken (name: string) =
    let name = Cycles.unnumbered name
    let part (c: char) = Char.IsLetterOrDigit c || c = '_' || c = '\''

    if name <> "" && (Char.IsLetter name[0] || name[0] = '_') && String.forall part name then
        $"`{name}`"
    else
        "the value taken apart here"

/// `loop@12-3` as who wrote it says it: without what tells instances and the library's overloads apart
let private plain (name: string) =
    // the functions the compiler writes for a type are named after all of it
    if name.Contains '<' || name.Contains '`' then
        "a function of the compiler"
    else
        // `loop@12-3` is a closure within `loop`
        let cut = name.Split([| '$'; '@' |])
        let name = Cycles.unnumbered cut[0]
        let at = name.LastIndexOf '_'

        if name = "" then
            "the start of the program"
        // the library tells its overloads apart by small letters after the name
        elif at > 0 && Char.IsUpper name[0] && String.forall (fun c -> c >= 'a' && c <= 'z') (name.Substring(at + 1)) then
            name.Substring(0, at)
        else
            name

/// which cells each allocation of a function ends up in: looked at only, or kept by something that outlives it
let private flows (lends: string -> bool[] voption) (types: WTypeDeclEntry[]) (fn: WFuncDecl) =
    let sites = Dictionary<int, Dest>()
    let uses = Dictionary<string, HashSet<Dest>>()
    let breaks = Dictionary<string, Dest>()
    let joins = Dictionary<string, string list>()

    let used (name: string) (into: Dest) =
        match uses.TryGetValue name with
        | true, found -> found.Add into |> ignore
        | _ -> uses[name] <- HashSet [ into ]

    let field (index: int) (i: int) =
        match types[index].Def with
        | WTypeDef.Struct(fields, _) when i < fields.Length -> Cycles.fieldName types index (List.item i fields).Name
        | _ -> Cycles.typeName types index

    let rec walk (into: Dest) (e: WExpr) =
        let look = walk Looked
        let stored (what: string) = walk (Leaves what)
        let holder (index: int) =
            match Cycles.typeName types index with
            | "closure" -> stored "captured by a closure"
            | name -> stored $"stored in `{name}`"

        let passed (name: string) (args: WExpr list) =
            let mask = lends name

            for i, argument in List.indexed args do
                match mask with
                | ValueSome mask when mask[i] -> look argument
                | _ -> stored $"handed over to `{plain name}`, not only lent to it" argument

        match e with
        | Sites.Site(struct (site, allocation)) ->
            sites[site] <- into
            walk into allocation
        | WExpr.LocalGet(name, _) -> used name into
        | WExpr.Cast(inner, _) -> walk into inner
        | WExpr.Let(name, value, body)
        | WExpr.LetMut(name, value, body) ->
            walk (Local name) value
            walk into body
        | WExpr.Assign(name, value) -> walk (Local name) value
        | WExpr.GlobalSet(_, value) -> stored "kept in a global" value
        | WExpr.StructNew(index, fields, _) -> List.iter (holder index) fields
        | WExpr.Closure(_, captures, _) -> List.iter (stored "captured by a closure") captures
        | WExpr.ArrayNewFixed(_, items, _) -> List.iter (stored "stored in an array") items
        | WExpr.ArrayNew(_, size, init, _) ->
            look size
            stored "stored in an array" init
        | WExpr.StructSet(obj, i, value) ->
            look obj

            match exprWType obj with
            | WType.Ref(index, _) -> stored $"stored in `{field index i}`" value
            | _ -> stored "stored in an object" value
        | WExpr.ArraySet(array, at, value) ->
            look array
            look at
            stored "stored in an array" value
        | WExpr.Call(name, args, _)
        | WExpr.TailCall(name, args, _) -> passed name args
        | WExpr.CallRef(_, args, code, _)
        | WExpr.ReturnCallRef(_, args, code, _) ->
            look code
            List.iter (stored "given to a function value") args
        | WExpr.CallVirtual(box, _, _, _, _, args, _) ->
            look box
            List.iter (stored "given to a method") args
        | WExpr.If(condition, yes, no, _) ->
            look condition
            walk into yes
            walk into no
        | WExpr.SwitchInt(scrutinee, cases, fallback, _) ->
            look scrutinee
            cases |> List.iter (snd >> walk into)
            walk into fallback
        | WExpr.Sequence items ->
            items |> List.iteri (fun i item -> walk (if i = items.Length - 1 then into else Looked) item)
        | WExpr.Block(label, body, _)
        | WExpr.Loop(label, body, _) ->
            breaks[label] <- into
            walk into body
        | WExpr.Break(label, Some value) ->
            walk
                (match breaks.TryGetValue label with
                 | true, into -> into
                 | _ -> Looked)
                value
        | WExpr.Return(Some value) -> stored "returned to the caller" value
        | WExpr.Throw value -> stored "raised" value
        | WExpr.TryCatch(body, handler, _, _) ->
            walk into body
            handler |> Option.iter (snd >> walk into)
        | WExpr.JoinPoint(label, parameters, body, rest, _) ->
            joins[label] <- List.map fst parameters
            walk into body
            walk into rest
        | WExpr.JoinApply(label, args, _) ->
            match joins.TryGetValue label with
            | true, parameters -> List.iter2 (fun p a -> walk (Local p) a) parameters args
            | _ -> List.iter look args
        | _ -> List.iter look (children e)

    walk (if fn.Result = WType.Void then Looked else Leaves "returned to the caller") fn.Body

    /// why a value that goes `into` outlives the function, if it does
    let escapes (into: Dest) =
        let seen = HashSet<string>()

        let rec reasons (into: Dest) : string seq =
            seq {
                match into with
                | Looked -> ()
                | Leaves why -> yield why
                | Local name ->
                    if seen.Add name then
                        match uses.TryGetValue name with
                        | true, found ->
                            for next in found do
                                yield! reasons next
                        | _ -> ()
            }

        reasons into |> Seq.distinct |> Seq.truncate 2 |> List.ofSeq

    fun (site: int) ->
        match sites.TryGetValue site with
        | true, into -> escapes into
        | _ -> []

/// why a cell of the size is not built where one was taken apart
let private notInPlace (shapes: Borrow.Shapes) (borrowed: HashSet<string>) (marked: WExpr) =
    let apart =
        fold
            (fun found e ->
                match Borrow.destructure e with
                | ValueSome(struct (cell, index, _, _, _)) ->
                    (cell, shapes.Size index, (Borrow.takesApart borrowed e).IsSome) :: found
                | ValueNone -> found)
            []
            marked

    fun (size: int) ->
        let fits = apart |> List.filter (fun (_, s, _) -> s = size)

        match fits |> List.tryFind (fun (_, _, owned) -> owned), fits, apart with
        | Some(cell, _, _), _, _ -> $"{spoken cell} has a cell of this size, but is not taken apart on the way here"
        | None, (cell, _, _) :: _, _ when borrowed.Contains cell ->
            $"{spoken cell} has a cell of this size, but is only lent here: whoever gave it keeps it"
        | None, (cell, _, _) :: _, _ -> $"{spoken cell} has a cell of this size, but is used again after it is taken apart"
        | None, [], (_, other, _) :: _ -> $"what is taken apart here has {other} bytes, this has {size}"
        | None, [], [] -> "nothing is taken apart here whose cell it could be built in"

/// the functions that can run
let private reachable (functions: WFuncDecl list) =
    let byName = dict [ for f in functions -> f.Name, f ]
    let found = HashSet<string>()

    let rec visit (name: string) =
        match byName.TryGetValue name with
        | true, f when found.Add name ->
            f.Body
            |> fold
                (fun () e ->
                    match e with
                    | WExpr.Call(callee, _, _)
                    | WExpr.TailCall(callee, _, _)
                    | WExpr.FuncRef callee
                    | WExpr.Closure(callee, _, _) -> visit callee
                    | _ -> ())
                ()
        | _ -> ()

    for f in functions do
        if f.Exported || f.Name = "_start" then
            visit f.Name

    found

/// `file` as seen from `directory`, both full paths
let private relative (directory: string) (file: string) =
    let parts (path: string) =
        path.Split([| '/'; '\\' |]) |> List.ofArray |> List.filter ((<>) "")

    let rec apart from into =
        match from, into with
        | f :: from, i :: into when f = i -> apart from into
        | _ -> List.map (fun _ -> "..") from @ into

    apart (parts directory) (parts file) |> String.concat "/"

/// the cells of the program that can be made, and how many constants are made once before it runs
let private cells (sites: Sites.Sites) (sources: string list) (emitted: Llvm.Emitted) (wmod: WModule) =
    let types = Array.ofList wmod.Types
    let functions = dict [ for f in wmod.Functions -> f.Name, f ]
    let reached = reachable wmod.Functions
    let own = HashSet<string>(List.map (fun (s: string) -> Path.GetFullPath s) sources)

    let lends (name: string) =
        match emitted.Lent.TryGetValue name with
        | true, mask -> ValueSome mask
        | _ -> ValueNone

    let analysed = Dictionary<string, (int -> string list) * (int -> string)>()

    let analysis (name: string) =
        match analysed.TryGetValue name with
        | true, found -> found
        | _ ->
            let fn = functions[name]
            let borrowed = Borrow.locals emitted.Shapes fn emitted.Lent[name]
            let marked = Ownership.mark emitted.Shapes.Managed borrowed lends fn.Body
            let found = flows lends types fn, notInPlace emitted.Shapes borrowed marked
            analysed[name] <- found
            found

    let explain (placed: Sites.Placed) (site: int) =
        let range = sites.Range site
        let escapes, fresh = analysis placed.Function
        let def = types[placed.Type].Def
        let isArray = def.IsArray
        let size = if isArray then ValueNone else ValueSome(emitted.Shapes.Size placed.Type)

        let stack =
            match escapes site with
            | [] -> "not on the stack: it does not outlive the function, but stack allocation is not built yet"
            | why -> "not on the stack: " + String.concat ", and " why

        let heap =
            [
                if isArray then
                    "not in place: arrays and strings are not built in place"
                else
                    "not in place: " + fresh size.Value
                stack
            ]

        let rung, discipline, because =
            match emitted.Cycles.Round placed.Type with
            | Some round -> 8, "cycle candidate", $"not only counted: its type can reach itself, {round}" :: heap
            | None when placed.Reused ->
                5,
                "in place",
                [
                    "built in the cell of a value taken apart before, when nothing else holds that one; a new cell otherwise"
                    "not freed without a test: whether it is shared is only known as the program runs"
                ]
            | None -> 6, "counted", heap

        let generated = Range.equals range Range.range0
        let file = Path.GetFullPath range.FileName
        let library = not (own.Contains file)

        {
            File =
                if generated then "(generated)"
                elif library then Path.GetFileName file
                else relative Environment.CurrentDirectory file
            Line = if generated then 0 else range.StartLine
            Column = if generated then 0 else range.StartColumn + 1
            Function = plain placed.Function
            Type =
                match def with
                | WTypeDef.Array(WType.I16, _) -> "string"
                | WTypeDef.Array _ -> "array"
                | _ -> Cycles.typeName types placed.Type
            Bytes = size
            Rung = rung
            Discipline = discipline
            Because = because
            Library = library
        }

    let live = emitted.Cells |> List.filter (fun c -> reached.Contains c.Function)

    live
    |> List.choose (fun placed ->
        match placed.Site with
        | ValueSome site -> Some(explain placed site)
        | ValueNone -> None)
    |> List.distinct
    |> List.sortBy (fun c -> c.Library, c.File, c.Line, c.Column, c.Function),
    live |> List.sumBy (fun c -> if c.Site.IsNone then 1 else 0)

let report (format: Format) (sites: Sites.Sites) (sources: string list) (emitted: Llvm.Emitted) (wmod: WModule) =
    let cells, constants = cells sites sources emitted wmod
    let cycles = emitted.Cycles.Reasons

    match format with
    | Json ->
        Members
            [
                "cycles", Items(List.map String cycles)
                "constants", Number constants
                "cells", Items(List.map json cells)
            ]
        |> written ""
        |> printfn "%s"
    | Text ->
        if cycles.IsEmpty then
            printfn "cycle collector: none, no value of this program can reach itself"
        else
            printfn "cycle collector: watches what can reach itself, one way round each:"
            cycles |> List.iter (printfn "  %s")

        printfn "constants made once, before the program runs (rung 1): %d" constants

        let show (c: Cell) =
            let at = if c.Line = 0 then c.File else $"{c.File}:{c.Line}:{c.Column}"
            let size =
                match c.Bytes with
                | ValueSome bytes -> $", {bytes} bytes"
                | ValueNone -> ""
            printfn "%s  %s  %s%s  rung %d %s" at c.Function c.Type size c.Rung c.Discipline
            c.Because |> List.iter (printfn "    %s")

        let library, own = cells |> List.partition (fun c -> c.Library)
        List.iter show own

        if not library.IsEmpty then
            printfn "in the base library:"
            List.iter show library
