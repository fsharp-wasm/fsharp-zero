/// What names a value or a type the same in every file that sees it
module internal FSharp.Zero.Wasm.Symbols

open System.Collections.Generic
open FSharp.Compiler.TcGlobals
open FSharp.Compiler.TypedTree
open FSharp.Compiler.TypedTreeOps
open FSharp.Zero.Wasm.Layout

/// A type as a signature and its implementation both mean it, however each spells it: abbreviations expanded, type
/// parameters numbered as they appear
let private meaning (g: TcGlobals) (ty: TType) : string =
    let numbers = Dictionary<Stamp, int>()

    let rec say ty =
        match stripTyEqns g ty with
        | TType_forall(typars, body) -> $"<{typars.Length}>{say body}"
        | TType_app(tcref, arguments, _) -> $"{fullName tcref}[{sayAll arguments}]"
        | TType_fun(domain, codomain, _) -> $"({say domain}>{say codomain})"
        | TType_tuple(info, elements) ->
            let kind = if evalTupInfoIsStruct info then "struct" else ""
            $"{kind}({sayAll elements})"
        | TType_anon(info, elements) ->
            let names = String.concat ";" info.SortedNames
            $"{{{names}:{sayAll elements}}}"
        | TType_ucase(case, arguments) -> $"{case.CaseName}[{sayAll arguments}]"
        | TType_var(typar, _) ->
            match numbers.TryGetValue typar.Stamp with
            | true, number -> $"'{number}"
            | _ ->
                numbers[typar.Stamp] <- numbers.Count
                $"'{numbers.Count - 1}"
        | TType_measure _ -> "measure"

    and sayAll types =
        types |> List.map say |> String.concat ","

    say ty

/// A file sees the values of other files as its own signature of them, not as the ones bound there, so module
/// values and members are told apart by where they live, their name and their type; locals by their stamp.
let identity (g: TcGlobals) (v: Val) : string =
    match v.TryDeclaringEntity with
    | Parent entity ->
        let ty = meaning g v.Type
        let place = if v.IsCompilerGenerated then string v.Range else ""
        $"{fullName entity}::{v.LogicalName}::{ty}{place}"
    | ParentNone -> string v.Stamp
