// a message whose text is only known when the program runs, and whose arguments a format says: what the compiler's
// diagnostic texts need.  .NET builds the function by reflection, fsz from the type at compile time

#if FSZ
open FSharp.Zero.Prelude

let message (template: string) (_: Printf.StringFormat<'T>) : 'T =
    Wasm.collected (Runtime.composite template)
#else
open Microsoft.FSharp.Reflection

let rec private curried (ty: System.Type) (taken: obj list) (finish: obj[] -> string) : obj =
    if FSharpType.IsFunction ty then
        let _, range = FSharpType.GetFunctionElements ty
        FSharpValue.MakeFunction(ty, fun argument -> curried range (argument :: taken) finish)
    else
        box (finish (Array.ofList (List.rev taken)))

let message (template: string) (_: Printf.StringFormat<'T>) : 'T =
    unbox (curried typeof<'T> [] (fun values -> System.String.Format(template, values)))
#endif

type Text<'T>(template: string, format: Printf.StringFormat<'T>) =
    member _.Format: 'T = message template format

let describe (kind: string) (count: int) =
    message "{1} of the kind {0}" "%s%d" kind count

[<EntryPoint>]
let main _ =
    printfn "%s" (message "nothing to fill in" "")
    printfn "%s" (message "See also {0}." "%s" "there")
    printfn "%s" (message "{0} and {1}, then {0} again" "%s%s" "a {1} b" "{0}")
    printfn "%s" (message "{{braces}} around {0}: {{{1}}}" "%d%s" 42 "x")
    printfn "%s" (message "{4} {3} {2} {1} {0}" "%d%s%f%s%d" 1 "two" 3.5 "four" -5)
    printfn "[%s]" (message "{0}" "%s" null)
    printfn "%s" (describe "gap" 3)

    let text = Text("{0} is not {1}", "%s%s")
    let expected = text.Format "int"
    printfn "%s; %s" (expected "string") (expected "bool")

    for name in [ "x"; "y" ] do
        printfn "%s" (Text("value {0}", "%s").Format name)

    0
