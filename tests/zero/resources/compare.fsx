// Every message of the compiler's resources, asked from both versions of `FSComp.SR`: the one that reads resources and
// reflects (in the built compiler) and the one with the messages written into the functions.
//   dotnet fsi compare.fsx <FSharp.Compiler.Service.dll> <compiled.dll>
open System
open System.Globalization
open System.Reflection

CultureInfo.DefaultThreadCurrentUICulture <- CultureInfo.InvariantCulture
CultureInfo.DefaultThreadCurrentCulture <- CultureInfo.InvariantCulture

let private anything =
    BindingFlags.Static ||| BindingFlags.Public ||| BindingFlags.NonPublic

// read as bytes: the script runner has a compiler of its own loaded under the same name
let private load (path: string) =
    (Assembly.Load(IO.File.ReadAllBytes path)).GetType("FSComp.SR", true)

let resources, compiled =
    match fsi.CommandLineArgs with
    | [| _; a; b |] -> load a, load b
    | _ -> failwith "usage: compare.fsx <FSharp.Compiler.Service.dll> <compiled.dll>"

let private sample (i: int) (ty: Type) : obj =
    if ty = typeof<string> then box $"<{i}{{x}}\\n>"
    elif ty = typeof<int> then box (-42 - i)
    elif ty = typeof<uint32> then box (3000000000u + uint32 i)
    elif ty = typeof<float> then box (1.25 + float i)
    else failwith $"no sample for {ty}"

let private messages =
    [|
        for m in compiled.GetMethods anything do
            if not m.IsSpecialName && m.DeclaringType = compiled && m.Name <> "GetTextOpt" && m.Name <> "RunStartupValidation" then
                m
    |]

let private differences = Collections.Generic.List<string>()

// an empty text in FSComp.txt comes back from the resources as the indentation the XML writer put into the file
let private blank (value: obj) =
    let text (s: string) = if String.IsNullOrWhiteSpace s then "" else s

    match value with
    | :? string as s -> box (text s)
    | :? (int * string) as (number, s) -> box (number, text s)
    | :? (string option) as s -> box (Option.map text s)
    | _ -> value

let private same (what: string) (expected: obj) (actual: obj) =
    let expected = blank expected

    if $"%A{expected}" <> $"%A{actual}" then
        differences.Add $"{what}: resources %A{expected}, compiled %A{actual}"

for swallow in [ false; true ] do
    for sr in [ resources; compiled ] do
        sr.GetProperty("SwallowResourceText", anything).SetValue(null, swallow)

    for m in messages do
        let types = [| for p in m.GetParameters() -> p.ParameterType |]
        let arguments = Array.mapi sample types

        match resources.GetMethod(m.Name, anything, null, types, null) with
        | null -> differences.Add $"{m.Name}: not in the resource version"
        | original -> same $"{m.Name} (swallow {swallow})" (original.Invoke(null, arguments)) (m.Invoke(null, arguments))

for m in messages do
    let text (sr: Type) =
        sr.GetMethod("GetTextOpt", anything).Invoke(null, [| box m.Name |])

    same $"GetTextOpt {m.Name}" (text resources) (text compiled)

// the diagnostic texts of FSStrings.resx, against the module `resx.fsx` writes
let private texts =
    let written = compiled.Assembly.GetType("FSharp.Compiler.FSStrings", true).GetMethod("GetString", anything)
    let manager = Resources.ResourceManager("FSStrings", resources.Assembly)

    [|
        for entry in manager.GetResourceSet(CultureInfo.InvariantCulture, true, true) |> Seq.cast<Collections.DictionaryEntry> ->
            let name = string entry.Key
            same $"FSStrings {name}" entry.Value (written.Invoke(null, [| box name |]))
    |]

for difference in Seq.truncate 10 differences do
    printfn "%s" difference

printfn "%d messages and %d diagnostic texts, %d differences" messages.Length texts.Length differences.Count
exit (if differences.Count = 0 && messages.Length > 1000 && texts.Length > 300 then 0 else 1)
