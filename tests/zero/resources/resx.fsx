// FSStrings.resx as a module, for a compiler that has no .NET and so no resources (FSZ).
//   dotnet fsi resx.fsx <FSStrings.resx> <FSStrings.fs>
open System
open System.IO
open System.Xml.Linq

let resx, target =
    match fsi.CommandLineArgs with
    | [| _; resx; target |] -> resx, target
    | _ -> failwith "usage: resx.fsx <FSStrings.resx> <FSStrings.fs>"

let private literal (text: string) =
    let escaped =
        text
        |> String.collect (function
            | '\\' -> @"\\"
            | '"' -> "\\\""
            | '\n' -> @"\n"
            | '\r' -> @"\r"
            | '\t' -> @"\t"
            | c when Char.IsControl c -> sprintf @"\u%04x" (int c)
            | c -> string c)

    $"\"{escaped}\""

let private element (name: string) = XName.op_Implicit name

let private cases =
    [
        for data in XDocument.Load(resx).Root.Elements(element "data") ->
            let name = data.Attribute(element "name").Value
            let text = data.Element(element "value").Value
            $"    | {literal name} -> {literal text}"
    ]

File.WriteAllLines(
    target,
    [
        $"// generated from {Path.GetFileName resx} by resx.fsx"
        "module internal FSharp.Compiler.FSStrings"
        ""
        "let GetString (name: string) : string ="
        "    match name with"
        yield! cases
        "    | other -> failwith (\"no resource text \" + other)"
    ]
)
