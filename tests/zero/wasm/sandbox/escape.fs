/// What a program can reach: its working directory and what `fsz run --dir` names, nothing else
module Escape

open System
open System.IO

let attempt (name: string) (work: unit -> string) =
    try
        printfn "%s: %s" name (work ())
    with
    | :? UnauthorizedAccessException -> printfn "%s: denied" name
    | :? IOException -> printfn "%s: not found" name

let read (path: string) () = File.ReadAllText path

[<EntryPoint>]
let main argv =
    let outside = argv.[0]
    attempt "inside" (read "inside.txt")
    attempt "absolute" (read (outside + "/secret.txt"))
    attempt "dotdot" (read "../outside/secret.txt")
    attempt "link" (read "link/secret.txt")
    attempt "dangling" (fun () ->
        File.WriteAllText("dangling", "no")
        "written")

    attempt "exists" (fun () -> string (File.Exists(outside + "/secret.txt")))

    attempt "write" (fun () ->
        File.WriteAllText(outside + "/written.txt", "no")
        "written")

    attempt "mkdir" (fun () ->
        (Directory.CreateDirectory(outside + "/made")).FullName)

    // between two opened directories the two paths are relative to different ones
    attempt "move" (fun () ->
        File.WriteAllText("moving.txt", "moved")
        File.Move("moving.txt", outside + "/moved.txt")
        File.ReadAllText(outside + "/moved.txt"))

    attempt "list" (fun () -> string (Directory.GetFiles outside).Length)
    0
