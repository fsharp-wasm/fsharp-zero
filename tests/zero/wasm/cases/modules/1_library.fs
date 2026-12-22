/// what a program of several files needs: values, functions and types of one file used in another
namespace Modules.Library

exception Refused of reason: string

type Colour =
    | Red
    | Green
    | Blue of shade: int

type Person = { Name: string; Age: int }

type Counter(start: int) =
    let mutable count = start

    member _.Next() =
        count <- count + 1
        count

type ISpeaker =
    abstract Speak: unit -> string

module Helpers =
    let limit = 3
    let mutable calls = 0
    let shout (s: string) = s.ToUpper()

    let identity x =
        calls <- calls + 1
        x

    let rec sum list =
        match list with
        | [] -> 0
        | x :: rest -> x + sum rest

    let private secret = 42
    let reveal () = secret
