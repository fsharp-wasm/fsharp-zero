// expect: guard does not hold: threePressesComeBack (Dimmed true)
namespace FSharp.Zero

type GuardAttribute() =
    inherit System.Attribute()

namespace Demo

open FSharp.Zero

type Light =
    | Off
    | Dimmed of bright: bool
    | On

module Program =
    let press light =
        match light with
        | Off -> Dimmed false
        | Dimmed false -> Dimmed true
        | Dimmed true -> On
        | On -> Off

    [<Guard>]
    let threePressesComeBack (light: Light) =
        match light with
        | Dimmed true -> press (press (press light)) = light
        | _ -> press (press (press (press light))) = light

    [<EntryPoint>]
    let main _ = 0
