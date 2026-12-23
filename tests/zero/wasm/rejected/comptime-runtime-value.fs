// expect: a Comptime value depends on size, which is computed when the program runs
namespace FSharp.Zero

[<System.AttributeUsage(System.AttributeTargets.Field)>]
type ComptimeAttribute() =
    inherit System.Attribute()

namespace App

module Program =
    let size = List.length [ 1; 2; 3 ]

    [<FSharp.Zero.Comptime>]
    let table = Array.init size id

    [<EntryPoint>]
    let main _ =
        printfn "%A" table
        0
