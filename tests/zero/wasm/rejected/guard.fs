// expect: guard does not hold: reversingKeepsTheOrder (guard.fs:
namespace FSharp.Zero

type GuardAttribute() =
    inherit System.Attribute()

namespace Demo

open FSharp.Zero

module Program =
    [<Guard>]
    let reversingKeepsTheOrder () = List.rev [ 1; 2; 3 ] = [ 1; 2; 3 ]

    [<EntryPoint>]
    let main _ = 0
