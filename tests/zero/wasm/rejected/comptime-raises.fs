// expect: a Comptime value could not be computed
namespace FSharp.Zero

[<System.AttributeUsage(System.AttributeTargets.Field)>]
type ComptimeAttribute() =
    inherit System.Attribute()

namespace App

module Program =
    [<FSharp.Zero.Comptime>]
    let quotient = List.sum [ 1; 2; 3 ] / List.length []

    [<EntryPoint>]
    let main _ = quotient
