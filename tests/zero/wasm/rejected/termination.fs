// expect: 'countDown'
namespace FSharp.Zero

type TerminatingAttribute() =
    inherit System.Attribute()

namespace Demo

open FSharp.Zero

module Program =
    [<Terminating>]
    let rec countDown (n: int) : int = if n = 0 then 0 else countDown (n - 1)

    [<EntryPoint>]
    let main _ = countDown 3
