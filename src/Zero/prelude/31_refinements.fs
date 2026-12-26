// what `when` in a signature of a `.fsz` file stands for: fsz proves these when it builds a program and leaves them
// out, any other build of this repository's compiler runs them.  The compiler writes the calls (SyntaxTreeOps)
namespace FSharp.Zero

module Refinements =
    let requires (condition: bool) =
        if not condition then invalidArg "condition" "a requirement does not hold"

    let ensures (property: 'a -> bool) (result: 'a) =
        if not (property result) then invalidOp "a promise does not hold"
        result
