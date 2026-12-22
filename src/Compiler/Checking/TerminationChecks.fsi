// fsharp-zero. Licensed under the MIT license, see License.txt in the project root.

/// Termination of functions marked [<FSharp.Zero.Terminating>], the ground that type-level computation needs.
module internal FSharp.Compiler.TerminationChecks

open FSharp.Compiler.TcGlobals
open FSharp.Compiler.TypedTree

/// Report every marked function of the file whose termination is not proven. The tree is not changed.
val CheckImplFile: g: TcGlobals * implFile: CheckedImplFile -> unit
