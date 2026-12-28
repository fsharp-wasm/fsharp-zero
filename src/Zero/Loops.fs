/// A function that calls itself in its place runs as a loop: an engine runs `return_call` much slower than a branch.
/// Only for WebAssembly output: natively LLVM does this, and reuse needs parameters that are not written.
module internal FSharp.Zero.Wasm.Loops

open WasmGc.Core.AST
open WasmGc.Core.Traverse

[<Literal>]
let private Self = "$self"

let private looped (fn: WFuncDecl) =
    let calls (e: WExpr) =
        match e with
        | WExpr.TailCall(name, _, _) -> name = fn.Name
        | _ -> false

    if not (exists calls fn.Body) then
        fn
    else
        // every argument is computed before a parameter changes
        let next = [ for name, ty in fn.Params -> name + "$next", ty ]

        let again (args: WExpr list) =
            WExpr.Sequence(
                [ for (name, _), value in List.zip next args -> WExpr.Assign(name, value) ]
                @ [ for (parameter, _), (name, ty) in List.zip fn.Params next ->
                        WExpr.Assign(parameter, WExpr.LocalGet(name, ty)) ]
                @ [ WExpr.Continue(Self, []) ]
            )

        let rec replace (e: WExpr) =
            match e with
            | WExpr.TailCall(name, args, _) when name = fn.Name -> again (List.map replace args)
            | _ -> mapChildren replace e

        { fn with
            Locals = fn.Locals @ next
            Body = WExpr.Loop(Self, replace fn.Body, fn.Result)
        }

let selfTail (wmod: WModule) =
    { wmod with
        Functions = List.map looped wmod.Functions
    }
