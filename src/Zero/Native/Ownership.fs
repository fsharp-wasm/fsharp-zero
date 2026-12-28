/// Who gives a reference up.  Every local owns what it holds; the last use of a value takes it over instead of
/// taking a reference of its own, which is what spares most of the counting.
///
/// Marking too little is only slower (the end of the function drops what is left), marking too much is a use after
/// free.  So liveness is over-approximated wherever control jumps.
module internal FSharp.Zero.Wasm.Ownership

open System.Collections.Generic
open WasmGc.Core.AST
open WasmGc.Core.Traverse

/// the last use of a local: it is taken, not shared
[<Literal>]
let Move = "$rc.move"

let private usesOf (e: WExpr) : Set<string> =
    fold
        (fun used e ->
            match e with
            | WExpr.LocalGet(name, _) -> Set.add name used
            | _ -> used)
        Set.empty
        e

/// the locals that are written again: they are never taken over, so that reading one always finds it
let mutables (body: WExpr) : HashSet<string> =
    HashSet(
        fold
            (fun found e ->
                match e with
                | WExpr.Assign(name, _)
                | WExpr.LetMut(name, _, _) -> name :: found
                | _ -> found)
            []
            body
    )

/// the local under any casts: looking at a value through them is looking at the local
let rec private under (e: WExpr) =
    match e with
    | WExpr.LocalGet(name, ty) -> ValueSome struct (name, ty)
    | WExpr.Cast(inner, _) -> under inner
    | _ -> ValueNone

let rec private taken (e: WExpr) =
    match e with
    | WExpr.Cast(inner, ty) -> WExpr.Cast(taken inner, ty)
    | _ -> WExpr.Call(Move, [ e ], exprWType e)

/// `body` with every last use of a local that `managed` accepts wrapped in a `Move`.  What is `borrowed` is never
/// taken, and an argument that a function is only `lent` is looked at like the object of a field
let mark (managed: WType -> bool) (borrowed: HashSet<string>) (lends: string -> bool[] voption) (body: WExpr) : WExpr =
    let mutables = mutables body
    let joins = Dictionary<string, Set<string>>()
    // the mutables whose next value is being computed: the old one can be given away for it
    let retaken = HashSet<string>()
    let mutable guarded = 0

    let movable name ty =
        managed ty && not (borrowed.Contains name) && (not (mutables.Contains name) || retaken.Contains name)

    let rec walk (live: Set<string>) (e: WExpr) : WExpr * Set<string> =
        match e with
        | WExpr.LocalGet(name, ty) ->
            let read =
                if movable name ty && not (live.Contains name) then
                    WExpr.Call(Move, [ e ], ty)
                else
                    e

            read, live.Add name
        | WExpr.Const _
        | WExpr.GlobalGet _
        | WExpr.FuncRef _
        | WExpr.Nop
        | WExpr.MemorySize -> e, live
        | WExpr.GlobalSet(name, value) -> one live value (fun v -> WExpr.GlobalSet(name, v))
        // `x <- f x` gives `x` to `f`.  Not under a `try`: the handler could read what is then gone
        | WExpr.Assign(name, value) when guarded = 0 && retaken.Add name ->
            let value, before = walk (live.Remove name) value
            retaken.Remove name |> ignore
            WExpr.Assign(name, value), before
        | WExpr.Assign(name, value) -> one live value (fun v -> WExpr.Assign(name, v))
        | WExpr.Let(name, value, body) -> binding live name value body (fun v b -> WExpr.Let(name, v, b))
        | WExpr.LetMut(name, value, body) -> binding live name value body (fun v b -> WExpr.LetMut(name, v, b))
        | WExpr.Call(func, args, ty) -> passing live func args (fun a -> WExpr.Call(func, a, ty))
        | WExpr.TailCall(func, args, ty) -> passing live func args (fun a -> WExpr.TailCall(func, a, ty))
        // the code pointer is read before the arguments are taken
        | WExpr.CallRef(ft, args, code, ty) -> calling live code args (fun c a -> WExpr.CallRef(ft, a, c, ty))
        | WExpr.ReturnCallRef(ft, args, code, ty) -> calling live code args (fun c a -> WExpr.ReturnCallRef(ft, a, c, ty))
        | WExpr.CallVirtual(box, bt, vt, slot, ft, args, ty) ->
            borrowing live [ box ] args (fun t a -> WExpr.CallVirtual(t.Head, bt, vt, slot, ft, a, ty))
        | WExpr.StructNew(index, fields, ty) -> many live fields (fun f -> WExpr.StructNew(index, f, ty))
        | WExpr.ArrayNewFixed(index, items, ty) -> many live items (fun i -> WExpr.ArrayNewFixed(index, i, ty))
        | WExpr.Closure(func, captures, ty) -> many live captures (fun c -> WExpr.Closure(func, c, ty))
        // the initial value is computed before the size
        | WExpr.ArrayNew(index, size, init, ty) ->
            many live [ init; size ] (fun a -> WExpr.ArrayNew(index, a[1], a[0], ty))
        | WExpr.StructGet(obj, i, ty) -> borrowing live [ obj ] [] (fun t _ -> WExpr.StructGet(t.Head, i, ty))
        | WExpr.StructSet(obj, i, value) ->
            borrowing live [ obj ] [ value ] (fun t a -> WExpr.StructSet(t.Head, i, a.Head))
        | WExpr.ArrayGet(arr, index, ty) ->
            borrowing live [ arr ] [ index ] (fun t a -> WExpr.ArrayGet(t.Head, a.Head, ty))
        | WExpr.ArraySet(arr, index, value) ->
            borrowing live [ arr ] [ index; value ] (fun t a -> WExpr.ArraySet(t.Head, a[0], a[1]))
        | WExpr.ArrayLen arr -> borrowing live [ arr ] [] (fun t _ -> WExpr.ArrayLen t.Head)
        | WExpr.ArrayCopy(dst, dstOff, src, srcOff, length) ->
            borrowing live [ dst; src ] [ dstOff; srcOff; length ] (fun t a ->
                WExpr.ArrayCopy(t[0], a[0], t[1], a[1], a[2]))
        | WExpr.TagOf obj -> borrowing live [ obj ] [] (fun t _ -> WExpr.TagOf t.Head)
        | WExpr.RefIsNull obj -> borrowing live [ obj ] [] (fun t _ -> WExpr.RefIsNull t.Head)
        | WExpr.RefTest(obj, ty) -> borrowing live [ obj ] [] (fun t _ -> WExpr.RefTest(t.Head, ty))
        | WExpr.Cast(obj, ty) -> one live obj (fun o -> WExpr.Cast(o, ty))
        | WExpr.Unary(op, operand, ty) -> one live operand (fun o -> WExpr.Unary(op, o, ty))
        | WExpr.Binary(op, left, right, ty) ->
            many live [ left; right ] (fun a -> WExpr.Binary(op, a[0], a[1], ty))
        | WExpr.Compare(op, left, right) when managed (exprWType left) ->
            borrowing live [ left; right ] [] (fun t _ -> WExpr.Compare(op, t[0], t[1]))
        | WExpr.Compare(op, left, right) -> many live [ left; right ] (fun a -> WExpr.Compare(op, a[0], a[1]))
        | WExpr.Sequence items -> many live items WExpr.Sequence
        | WExpr.If(condition, yes, no, ty) ->
            let yes, inYes = walk live yes
            let no, inNo = walk live no
            let condition, before = walk (Set.union inYes inNo) condition
            WExpr.If(condition, yes, no, ty), before
        | WExpr.SwitchInt(scrutinee, cases, fallback, ty) ->
            let fallback, inFallback = walk live fallback

            let cases =
                [ for tag, body in cases ->
                      let body, used = walk live body
                      tag, body, used ]

            let after = (inFallback, cases) ||> List.fold (fun all (_, _, used) -> Set.union all used)
            let scrutinee, before = walk after scrutinee
            WExpr.SwitchInt(scrutinee, [ for tag, body, _ in cases -> tag, body ], fallback, ty), before
        | WExpr.Block(label, body, ty) ->
            let body, before = walk live body
            WExpr.Block(label, body, ty), before
        // what the loop reads and does not bind is read again in the next round
        | WExpr.Loop(label, body, ty) ->
            let bound =
                fold
                    (fun found e ->
                        match e with
                        | WExpr.Let(name, _, _)
                        | WExpr.LetMut(name, _, _) -> Set.add name found
                        | _ -> found)
                    Set.empty
                    body

            let body, before = walk (Set.union live (usesOf body - bound)) body
            WExpr.Loop(label, body, ty), before
        | WExpr.Break(label, Some value) -> one live value (fun v -> WExpr.Break(label, Some v))
        | WExpr.Break(_, None)
        | WExpr.Continue _ -> e, live
        | WExpr.Return(Some value) -> one live value (fun v -> WExpr.Return(Some v))
        | WExpr.Return None -> e, live
        | WExpr.JoinPoint(label, parameters, body, rest, ty) ->
            let body, inBody = walk live body
            let needed = inBody - Set.ofList (List.map fst parameters)
            joins[label] <- needed
            let rest, before = walk (Set.union live needed) rest
            WExpr.JoinPoint(label, parameters, body, rest, ty), Set.union before needed
        | WExpr.JoinApply(label, args, ty) ->
            let needed =
                match joins.TryGetValue label with
                | true, needed -> needed
                | _ -> Set.empty

            many (Set.union live needed) args (fun a -> WExpr.JoinApply(label, a, ty))
        // anything in the body may go to the handler
        | WExpr.TryCatch(body, handler, final, ty) ->
            let handler, inHandler =
                match handler with
                | Some(name, handler) ->
                    let handler, used = walk live handler
                    Some(name, handler), used
                | None -> None, live

            guarded <- guarded + 1
            let body, before = walk (Set.union live inHandler) body
            guarded <- guarded - 1
            WExpr.TryCatch(body, handler, final, ty), Set.union before inHandler
        | WExpr.Throw value -> one live value WExpr.Throw
        | WExpr.MemLoad(kind, offset, address) -> one live address (fun a -> WExpr.MemLoad(kind, offset, a))
        | WExpr.MemStore(kind, offset, address, value) ->
            many live [ address; value ] (fun a -> WExpr.MemStore(kind, offset, a[0], a[1]))
        | WExpr.MemoryGrow pages -> one live pages WExpr.MemoryGrow
        | WExpr.CallIndirect _
        | WExpr.ClosureApply _
        | WExpr.TailCallRef _ -> failwith "the module has to be lowered before ownership is marked"

    and one (live: Set<string>) (child: WExpr) (make: WExpr -> WExpr) : WExpr * Set<string> =
        let child, before = walk live child
        make child, before

    /// parts evaluated from left to right
    and sequence (live: Set<string>) (items: WExpr list) : WExpr list * Set<string> =
        List.foldBack
            (fun item (done', live) ->
                let item, before = walk live item
                item :: done', before)
            items
            ([], live)

    and many (live: Set<string>) (items: WExpr list) (make: WExpr list -> WExpr) : WExpr * Set<string> =
        let items, before = sequence live items
        make items, before

    and calling
        (live: Set<string>)
        (code: WExpr)
        (args: WExpr list)
        (make: WExpr -> WExpr list -> WExpr)
        : WExpr * Set<string> =
        let args, afterCode = sequence live args
        let code, before = walk afterCode code
        make code args, before

    and binding
        (live: Set<string>)
        (name: string)
        (value: WExpr)
        (body: WExpr)
        (make: WExpr -> WExpr -> WExpr)
        : WExpr * Set<string> =
        let body, inBody = walk live body
        let value, before = walk (inBody.Remove name) value
        make value body, before

    /// the arguments of a direct call: some are lent, the others given
    and passing (live: Set<string>) (func: string) (args: WExpr list) (make: WExpr list -> WExpr) : WExpr * Set<string> =
        match lends func with
        | ValueSome mask when Array.contains true mask ->
            let lent, given = args |> List.indexed |> List.partition (fun (i, _) -> mask[i])

            borrowing live (List.map snd lent) (List.map snd given) (fun looked taken ->
                let all = Array.zeroCreate args.Length
                List.iter2 (fun (i, _) a -> all[i] <- a) lent looked
                List.iter2 (fun (i, _) a -> all[i] <- a) given taken
                make (List.ofArray all))
        | _ -> many live args make

    /// `targets` are only looked into, and are read before the `rest`: the last use of one gives it up after the
    /// operation, so none of the others may take it before
    and borrowing
        (live: Set<string>)
        (targets: WExpr list)
        (rest: WExpr list)
        (make: WExpr list -> WExpr list -> WExpr)
        : WExpr * Set<string> =
        let kept = (live, targets) ||> List.fold (fun kept target -> Set.union kept (usesOf target))

        let rest, inRest = sequence kept rest
        let given = HashSet<string>()

        let targets, before =
            List.foldBack
                (fun target (done', after) ->
                    match under target with
                    | ValueSome(struct (name, ty)) ->
                        let target =
                            if movable name ty && not (live.Contains name) && given.Add name then
                                taken target
                            else
                                target

                        target :: done', Set.add name after
                    | ValueNone ->
                        let target, before = walk after target
                        target :: done', before)
                targets
                ([], inRest)

        make targets rest, before

    fst (walk Set.empty body)
