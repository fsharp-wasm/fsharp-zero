/// Native code: the module as LLVM IR, with our own heap and reference counting instead of the engine's collector
/// (`runtime.ll`).  A slot (local, temporary, global, field, element) owns the reference it holds; an expression
/// gives an owned one.  What a function still holds when it ends, however it ends, it drops; what was taken is null
/// and costs nothing.  What is only lent (`Borrow`) is not counted at all.
module internal FSharp.Zero.Wasm.Llvm

open System
open System.Collections.Generic
open System.Text
open WasmGc.Core.AST
open WasmGc.Core.Traverse

let private quoted (name: string) =
    "\"" + name.Replace("\\", "\\5C").Replace("\"", "\\22") + "\""

let private func (name: string) = "@" + quoted ("f." + name)
let private host (name: string) = "@" + quoted ("wasi." + name)
let private glob (name: string) = "@" + quoted ("g." + name)

/// the calls of WASI that `runtime.ll` has
let private hosted =
    set
        [
            "proc_exit"
            "fd_write"
            "fd_read"
            "args_sizes_get"
            "args_get"
            "environ_sizes_get"
            "environ_get"
            "clock_time_get"
            "poll_oneoff"
        ]

/// why a program is stopped
let private traps =
    [ "index", "index out of range"
      "cast", "invalid cast"
      "zero", "division by zero"
      "overflow", "integer overflow"
      "float", "the float has no integer value"
      "length", "negative array length" ]

/// a name, and the constant with its text
let private trapText (name: string, text: string) =
    $"@.trap.{name} = private unnamed_addr constant [{text.Length + 1} x i8] c\"{text}\\00\""

let private sizeOf (ty: string) =
    $"ptrtoint (ptr getelementptr ({ty}, ptr null, i32 1) to i64)"

/// what the program's types are on the heap
/// an index, and whether the build proved it inside its array
let private unproven (e: WExpr) =
    match e with
    | WExpr.Call(Contracts.InBounds, [ index ], _) -> index, true
    | _ -> e, false

type private Heap(types: WTypeDeclEntry list, managed: WType -> bool, candidate: bool[]) =
    let defs = [| for t in types -> t.Def |]

    /// can a value of the static type be part of a cycle: its type or one below it is a candidate
    let below =
        let can = Array.copy candidate

        for i in 0 .. defs.Length - 1 do
            if candidate[i] then
                let mutable parent =
                    match defs[i] with
                    | WTypeDef.Struct(_, p) -> p
                    | _ -> None

                while parent.IsSome do
                    can[parent.Value] <- true

                    parent <-
                        match defs[parent.Value] with
                        | WTypeDef.Struct(_, p) -> p
                        | _ -> None

        can

    let any = Array.contains true candidate

    /// each struct's number and the largest of its subtypes', numbered in depth-first order, so that a type test is a
    /// range test
    let ids = Dictionary<int, int * int>()

    do
        let children =
            [| 0 .. defs.Length - 1 |]
            |> Array.choose (fun i ->
                match defs[i] with
                | WTypeDef.Struct(_, parent) -> Some(parent, i)
                | _ -> None)
            |> Array.groupBy fst
            |> Array.map (fun (parent, kids) -> parent, Array.map snd kids)
            |> dict

        let mutable next = 0

        let rec number (i: int) =
            next <- next + 1
            let own = next

            match children.TryGetValue(Some i) with
            | true, kids -> Array.iter number kids
            | _ -> ()

            ids[i] <- (own, next)

        match children.TryGetValue None with
        | true, roots -> Array.iter number roots
        | _ -> ()

        for i in 0 .. defs.Length - 1 do
            match defs[i] with
            | WTypeDef.Array _ ->
                next <- next + 1
                ids[i] <- (next, next)
            | _ -> ()

    member _.Cyclic(ty: WType) =
        match ty with
        | WType.Ref(i, _) -> below[i]
        | WType.EqRef
        | WType.AnyRef -> any
        | _ -> false

    member _.Def i = defs[i]
    member _.Id i = ids[i]

    member _.Managed(ty: WType) =
        match ty with
        | WType.Externref
        | WType.ExternNonNull -> failwith "host references are not available natively"
        | _ -> managed ty

    member _.Lltype(ty: WType) =
        match ty with
        | WType.I32 -> "i32"
        | WType.I64 -> "i64"
        | WType.F32 -> "float"
        | WType.F64 -> "double"
        | WType.I16 -> "i16"
        | WType.I8 -> "i8"
        | WType.Void -> "void"
        | _ -> "ptr"

    member this.Fields(i: int) =
        match defs[i] with
        | WTypeDef.Struct(fields, _) -> [ for f in fields -> f.Type ]
        | _ -> failwithf "type %d is not a struct" i

    member _.Element(i: int) =
        match defs[i] with
        | WTypeDef.Array(element, _) -> element
        | _ -> failwithf "type %d is not an array" i

    member this.Declarations =
        [
            for i in 0 .. defs.Length - 1 do
                match defs[i] with
                | WTypeDef.Struct(fields, _) ->
                    let body =
                        String.concat ", " [ yield "i32"; yield "i32"; for f in fields -> this.Lltype f.Type ]

                    yield $"%%t{i} = type {{ {body} }}"
                | WTypeDef.Array(element, _) -> yield $"%%t{i} = type {{ i32, i32, i64, [0 x {this.Lltype element}] }}"
                | WTypeDef.Func _ -> ()
        ]

    /// the functions of the runtime that depend on the types: what an object holds, and how large it is
    member this.Runtime =
        let text = StringBuilder()
        let line (s: string) = text.AppendLine s |> ignore

        let structs, arrays =
            [ 0 .. defs.Length - 1 ]
            |> List.filter (fun i -> ids.ContainsKey i)
            |> List.partition (fun i -> defs[i].IsStruct)

        let dispatch (name: string) (result: string) (cases: int list) =
            line $"define internal fastcc {result} @{name}(ptr %%p) {{"
            line "  %at = getelementptr i8, ptr %p, i64 4"
            line "  %id = load i32, ptr %at"
            line "  switch i32 %id, label %other ["

            for i in cases do
                line $"    i32 {fst ids[i]}, label %%t{i}"

            line "  ]"

        let holding =
            (structs |> List.filter (fun i -> this.Fields i |> List.exists this.Managed))
            @ (arrays |> List.filter (fun i -> this.Managed(this.Element i)))

        /// each counted reference an object of type `i` holds that `wanted` picks: `use` says what is done with it
        let references (i: int) (label: string) (wanted: WType -> bool) (act: WType -> string -> unit) =
            match defs[i] with
            | WTypeDef.Struct _ ->
                for field, ty in List.indexed (this.Fields i) do
                    if this.Managed ty && wanted ty then
                        line $"  %%a{i}.{field} = getelementptr %%t{i}, ptr %%p, i32 0, i32 {field + 2}"
                        line $"  %%c{i}.{field} = load ptr, ptr %%a{i}.{field}"
                        act ty $"%%c{i}.{field}"

                line "  ret void"
            | _ when not (wanted (this.Element i)) -> line "  ret void"
            | _ ->
                line $"  %%n{i}.at = getelementptr i8, ptr %%p, i64 8"
                line $"  %%n{i} = load i64, ptr %%n{i}.at"
                line $"  br label %%loop{i}"
                line $"loop{i}:"
                line $"  %%k{i} = phi i64 [ 0, %%{label}{i} ], [ %%j{i}, %%each{i} ]"
                line $"  %%more{i} = icmp ult i64 %%k{i}, %%n{i}"
                line $"  br i1 %%more{i}, label %%each{i}, label %%end{i}"
                line $"each{i}:"
                line $"  %%a{i} = getelementptr %%t{i}, ptr %%p, i32 0, i32 3, i64 %%k{i}"
                line $"  %%c{i} = load ptr, ptr %%a{i}"
                act (this.Element i) $"%%c{i}"
                line $"  %%j{i} = add i64 %%k{i}, 1"
                line $"  br label %%loop{i}"
                line $"end{i}:"
                line "  ret void"

        let walk (cases: int list) (wanted: WType -> bool) (act: WType -> string -> unit) =
            for i in cases do
                line $"t{i}:"
                references i "t" wanted act

            line "other:"
            line "  ret void"
            line "}"

        dispatch "fs_children" "void" holding

        walk holding (fun _ -> true) (fun ty child ->
            let drop = if this.Cyclic ty then "rc_child_cyclic" else "rc_child"
            line $"  call fastcc void @{drop}(ptr {child})")

        // the collector sees candidates only, by what they are and not by what the field says: an `obj` or a base
        // class may hold either kind, and what is not watched is counted as ever
        let watched = holding |> List.filter (fun i -> candidate[i])
        line "define internal fastcc i1 @fs_watched(ptr %p) {"
        line "  %at = getelementptr i8, ptr %p, i64 4"
        line "  %id = load i32, ptr %at"
        line "  switch i32 %id, label %no ["

        for i in watched do
            line $"    i32 {fst ids[i]}, label %%yes"

        line "  ]"
        line "yes:\n  ret i1 true\nno:\n  ret i1 false\n}"
        line "define internal fastcc void @fs_visit(ptr %p, i32 %mode) {"
        line "  %at = getelementptr i8, ptr %p, i64 4"
        line "  %id = load i32, ptr %at"
        line "  switch i32 %id, label %other ["

        for i in watched do
            line $"    i32 {fst ids[i]}, label %%t{i}"

        line "  ]"
        walk watched this.Cyclic (fun _ child -> line $"  call fastcc void @cyc_edge(ptr {child}, i32 %%mode)")

        // what a piece of garbage holds: the trial has counted what is watched, the rest is let go now
        dispatch "fs_release_garbage" "void" watched

        walk watched (fun _ -> true) (fun ty child ->
            if this.Cyclic ty then
                line $"  call fastcc void @cyc_edge(ptr {child}, i32 4)"
            else
                line $"  call fastcc void @rc_child(ptr {child})")

        // collections happen where an object is asked for, and only a program with candidates has any
        line "define internal void @fs_safepoint() alwaysinline {"

        if any then
            line "  %count = load i64, ptr getelementptr (%vec, ptr @cyc.roots, i32 0, i32 1)"
            line "  %limit = load i64, ptr @cyc.threshold"
            line "  %due = icmp uge i64 %count, %limit"
            line "  br i1 %due, label %collect, label %done"
            line "collect:"
            line "  call fastcc void @cyc_collect()"
            line "  br label %done"
            line "done:"

        line "  ret void\n}"

        dispatch "fs_size" "i64" (structs @ arrays)

        for i in structs do
            line $"t{i}:"
            line $"""  ret i64 {sizeOf $"%%t{i}"}"""

        for i in arrays do
            line $"t{i}:"
            line $"  %%n{i}.at = getelementptr i8, ptr %%p, i64 8"
            line $"  %%n{i} = load i64, ptr %%n{i}.at"
            line $"  %%b{i} = mul i64 %%n{i}, {sizeOf (this.Lltype(this.Element i))}"
            line $"  %%s{i} = add i64 %%b{i}, 16"
            line $"  ret i64 %%s{i}"

        line "other:"
        line "  ret i64 0"
        line "}"
        text.ToString()

/// what a body needs to know of the module
[<NoEquality; NoComparison>]
type private Module =
    {
        Heap: Heap
        Shapes: Borrow.Shapes
        /// for each function, which of its parameters it is only lent
        Lent: Dictionary<string, bool[]>
        /// the functions that can leave with an exception
        Throwing: HashSet<string>
        Imports: HashSet<string>
        Functions: Dictionary<string, WFuncDecl>
        Globals: Dictionary<string, WType>
        /// every cell the code makes, for `--explain`
        Cells: ResizeArray<Sites.Placed>
    }

type private Body(m: Module, fn: WFuncDecl) =
    let heap = m.Heap
    let code = StringBuilder()
    let slotDeclarations = StringBuilder()
    /// the site of the allocation that is emitted next
    let mutable site = ValueNone
    let mutable names = 0
    let mutable terminated = false

    let slots = Dictionary<string, string * WType>()
    /// the slots that own what they hold
    let owned = ResizeArray<string * WType>()
    let mutables = Ownership.mutables fn.Body

    let lends (name: string) =
        match m.Lent.TryGetValue name with
        | true, mask -> ValueSome mask
        | _ -> ValueNone

    /// the locals that hold what something else keeps alive
    let borrowed =
        Borrow.locals m.Shapes fn m.Lent[fn.Name]

    /// the cells kept for something of their size, the innermost first, and every slot one is kept in
    let offers = Stack<int * string>()
    let tokens = ResizeArray<int * string>()
    let targets = Dictionary<string, string * (string * WType) option>()
    let joins = Dictionary<string, string * (string * WType) list>()
    let handlers = Stack<string>()

    [<Literal>]
    let Cleanup = ";;cleanup\n"

    member private _.Fresh(prefix: string) =
        names <- names + 1
        $"{prefix}{names}"

    member private this.Line(text: string) =
        if terminated then
            code.Append(this.Fresh "dead").Append(":\n") |> ignore
            terminated <- false

        code.Append("  ").Append(text).Append('\n') |> ignore

    member private this.Value(instruction: string) =
        let name = "%" + this.Fresh "v"
        this.Line $"{name} = {instruction}"
        name

    member private this.End(instruction: string) =
        this.Line instruction
        terminated <- true

    member private this.Goto(label: string) = this.End $"br label %%{label}"

    member private this.Place(label: string) =
        if not terminated then
            code.Append($"  br label %%{label}\n") |> ignore

        code.Append(label).Append(":\n") |> ignore
        terminated <- false

    member private this.Branch(condition: string, yes: string, no: string) =
        this.End $"br i1 {condition}, label %%{yes}, label %%{no}"

    member private this.NonZero(value: string) = this.Value $"icmp ne i32 {value}, 0"
    member private this.Widen(bit: string) = this.Value $"zext i1 {bit} to i32"

    /// stops the program, saying why, if `bad` holds
    member private this.TrapIf(bad: string, why: string) =
        let stop, go = this.Fresh "trap", this.Fresh "ok"
        this.Branch(bad, stop, go)
        this.Place stop
        this.Line $"call void @rt_trap(ptr @.trap.{why})"
        this.End "unreachable"
        this.Place go

    // ── slots ────────────────────────────────────────────────────────────────

    member private this.Declare(name: string, ty: WType) =
        let slot = "%" + quoted ("l." + name)
        let lltype = heap.Lltype ty
        slotDeclarations.Append($"  {slot} = alloca {lltype}\n  store {lltype} zeroinitializer, ptr {slot}\n") |> ignore
        slots[name] <- (slot, ty)

        if heap.Managed ty && not (borrowed.Contains name) then
            owned.Add(slot, ty)

        slot, ty

    member private this.Temporary(ty: WType) = this.Declare(this.Fresh "tmp.", ty)

    member private this.Drop(value: string, ty: WType) =
        if value <> "" && heap.Managed ty then
            let drop = if heap.Cyclic ty then "rc_drop_cyclic" else "rc_drop"
            this.Line $"call void @{drop}(ptr {value})"

    member private this.Dup(value: string) = this.Line $"call void @rc_dup(ptr {value})"

    /// gives the slot a new owned value, and drops what it held
    member private this.Store((slot: string, ty: WType), value: string) =
        if value <> "" then
            if heap.Managed ty then
                let old = this.Value $"load ptr, ptr {slot}"
                this.Line $"store ptr {value}, ptr {slot}"
                this.Drop(old, ty)
            else
                this.Line $"store {heap.Lltype ty} {value}, ptr {slot}"

    /// takes what the slot holds: the reference moves with it
    member private this.Take((slot: string, ty: WType)) =
        let value = this.Value $"load {heap.Lltype ty}, ptr {slot}"

        if heap.Managed ty then
            this.Line $"store ptr null, ptr {slot}"

        value

    member private this.ResultSlot(ty: WType) =
        if ty = WType.Void then None else Some(this.Temporary ty)

    member private this.Result(slot: (string * WType) option) =
        match slot with
        | Some slot -> this.Take slot
        | None -> ""

    /// the value of `e` goes into the slot, if there is one to go to, and is dropped otherwise
    member private this.Into(slot: (string * WType) option, e: WExpr) =
        match slot with
        | Some slot -> this.Store(slot, this.Emit e)
        | None -> this.Discard e

    member private this.Discard(e: WExpr) =
        this.Drop(this.Emit e, exprWType e)

    /// evaluated from left to right.  A reference already computed is parked in a slot while what follows runs, so
    /// that it is not lost if that leaves the function
    member private this.Operands(items: (WType * bool * (unit -> string)) list) : string list =
        let trailingSimple =
            items |> List.map (fun (_, simple, _) -> simple) |> List.rev |> List.takeWhile id |> List.length

        let last = items.Length - trailingSimple - 1

        let parked =
            [
                for i, (ty, _, produce) in List.indexed items do
                    let value = produce ()

                    if i < last && value <> "" && heap.Managed ty then
                        let slot = this.Temporary ty
                        this.Store(slot, value)
                        yield Choice2Of2 slot
                    else
                        yield Choice1Of2 value
            ]

        [
            for operand in parked ->
                match operand with
                | Choice1Of2 value -> value
                | Choice2Of2 slot -> this.Take slot
        ]

    member private this.Operand(e: WExpr) =
        let simple =
            match e with
            | WExpr.Const _
            | WExpr.LocalGet _
            | WExpr.GlobalGet _
            | WExpr.FuncRef _ -> true
            | WExpr.Call(Ownership.Move, _, _) -> true
            | _ -> false

        exprWType e, simple, fun () -> this.Emit e

    member private this.All(expressions: WExpr list) =
        this.Operands(List.map this.Operand expressions)

    /// traps unless what is cast is of the type
    member private this.Check(value: string, target: WType) =
        match target with
        | WType.Ref(index, nullable) when heap.Managed target ->
            let passes = this.Test(value, index, nullable)
            this.TrapIf(this.Value $"icmp eq i32 {passes}, 0", "cast")
        | WType.Externref -> failwith "host references are not available natively"
        | _ -> ()

    /// a lent value: nothing is counted for looking at it
    member private this.Peek(e: WExpr) : string =
        match e with
        | WExpr.LocalGet(name, _) -> this.Value $"load ptr, ptr {fst slots[name]}"
        | WExpr.Const(WConst.Null _) -> "null"
        | WExpr.Cast(inner, target) ->
            let value = this.Peek inner
            this.Check(value, target)
            value
        | WExpr.StructGet(obj, field, ty) ->
            match exprWType obj with
            | WType.Ref(index, _) ->
                let p, release = this.Borrow obj
                let value = this.Value $"load {heap.Lltype((heap.Fields index)[field])}, ptr {this.Field(index, p, field)}"
                release ()
                value
            | other -> failwithf "a field of %A" other
        | other -> failwithf "%A is not lent" other

    /// an argument that is only lent.  One made for the call is held in a slot until it is over, so that an exception
    /// drops it too
    member private this.Lend(e: WExpr) : string * (unit -> unit) =
        match Borrow.target e with
        | ValueSome name when not (mutables.Contains name) -> this.Borrow e
        | _ when Borrow.lent m.Shapes borrowed e -> this.Peek e, ignore
        | _ ->
            let ty = exprWType e
            let slot = this.Temporary ty
            this.Store(slot, this.Emit e)
            this.Value $"load ptr, ptr {fst slot}", (fun () -> this.Drop(this.Take slot, ty))

    /// a value that is only looked into, and what releases it afterwards
    member private this.Borrow(e: WExpr) : string * (unit -> unit) =
        match e with
        | _ when Borrow.lent m.Shapes borrowed e -> this.Peek e, ignore
        | WExpr.Cast(inner, target) ->
            let value, release = this.Borrow inner
            this.Check(value, target)
            value, release
        | WExpr.LocalGet(name, ty) when heap.Managed ty && not (mutables.Contains name) && slots.ContainsKey name ->
            this.Value $"load ptr, ptr {fst slots[name]}", ignore
        | WExpr.Call(Ownership.Move, [ WExpr.LocalGet(name, ty) ], _) ->
            let slot = slots[name]
            this.Value $"load ptr, ptr {fst slot}", (fun () -> this.Drop(this.Take slot, ty))
        | _ ->
            let ty = exprWType e
            let value = this.Emit e

            if heap.Managed ty then
                let slot = this.Temporary ty
                this.Store(slot, value)
                value, (fun () -> this.Drop(this.Take slot, ty))
            else
                value, ignore

    /// gives a local its value: one of its own, or a lent one
    member private this.Set(name: string, value: WExpr) =
        match slots.TryGetValue name with
        | true, (slot, _) when borrowed.Contains name -> this.Line $"store ptr {this.Peek value}, ptr {slot}"
        | true, slot -> this.Store(slot, this.Emit value)
        | _ -> this.Discard value

    // ── calls ────────────────────────────────────────────────────────────────

    /// after a call that can throw: on to the handler if it did
    member private this.Raised() =
        let flag = this.Value "load i8, ptr @exn.pending"
        let raised = this.Value $"icmp ne i8 {flag}, 0"
        let go = this.Fresh "ok"

        this.Branch(raised, (if handlers.Count > 0 then handlers.Peek() else "unwind"), go)
        this.Place go

    member private this.Arguments(values: (WExpr * string) list) =
        values
        |> List.choose (fun (e, value) ->
            match exprWType e with
            | WType.Void -> None
            | ty -> Some $"{heap.Lltype ty} {value}")
        |> String.concat ", "

    member private this.Invoke(target: string, result: WType, arguments: string, mayThrow: bool) =
        let call = $"call tailcc {heap.Lltype result} {target}({arguments})"

        let value =
            if result = WType.Void then
                this.Line call
                ""
            else
                this.Value call

        if mayThrow then
            this.Raised()

        value

    /// a call that leaves this function: the frame is given up first
    member private this.TailInvoke(target: string, result: WType, arguments: string) =
        code.Append Cleanup |> ignore
        let call = $"musttail call tailcc {heap.Lltype result} {target}({arguments})"

        if result = WType.Void then
            this.Line call
            this.End "ret void"
        else
            let value = this.Value call
            this.End $"ret {heap.Lltype result} {value}"

    member private this.Target(name: string) =
        if m.Imports.Contains name then host name else func name

    member private this.Direct(name: string, args: WExpr list, result: WType, tail: bool) =
        if not (m.Imports.Contains name || m.Functions.ContainsKey name) then
            failwithf "call of an unknown function %s" name

        let mask = lends name
        let releases = ResizeArray<unit -> unit>()
        // only calls of the same result type can give up the frame
        let inPlace = tail && result = fn.Result

        let values =
            this.Operands
                [
                    for i, argument in List.indexed args ->
                        let ty, simple, produce = this.Operand argument

                        match mask with
                        | ValueSome mask when mask[i] ->
                            if inPlace && not (Borrow.stays borrowed argument) then
                                failwithf "an argument lent to %s would have to be released after it" name

                            // what is lent is not parked either: it is not ours
                            WType.Void,
                            simple,
                            fun () ->
                                let value, release = this.Lend argument
                                releases.Add release
                                value
                        | _ -> ty, simple, produce
                ]

        let arguments = this.Arguments(List.zip args values)

        if inPlace then
            this.TailInvoke(this.Target name, result, arguments)
            ""
        else
            let value = this.Invoke(this.Target name, result, arguments, m.Throwing.Contains name)

            for release in releases do
                release ()

            if tail then
                this.Return value

            value

    member private this.Indirect(args: WExpr list, pointer: WExpr, result: WType, tail: bool) =
        let pointer = this.Emit pointer
        let values = this.All args
        let arguments = this.Arguments(List.zip args values)

        if tail && result = fn.Result then
            this.TailInvoke(pointer, result, arguments)
            ""
        else
            let value = this.Invoke(pointer, result, arguments, true)

            if tail then
                this.Return value

            value

    member private this.Return(value: string) =
        if fn.Result <> WType.Void && value <> "" then
            this.Line $"store {heap.Lltype fn.Result} {value}, ptr %%result"

        this.Goto "exit"

    // ── the heap ─────────────────────────────────────────────────────────────

    member private this.Allocate(size: string, id: int) =
        let p = this.Value $"call fastcc ptr @heap_alloc(i64 {size})"
        this.Line $"store i32 1, ptr {p}"
        let at = this.Value $"getelementptr i8, ptr {p}, i64 4"
        this.Line $"store i32 {id}, ptr {at}"
        p

    /// the site of the allocation at hand, which its operands do not have
    member private _.TakeSite() =
        let taken = site
        site <- ValueNone
        taken

    member private _.Placed(at: int voption, index: int, reused: bool) =
        m.Cells.Add
            {
                Function = fn.Name
                Site = at
                Type = index
                Reused = reused
            }

    /// a cell for the struct type: one that was taken apart and nothing else holds, or a new one
    member private this.Cell(index: int) : string =
        let fresh () =
            this.Allocate(sizeOf $"%%t{index}", fst (heap.Id index))

        match [ for size, slot in offers do if size = m.Shapes.Size index then slot ] with
        | [] -> fresh ()
        | candidates ->
            // one may have been built into already on the way here: the next of the size is asked then
            let made = this.Fresh "made"

            let reused, last =
                (([], ""), candidates)
                ||> List.fold (fun (reused, _) slot ->
                    let kept = this.Value $"load ptr, ptr {slot}"
                    let none = this.Value $"icmp eq ptr {kept}, null"
                    let next, again = this.Fresh "next", this.Fresh "again"
                    this.Branch(none, next, again)
                    this.Place again
                    this.Line $"store ptr null, ptr {slot}"
                    this.Line $"store i32 1, ptr {kept}"
                    let at = this.Value $"getelementptr i8, ptr {kept}, i64 4"
                    this.Line $"store i32 {fst (heap.Id index)}, ptr {at}"
                    this.Line "call void @rc_reused()"
                    this.Goto made
                    this.Place next
                    (kept, again) :: reused, next)

            let other = fresh ()
            this.Goto made
            this.Place made

            let sources =
                String.concat ", " [ for value, block in (other, last) :: reused -> $"[ {value}, %%{block} ]" ]

            this.Value $"phi ptr {sources}"

    /// `body` after its cell was taken apart into locals.  Held by nothing else, the cell gives the references it has
    /// to the locals and is kept for what `body` builds; otherwise the locals get references of their own
    member private this.TakeApart
        (cell: string, index: int, reads: (string * int) list, last: WExpr, body: WExpr)
        : string =
        let fields = heap.Fields index
        // a field that no local takes stays in the cell and is released with it
        let reads = reads |> List.filter (fun (name, _) -> slots.ContainsKey name)
        let size = m.Shapes.Size index
        let bytes = sizeOf $"%%t{index}"
        let p = this.Take slots[cell]

        let rec check (e: WExpr) =
            match e with
            | WExpr.Cast(inner, target) ->
                check inner
                this.Check(p, target)
            | _ -> ()

        check last

        let taken =
            [
                for name, field in reads ->
                    let ty = fields[field]
                    let value = this.Value $"load {heap.Lltype ty}, ptr {this.Field(index, p, field)}"

                    match slots.TryGetValue name with
                    | true, slot -> this.Store(slot, value)
                    | _ -> ()

                    ty, value
            ]

        let token =
            if m.Shapes.Builds(size, body) then
                let slot = "%" + this.Fresh "token."
                slotDeclarations.Append($"  {slot} = alloca ptr\n  store ptr null, ptr {slot}\n") |> ignore
                tokens.Add((size, slot))
                // in a loop the slot may still hold the cell of the round before
                let old = this.Value $"load ptr, ptr {slot}"
                this.Line $"call void @rc_discard(ptr {old}, i64 {bytes})"
                this.Line $"store ptr null, ptr {slot}"
                Some slot
            else
                None

        let count = this.Value $"load i32, ptr {p}"
        let alone = this.Value $"icmp eq i32 {count}, 1"
        let only, shared, on = this.Fresh "only", this.Fresh "shared", this.Fresh "apart"
        this.Branch(alone, only, shared)
        this.Place only

        for field, ty in List.indexed fields do
            if heap.Managed ty && not (reads |> List.exists (fun (_, read) -> read = field)) then
                this.Drop(this.Value $"load ptr, ptr {this.Field(index, p, field)}", ty)

        match token with
        | Some slot -> this.Line $"store ptr {p}, ptr {slot}"
        | None -> this.Line $"call fastcc void @heap_free(ptr {p}, i64 {bytes})"

        this.Goto on
        this.Place shared

        for ty, value in taken do
            if heap.Managed ty then
                this.Dup value

        // another holds it, or the collector watches it, which its count says too
        if heap.Cyclic(WType.Ref(index, true)) then
            this.Line $"call void @rc_drop_cyclic(ptr {p})"
        else
            let less = this.Value $"sub i32 {count}, 1"
            this.Line $"store i32 {less}, ptr {p}"

        this.Goto on
        this.Place on

        match token with
        | Some slot ->
            offers.Push((size, slot))
            let value = this.Emit body
            offers.Pop() |> ignore
            value
        | None -> this.Emit body

    /// a destructuring whose last read is the last use of a cell of ours
    member private this.TakingApart(e: WExpr) =
        match Borrow.takesApart borrowed e with
        | ValueSome(struct (cell, _, _, _, _) as found) when slots.ContainsKey cell -> ValueSome found
        | _ -> ValueNone

    member private this.Field(index: int, p: string, field: int) =
        this.Value $"getelementptr %%t{index}, ptr {p}, i32 0, i32 {field + 2}"

    member private this.Struct(index: int, fields: (WType * bool * (unit -> string)) list) =
        let at = this.TakeSite()
        let values = this.Operands fields
        this.Placed(at, index, offers |> Seq.exists (fun (size, _) -> size = m.Shapes.Size index))
        let p = this.Cell index

        for field, (ty, value) in List.indexed (List.zip (heap.Fields index) values) do
            this.Line $"store {heap.Lltype ty} {value}, ptr {this.Field(index, p, field)}"

        p

    member private this.ArrayOf(index: int, length: string) =
        let element = heap.Lltype(heap.Element index)
        let bytes = this.Value $"mul i64 {length}, {sizeOf element}"
        let size = this.Value $"add i64 {bytes}, 16"
        let p = this.Allocate(size, fst (heap.Id index))
        let at = this.Value $"getelementptr i8, ptr {p}, i64 8"
        this.Line $"store i64 {length}, ptr {at}"
        p

    member private this.Length(p: string) =
        let at = this.Value $"getelementptr i8, ptr {p}, i64 8"
        this.Value $"load i64, ptr {at}"

    member private this.ElementAt(index: int, p: string, at: string) =
        this.Value $"getelementptr %%t{index}, ptr {p}, i32 0, i32 3, i64 {at}"

    /// the position in the array, checked
    /// a position as the machine takes it, checked unless the build proved it
    member private this.Position(p: string, index: string, proven: bool) =
        if proven then
            this.Value $"zext i32 {index} to i64"
        else
            this.Index(p, index)

    member private this.Index(p: string, index: string) =
        let wide = this.Value $"zext i32 {index} to i64"
        let beyond = this.Value $"icmp uge i64 {wide}, {this.Length p}"
        this.TrapIf(beyond, "index")
        wide

    /// `body` for every position from 0 below `count`
    member private this.Each(count: string, body: string -> unit) =
        let slot = "%" + this.Fresh "i."
        slotDeclarations.Append($"  {slot} = alloca i64\n") |> ignore
        this.Line $"store i64 0, ptr {slot}"
        let head, go, out = this.Fresh "loop", this.Fresh "each", this.Fresh "end"
        this.Place head
        let i = this.Value $"load i64, ptr {slot}"
        this.Branch(this.Value $"icmp ult i64 {i}, {count}", go, out)
        this.Place go
        body i
        let next = this.Value $"add i64 {i}, 1"
        this.Line $"store i64 {next}, ptr {slot}"
        this.Goto head
        this.Place out

    member private this.Narrow(element: WType, value: string) =
        match element with
        | WType.I8 -> this.Value $"trunc i32 {value} to i8"
        | WType.I16 -> this.Value $"trunc i32 {value} to i16"
        | _ -> value

    /// is the object `p`, which is not null, of the type or a subtype of it
    member private this.IsOfType(p: string, index: int) =
        let at = this.Value $"getelementptr i8, ptr {p}, i64 4"
        let id = this.Value $"load i32, ptr {at}"
        let first, last = heap.Id index
        let offset = this.Value $"sub i32 {id}, {first}"
        this.Value $"icmp ule i32 {offset}, {last - first}"

    /// the type test of WasmGC, null included
    member private this.Test(p: string, index: int, nullable: bool) : string =
        let result = this.Temporary WType.I32
        let some, out = this.Fresh "some", this.Fresh "tested"
        this.Line $"store i32 {(if nullable then 1 else 0)}, ptr {fst result}"
        this.Branch(this.Value $"icmp eq ptr {p}, null", out, some)
        this.Place some
        this.Line $"store i32 {this.Widen(this.IsOfType(p, index))}, ptr {fst result}"
        this.Place out
        this.Take result

    // ── numbers ──────────────────────────────────────────────────────────────

    member private this.Intrinsic(name: string, ty: string, arguments: string list) =
        let suffix =
            match ty with
            | "float" -> "f32"
            | "double" -> "f64"
            | t -> t

        let typed = arguments |> List.map (fun a -> $"{ty} {a}") |> String.concat ", "
        this.Value $"call {ty} @llvm.{name}.{suffix}({typed})"

    member private this.Unary(op: WUnaryOp, operand: WExpr, result: WType) =
        let from = heap.Lltype(exprWType operand)
        let into = heap.Lltype result
        let x = this.Emit operand
        let cast (instruction: string) (target: string) = this.Value $"{instruction} {from} {x} to {target}"

        /// a float cut to an integer, which stops the program where the integer has no such value
        let truncated (instruction: string) =
            let back = this.Intrinsic("trunc", from, [ x ])
            let limit = if into = "i32" then 2147483648.0 else 9223372036854775808.0
            let hex (v: float) = $"0x{BitConverter.DoubleToInt64Bits v:X16}"
            let high = this.Value $"fcmp uge {from} {back}, {hex limit}"
            let low = this.Value $"fcmp ult {from} {back}, {hex -limit}"
            this.TrapIf(this.Value $"or i1 {high}, {low}", "float")
            cast instruction into

        match op with
        | WUnaryOp.Neg when into = "i32" || into = "i64" -> this.Value $"sub {into} 0, {x}"
        | WUnaryOp.Neg -> this.Value $"fneg {into} {x}"
        | WUnaryOp.Not -> this.Value $"xor {into} {x}, -1"
        | WUnaryOp.Eqz -> this.Widen(this.Value $"icmp eq {from} {x}, 0")
        | WUnaryOp.Abs -> this.Intrinsic("fabs", into, [ x ])
        | WUnaryOp.Sqrt -> this.Intrinsic("sqrt", into, [ x ])
        | WUnaryOp.Ceil -> this.Intrinsic("ceil", into, [ x ])
        | WUnaryOp.Floor -> this.Intrinsic("floor", into, [ x ])
        | WUnaryOp.Trunc -> this.Intrinsic("trunc", into, [ x ])
        | WUnaryOp.Nearest -> this.Intrinsic("roundeven", into, [ x ])
        | WUnaryOp.Clz -> this.Value $"call {into} @llvm.ctlz.{into}({into} {x}, i1 false)"
        | WUnaryOp.Ctz -> this.Value $"call {into} @llvm.cttz.{into}({into} {x}, i1 false)"
        | WUnaryOp.Popcnt -> this.Intrinsic("ctpop", into, [ x ])
        | WUnaryOp.WrapI64 -> cast "trunc" "i32"
        | WUnaryOp.ExtendI32S -> cast "sext" "i64"
        | WUnaryOp.ExtendI32U -> cast "zext" "i64"
        | WUnaryOp.TruncF64S
        | WUnaryOp.TruncF32S -> truncated "fptosi"
        | WUnaryOp.TruncSatF64S
        | WUnaryOp.TruncSatF32S ->
            let suffix = if from = "float" then "f32" else "f64"
            this.Value $"call {into} @llvm.fptosi.sat.{into}.{suffix}({from} {x})"
        | WUnaryOp.ConvertI32S
        | WUnaryOp.ConvertI64S -> cast "sitofp" into
        | WUnaryOp.PromoteF32 -> cast "fpext" "double"
        | WUnaryOp.DemoteF64 -> cast "fptrunc" "float"
        | WUnaryOp.ReinterpretI32ToF32 -> cast "bitcast" "float"
        | WUnaryOp.ReinterpretF32ToI32 -> cast "bitcast" "i32"
        | WUnaryOp.ReinterpretI64ToF64 -> cast "bitcast" "double"
        | WUnaryOp.ReinterpretF64ToI64 -> cast "bitcast" "i64"

    member private this.Binary(op: WBinaryOp, a: string, b: string, ty: WType) =
        let t = heap.Lltype ty
        let integer = t = "i32" || t = "i64"
        let bits = if t = "i64" then 64 else 32
        let lowest = if t = "i64" then "-9223372036854775808" else "-2147483648"
        let plain (instruction: string) = this.Value $"{instruction} {t} {a}, {b}"

        let shift (instruction: string) =
            let count = this.Value $"and {t} {b}, {bits - 1}"
            this.Value $"{instruction} {t} {a}, {count}"

        let nonZero () =
            this.TrapIf(this.Value $"icmp eq {t} {b}, 0", "zero")

        match op with
        | WBinaryOp.Add -> plain (if integer then "add" else "fadd")
        | WBinaryOp.Sub -> plain (if integer then "sub" else "fsub")
        | WBinaryOp.Mul -> plain (if integer then "mul" else "fmul")
        | WBinaryOp.DivS when not integer -> plain "fdiv"
        | WBinaryOp.DivU when not integer -> plain "fdiv"
        | WBinaryOp.DivS ->
            nonZero ()
            let minus = this.Value $"icmp eq {t} {b}, -1"
            let smallest = this.Value $"icmp eq {t} {a}, {lowest}"
            this.TrapIf(this.Value $"and i1 {minus}, {smallest}", "overflow")
            plain "sdiv"
        | WBinaryOp.DivU ->
            nonZero ()
            plain "udiv"
        | WBinaryOp.RemS ->
            nonZero ()
            // the remainder by -1 is 0; LLVM leaves it undefined for the smallest number
            let minus = this.Value $"icmp eq {t} {b}, -1"
            let safe = this.Value $"select i1 {minus}, {t} 1, {t} {b}"
            this.Value $"srem {t} {a}, {safe}"
        | WBinaryOp.RemU ->
            nonZero ()
            plain "urem"
        | WBinaryOp.And -> plain "and"
        | WBinaryOp.Or -> plain "or"
        | WBinaryOp.Xor -> plain "xor"
        | WBinaryOp.Shl -> shift "shl"
        | WBinaryOp.ShrS -> shift "ashr"
        | WBinaryOp.ShrU -> shift "lshr"
        | WBinaryOp.Rotl -> this.Intrinsic("fshl", t, [ a; a; b ])
        | WBinaryOp.Rotr -> this.Intrinsic("fshr", t, [ a; a; b ])
        | WBinaryOp.Min -> this.Intrinsic("minimum", t, [ a; b ])
        | WBinaryOp.Max -> this.Intrinsic("maximum", t, [ a; b ])
        | WBinaryOp.CopySign -> this.Intrinsic("copysign", t, [ a; b ])

    member private this.Compare(op: WCompareOp, left: WExpr, right: WExpr) =
        let ty = exprWType left

        if heap.Lltype ty = "ptr" then
            let a, releaseA = this.Borrow left
            let b, releaseB = this.Borrow right
            let predicate = if op = WCompareOp.Ne then "ne" else "eq"
            let result = this.Widen(this.Value $"icmp {predicate} ptr {a}, {b}")
            releaseA ()
            releaseB ()
            result
        else
            let a = this.Emit left
            let b = this.Emit right
            let t = heap.Lltype ty

            let instruction =
                if t = "i32" || t = "i64" then
                    match op with
                    | WCompareOp.Eq
                    | WCompareOp.RefEq -> "icmp eq"
                    | WCompareOp.Ne -> "icmp ne"
                    | WCompareOp.LtS -> "icmp slt"
                    | WCompareOp.LtU -> "icmp ult"
                    | WCompareOp.GtS -> "icmp sgt"
                    | WCompareOp.GtU -> "icmp ugt"
                    | WCompareOp.LeS -> "icmp sle"
                    | WCompareOp.LeU -> "icmp ule"
                    | WCompareOp.GeS -> "icmp sge"
                    | WCompareOp.GeU -> "icmp uge"
                else
                    match op with
                    | WCompareOp.Eq -> "fcmp oeq"
                    | WCompareOp.Ne -> "fcmp une"
                    | WCompareOp.LtS
                    | WCompareOp.LtU -> "fcmp olt"
                    | WCompareOp.GtS
                    | WCompareOp.GtU -> "fcmp ogt"
                    | WCompareOp.LeS
                    | WCompareOp.LeU -> "fcmp ole"
                    | WCompareOp.GeS
                    | WCompareOp.GeU
                    | WCompareOp.RefEq -> "fcmp oge"

            this.Widen(this.Value $"{instruction} {t} {a}, {b}")

    // ── expressions ──────────────────────────────────────────────────────────

    /// emits `e`; the operand that holds its value, or "" if it has none.  A reference is owned by whoever asked
    member private this.Emit(e: WExpr) : string =
        match e with
        | WExpr.Const c ->
            match c with
            | WConst.I32 n -> string n
            | WConst.I64 n -> string n
            | WConst.F32 f -> $"0x{BitConverter.DoubleToInt64Bits(float f):X16}"
            | WConst.F64 f -> $"0x{BitConverter.DoubleToInt64Bits f:X16}"
            | WConst.Null _ -> "null"
            | WConst.Unit -> ""
            | WConst.String _ -> failwith "a string literal reached the back end"
        | WExpr.LocalGet(name, _) ->
            match slots.TryGetValue name with
            | true, (slot, ty) ->
                let value = this.Value $"load {heap.Lltype ty}, ptr {slot}"

                if heap.Managed ty then
                    this.Dup value

                value
            | _ -> ""
        | Sites.Site(struct (at, allocation)) ->
            site <- ValueSome at
            this.Emit allocation
        | WExpr.Call(Ownership.Move, [ WExpr.LocalGet(name, _) ], _) -> this.Take slots[name]
        | WExpr.GlobalGet(name, _) ->
            let ty = m.Globals[name]
            let value = this.Value $"load {heap.Lltype ty}, ptr {glob name}"

            if heap.Managed ty then
                this.Dup value

            value
        | WExpr.GlobalSet(name, value) ->
            this.Store((glob name, m.Globals[name]), this.Emit value)
            ""
        | WExpr.Let(name, value, body) ->
            match this.TakingApart e with
            | ValueSome(struct (cell, index, reads, last, rest)) -> this.TakeApart(cell, index, reads, last, rest)
            | ValueNone ->
                this.Set(name, value)
                this.Emit body
        | WExpr.LetMut(name, value, body) ->
            this.Set(name, value)
            this.Emit body
        | WExpr.Assign(name, value) ->
            this.Set(name, value)
            ""
        | WExpr.Call(name, args, result) -> this.Direct(name, args, result, false)
        | WExpr.TailCall(name, args, result) -> this.Direct(name, args, result, true)
        | WExpr.CallRef(_, args, pointer, result) -> this.Indirect(args, pointer, result, false)
        | WExpr.ReturnCallRef(_, args, pointer, result) -> this.Indirect(args, pointer, result, true)
        | WExpr.CallVirtual(box, boxType, vtableType, slot, _, args, result) ->
            let p, release = this.Borrow box

            let self () =
                let value = this.Value $"load ptr, ptr {this.Field(boxType, p, 1)}"
                this.Dup value
                value

            let values = this.Operands((WType.EqRef, false, self) :: List.map this.Operand args)
            let table = this.Value $"load ptr, ptr {this.Field(boxType, p, 0)}"
            let pointer = this.Value $"load ptr, ptr {this.Field(vtableType, table, slot)}"
            release ()
            let rest = this.Arguments(List.zip args values.Tail)

            let arguments =
                if rest = "" then $"ptr {values.Head}" else $"ptr {values.Head}, {rest}"

            this.Invoke(pointer, result, arguments, true)
        | WExpr.FuncRef name -> func name
        | WExpr.StructNew(index, fields, _) -> this.Struct(index, List.map this.Operand fields)
        | WExpr.Closure(name, captures, WType.Ref(index, _)) ->
            this.Struct(index, (WType.I32, true, (fun () -> func name)) :: List.map this.Operand captures)
        | WExpr.StructGet(obj, field, _) ->
            let index =
                match exprWType obj with
                | WType.Ref(index, _) -> index
                | other -> failwithf "a field of %A" other

            let ty = (heap.Fields index)[field]
            let p, release = this.Borrow obj
            let value = this.Value $"load {heap.Lltype ty}, ptr {this.Field(index, p, field)}"

            if heap.Managed ty then
                this.Dup value

            release ()
            value
        | WExpr.StructSet(obj, field, value) ->
            let index =
                match exprWType obj with
                | WType.Ref(index, _) -> index
                | other -> failwithf "a field of %A" other

            let ty = (heap.Fields index)[field]
            let p, release = this.Borrow obj
            let value = this.Emit value
            this.Store((this.Field(index, p, field), ty), value)
            release ()
            ""
        | WExpr.ArrayNew(index, size, init, _) ->
            this.Placed(this.TakeSite(), index, false)
            let element = heap.Element index
            let values = this.All [ init; size ]
            let value, length = values[0], values[1]
            this.TrapIf(this.Value $"icmp slt i32 {length}, 0", "length")
            let length = this.Value $"zext i32 {length} to i64"
            let p = this.ArrayOf(index, length)
            let stored = this.Narrow(element, value)

            this.Each(
                length,
                fun i ->
                    if heap.Managed element then
                        this.Dup stored

                    this.Line $"store {heap.Lltype element} {stored}, ptr {this.ElementAt(index, p, i)}"
            )

            this.Drop(value, element)
            p
        | WExpr.ArrayNewFixed(index, items, _) ->
            this.Placed(this.TakeSite(), index, false)
            let element = heap.Element index
            let values = this.All items
            let p = this.ArrayOf(index, string items.Length)

            for i, value in List.indexed values do
                this.Line $"store {heap.Lltype element} {this.Narrow(element, value)}, ptr {this.ElementAt(index, p, string i)}"

            p
        | WExpr.ArrayGet(arr, at, _) ->
            let index =
                match exprWType arr with
                | WType.Ref(index, _) -> index
                | other -> failwithf "an element of %A" other

            let element = heap.Element index
            let p, release = this.Borrow arr
            let at, proven = unproven at
            let at = this.Position(p, this.Emit at, proven)
            let value = this.Value $"load {heap.Lltype element}, ptr {this.ElementAt(index, p, at)}"

            let value =
                match element with
                | WType.I8 -> this.Value $"zext i8 {value} to i32"
                | WType.I16 -> this.Value $"sext i16 {value} to i32"
                | _ -> value

            if heap.Managed element then
                this.Dup value

            release ()
            value
        | WExpr.ArraySet(arr, at, value) ->
            let index =
                match exprWType arr with
                | WType.Ref(index, _) -> index
                | other -> failwithf "an element of %A" other

            let element = heap.Element index
            let p, release = this.Borrow arr
            let at, proven = unproven at
            let at = this.Emit at
            let value = this.Emit value
            let at = this.Position(p, at, proven)
            let target = this.ElementAt(index, p, at)

            if heap.Managed element then
                this.Store((target, element), value)
            else
                this.Line $"store {heap.Lltype element} {this.Narrow(element, value)}, ptr {target}"

            release ()
            ""
        | WExpr.ArrayLen arr ->
            let p, release = this.Borrow arr
            let length = this.Value $"trunc i64 {this.Length p} to i32"
            release ()
            length
        | WExpr.ArrayCopy(dst, dstAt, src, srcAt, count) ->
            let index =
                match exprWType dst with
                | WType.Ref(index, _) -> index
                | other -> failwithf "a copy into %A" other

            let element = heap.Element index
            let target, releaseTarget = this.Borrow dst
            let dstAt = this.Emit dstAt
            let source, releaseSource = this.Borrow src
            let srcAt = this.Emit srcAt
            let count = this.Value $"zext i32 {this.Emit count} to i64"

            let start (p: string) (at: string) =
                let first = this.Value $"zext i32 {at} to i64"
                let past = this.Value $"add i64 {first}, {count}"
                this.TrapIf(this.Value $"icmp ugt i64 {past}, {this.Length p}", "index")
                first

            let toFirst = start target dstAt
            let fromFirst = start source srcAt

            let element' (p: string) (first: string) (i: string) =
                this.ElementAt(index, p, this.Value $"add i64 {first}, {i}")

            if heap.Managed element then
                // what is copied is counted before what it replaces is dropped: the ranges may overlap
                this.Each(count, fun i -> this.Dup(this.Value $"load ptr, ptr {element' source fromFirst i}"))
                this.Each(count, fun i -> this.Drop(this.Value $"load ptr, ptr {element' target toFirst i}", element))

            let bytes = this.Value $"mul i64 {count}, {sizeOf (heap.Lltype element)}"
            let into = this.ElementAt(index, target, toFirst)
            let from = this.ElementAt(index, source, fromFirst)
            this.Line $"call void @llvm.memmove.p0.p0.i64(ptr {into}, ptr {from}, i64 {bytes}, i1 false)"
            releaseTarget ()
            releaseSource ()
            ""
        | WExpr.TagOf obj ->
            match exprWType obj with
            | WType.Ref(index, _) ->
                let p, release = this.Borrow obj
                let tag = this.Value $"load i32, ptr {this.Field(index, p, 0)}"
                release ()
                tag
            | _ -> this.Emit obj
        // how a program that has said why stops: WasmIR has no instruction for it, so it casts null
        | WExpr.Cast(WExpr.Const(WConst.Null _), WType.Ref(_, false)) ->
            this.Line "call void @exit(i32 134)"
            this.End "unreachable"
            "null"
        | WExpr.Cast(obj, target) ->
            let value = this.Emit obj
            this.Check(value, target)
            value
        | WExpr.RefIsNull obj ->
            let p, release = this.Borrow obj
            let result = this.Widen(this.Value $"icmp eq ptr {p}, null")
            release ()
            result
        | WExpr.RefTest(obj, target) ->
            let p, release = this.Borrow obj

            let result =
                match target with
                | WType.Ref(index, nullable) -> this.Test(p, index, nullable)
                | _ -> "1"

            release ()
            result
        | WExpr.Unary(op, operand, ty) -> this.Unary(op, operand, ty)
        | WExpr.Binary(op, left, right, ty) ->
            let a = this.Emit left
            let b = this.Emit right
            this.Binary(op, a, b, ty)
        | WExpr.Compare(op, left, right) -> this.Compare(op, left, right)
        | WExpr.Sequence items ->
            match items with
            | [] -> ""
            | _ ->
                for item in List.take (items.Length - 1) items do
                    this.Discard item

                this.Emit(List.last items)
        | WExpr.Nop -> ""
        | WExpr.If(condition, yes, no, ty) ->
            let result = this.ResultSlot ty
            let thenAt, elseAt, out = this.Fresh "then", this.Fresh "else", this.Fresh "fi"
            this.Branch(this.NonZero(this.Emit condition), thenAt, elseAt)
            this.Place thenAt
            this.Into(result, yes)
            this.Goto out
            this.Place elseAt
            this.Into(result, no)
            this.Place out
            this.Result result
        | WExpr.SwitchInt(scrutinee, cases, fallback, ty) ->
            let result = this.ResultSlot ty
            let value = this.Emit scrutinee
            let out, other = this.Fresh "switched", this.Fresh "default"
            let arms = [ for tag, body in cases -> tag, this.Fresh "case", body ]
            let table = String.concat " " [ for tag, at, _ in arms -> $"i32 {tag}, label %%{at}" ]
            this.End $"switch i32 {value}, label %%{other} [ {table} ]"

            for _, at, body in arms do
                this.Place at
                this.Into(result, body)
                this.Goto out

            this.Place other
            this.Into(result, fallback)
            this.Place out
            this.Result result
        | WExpr.Block(label, body, ty) ->
            let result = this.ResultSlot ty
            let out = this.Fresh "block"
            targets[label] <- (out, result)
            this.Into(result, body)
            this.Place out
            this.Result result
        | WExpr.Loop(label, body, ty) ->
            let result = this.ResultSlot ty
            let head = this.Fresh "head"
            targets[label] <- (head, None)
            this.Place head
            this.Into(result, body)
            this.Result result
        | WExpr.Break(label, value) ->
            let target, result = targets[label]
            value |> Option.iter (fun v -> this.Into(result, v))
            this.Goto target
            ""
        | WExpr.Continue(label, _) ->
            this.Goto(fst targets[label])
            ""
        | WExpr.Return value ->
            this.Return(
                match value with
                | Some v -> this.Emit v
                | None -> ""
            )

            ""
        | WExpr.JoinPoint(label, parameters, body, rest, ty) ->
            if not (exists (fun e -> match e with | WExpr.JoinApply(l, _, _) -> l = label | _ -> false) rest) then
                this.Emit rest
            else
                let result = this.ResultSlot ty
                let join, out = this.Fresh "join", this.Fresh "joined"
                joins[label] <- (join, parameters)
                this.Into(result, rest)
                this.Goto out
                this.Place join
                this.Into(result, body)
                this.Place out
                this.Result result
        | WExpr.JoinApply(label, args, _) ->
            let join, parameters = joins[label]
            let values = this.All args

            for (name, _), value in List.zip parameters values do
                match slots.TryGetValue name with
                | true, slot -> this.Store(slot, value)
                | _ -> ()

            this.Goto join
            ""
        | WExpr.TryCatch(body, Some(_, handler), _, ty) ->
            let result = this.ResultSlot ty
            let catch, out = this.Fresh "catch", this.Fresh "tried"
            handlers.Push catch
            this.Into(result, body)
            handlers.Pop() |> ignore
            this.Goto out
            this.Place catch
            this.Line "store i8 0, ptr @exn.pending"
            this.Into(result, handler)
            this.Place out
            this.Result result
        | WExpr.TryCatch(body, None, _, _) -> this.Emit body
        | WExpr.Throw value ->
            match value with
            // what is in the carrier is raised again
            | WExpr.Nop -> ()
            | _ ->
                let thrown = this.Emit value

                match m.Globals.TryGetValue "$fsharp_exn_carrier" with
                | true, ty ->
                    this.Store((glob "$fsharp_exn_carrier", ty), (if thrown = "" then "null" else thrown))
                | _ -> this.Drop(thrown, exprWType value)

            this.Line "store i8 1, ptr @exn.pending"
            this.Goto(if handlers.Count > 0 then handlers.Peek() else "unwind")
            ""
        | WExpr.MemLoad(kind, offset, address) ->
            let p = this.Memory(this.Emit address, offset)

            match kind with
            | WMemKind.Byte ->
                let byte = this.Value $"load i8, ptr {p}"
                this.Value $"zext i8 {byte} to i32"
            | WMemKind.I32 -> this.Value $"load i32, ptr {p}, align 1"
            | WMemKind.I64 -> this.Value $"load i64, ptr {p}, align 1"
            | WMemKind.F32 -> this.Value $"load float, ptr {p}, align 1"
            | WMemKind.F64 -> this.Value $"load double, ptr {p}, align 1"
        | WExpr.MemStore(kind, offset, address, value) ->
            let address = this.Emit address
            let value = this.Emit value
            let p = this.Memory(address, offset)

            match kind with
            | WMemKind.Byte ->
                let byte = this.Value $"trunc i32 {value} to i8"
                this.Line $"store i8 {byte}, ptr {p}"
            | WMemKind.I32 -> this.Line $"store i32 {value}, ptr {p}, align 1"
            | WMemKind.I64 -> this.Line $"store i64 {value}, ptr {p}, align 1"
            | WMemKind.F32 -> this.Line $"store float {value}, ptr {p}, align 1"
            | WMemKind.F64 -> this.Line $"store double {value}, ptr {p}, align 1"

            ""
        | WExpr.MemorySize -> this.Value "load i32, ptr @mem.pages"
        | WExpr.MemoryGrow pages -> this.Value $"call i32 @mem_grow(i32 {this.Emit pages})"
        | WExpr.Closure _
        | WExpr.CallIndirect _
        | WExpr.ClosureApply _
        | WExpr.TailCallRef _ -> failwithf "not expected in a lowered module: %A" e

    member private this.Memory(address: string, offset: int) =
        let address =
            if offset = 0 then address else this.Value $"add i32 {address}, {offset}"

        this.Value $"call ptr @mem_at(i32 {address})"

    member this.Function() : string =
        let parameters =
            [
                for i, (name, ty) in List.indexed fn.Params do
                    if ty <> WType.Void then
                        yield i, name, ty
            ]

        for i, name, ty in parameters do
            let slot, _ = this.Declare(name, ty)
            slotDeclarations.Append($"  store {heap.Lltype ty} %%a{i}, ptr {slot}\n") |> ignore

        for name, ty in fn.Locals do
            if ty <> WType.Void && not (slots.ContainsKey name) then
                this.Declare(name, ty) |> ignore

        let result = heap.Lltype fn.Result
        let value = this.Emit(Ownership.mark heap.Managed borrowed lends fn.Body)

        if not terminated then
            this.Return value

        let drops () =
            let text = StringBuilder()

            for slot, ty in owned do
                let v = "%" + this.Fresh "d"
                let drop = if heap.Cyclic ty then "rc_drop_cyclic" else "rc_drop"
                text.Append($"  {v} = load ptr, ptr {slot}\n  call void @{drop}(ptr {v})\n") |> ignore

            for size, slot in tokens do
                let v = "%" + this.Fresh "d"
                // the heap files a cell by its size rounded up, so the size of the layout does
                text.Append($"  {v} = load ptr, ptr {slot}\n  call void @rc_discard(ptr {v}, i64 {size})\n") |> ignore

            text.ToString()

        // the drops are known only now, at the end
        let body =
            let parts = code.ToString().Split Cleanup
            let text = StringBuilder(parts[0])

            for part in Array.tail parts do
                text.Append(drops ()).Append(part) |> ignore

            text.ToString()

        let leave =
            if result = "void" then
                $"exit:\n{drops ()}  ret void\nunwind:\n{drops ()}  ret void\n"
            else
                let v = "%" + this.Fresh "r"

                $"exit:\n{drops ()}  {v} = load {result}, ptr %%result\n  ret {result} {v}\nunwind:\n{drops ()}  ret {result} zeroinitializer\n"

        let signature =
            String.concat ", " [ for i, _, ty in parameters -> $"{heap.Lltype ty} %%a{i}" ]

        let resultSlot =
            if result = "void" then
                ""
            else
                $"  %%result = alloca {result}\n  store {result} zeroinitializer, ptr %%result\n"

        $"define internal tailcc {result} {func fn.Name}({signature}) {{\nentry:\n{resultSlot}{slotDeclarations}{body}{leave}}}\n"

/// the functions that can leave with an exception: they raise, call through a pointer, or call one that can
let private throwing (functions: WFuncDecl list) : HashSet<string> =
    let found = HashSet<string>()

    let raises (body: WExpr) =
        exists
            (fun e ->
                match e with
                | WExpr.Throw _
                | WExpr.CallRef _
                | WExpr.ReturnCallRef _
                | WExpr.CallVirtual _ -> true
                | WExpr.Call(name, _, _)
                | WExpr.TailCall(name, _, _) -> found.Contains name
                | _ -> false)
            body

    let mutable more = true

    while more do
        more <- false

        for f in functions do
            if not (found.Contains f.Name) && raises f.Body then
                found.Add f.Name |> ignore
                more <- true

    found

type Emitted =
    {
        /// the LLVM IR of the module, which together with the runtime is the whole program
        Ir: string
        /// the calls of the host that the program has and the native runtime does not
        Missing: string list
        /// which types the cycle collector watches, and why
        Cycles: Cycles.Analysis
        /// what the passes found, and what was made of it
        Shapes: Borrow.Shapes
        Lent: Dictionary<string, bool[]>
        Cells: Sites.Placed list
    }

let emit (runtime: string) (growsOnly: HashSet<int>) (wmod: WModule) : Emitted =

    let constant (e: WExpr) =
        match e with
        | WExpr.Const _ -> true
        | _ -> false

    // the globals whose first value is computed are set before the program starts
    let initialise: WFuncDecl =
        let body =
            WExpr.Sequence
                [
                    for g in wmod.Globals do
                        if not (constant g.Init) then
                            WExpr.GlobalSet(g.Name, g.Init)
                ]

        {
            Name = "$fsz.globals"
            Params = []
            Result = WType.Void
            Locals = []
            Body = body
            Exported = false
        }

    let functions = initialise :: wmod.Functions

    let imports =
        [
            for import in wmod.Imports do
                match import.Desc with
                | ImportFunc(parameters, result) ->
                    yield (if import.CallName = "" then import.Name else import.CallName), import.Name, parameters, result
                | _ -> ()
        ]

    let shapes = Borrow.Shapes(wmod.Types, growsOnly, functions)
    let cycles = Cycles.analyse wmod.Types (fun (index, field) -> shapes.Keeps(index, field))
    let heap = Heap(wmod.Types, shapes.Managed, cycles.Candidate)

    let m =
        {
            Heap = heap
            Shapes = shapes
            Lent = Borrow.parameters shapes functions [ "_start"; initialise.Name ]
            Throwing = throwing functions
            Imports = HashSet [ for call, _, _, _ in imports -> call ]
            Functions = Dictionary(dict [ for f in functions -> f.Name, f ])
            Globals = Dictionary(dict [ for g in wmod.Globals -> g.Name, g.Type ])
            Cells = ResizeArray()
        }

    let text = StringBuilder()
    let line (s: string) = text.Append(s).Append('\n') |> ignore

    for declaration in heap.Declarations do
        line declaration

    line "@exn.pending = internal global i8 0"
    for trap in traps do
        line (trapText trap)
    line "declare void @llvm.memmove.p0.p0.i64(ptr, ptr, i64, i1)"

    for g in wmod.Globals do
        let ty = heap.Lltype g.Type

        line $"{glob g.Name} = internal global {ty} zeroinitializer"

    line runtime
    line heap.Runtime

    line "define internal void @fs_drop_globals() {"

    for i, g in List.indexed wmod.Globals do
        if heap.Managed g.Type then
            line $"  %%g{i} = load ptr, ptr {glob g.Name}"
            line $"  store ptr null, ptr {glob g.Name}"
            let drop = if heap.Cyclic g.Type then "rc_drop_cyclic" else "rc_drop"
            line $"  call void @{drop}(ptr %%g{i})"

    line "  ret void\n}"
    line $"define internal void @fs_init_globals() {{\n  call tailcc void {func initialise.Name}()\n  ret void\n}}"

    let missing =
        [
            for call, name, parameters, result in imports do
                if not (hosted.Contains name) then
                    let types = String.concat ", " [ for p in parameters -> heap.Lltype p ]
                    // the error number of WASI for a call that is not there
                    let answer = if result = WType.Void then "ret void" else "ret i32 52"
                    line $"define internal tailcc {heap.Lltype result} {host call}({types}) {{\n  {answer}\n}}"
                    yield name
        ]

    for f in functions do
        try
            line (Body(m, f).Function())
        with error ->
            failwith $"in {f.Name}: {error.Message}"

    { Ir = text.ToString()
      Missing = missing
      Cycles = cycles
      Shapes = shapes
      Lent = m.Lent
      Cells = List.ofSeq m.Cells }
