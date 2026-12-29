/// `async { }`: a computation that hands its result on.  There is one thread.  `Start` and `Parallel` run what they
/// are given until it waits; what sleeps is queued, and `RunSynchronously` works the queue, waiting when it must.
namespace FSharp.Zero.Prelude

open System

type AsyncOf<'T> = { Run: ('T -> unit) -> (exn -> unit) -> unit }

type AsyncBuilderOf = { Name: string }

/// there is one thread, so there is nothing to cancel from yet
type CancellationOf = { Source: int }

/// `AsyncLocal<'T>`: a value of the flow of control, kept in the context that goes with it
type AsyncLocalOf<'T> = { Key: int }

/// there is no `CancellationTokenSource`, so no token is ever cancelled
module Cancellations =
    let get_None_ () : CancellationOf = { Source = 0 }
    let get_IsCancellationRequested_ (_: CancellationOf) = false
    let get_CanBeCanceled_ (_: CancellationOf) = false
    let ThrowIfCancellationRequested_ (_: CancellationOf) = ()

module AsyncRuntime =
    type Timer = { Due: int64; Wake: unit -> unit }

    /// what the `AsyncLocal`s hold here.  A computation keeps its own across a wait, and what one that is started
    /// writes is its own
    let mutable private context: (int * obj) list = []

    let mutable private keys = 0

    let newKey () =
        keys <- keys + 1
        keys

    let read (key: int) : 'T =
        match context |> List.tryFind (fun (other, _) -> other = key) with
        | Some(_, value) -> unbox value
        | None -> Unchecked.defaultof<'T>

    let write (key: int) (value: 'T) =
        context <- (key, box value) :: List.filter (fun (other, _) -> other <> key) context

    /// runs what may write the context without the caller seeing it
    let isolated (run: unit -> unit) =
        let mine = context

        try
            run ()
        finally
            context <- mine

    /// milliseconds slept since the program began, and who waits for which of them, earliest first
    let mutable private clock = 0L
    let mutable private timers: Timer list = []

    let after (milliseconds: int) (wake: unit -> unit) =
        let mine = context
        let resume () =
            context <- mine
            wake ()

        let timer = { Due = clock + int64 (max 0 milliseconds); Wake = resume }

        let rec insert (waiting: Timer list) =
            match waiting with
            | first :: rest when first.Due <= timer.Due -> first :: insert rest
            | _ -> timer :: waiting

        timers <- insert timers

    /// wakes the next sleeper; false when nothing sleeps
    let step () =
        match timers with
        | [] -> false
        | next :: rest ->
            timers <- rest

            if next.Due > clock then
                Runtime.sleep (next.Due - clock)
                clock <- next.Due

            isolated next.Wake
            true

    /// makes the next computation inside the handler and runs it outside, so that a loop does not grow the stack
    let protect (next: unit -> AsyncOf<'T>) (ok: 'T -> unit) (fail: exn -> unit) =
        match (try Ok(next ()) with error -> Error error) with
        | Ok computation -> computation.Run ok fail
        | Error error -> fail error

    let succeed (value: 'T) : AsyncOf<'T> = { Run = fun ok _ -> ok value }

    let bind (computation: AsyncOf<'T>) (next: 'T -> AsyncOf<'U>) : AsyncOf<'U> =
        { Run = fun ok fail -> computation.Run (fun value -> protect (fun () -> next value) ok fail) fail }

    let delay (make: unit -> AsyncOf<'T>) : AsyncOf<'T> = { Run = fun ok fail -> protect make ok fail }

    let rec loop (guard: unit -> bool) (body: AsyncOf<unit>) : AsyncOf<unit> =
        delay (fun () -> if guard () then bind body (fun () -> loop guard body) else succeed ())

    /// runs `release` however the computation ends
    let ensure (computation: AsyncOf<'T>) (release: unit -> unit) : AsyncOf<'T> =
        let after (finish: unit -> unit) (fail: exn -> unit) =
            match (try Ok(release ()) with error -> Error error) with
            | Ok() -> finish ()
            | Error error -> fail error

        {
            Run =
                fun ok fail ->
                    computation.Run
                        (fun value -> after (fun () -> ok value) fail)
                        (fun error -> after (fun () -> fail error) fail)
        }

module AsyncLocals =
    let New_ () : AsyncLocalOf<'T> = { Key = AsyncRuntime.newKey () }
    let get_Value_ (local: AsyncLocalOf<'T>) : 'T = AsyncRuntime.read local.Key
    let set_Value_x (local: AsyncLocalOf<'T>) (value: 'T) = AsyncRuntime.write local.Key value

module FSharpAsyncBuilder =
    let Return (_: AsyncBuilderOf) (value: 'T) = AsyncRuntime.succeed value
    let ReturnFrom (_: AsyncBuilderOf) (computation: AsyncOf<'T>) = computation
    let Zero (_: AsyncBuilderOf) = AsyncRuntime.succeed ()
    let Delay (_: AsyncBuilderOf) (make: unit -> AsyncOf<'T>) = AsyncRuntime.delay make
    let Bind (_: AsyncBuilderOf) (computation: AsyncOf<'T>, next: 'T -> AsyncOf<'U>) = AsyncRuntime.bind computation next

    let Combine (_: AsyncBuilderOf) (first: AsyncOf<unit>, rest: AsyncOf<'T>) =
        AsyncRuntime.bind first (fun () -> rest)

    let While (_: AsyncBuilderOf) (guard: unit -> bool, body: AsyncOf<unit>) = AsyncRuntime.loop guard body

    let For (_: AsyncBuilderOf) (items: Sequence<'T>, body: 'T -> AsyncOf<unit>) =
        AsyncRuntime.delay (fun () ->
            let next = items.Start()
            let mutable current = None

            let advance () =
                current <- next ()
                Option.isSome current

            AsyncRuntime.loop advance (AsyncRuntime.delay (fun () -> body current.Value)))

    let TryWith (_: AsyncBuilderOf) (body: AsyncOf<'T>, handler: exn -> AsyncOf<'T>) : AsyncOf<'T> =
        { Run = fun ok fail -> body.Run ok (fun error -> AsyncRuntime.protect (fun () -> handler error) ok fail) }

    let TryFinally (_: AsyncBuilderOf) (body: AsyncOf<'T>, release: unit -> unit) = AsyncRuntime.ensure body release

    let Using (_: AsyncBuilderOf) (resource: 'R :> IDisposable, body: 'R -> AsyncOf<'T>) =
        AsyncRuntime.ensure (AsyncRuntime.delay (fun () -> body resource)) (fun () ->
            if not (isNull (box resource)) then
                resource.Dispose())

module FSharpAsync =
    let Sleep (milliseconds: int) : AsyncOf<unit> =
        { Run = fun ok _ -> AsyncRuntime.after milliseconds (fun () -> ok ()) }

    // static properties: values here, as F# reads them without an argument
    let get_DefaultCancellationToken: CancellationOf = Cancellations.get_None_ ()
    let get_CancellationToken: AsyncOf<CancellationOf> = AsyncRuntime.succeed get_DefaultCancellationToken

    let RunSynchronously (computation: AsyncOf<'T>, _: int option, _: CancellationOf option) : 'T =
        let mutable outcome: Result<'T, exn> option = None
        AsyncRuntime.isolated (fun () ->
            computation.Run (fun value -> outcome <- Some(Ok value)) (fun error -> outcome <- Some(Error error)))

        while outcome.IsNone && AsyncRuntime.step () do
            ()

        match outcome with
        | Some(Ok value) -> value
        | Some(Error error) -> raise error
        | None -> failwith "the computation waits for something that cannot happen"

    let StartImmediate (computation: AsyncOf<unit>, _: CancellationOf option) =
        computation.Run ignore (fun error -> raise error)

    let Start (computation: AsyncOf<unit>, token: CancellationOf option) =
        AsyncRuntime.isolated (fun () -> StartImmediate(computation, token))

    /// every computation is started in order; the first failure ends the whole
    let Parallel (computations: Sequence<AsyncOf<'T>>) : AsyncOf<'T[]> =
        {
            Run =
                fun ok fail ->
                    let all = Sequences.toArray computations
                    let results = Array.zeroCreate<'T> all.Length
                    let mutable remaining = all.Length
                    let mutable failed = false

                    let finish () =
                        if remaining = 0 && not failed then
                            ok results

                    // what follows the whole runs in the context of the child that ended last, as under .NET
                    for i in 0 .. all.Length - 1 do
                        AsyncRuntime.isolated (fun () ->
                            all.[i].Run
                                (fun value ->
                                    results.[i] <- value
                                    remaining <- remaining - 1
                                    finish ())
                                (fun error ->
                                    if not failed then
                                        failed <- true
                                        fail error))

                    if all.Length = 0 then
                        finish ()
        }

    let Sequential (computations: Sequence<AsyncOf<'T>>) : AsyncOf<'T[]> =
        AsyncRuntime.delay (fun () ->
            let all = Sequences.toArray computations
            let results = Array.zeroCreate<'T> all.Length
            let mutable i = 0

            let step =
                AsyncRuntime.delay (fun () ->
                    AsyncRuntime.bind all.[i] (fun value ->
                        results.[i] <- value
                        i <- i + 1
                        AsyncRuntime.succeed ()))

            AsyncRuntime.bind (AsyncRuntime.loop (fun () -> i < all.Length) step) (fun () ->
                AsyncRuntime.succeed results))

    let Catch (computation: AsyncOf<'T>) : AsyncOf<Choice<'T, exn>> =
        { Run = fun ok _ -> computation.Run (fun value -> ok (Choice1Of2 value)) (fun error -> ok (Choice2Of2 error)) }

    let Ignore (computation: AsyncOf<'T>) : AsyncOf<unit> =
        AsyncRuntime.bind computation (fun _ -> AsyncRuntime.succeed ())
