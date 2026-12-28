/// F#'s events.  What an event publishes is an `IObservable`: a handler is added by subscribing, and the functions
/// of the `Event` and `Observable` modules make further observables of one.
namespace FSharp.Zero.Prelude

/// an event as it is published, where F# says `IEvent`
type Published<'Delegate, 'T> =
    inherit System.IObservable<'T>

/// the handlers in the order they were added, each under its number.  A trigger calls those there are when it
/// begins, as a .NET delegate does
type Event<'T> =
    { mutable Handlers: (int * ('T -> unit)) list
      mutable Added: int }

module Observing =
    let observer (handle: 'T -> unit) =
        { new System.IObserver<'T> with
            member _.OnNext value = handle value
            member _.OnError _ = ()
            member _.OnCompleted() = () }

    let disposal (release: unit -> unit) =
        { new System.IDisposable with
            member _.Dispose() = release () }

    let published (subscribe: System.IObserver<'T> -> System.IDisposable) : Published<'Delegate, 'T> =
        { new Published<'Delegate, 'T> with
            member _.Subscribe observer = subscribe observer }

    /// what `step` makes of each value of `source`
    let stepped (step: ('U -> unit) -> 'T -> unit) (source: System.IObservable<'T>) : Published<'Delegate, 'U> =
        published (fun next -> source.Subscribe(observer (step next.OnNext)))

    let mapping (f: 'T -> 'U) (next: 'U -> unit) value = next (f value)
    let filtering (keep: 'T -> bool) (next: 'T -> unit) value = if keep value then next value

    let choosing (f: 'T -> 'U option) (next: 'U -> unit) value =
        match f value with
        | Some chosen -> next chosen
        | None -> ()

    let merged (first: System.IObservable<'T>) (second: System.IObservable<'T>) : Published<'Delegate, 'T> =
        published (fun next ->
            let one = first.Subscribe(observer next.OnNext)
            let other = second.Subscribe(observer next.OnNext)

            disposal (fun () ->
                one.Dispose()
                other.Dispose()))

module FSharpEvent =
    let New () : Event<'T> = { Handlers = []; Added = 0 }

    let Trigger (event: Event<'T>) (value: 'T) =
        for _, handle in event.Handlers do
            handle value

    let get_Publish (event: Event<'T>) : Published<'Delegate, 'T> =
        Observing.published (fun observer ->
            let number = event.Added
            event.Added <- number + 1
            event.Handlers <- event.Handlers @ [ number, observer.OnNext ]
            Observing.disposal (fun () -> event.Handlers <- event.Handlers |> List.filter (fun (n, _) -> n <> number)))

/// the extensions of `IObservable` that F# code calls as `Add` and `Subscribe`
module IObservable =
    let Add (source: System.IObservable<'T>) (callback: 'T -> unit) =
        source.Subscribe(Observing.observer callback) |> ignore

    let Subscribe (source: System.IObservable<'T>) (callback: 'T -> unit) =
        source.Subscribe(Observing.observer callback)

module ObservableModule =
    let add (callback: 'T -> unit) (source: System.IObservable<'T>) = IObservable.Add source callback
    let subscribe (callback: 'T -> unit) (source: System.IObservable<'T>) = IObservable.Subscribe source callback

    let map (f: 'T -> 'U) (source: System.IObservable<'T>) =
        Observing.stepped (Observing.mapping f) source :> System.IObservable<'U>

    let filter (keep: 'T -> bool) (source: System.IObservable<'T>) =
        Observing.stepped (Observing.filtering keep) source :> System.IObservable<'T>

    let choose (f: 'T -> 'U option) (source: System.IObservable<'T>) =
        Observing.stepped (Observing.choosing f) source :> System.IObservable<'U>

    let merge (first: System.IObservable<'T>) (second: System.IObservable<'T>) =
        Observing.merged first second :> System.IObservable<'T>

    let partition (keep: 'T -> bool) (source: System.IObservable<'T>) =
        filter keep source, filter (keep >> not) source

module EventModule =
    let add (callback: 'T -> unit) (source: Published<'Delegate, 'T>) =
        ObservableModule.add callback (source :> System.IObservable<'T>)

    let map (f: 'T -> 'U) (source: Published<'Delegate, 'T>) : Published<'Mapped, 'U> =
        Observing.stepped (Observing.mapping f) (source :> System.IObservable<'T>)

    let filter (keep: 'T -> bool) (source: Published<'Delegate, 'T>) : Published<'Filtered, 'T> =
        Observing.stepped (Observing.filtering keep) (source :> System.IObservable<'T>)

    let choose (f: 'T -> 'U option) (source: Published<'Delegate, 'T>) : Published<'Chosen, 'U> =
        Observing.stepped (Observing.choosing f) (source :> System.IObservable<'T>)

    let merge (first: Published<'First, 'T>) (second: Published<'Second, 'T>) : Published<'Merged, 'T> =
        Observing.merged (first :> System.IObservable<'T>) (second :> System.IObservable<'T>)

    let partition (keep: 'T -> bool) (source: Published<'Delegate, 'T>) : Published<'Kept, 'T> * Published<'Dropped, 'T> =
        filter keep source, filter (keep >> not) source
