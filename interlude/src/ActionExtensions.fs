namespace Interlude

open System
open System.Runtime.CompilerServices
open Percyqaz.Flux.Windowing

type ActionExtensions =

    [<Extension>]
    static member DeferGameThread(action: unit -> unit) : unit = GameThread.ACTION_QUEUE.Defer(action)

    [<Extension>]
    static member DeferGameThread(action: 'T -> unit, arg: 'T) : unit =
        GameThread.ACTION_QUEUE.Defer(fun () -> action arg)

    [<Extension>]
    static member OnGameThread(action: unit -> unit) : unit =
        GameThread.ACTION_QUEUE.EnsureCurrent(action)

    [<Extension>]
    static member OnGameThread(action: 'T -> unit, arg: 'T) : unit =
        GameThread.ACTION_QUEUE.EnsureCurrent(fun () -> action arg)

    [<Extension>]
    static member DeferWindowThread(action: unit -> unit) : unit = WindowThread.ACTION_QUEUE.Defer(action)

    [<Extension>]
    static member DeferWindowThread(action: 'T -> unit, arg: 'T) : unit =
        WindowThread.ACTION_QUEUE.Defer(fun () -> action arg)

    [<Extension>]
    static member OnWindowThread(action: unit -> unit) : unit =
        WindowThread.ACTION_QUEUE.EnsureCurrent(action)

    [<Extension>]
    static member OnWindowThread(action: 'T -> unit, arg: 'T) : unit =
        WindowThread.ACTION_QUEUE.EnsureCurrent(fun () -> action arg)

type EventExtensions =

    [<Extension>]
    static member AddGameThread(event: IEvent<'T>, callback: 'T -> unit) : unit = event.Add(callback.OnGameThread)

    [<Extension>]
    static member SubscribeGameThread(event: IEvent<'T>, callback: 'T -> unit) : IDisposable =
        event.Subscribe(callback.OnGameThread)

    [<Extension>]
    static member AddWindowThread(event: IEvent<'T>, callback: 'T -> unit) : unit = event.Add(callback.OnWindowThread)

    [<Extension>]
    static member SubscribeWindowThread(event: IEvent<'T>, callback: 'T -> unit) : IDisposable =
        event.Subscribe(callback.OnWindowThread)
