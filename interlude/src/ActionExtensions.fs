namespace Interlude

open System
open System.Runtime.CompilerServices
open Percyqaz.Flux.Windowing

type ActionExtensions =

    [<Extension>]
    static member DeferGameThread(action: unit -> unit) : unit = GameThread.ACTION_QUEUE.Defer(action)

    [<Extension>]
    static member OnGameThread(action: unit -> unit) : unit =
        GameThread.ACTION_QUEUE.EnsureCurrent(action)

    [<Extension>]
    static member DeferWindowThread(action: unit -> unit) : unit = WindowThread.ACTION_QUEUE.Defer(action)

    [<Extension>]
    static member OnWindowThread(action: unit -> unit) : unit =
        WindowThread.ACTION_QUEUE.EnsureCurrent(action)

type EventExtensions =

    [<Extension>]
    static member AddGameThread(event: IEvent<'T>, callback: 'T -> unit) : unit =
        event.Add(fun x -> (fun () -> callback(x)).OnGameThread())

    [<Extension>]
    static member SubscribeGameThread(event: IEvent<'T>, callback: 'T -> unit) : IDisposable =
        event.Subscribe(fun x -> (fun () -> callback(x)).OnGameThread())

    [<Extension>]
    static member AddWindowThread(event: IEvent<'T>, callback: 'T -> unit) : unit =
        event.Add(fun x -> (fun () -> callback(x)).OnWindowThread())

    [<Extension>]
    static member SubscribeWindowThread(event: IEvent<'T>, callback: 'T -> unit) : IDisposable =
        event.Subscribe(fun x -> (fun () -> callback(x)).OnWindowThread())
