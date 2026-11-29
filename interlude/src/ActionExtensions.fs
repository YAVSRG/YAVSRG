namespace Interlude

open System.Runtime.CompilerServices
open Percyqaz.Flux.Windowing

type ActionExtensions =

    [<Extension>]
    static member DeferToGameThread(action: unit -> unit) : unit = GameThread.ACTION_QUEUE.Defer(action)

    [<Extension>]
    static member RunOnGameThread(action: unit -> unit) : unit =
        GameThread.ACTION_QUEUE.EnsureCurrent(action)

    [<Extension>]
    static member DeferToWindowThread(action: unit -> unit) : unit = WindowThread.ACTION_QUEUE.Defer(action)

    [<Extension>]
    static member RunOnWindowThread(action: unit -> unit) : unit =
        WindowThread.ACTION_QUEUE.EnsureCurrent(action)
