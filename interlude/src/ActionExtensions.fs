namespace Interlude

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
