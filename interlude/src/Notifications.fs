namespace Interlude.UI

open Percyqaz.Flux.Windowing

[<RequireQualifiedAccess>]
type NotificationType =
    private
    | Task
    | System
    | Error
    | Result of button: (string * (unit -> unit)) option

type Notification = { Title: string; Description: string; Type: NotificationType }

type Notifications =

    static let notification_ev = Event<Notification>()

    static member val OnNotificationAdded = notification_ev.Publish

    static member internal Send(notification: Notification) : unit =
        GameThread.on_game_thread(fun () -> notification_ev.Trigger(notification))

    static member internal Send(title: string, description: string, ntype: NotificationType) : unit =
        Notifications.Send({ Title = title; Description = description; Type = ntype })

    static member Task(title: string, description: string) : unit =
        Notifications.Send(title, description, NotificationType.Task)

    static member Task(title: string) : unit = Notifications.Task(title, "")

    static member Result(title: string, description: string) : unit =
        Notifications.Send(title, description, NotificationType.Result(None))

    static member Result(title: string) : unit = Notifications.Result(title, "")

    static member Result(title: string, description: string, button_label: string, button_action: unit -> unit) : unit =
        Notifications.Send(title, description, NotificationType.Result(Some(button_label, button_action)))

    static member System(title: string, description: string) : unit =
        Notifications.Send(title, description, NotificationType.System)

    static member System(title: string) : unit = Notifications.System(title, "")

    static member Error(title: string, description: string) : unit =
        Notifications.Send(title, description, NotificationType.Error)

    static member Error(title: string) : unit = Notifications.Error(title, "")
