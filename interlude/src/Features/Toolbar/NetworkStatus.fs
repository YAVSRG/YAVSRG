namespace Interlude.Features.Toolbar

open Percyqaz.Flux.UI
open Percyqaz.Flux.Graphics
open Percyqaz.Flux.Input
open Prelude.State.Network
open Prelude.State.Localisation
open Interlude
open Interlude.UI
open Interlude.Features.Online
open Interlude.Features.Online.Players
open Interlude.Features.Multiplayer

type NetworkStatus() as this =
    inherit Container(NodeType.None)

    let retry_timer = Animation.Delay(10000.0)

    let dropdown_wrapper =
        DropdownWrapper(fun d ->
            Position.SliceT(d.Height + this.Bounds.Height).ShrinkT(this.Bounds.Height).Shrink(Style.PADDING, 0.0f)
        )

    override this.Init(parent: Widget) : unit =
        this.Add(dropdown_wrapper)
        base.Init(parent)

        Game.Network.OnLoginFailed.Add(fun reason ->
            if Screen.current_type <> ScreenType.SplashScreen then
                Notifications.Error(%"notification.network.loginfailed", reason)
        )

        Game.Network.OnLoginSucceeded.Add(fun name ->
            if Screen.current_type <> ScreenType.SplashScreen then
                Notifications.System([ name ] %> "notification.network.login")
        )

        Game.Network.OnDisconnected.Add(fun reason ->
            if Screen.current_type <> ScreenType.SplashScreen then
                Notifications.Error(%"notification.network.disconnected", reason)
        )

    override this.Draw() : unit =
        let area = this.Bounds.ShrinkX(30.0f).SliceT(InlaidButton.HEIGHT)

        let text, color =
            match Game.Network.Status with
            | NetworkStatus.NotConnected -> Icons.USER_X + "  " + %"network.connection.offline", Colors.grey_2
            | NetworkStatus.Connecting -> Icons.GLOBE + "  " + %"network.connection.connecting" + "..", Colors.grey_1
            | NetworkStatus.ConnectionFailed -> Icons.WIFI_OFF + "  " + %"network.connection.offline", Colors.red_accent
            | NetworkStatus.Connected -> Icons.GLOBE + "  " + %"network.connection.not_logged_in", Colors.green_accent
            | NetworkStatus.LoggedIn -> Icons.GLOBE + "  " + Game.Network.Username, Colors.green_accent

        Render.rect area Colors.shadow_1.O2
        Text.fill_b(Style.font, text, area.Shrink(10.0f, 5.0f), (color, Colors.shadow_1), Alignment.CENTER)

        if Game.Network.Credentials.Host = "localhost" then
            Text.fill_b(Style.font, "LOCALHOST", this.Bounds.SliceB(20.0f), Colors.text, Alignment.CENTER)

        if Screen.current_type <> ScreenType.Lobby && Game.Network.Lobby.IsSome then
            let area = area.Translate(-300.0f, 0.0f)
            Render.rect area Colors.shadow_1.O2

            Text.fill_b(
                Style.font,
                Icons.USERS + "  " + %"network.multiplayer.in_lobby",
                area.Shrink(10.0f, 5.0f),
                Colors.text_subheading,
                Alignment.CENTER
            )

        base.Draw()

    override this.Update(elapsed_ms: float, moved: bool) : unit =
        base.Update(elapsed_ms, moved)

        if Game.Network.ShouldAttemptReconnect then
            retry_timer.Update(elapsed_ms)

            if retry_timer.Complete then
                retry_timer.Reset()
                Game.Network.Connect()

        if Mouse.hover this.Bounds && Mouse.left_clicked() then
            Selection.clear()
            this.ToggleDropdown()

        if not Toolbar.hidden && Game.Network.IsLoggedIn && (%%"player_list").Pressed() then
            PlayerListPage().Show()

    member this.MenuItems: ((unit -> unit) * string) seq =
        match Game.Network.Status with
        | NetworkStatus.NotConnected ->
            [
                (fun () -> Game.Network.Connect()), Icons.GLOBE + " " + %"network.connection.connect"
            ]
        | NetworkStatus.Connecting -> [ ignore, Icons.SLASH + " " + %"network.connection.cancel" ]
        | NetworkStatus.ConnectionFailed ->
            [
                (fun () -> Game.Network.Connect()), Icons.GLOBE + " " + %"network.connection.reconnect"
            ]
        | NetworkStatus.Connected ->
            [
                fun () ->
                    if Game.Network.Credentials.Token <> "" then
                        Game.Network.LoginWithToken()
                    else
                        Menu.ShowPage(LoginPage)
                , Icons.LOG_IN + " " + %"network.login"
            ]
        | NetworkStatus.LoggedIn ->
            [
                fun () ->
                    match Game.Network.Lobby with
                    | Some _ -> Screen.change ScreenType.Lobby Transitions.Default |> ignore
                    | None -> LobbySelectPage().Show()
                , Icons.USERS + " " + %"network.multiplayer"
                (fun () -> PlayerListPage().Show()), Icons.SEARCH + " " + %"network.players"
                Game.Network.Logout, Icons.LOG_OUT + " " + %"network.logout"
            ]

    member this.ToggleDropdown() : unit =
        dropdown_wrapper.Toggle(fun () -> DropdownMenu { Items = this.MenuItems })
