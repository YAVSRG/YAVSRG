namespace Interlude.Features.Online

open System
open System.Net
open System.IO
open Percyqaz.Common
open Percyqaz.Flux.Windowing
open Prelude
open Prelude.Gameplay.Replays
open Prelude.Web
open Interlude

[<RequireQualifiedAccess>]
type NetworkStatus =
    | NotConnected
    | Connecting
    | ConnectionFailed
    | Connected
    | LoggedIn

type IGameThread =
    abstract member Defer: action: (unit -> unit) -> unit
    abstract member IsCurrent: unit -> bool

type Network(game_thread: IGameThread) =

    let mutable api_initialised: bool = false
    let mutable kicked_no_reconnect: bool = false
    let mutable status: NetworkStatus = NetworkStatus.NotConnected
    let mutable lobby_invites: LobbyInvite list = []
    let mutable lobby: Lobby option = None

    let credentials = Credentials.Load()

    let target_ip =
        try
            Dns.GetHostAddresses(credentials.Host).[0]
        with err ->
            Logging.Error "Failed to perform DNS lookup for %s: %O" credentials.Host err
            IPAddress.Parse("0.0.0.0")

    let waiting_registration_ev = Event<string>()
    let login_failed_ev = Event<string>()
    let registration_failed_ev = Event<string>()
    let successful_login_ev = Event<string>()
    let receive_lobby_list_ev = Event<LobbyInfo array>()
    let receive_invite_ev = Event<string * Guid>()
    let join_lobby_ev = Event<Lobby>()
    let leave_lobby_ev = Event<unit>()
    let disconnected_ev = Event<string>()

    let on_connected () : unit = status <- NetworkStatus.Connected

    let on_disconnected () : unit =
        status <-
            if status = NetworkStatus.Connecting then NetworkStatus.ConnectionFailed else NetworkStatus.NotConnected

        if lobby.IsSome then
            lobby <- None
            leave_lobby_ev.Trigger()

    let on_packet_received (client: Client, packet: Downstream) : unit =
        match packet with
        | Downstream.DISCONNECT reason ->
            Logging.Info "Disconnected from server: %s" reason
            kicked_no_reconnect <- true
            game_thread.Defer(fun () -> disconnected_ev.Trigger(reason))
        | Downstream.HANDSHAKE_SUCCESS ->
            if credentials.Token <> "" then
                client.Send(Upstream.LOGIN(credentials.Token))
        | Downstream.DISCORD_AUTH_URL url ->
            if not(url.StartsWith("https://discord.com/api/oauth2")) then
                Logging.Error "Got a strange auth link! %s" url
            else
                open_url url
        | Downstream.COMPLETE_REGISTRATION_WITH_DISCORD discord_tag ->
            Logging.Debug "Linking an account with: %s" discord_tag
            game_thread.Defer(fun () -> waiting_registration_ev.Trigger(discord_tag))
        | Downstream.REGISTRATION_FAILED reason ->
            Logging.Info "Registration failed: %s" reason
            game_thread.Defer(fun () -> registration_failed_ev.Trigger(reason))
        | Downstream.AUTH_TOKEN token ->
            credentials.Token <- token
            client.Send(Upstream.LOGIN(credentials.Token))
        | Downstream.LOGIN_SUCCESS name ->
            Logging.Info "Logged in as %s" name

            game_thread.Defer(fun () ->
                credentials.Username <- name
                status <- NetworkStatus.LoggedIn
                API.Client.authenticate credentials.Token
                successful_login_ev.Trigger(name)
            )
        | Downstream.LOGIN_FAILED reason ->
            Logging.Info "Login failed: %s" reason
            credentials.Token <- ""
            game_thread.Defer(fun () -> login_failed_ev.Trigger(reason))

        | Downstream.LOBBY_LIST lobbies -> game_thread.Defer(fun () -> receive_lobby_list_ev.Trigger(lobbies))
        | Downstream.YOU_JOINED_LOBBY(players: (string * int32) array) ->
            game_thread.Defer(fun () ->
                lobby <- Some(Lobby(client, credentials.Username, players))
                join_lobby_ev.Trigger(lobby.Value)
            )
        | Downstream.INVITED_TO_LOBBY(by_user, lobby_id) ->
            game_thread.Defer(fun () ->
                lobby_invites <- { InvitedBy = by_user; LobbyId = lobby_id } :: lobby_invites
                receive_invite_ev.Trigger(by_user, lobby_id)
            )

        | Downstream.YOU_LEFT_LOBBY ->
            game_thread.Defer(fun () ->
                lobby <- None
                leave_lobby_ev.Trigger()
            )
        | Downstream.YOU_ARE_HOST b -> game_thread.Defer(fun () -> lobby.Value.YouAreHost <- b)
        | Downstream.PLAYER_JOINED_LOBBY(username, color) ->
            game_thread.Defer(fun () ->
                match lobby with
                | None -> Logging.Debug "Unexpected lobby packet: %A" packet
                | Some lobby -> lobby.PlayerJoined(username, color)
            )
        | Downstream.PLAYER_LEFT_LOBBY username ->
            game_thread.Defer(fun () ->
                match lobby with
                | None -> Logging.Debug "Unexpected lobby packet: %A" packet
                | Some lobby -> lobby.PlayerLeft(username)
            )
        | Downstream.SELECT_CHART lc ->
            game_thread.Defer(fun () ->
                match lobby with
                | None -> Logging.Debug "Unexpected lobby packet: %A" packet
                | Some lobby -> lobby.ChartSelected(lc)
            )
        | Downstream.LOBBY_SETTINGS settings ->
            game_thread.Defer(fun () ->
                match lobby with
                | None -> Logging.Debug "Unexpected lobby packet: %A" packet
                | Some lobby -> lobby.UpdateSettings(settings)
            )
        | Downstream.LOBBY_EVENT(kind, data) ->
            game_thread.Defer(fun () ->
                match lobby with
                | None -> Logging.Debug "Unexpected lobby packet: %A" packet
                | Some lobby -> lobby.LobbyEvent(kind, data)
            )
        | Downstream.SYSTEM_MESSAGE msg ->
            Logging.Info "[NETWORK] %s" msg

            game_thread.Defer(fun () ->
                match lobby with
                | None -> Logging.Debug "Unexpected lobby packet: %A" packet
                | Some lobby -> lobby.SystemMessage(msg)
            )
        | Downstream.CHAT(sender, msg) ->
            game_thread.Defer(fun () ->
                match lobby with
                | None -> Logging.Debug "Unexpected lobby packet: %A" packet
                | Some lobby -> lobby.ChatMessage(sender, msg)
            )
        | Downstream.PLAYER_STATUS(username, status) ->
            game_thread.Defer(fun () ->
                match lobby with
                | None -> Logging.Debug "Unexpected lobby packet: %A" packet
                | Some lobby -> lobby.PlayerStatus(username, status)
            )
        | Downstream.COUNTDOWN(reason, seconds) ->
            game_thread.Defer(fun () ->
                match lobby with
                | None -> Logging.Debug "Unexpected lobby packet: %A" packet
                | Some lobby -> lobby.StartCountdown(reason, seconds)
            )
        | Downstream.GAME_COUNTDOWN b ->
            game_thread.Defer(fun () ->
                match lobby with
                | None -> Logging.Debug "Unexpected lobby packet: %A" packet
                | Some lobby -> lobby.Countdown <- b
            )
        | Downstream.GAME_START ->
            game_thread.Defer(fun () ->
                match lobby with
                | None -> Logging.Debug "Unexpected lobby packet: %A" packet
                | Some lobby -> lobby.GameStart()
            )
        | Downstream.GAME_END ->
            game_thread.Defer(fun () ->
                match lobby with
                | None -> Logging.Debug "Unexpected lobby packet: %A" packet
                | Some lobby -> lobby.GameEnd()
            )
        | Downstream.PLAY_DATA(username, timestamp, data) ->
            game_thread.Defer(fun () ->
                match lobby with
                | None -> Logging.Debug "Unexpected lobby packet: %A" packet
                | Some lobby ->
                    match lobby.GetReplayInfo(username) with
                    | None -> Logging.Debug "Unexpected replay data for %s" username
                    | Some replay_info ->
                        use ms = new MemoryStream(data)
                        use br = new BinaryReader(ms)

                        (replay_info.ReplaySource :?> NetworkReplaySource)
                            .ImportLiveBlock(Time.of_number timestamp, br)
            )

    let client =
        { new Client(target_ip, 32767) with
            override this.OnConnected() : unit = on_connected.OnGameThread()
            override this.OnDisconnected() : unit = on_disconnected.OnGameThread()
            override this.OnPacketReceived(packet: Downstream) : unit = on_packet_received(this, packet)
        }

    member this.JoinLobby(id: Guid) : unit = client.Send(Upstream.JOIN_LOBBY(id))

    member this.CreateLobby(requested_name: string) : unit =
        client.Send(Upstream.CREATE_LOBBY(requested_name))

    member this.GetLobbyList() : unit = client.Send(Upstream.GET_LOBBIES)

    member this.LoginWithToken() : unit =
        assert game_thread.IsCurrent()
        client.Send(Upstream.LOGIN(credentials.Token))

    member this.BeginLogin() : unit =
        assert game_thread.IsCurrent()
        client.Send(Upstream.LOGIN_WITH_DISCORD)

    member this.CompleteRegistration(requested_username: string) : unit =
        assert game_thread.IsCurrent()
        client.Send(Upstream.COMPLETE_REGISTRATION_WITH_DISCORD(requested_username))

    member this.Logout() : unit =
        assert game_thread.IsCurrent()

        if lobby.IsSome then
            leave_lobby_ev.Trigger()

        lobby <- None

        if status = NetworkStatus.LoggedIn then
            client.Send(Upstream.LOGOUT)
            status <- NetworkStatus.Connected
            credentials.Token <- ""

    member this.Connect() : unit =
        if not api_initialised then
            API.Client.init("https://" + credentials.Api)
            api_initialised <- true

        if status = NetworkStatus.NotConnected || status = NetworkStatus.ConnectionFailed then
            status <- NetworkStatus.Connecting
            client.Connect()

    member this.Disconnect() : unit =
        if lobby.IsSome then
            game_thread.Defer(leave_lobby_ev.Trigger)

        lobby <- None
        client.Disconnect()

    member this.Init() : unit =
        if target_ip.ToString() <> "0.0.0.0" then
            this.Connect()

    member this.Deinit() : unit =
        if status <> NetworkStatus.NotConnected then
            client.Disconnect()

        credentials.Save()

    member this.Status: NetworkStatus = status
    member this.IsLoggedIn: bool = status = NetworkStatus.LoggedIn
    member this.Credentials: Credentials = credentials
    /// Returns last known username if you aren't logged in
    member this.Username: string = credentials.Username
    member this.Lobby: Lobby option = lobby
    member this.LobbyInvites: LobbyInvite list = lobby_invites

    member this.ShouldAttemptReconnect: bool =
        status = NetworkStatus.NotConnected && not kicked_no_reconnect

    member this.OnWaitingRegistration = waiting_registration_ev.Publish
    member this.OnRegistrationFailed = registration_failed_ev.Publish
    member this.OnLoginFailed = login_failed_ev.Publish
    member this.OnLoginSucceeded = successful_login_ev.Publish
    member this.OnGetLobbyList = receive_lobby_list_ev.Publish
    member this.OnReceiveLobbyInvite = receive_invite_ev.Publish
    member this.OnJoinLobby = join_lobby_ev.Publish
    member this.OnLeaveLobby = leave_lobby_ev.Publish
    member this.OnDisconnected = disconnected_ev.Publish

[<AutoOpen>]
module Network__DonkeyBridge =

    let Network =
        let game_thread =
            { new IGameThread with
                override this.Defer(action: unit -> unit) : unit = GameThread.defer(action)
                override this.IsCurrent() : bool = GameThread.is_game_thread()
            }

        Network(game_thread)
