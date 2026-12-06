namespace Prelude.Web.Network

open System
open System.Collections.Generic
open Percyqaz.Common
open Prelude
open Prelude.Mods
open Prelude.Gameplay.Replays
open Prelude.Gameplay.Scoring
open Prelude.Web

type LobbyInvite = { InvitedBy: string; LobbyId: Guid }

type LobbyPlayer =
    {
        Color: Color
        mutable Status: LobbyPlayerStatus
    }

    static member Create(color: int) : LobbyPlayer =
        { Color = Color.FromArgb(color); Status = LobbyPlayerStatus.NotReady }

type LobbyPlayerReplayInfo<'ScoreInfo> =
    {
        ReplaySource: ReplaySource
        ScoreProcessor: ScoreProcessor
        Username: string option
        IsFailed: unit -> bool
    }

type Lobby<'ScoreInfo>(client: Client, your_username: string, players: (string * int32) array) =

    let players =
        let d = Dictionary<string, LobbyPlayer>()

        for username, color in players do
            d.Add(username, LobbyPlayer.Create(color))

        d

    let replays = Dictionary<string, LobbyPlayerReplayInfo<'ScoreInfo>>()

    let chat_message_ev = Event<string * string>()
    let system_message_ev = Event<string>()
    let lobby_settings_updated_ev = Event<LobbySettings>()
    let lobby_event_ev = Event<LobbyEvent * string>()
    let lobby_players_updated_ev = Event<unit>()
    let player_status_ev = Event<string * LobbyPlayerStatus>()
    let change_chart_ev = Event<LobbyChart>()
    let countdown_ev = Event<string * int>()
    let game_start_ev = Event<unit>()
    let game_end_ev = Event<unit>()

    (* Events *)

    member this.OnChatMessage = chat_message_ev.Publish
    member this.OnSystemMessage = system_message_ev.Publish
    member this.OnSettingsUpdated = lobby_settings_updated_ev.Publish
    member this.OnLobbyEvent = lobby_event_ev.Publish
    member this.OnPlayersUpdated = lobby_players_updated_ev.Publish
    member this.OnPlayerStatusChanged = player_status_ev.Publish
    member this.OnChartChanged = change_chart_ev.Publish
    member this.OnCountdown = countdown_ev.Publish
    member this.OnGameStart = game_start_ev.Publish
    member this.OnGameEnd = game_end_ev.Publish

    (* To be called by network code (via UI thread) *)

    member this.PlayerJoined(username: string, color: int32) : unit =
        this.Players.[username] <- LobbyPlayer.Create(color)
        lobby_players_updated_ev.Trigger()

    member this.PlayerLeft(username: string) : unit =
        this.Players.Remove(username) |> ignore
        lobby_players_updated_ev.Trigger()

    member this.ChartSelected(lc: LobbyChart) : unit =
        this.Chart <- Some lc

        for player in this.Players.Values do
            player.Status <- LobbyPlayerStatus.NotReady

        this.ReadyStatus <- ReadyFlag.NotReady
        change_chart_ev.Trigger(lc)
        lobby_players_updated_ev.Trigger()

    member this.UpdateSettings(settings: LobbySettings) : unit =
        this.Settings <- settings
        lobby_settings_updated_ev.Trigger(settings)

    member this.LobbyEvent(kind: LobbyEvent, player: string) : unit =
        if player = your_username || this.Players.ContainsKey(player) then
            lobby_event_ev.Trigger(kind, player)
        else
            Logging.Warn "Received event from untracked player %s" player

    member this.SystemMessage(msg: string) : unit = system_message_ev.Trigger(msg)

    member this.ChatMessage(sender: string, msg: string) : unit =
        if sender = your_username || this.Players.ContainsKey(sender) then
            chat_message_ev.Trigger(sender, msg)
        else
            Logging.Warn "Received chat message from untracked player %s" sender

    member this.PlayerStatus(username: string, status: LobbyPlayerStatus) : unit =
        match this.Players.TryGetValue(username) with
        | true, player ->
            player.Status <- status
            lobby_players_updated_ev.Trigger()
            player_status_ev.Trigger(username, status)
        | false, _ -> Logging.Warn "Received status for untracked player %s" username

    member this.StartCountdown(reason: string, seconds: int) : unit = countdown_ev.Trigger(reason, seconds)

    member this.GameStart() : unit =
        replays.Clear()
        this.Countdown <- false
        this.GameInProgress <- true
        game_start_ev.Trigger()

    member this.GameEnd() : unit =
        this.GameInProgress <- false

        for player in this.Players.Values do
            player.Status <- LobbyPlayerStatus.NotReady

        this.ReadyStatus <- ReadyFlag.NotReady
        game_end_ev.Trigger()

    (* To be called by UI thread *)

    member val Settings: LobbySettings = LobbySettings.Default with get, set
    member val Players: Dictionary<string, LobbyPlayer> = players with get
    member val YouAreHost: bool = false with get, set
    member val Spectate: bool = false with get, set
    member val ReadyStatus: ReadyFlag = ReadyFlag.NotReady with get, set
    member val Chart: LobbyChart option = None with get, set
    member val GameInProgress: bool = false with get, set
    member val Countdown: bool = false with get, set

    member this.SendMessage(msg: string) : unit = client.Send(Upstream.CHAT(msg))

    member this.InvitePlayer(username: string) : unit =
        client.Send(Upstream.INVITE_TO_LOBBY(username))

    member this.Leave() : unit = client.Send(Upstream.LEAVE_LOBBY)

    member this.TransferHost(username: string) : unit =
        client.Send(Upstream.TRANSFER_HOST(username))

    member this.ChangeSettings(settings: LobbySettings) : unit =
        client.Send(Upstream.LOBBY_SETTINGS(settings))

    member this.ReportMissingChart() : unit = client.Send(Upstream.MISSING_CHART)

    member this.SetReadyStatus(flag: ReadyFlag) : unit =
        if not this.GameInProgress then
            this.ReadyStatus <- flag
            client.Send(Upstream.READY_STATUS(flag))

    member this.StartRound() : unit = client.Send(Upstream.START_GAME)
    member this.CancelRound() : unit = client.Send(Upstream.CANCEL_GAME)
    member this.StartPlaying() : unit = client.Send(Upstream.BEGIN_PLAYING)
    member this.StartSpectating() : unit = client.Send(Upstream.BEGIN_SPECTATING)

    member this.SendReplayData(timestamp: float32, data: byte array) : unit =
        client.Send(Upstream.PLAY_DATA(timestamp, data))

    member this.FinishPlaying() : unit =
        client.Send(Upstream.FINISH_PLAYING(false))

    member this.AbandonPlaying() : unit =
        client.Send(Upstream.FINISH_PLAYING(true))

    member this.SelectChart
        (chart_id: string, artist: string, title: string, creator: string, rate: Rate, mods: ModState)
        : unit = // todo: overload should exist that just takes LoadingChartInfo from Prelude.State
        if this.YouAreHost then
            client.Send(
                Upstream.SELECT_CHART(
                    {
                        Hash = chart_id
                        Artist = artist
                        Title = title
                        Creator = creator
                        Rate = rate
                        Mods = Map.toArray mods
                    }
                )
            )

    member this.GetReplayInfo(username: string) : LobbyPlayerReplayInfo<'ScoreInfo> option =
        match replays.TryGetValue(username) with
        | true, data -> Some data
        | false, _ -> None

    member this.AddReplayInfo(username: string, info: LobbyPlayerReplayInfo<'ScoreInfo>) : unit =
        if replays.ContainsKey(username) then
            Logging.Warn "%s already has replay info" username

        replays.[username] <- info

    member this.Replays = replays
