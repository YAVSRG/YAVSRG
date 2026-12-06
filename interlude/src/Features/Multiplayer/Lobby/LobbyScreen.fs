namespace Interlude.Features.Multiplayer

open Percyqaz.Common
open Percyqaz.Flux.UI
open Percyqaz.Flux.Audio
open Percyqaz.Flux.Input
open Prelude.Gameplay.Replays
open Prelude.Gameplay.Scoring
open Prelude.Calculator
open Prelude.Web
open Prelude.Web.Network
open Prelude.State
open Prelude.State.Localisation
open Prelude.State.UserDatabase
open Interlude
open Interlude.UI
open Interlude.Options
open Interlude.Features.Play
open Interlude.Features.Play.Spectate
open Interlude.Features.Online
open Interlude.Features.LevelSelect
open Interlude.Features.Rulesets

type LobbySettingsPage(lobby: Lobby<ScoreInfo>) =
    inherit Page()

    let settings = lobby.Settings

    let name = Setting.simple settings.Name
    let host_rotation = Setting.simple settings.HostRotation
    let auto_countdown = Setting.simple settings.AutomaticRoundCountdown

    member this.SaveChanges() : unit =
        lobby.ChangeSettings(
            { Name = name.Value; HostRotation = host_rotation.Value; AutomaticRoundCountdown = auto_countdown.Value }
        )

    override this.Content() : Widget =
        this.OnClose(this.SaveChanges)

        page_container()
            .With(
                PageTextEntry(%"lobby.name", name).Pos(0),
                PageSetting(%"lobby.host_rotation", Checkbox host_rotation)
                    .Help(Help.Info("lobby.host_rotation"))
                    .Pos(3),
                PageSetting(%"lobby.auto_countdown", Checkbox auto_countdown)
                    .Help(Help.Info("lobby.auto_countdown"))
                    .Pos(5)
            )

    override this.Title = %"lobby"

type LobbyUI(lobby: Lobby<ScoreInfo>) =
    inherit Container(NodeType.None)

    override this.Init(parent: Widget) : unit =
        this.Add(
            Button(Icons.SETTINGS, fun () -> LobbySettingsPage(lobby).Show())
                .Position(Position.SliceT(90.0f).Shrink(10.0f).SliceR(70.0f))
                .Conditional(fun () -> lobby.YouAreHost),
            Text(fun () -> lobby.Settings.Name)
                .Align(Alignment.CENTER)
                .Position(Position.SliceT(90.0f).ShrinkPercentL(0.4f).Shrink(10.0f)),
            LobbyPlayerList(lobby).Position(Position.SlicePercentL(0.4f).Shrink(50.0f, 100.0f)),
            AngledButton(
                sprintf "%s %s" Icons.EYE (%"levelselect.preview"),
                (fun () -> Game.SelectedChart.IfLoaded(fun info -> ChartPreview(info, true).Show())),
                Palette.MAIN_100
            )
                .LeanLeft(false)
                .Hotkey("preview")
                .Position(
                    Position.SliceB(AngledButton.HEIGHT).SlicePercentL(0.4f).GridX(1, 3, AngledButton.LEAN_AMOUNT)
                )
                .Help(Help.Info("levelselect.preview")),
            AngledButton(sprintf "%s %s" Icons.ZAP (%"levelselect.mods"), ignore, Palette.DARK_100)
                .Hotkey("mods")
                .Disabled()
                .Position(
                    Position.SliceB(AngledButton.HEIGHT).SlicePercentL(0.4f).GridX(2, 3, AngledButton.LEAN_AMOUNT)
                )
                .Help(Help.Info("levelselect.mods")),
            RulesetSwitcher(options.Ruleset)
                .Position(
                    Position.SliceB(AngledButton.HEIGHT).SlicePercentL(0.4f).GridX(3, 3, AngledButton.LEAN_AMOUNT)
                )
                .Help(Help.Info("levelselect.rulesets", "ruleset_switch")),
            LobbySelectedChart(lobby)
                .Position(Position.SlicePercentT(0.5f).SlicePercentR(0.5f).ShrinkX(20.0f).ShrinkT(100.0f)),
            LobbyChat(lobby).Position(Position.ShrinkPercentL(0.4f).SlicePercentB(0.5f).ShrinkX(20.0f).ShrinkB(20.0f))
        )

        base.Init(parent)

        lobby.OnGameStart.Add(fun () ->
            if Screen.current_type = ScreenType.Lobby && lobby.ReadyStatus = ReadyFlag.Play then
                Game.SelectedChart.IfLoaded(fun info ->
                    if
                        Screen.change_new
                            (fun () -> MultiplayerScreen.Create(info, lobby))
                            ScreenType.Play
                            Transitions.EnterGameplayFadeAudio
                        |> not
                    then
                        Logging.Warn("Missed the start of the lobby song because you were changing screen")
                )
        )

        lobby.OnPlayerStatusChanged.Add(fun (username, status) ->
            if status = LobbyPlayerStatus.Playing then
                Game.SelectedChart.IfLoaded(fun info ->

                    let replay_source: NetworkReplaySource = NetworkReplaySource()

                    let scoring =
                        ScoreProcessor.Create(
                            Game.Rulesets.GetCurrent(info.ChartMeta),
                            replay_source,
                            info.WithMods,
                            info.Rate
                        )

                    let replay_info =
                        {
                            ReplaySource = replay_source
                            ScoreProcessor = scoring
                            GetScoreInfo =
                                fun () ->
                                    if not (replay_source :> ReplaySource).Finished then
                                        replay_source.Finish()

                                    scoring.ProcessEntireReplay()

                                    let replay = (replay_source :> ReplaySource).GetFullReplay()

                                    {
                                        ChartMeta = info.ChartMeta
                                        Chart = info.Chart
                                        WithMods = info.WithMods

                                        PlayedBy = ScorePlayedBy.Username(username)
                                        TimePlayed = Timestamp.now()
                                        Rate = info.Rate

                                        Replay = replay
                                        Scoring = scoring
                                        Lamp =
                                            Lamp.calculate
                                                scoring.Ruleset.Lamps
                                                scoring.JudgementCounts
                                                scoring.ComboBreaks
                                        Grade = Grade.calculate scoring.Ruleset.Grades scoring.Accuracy

                                        Rating = info.Difficulty
                                        Performance = Performance.calculate info.Difficulty scoring

                                        ImportedFromOsu = false
                                        IsFailed =
                                            match lobby.Players.TryGetValue(username) with
                                            | true, player -> player.Status = LobbyPlayerStatus.AbandonedPlay
                                            | false, _ -> true
                                    }
                        }

                    lobby.AddReplayInfo(username, replay_info)

                    if Screen.current_type = ScreenType.Lobby && lobby.ReadyStatus = ReadyFlag.Spectate then
                        if
                            Screen.change_new
                                (fun () -> SpectateScreen.Create(info, username, replay_info, lobby))
                                ScreenType.Replay
                                Transitions.Default
                            |> not
                        then
                            Logging.Warn("Missed the start of spectating because you were changing screen")
                )
        )

// Screen

type LobbyScreen() =
    inherit Screen()

    let current_lobby_ui = SwapContainer()
    let current_lobby = None

    do
        Network.OnJoinLobby.Add(fun lobby ->
            let lobby_ui = LobbyUI(lobby)
            current_lobby_ui.Current <- lobby_ui
        )

    override this.OnEnter(_: ScreenType) : unit =
        match Network.Lobby with
        | Some lobby -> LobbySelectedChart.on_screen_enter lobby
        | None -> ()

        Song.OnFinish(SongFinishAction.LoopFromPreview)
        DiscordRPC.in_menus(%"discord_status.multiplayer_lobby")

    override this.OnExit(_: ScreenType) : unit =
        Selection.clear()
        Input.remove_listener()

    override this.OnBack() : ScreenType option =
        match Network.Lobby with
        | Some lobby ->
            ConfirmPage(%"lobby.confirm_leave", lobby.Leave).Show()
            None
        | None -> Some ScreenType.LevelSelect

    override this.Init(parent: Widget) : unit =
        this.Add(current_lobby_ui)

        base.Init(parent)

    override this.Update(elapsed_ms: float, moved: bool) : unit =
        match Network.Lobby with
        | None ->
            if not(Transitions.in_progress()) then
                Screen.back Transitions.Default |> ignore
        | Some _ -> base.Update(elapsed_ms, moved)
