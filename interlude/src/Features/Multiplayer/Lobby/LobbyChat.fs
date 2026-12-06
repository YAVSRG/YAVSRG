namespace Interlude.Features.Multiplayer

open Interlude
open Interlude.Features.Gameplay
open Percyqaz.Common
open Percyqaz.Flux.Input
open Percyqaz.Flux.Graphics
open Percyqaz.Flux.Windowing
open Percyqaz.Flux.UI
open Prelude
open Prelude.Calculator
open Prelude.Gameplay.Replays
open Prelude.Gameplay.Scoring
open Prelude.State
open Prelude.Web
open Prelude.Web.Network
open Prelude.State.Localisation
open Prelude.State.UserDatabase
open Interlude.UI
open Interlude.Features.Score
open Interlude.Features.Online

type LobbyChat(lobby: Lobby<ScoreInfo>) =
    inherit Container(NodeType.None)

    let MESSAGE_HEIGHT = 40.0f

    let current_message = Setting.simple ""

    let chat_msg (sender: string, message: string) : Container =
        let w = Text.measure(Style.font, sender) * 0.6f * MESSAGE_HEIGHT

        let sender_color =
            if sender = Network.Username then
                Colors.text_subheading // todo: know your own username color
            else
                lobby.Players.[sender].Color, Colors.shadow_2

        Container(NodeType.None)
            .With(
                Text(sender).Color(sender_color).Align(Alignment.RIGHT).Position(Position.SliceL(w)),
                Text(": " + message).Color(Colors.text).Align(Alignment.LEFT).Position(Position.ShrinkL(w))
            )

    let messages = FlowContainer.Vertical<Widget>(MESSAGE_HEIGHT, Spacing = 2.0f)

    let message_history =
        ScrollContainer(messages).Position(Position.ShrinkB(60.0f).Shrink(5.0f))

    let chatline =
        TextEntry(current_message, "none", true).Position(Position.SliceB(50.0f).Shrink(5.0f))

    let mutable last_msg: Widget option = None

    let add_msg (w: Widget) =
        messages.Add(w)

        match last_msg with
        | Some m ->
            if m.Bounds.Top - message_history.RemainingScrollAnimation - message_history.Bounds.Bottom < 200.0f then
                GameThread.defer(fun () -> message_history.Scroll(infinityf))
        | None -> ()

        last_msg <- Some w

    let game_end_report (info: LoadedChartInfo) : unit =
        let replays = lobby.Replays

        let get_player_score (lobby_info: LobbyPlayerReplayInfo<ScoreInfo>) : ScoreInfo =
            if not lobby_info.ReplaySource.Finished then
                match lobby_info.ReplaySource with
                // todo: surely the interface should have a Finish member instead
                | :? GameplayReplaySource as lr -> lr.Finish()
                | :? NetworkReplaySource as nr -> nr.Finish()
                | _ -> ()

            lobby_info.ScoreProcessor.ProcessEntireReplay()

            let replay = lobby_info.ReplaySource.GetFullReplay()

            {
                ChartMeta = info.ChartMeta
                Chart = info.Chart
                WithMods = info.WithMods

                PlayedBy =
                    match lobby_info.Username with
                    | Some username -> ScorePlayedBy.Username(username)
                    | None -> ScorePlayedBy.You
                TimePlayed = Timestamp.now()
                Rate = info.Rate

                Replay = replay
                Scoring = lobby_info.ScoreProcessor
                Lamp =
                    Lamp.calculate
                        lobby_info.ScoreProcessor.Ruleset.Lamps
                        lobby_info.ScoreProcessor.JudgementCounts
                        lobby_info.ScoreProcessor.ComboBreaks
                Grade = Grade.calculate lobby_info.ScoreProcessor.Ruleset.Grades lobby_info.ScoreProcessor.Accuracy

                Rating = info.Difficulty
                Performance = Performance.calculate info.Difficulty lobby_info.ScoreProcessor

                ImportedFromOsu = false
                IsFailed = lobby_info.IsFailed()
            }

        if replays.Keys.Count > 0 then
            add_msg(
                Text(sprintf "== %s ==" ([ lobby.Chart.Value.Title ] %> "lobby.results_title"))
                    .Color(Colors.text)
                    .Align(Alignment.CENTER)
            )

            let scores =
                replays.Keys
                |> Seq.map(fun username ->
                    let replay_info = replays.[username]
                    replay_info.ScoreProcessor.ProcessEntireReplay()
                    username, get_player_score(replay_info)
                )
                |> Seq.sortByDescending(fun (_, s) -> s.Scoring.Accuracy)

            let mutable place = 0

            for username, score_info in scores do
                place <- place + 1

                let color =
                    match place with
                    | 1 -> Color.Gold
                    | 2 -> Color.Silver
                    | 3 -> Color.DarkOrange
                    | _ -> Color.White

                let cmp =
                    let lamp = score_info.Lamp
                    let grade = score_info.Grade

                    let container =
                        { new Container(NodeType.Leaf) with
                            override this.Draw() : unit =
                                if this.Focused then
                                    Render.rect this.Bounds Colors.grey_2.O1

                                base.Draw()
                        }

                    container.With(
                        MouseListener()
                            .OnLeftClick(fun () ->
                                Screen.change_new
                                    (fun () -> ScoreScreen(ScoreScreenInfo.FromExistingScore(score_info)) :> Screen)
                                    ScreenType.Score
                                    Transitions.EnterGameplayNoFadeAudio
                                |> ignore
                            )
                            .FocusOnHover(container),
                        Text(sprintf "%i. %s" place username)
                            .Color(fun () ->
                                if container.Focused then Colors.text_yellow_2 else (color, Colors.shadow_1)
                            )
                            .Align(Alignment.LEFT),
                        Text(score_info.Scoring.FormattedAccuracy)
                            .Color(score_info.Ruleset.GradeColor(grade), Colors.shadow_1)
                            .Align(Alignment.CENTER),
                        Text(score_info.Ruleset.LampName(lamp))
                            .Color(score_info.Ruleset.LampColor(lamp), Colors.shadow_1)
                            .Align(0.75f),
                        Text(sprintf "%ix" score_info.Scoring.BestCombo)
                            .Color(score_info.Ruleset.LampColor(lamp), Colors.shadow_1)
                            .Align(Alignment.RIGHT)
                    )

                add_msg cmp

            add_msg(Text(%"lobby.results_hint").Color(Colors.text_greyout).Align(Alignment.CENTER))

    let countdown (reason, seconds) =
        let now = System.DateTime.UtcNow

        let seconds_left () =
            let elapsed =
                (System.DateTime.UtcNow - now).TotalSeconds |> System.Math.Floor |> int

            max 0 (seconds - elapsed)

        Container(NodeType.None)
            .With(
                Text(fun () -> sprintf "%s %s: %i" Icons.CLOCK reason (seconds_left()))
                    .Color(fun () -> if seconds_left() > 0 then Colors.text_green_2 else Colors.text_greyout)
                    .Align(Alignment.CENTER)
            )
        |> add_msg

    override this.Init(parent: Widget) : unit =
        this.Add(
            chatline,
            Text([ (%%"select").ToString().ToUpperInvariant() ] %> "lobby.chat_hint")
                .Color(Colors.text_subheading)
                .Align(Alignment.LEFT)
                .Position(Position.SliceB(50.0f).Shrink(5.0f))
                .Conditional(fun () -> current_message.Value = ""),
            message_history
        )

        lobby.OnChatMessage.Add(chat_msg >> add_msg)
        lobby.OnSystemMessage.Add(fun msg -> add_msg(Text(msg).Align(Alignment.CENTER)))

        lobby.OnLobbyEvent.Add(fun (kind, data) ->
            let text, color =
                match (kind, data) with
                | LobbyEvent.Join, who ->
                    sprintf "%s %s %s" Icons.LOG_IN who %"lobby.action.joined", Colors.green_accent
                | LobbyEvent.Leave, who -> sprintf "%s %s %s" Icons.LOG_OUT who %"lobby.action.left", Colors.red_accent
                | LobbyEvent.Host, who ->
                    sprintf "%s %s %s" Icons.STAR who %"lobby.action.became_host", Colors.yellow_accent
                | LobbyEvent.Ready, who -> sprintf "%s %s %s" Icons.CHECK who %"lobby.action.ready", Colors.green
                | LobbyEvent.Ready_Spectate, who ->
                    sprintf "%s %s %s" Icons.EYE who %"lobby.action.ready", Colors.green
                | LobbyEvent.NotReady, who -> sprintf "%s %s %s" Icons.X who %"lobby.action.not_ready", Colors.pink
                | LobbyEvent.Invite, who ->
                    sprintf "%s %s %s" Icons.MAIL who %"lobby.action.invited", Colors.cyan_accent
                | LobbyEvent.Generic, msg -> sprintf "%s %s" Icons.INFO msg, Colors.grey_1
                | _, msg -> msg, Colors.white

            add_msg(Text(text).Color(fun () -> color, Colors.shadow_1).Align(Alignment.CENTER))
        )

        lobby.OnGameEnd.Add(fun () -> Game.SelectedChart.IfLoaded(game_end_report))
        lobby.OnCountdown.Add(countdown)

        base.Init(parent)

    override this.Draw() : unit =
        Render.rect (this.Bounds.ShrinkB(60.0f)) Colors.shadow_2.O3
        Render.rect (this.Bounds.SliceB(50.0f)) Colors.shadow_2.O3
        base.Draw()

    override this.Update(elapsed_ms: float, moved: bool) : unit =
        if (%%"select").Pressed() then
            if chatline.Selected && current_message.Value <> "" then
                lobby.SendMessage(current_message.Value)
                current_message.Set("")
            else
                chatline.Select(false)

        base.Update(elapsed_ms, moved)
