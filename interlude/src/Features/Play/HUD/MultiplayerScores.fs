namespace Interlude.Features.Play.HUD

open System.Collections.Generic
open Percyqaz.Flux.Graphics
open Percyqaz.Flux.UI
open Prelude
open Prelude.Gameplay.Replays
open Prelude.State.UserDatabase
open Prelude.Web
open Prelude.Web.Network
open Interlude.Features.Online
open Interlude.Features.Play

// todo: config on your username color vs other peoples
type MultiplayerScores(ctx: HudContext) =
    inherit StaticWidget(NodeType.None)

    let replays =
        match ctx.Inner with
        | HudContextInner.Multiplayer replays -> replays
        | HudContextInner.Spectate replays -> replays
        | _ ->
            let replays = Dictionary<string, LobbyPlayerReplayInfo<ScoreInfo>>()

            let refresh () =
                replays.Clear()

                replays.Add(
                    "Player 1",
                    {
                        ReplaySource = Unchecked.defaultof<NetworkReplaySource>
                        ScoreProcessor = ctx.State.Scoring
                        IsFailed = fun _ -> false
                        Username = Some "Player 1"
                    }
                )

                replays.Add(
                    "Player 2",
                    {
                        ReplaySource = Unchecked.defaultof<NetworkReplaySource>
                        ScoreProcessor = ctx.State.Scoring
                        IsFailed = fun _ -> false
                        Username = None
                    }
                )

            refresh()
            ctx.State.OnScoringChanged(refresh) |> ignore
            replays

    override this.Draw() : unit =
        let x = this.Bounds.CenterX
        let mutable y = this.Bounds.Top

        replays
        |> Seq.map (|KeyValue|)
        |> Seq.sortByDescending(fun (_: string, replay_info: LobbyPlayerReplayInfo<ScoreInfo>) ->
            replay_info.ScoreProcessor.Accuracy
        )
        |> Seq.iter(fun (username: string, replay_info: LobbyPlayerReplayInfo<ScoreInfo>) ->
            let color = if username = Network.Username then Color.SkyBlue else Color.White

            Text.draw(Style.font, username, 20.0f, x, y, color)

            Text.draw_aligned(
                Style.font,
                replay_info.ScoreProcessor.FormattedAccuracy,
                20.0f,
                x - 10.0f,
                y,
                color,
                1.0f
            )

            y <- y + 25.0f
        )

    override this.Update(elapsed_ms: float, moved: bool) : unit =
        base.Update(elapsed_ms, moved)

        for replay_info in replays.Values do
            replay_info.ScoreProcessor.Update(ctx.State.CurrentChartTime() - MULTIPLAYER_REPLAY_DELAY_MS * 2.0f<ms>)
