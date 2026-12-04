namespace Interlude.Features.LevelSelect

open Percyqaz.Common
open Percyqaz.Flux.UI
open Prelude
open Prelude.Data
open Interlude
open Interlude.UI
open Interlude.Features.Gameplay
open Interlude.Features.LevelSelect

type Leaderboard(display: Setting<InfoPanelMode>) =
    inherit Container(NodeType.None)

    let mutable load_if_visible = true

    let scores_list =
        FlowContainer.Vertical<OnlineScoreCard>(75.0f, Spacing = Style.PADDING * 3.0f)

    do Game.OnlineScores.OnScoreLoaded.Add(fun score_info -> score_info |> OnlineScoreCard |> scores_list.Add)

    override this.Init(parent: Widget) : unit =
        Game.SelectedChart.OnChartChangeStarted.Add(fun _ -> scores_list.Iter(_.FadeOut()))

        Game.SelectedChart.OnChartChangeFinished.Add(fun _ ->
            scores_list.Clear()
            load_if_visible <- true
        )

        Gameplay.leaderboard_rank_changed.Add(fun _ -> scores_list.Clear())

        this.Add(
            AngledButton(
                %"levelselect.info.leaderboard",
                (fun () -> display.Set(InfoPanelMode.Patterns)),
                Palette.MAIN_100
            )
                .Hotkey("scoreboard_storage")
                .LeanLeft(false)
                .Position(Position.SliceT(AngledButton.HEIGHT).GridX(1, 3, AngledButton.LEAN_AMOUNT))
                .Help(Help.Info("levelselect.info.mode", "scoreboard_storage")),
            AngledButton(
                Icons.CHEVRONS_UP + " " + %"levelselect.info.scoreboard.sort.accuracy",
                ignore,
                Palette.DARK_100
            )
                .Hotkey("scoreboard_sort")
                .Disabled()
                .Position(Position.SliceT(AngledButton.HEIGHT).GridX(2, 3, AngledButton.LEAN_AMOUNT))
                .Help(Help.Info("levelselect.info.scoreboard.sort", "scoreboard_sort")),
            AngledButton(Icons.FILTER + " " + %"levelselect.info.scoreboard.filter.none", ignore, Palette.MAIN_100)
                .Hotkey("scoreboard_filter")
                .Disabled()
                .LeanRight(false)
                .Position(Position.SliceT(AngledButton.HEIGHT).GridX(3, 3, AngledButton.LEAN_AMOUNT))
                .Help(Help.Info("levelselect.info.scoreboard.filter", "scoreboard_filter")),
            ScrollContainer(scores_list).Margin(Style.PADDING).Position(Position.ShrinkT(50.0f)),
            HotkeyListener(
                "scoreboard",
                fun () -> if scores_list.Focused then Selection.clear() else scores_list.Focus(false)
            ),
            EmptyState(
                Icons.FLAG,
                %"levelselect.info.leaderboard.empty",
                Subtitle = %"levelselect.info.leaderboard.empty.subtitle"
            )
                .Conditional(fun () -> Game.OnlineScores.State = OnlineScoresState.Loaded && scores_list.Count = 0),
            EmptyState(
                Icons.CLOUD_OFF,
                %"levelselect.info.leaderboard.unavailable",
                Subtitle = %"levelselect.info.leaderboard.unavailable.subtitle"
            )
                .Conditional(fun () -> Game.OnlineScores.State = OnlineScoresState.NoLeaderboard),
            EmptyState(Icons.GLOBE, %"misc.offline")
                .Conditional(fun () -> Game.OnlineScores.State = OnlineScoresState.Offline)
        )

        base.Init(parent)

    override this.Update(elapsed_ms: float, moved: bool) : unit =
        if load_if_visible then
            Game.SelectedChart.IfLoaded(Game.OnlineScores.Load)
            load_if_visible <- false

        base.Update(elapsed_ms, moved)
        Game.OnlineScores.Update()
