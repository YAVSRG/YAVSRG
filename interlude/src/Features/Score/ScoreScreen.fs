namespace Interlude.Features.Score

open Interlude.Features.Gameplay
open Percyqaz.Flux.Audio
open Percyqaz.Flux.UI
open Percyqaz.Flux.Graphics
open Prelude.Gameplay.Scoring
open Prelude.State
open Prelude.State.Localisation
open Prelude.State.UserDatabase
open Interlude
open Interlude.UI
open Interlude.Features.Online

#nowarn "3370"

type ScoreScreen(score_screen_info: ScoreScreenInfo) =
    inherit Screen()

    let score_info = score_screen_info.ScoreInfo
    let personal_bests = ref score_screen_info.Improvements

    let grade =
        ref(Grade.calculate_with_target score_info.Ruleset.Grades score_info.Accuracy)

    let lamp =
        ref(
            Lamp.calculate_with_target
                score_info.Ruleset.Lamps
                score_info.Scoring.JudgementCounts
                score_info.Scoring.ComboBreaks
        )

    let stats =
        ref(ScoreScreenStats.calculate score_info.Scoring ScoreGraphSettings.column_filter)

    let previous_personal_bests =
        match Game.SelectedChart.Info with
        | Some info when
            info.ChartMeta = score_info.ChartMeta
            && info.SaveData.PersonalBests.ContainsKey(score_info.RulesetInfo.Hash)
            ->
            Some info.SaveData.PersonalBests.[score_info.RulesetInfo.Hash]
        | _ -> None
        |> ref

    let graph = new ScoreGraph(score_info, stats)

    let refresh () =
        personal_bests := ImprovementFlags.None

        grade := Grade.calculate_with_target score_info.Ruleset.Grades score_info.Accuracy

        lamp
        := Lamp.calculate_with_target
            score_info.Ruleset.Lamps
            score_info.Scoring.JudgementCounts
            score_info.Scoring.ComboBreaks

        stats := ScoreScreenStats.calculate score_info.Scoring ScoreGraphSettings.column_filter
        previous_personal_bests := None
        graph.Refresh()

    let on_ruleset_changed = Game.Rulesets.OnChanged.Subscribe(fun _ -> refresh())

    let bottom_info =
        BottomBanner(score_info, score_screen_info.PlayedJustNow, graph, refresh)
            .Position(Position.SlicePercentB(0.35f))

    override this.Init(parent: Widget) : unit =
        this.Add(
            Results(grade, lamp, personal_bests, previous_personal_bests, stats, score_info)
                .Position({ Position.DEFAULT with Left = 0.35f %+ 0.0f; Top = 0.0f %+ 175.0f; Bottom = 0.65f %+ 0.0f }),
            TopBanner(score_info).Position(Position.SliceT(180.0f)),
            Sidebar(stats, score_info)
                .Position(
                    {
                        Left = 0.0f %+ 20.0f
                        Top = 0.0f %+ 215.0f
                        Right = 0.35f %- 0.0f
                        Bottom = 1.0f %- 70.0f
                    }
                ),
            bottom_info,
            Confetti()
        )

        ScoreScreenHelpers.animation_queue.Add(Animation.Delay(1000.0))

        //match score_screen_info.XP with
        //| Some x ->
        //    SessionScoreBar(x)
        //        .Position(Position.SlicePercentR(0.65f).ShrinkT(395.0f).SliceT(40.0f).ShrinkX(40.0f))
        //    |> this.Add
        //| None -> ()

        base.Init(parent)

    override this.Update(elapsed_ms: float, moved: bool) : unit =
        ScoreScreenHelpers.animation_queue.Update(elapsed_ms)
        base.Update(elapsed_ms, moved)

    override this.OnEnter(_: ScreenType) : unit =
        Toolbar.hide()
        Song.OnFinish(SongFinishAction.Wait)
        DiscordRPC.in_menus(%"discord_status.score_screen")

    override this.OnExit(_: ScreenType) : unit =
        score_info.RulesetInfo <- Game.Rulesets.GetCurrent(Game.SelectedChart.ChartMeta)
        (graph :> System.IDisposable).Dispose()
        on_ruleset_changed.Dispose()
        Toolbar.show()

    override this.OnBack() : ScreenType option =
        if Game.Network.Lobby.IsSome then Some ScreenType.Lobby else Some ScreenType.LevelSelect

    override this.Draw() : unit =

        Render.rect (this.Bounds.ShrinkT(175.0f).SliceT(160.0f).ShrinkT(5.0f)) Colors.shadow_2.O2
        Render.rect (this.Bounds.ShrinkT(175.0f).ShrinkT(160.0f).SliceT(5.0f)) Colors.white

        Render.rect (bottom_info.Bounds.ShrinkT(5.0f)) (Palette.color(127, 0.5f, 0.0f))
        Render.rect (bottom_info.Bounds.SliceT(5.0f)) Colors.white.O2

        base.Draw()
