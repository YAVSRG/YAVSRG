namespace Interlude.Features.LevelSelect

open Percyqaz.Common
open Prelude.Charts
open Prelude.Mods
open Prelude.Gameplay.Rulesets
open Prelude.Data.UserDatabase
open Prelude.Data.Library
open Interlude

module LocalScores =

    type Request =
        {
            RulesetInfo: RulesetInfo
            ChartMeta: ChartMeta
            CurrentChart: Chart
            ChartSaveData: ChartSaveData
        }

        override this.ToString() : string = "<local scores calculation>"

    // Can be accessed from the UI thread at any time
    // Contains scores for the current loaded chart that have been calculated for current ruleset
    let local_scores: ResizeArray<ScoreInfo> = ResizeArray()

    let private score_loaded_ev = Event<ScoreInfo>()
    let score_loaded = score_loaded_ev.Publish

    let private scores_loaded_ev = Event<unit>()
    let scores_loaded = scores_loaded_ev.Publish

    let private load_score (score_info: ScoreInfo) =
        // score_info was loaded on a background thread, the user could have changed the ruleset since then
        // if so, set it to that ruleset on the main thread
        let current_ruleset = Game.Rulesets.GetCurrent(score_info.ChartMeta)

        if score_info.RulesetInfo <> current_ruleset then
            score_info.RulesetInfo <- current_ruleset

        local_scores.Add(score_info)
        score_loaded_ev.Trigger(score_info)

    let private finish_loading () =
        let mutable new_bests = None

        let ruleset_info = Game.Rulesets.GetCurrent(Game.SelectedChart.ChartMeta)

        for score_info in local_scores do
            assert (score_info.RulesetInfo = ruleset_info)

            if score_info.ModStatus = ModStatus.Ranked then
                new_bests <-
                    Some(
                        match new_bests with
                        | None -> Bests.create score_info
                        | Some b -> fst(Bests.update score_info b)
                    )

        match new_bests, Game.SelectedChart.Info with
        | Some new_bests, Some info ->
            let old_bests = info.SaveData.PersonalBests
            let new_bests = Map.add ruleset_info.Hash new_bests old_bests

            if new_bests <> old_bests then
                info.SaveData.PersonalBests <- new_bests
                LevelSelect.refresh_details()
        | _ -> ()

        scores_loaded_ev.Trigger()

    let score_loader =
        { new Async.CancelQueueSeq<Request, unit -> unit>() with
            member this.Process(req: Request) : seq<unit -> unit> =
                seq {
                    for score in req.ChartSaveData.Scores do
                        let score_info =
                            ScoreInfo.CreateFromScore(req.ChartMeta, req.CurrentChart, req.RulesetInfo, score)

                        yield fun () -> load_score score_info

                    yield finish_loading
                }

            member this.Handle(action: unit -> unit) : unit = action()
        }

    do
        Game.SelectedChart.OnChartChangeStarted.Add(fun _ ->
            local_scores.Clear()
            score_loader.Cancel()
        )

        Game.SelectedChart.OnChartChangeFinished.Add(fun info ->
            score_loader.Request(
                {
                    RulesetInfo = Game.Rulesets.GetCurrent(info.ChartMeta)
                    ChartMeta = info.ChartMeta
                    CurrentChart = info.Chart
                    ChartSaveData = info.SaveData
                }
            )
        )

        Game.SelectedChart.WhenLoaded(fun info ->
            score_loader.Request(
                {
                    RulesetInfo = Game.Rulesets.GetCurrent(info.ChartMeta)
                    ChartMeta = info.ChartMeta
                    CurrentChart = info.Chart
                    ChartSaveData = info.SaveData
                }
            )
        )

        Game.Rulesets.OnChanged.Add(fun () ->
            for score_info in local_scores do
                score_info.RulesetInfo <- Game.Rulesets.GetCurrent(Game.SelectedChart.ChartMeta)
        )

        Game.UserData.OnScoreSaved.Add(fun score_info ->
            // todo: this assumes scores set are always for the current chart - remove this assumption?
            load_score(score_info)
        )

        Game.UserData.OnScoreDeleted.Add(fun (_, timestamp) ->
            local_scores.RemoveAll(fun score_info -> score_info.TimePlayed = timestamp) |> ignore
        )
