namespace Prelude.State

open Percyqaz.Common
open Prelude.Charts
open Prelude.State
open Prelude.State.Options
open Prelude.Mods
open Prelude.Gameplay.Rulesets
open Prelude.State.UserDatabase
open Prelude.State.Library

type private LocalScoresLoadRequest =
    {
        RulesetInfo: RulesetInfo
        ChartMeta: ChartMeta
        CurrentChart: Chart
        ChartSaveData: ChartSaveData
    }

    override this.ToString() : string = "<local scores calculation>"

type LocalScores(selected_chart: SelectedChart, rulesets: RulesetLibrary, user_db: UserDatabase) =

    // Can be accessed from the UI thread at any time
    // Contains scores for the current loaded chart that have been calculated for current ruleset
    let local_scores: ResizeArray<ScoreInfo> = ResizeArray()

    let score_loaded_ev = Event<ScoreInfo>()
    let scores_loaded_ev = Event<unit>()
    let pbs_updated_ev = Event<unit>()

    let load_score (score_info: ScoreInfo) : unit =
        // score_info was loaded on a background thread, the user could have changed the ruleset since then
        // if so, set it to that ruleset on the main thread
        let current_ruleset = rulesets.GetCurrent(score_info.ChartMeta)

        if score_info.RulesetInfo <> current_ruleset then
            score_info.RulesetInfo <- current_ruleset

        local_scores.Add(score_info)
        score_loaded_ev.Trigger(score_info)

    let finish_loading () : unit =
        let mutable new_bests = None

        let ruleset_info = rulesets.GetCurrent(selected_chart.ChartMeta)

        for score_info in local_scores do
            assert (score_info.RulesetInfo = ruleset_info)

            if score_info.ModStatus = ModStatus.Ranked then
                new_bests <-
                    Some(
                        match new_bests with
                        | None -> Bests.create score_info
                        | Some b -> fst(Bests.update score_info b)
                    )

        match new_bests, selected_chart.Info with
        | Some new_bests, Some info ->
            let old_bests = info.SaveData.PersonalBests
            let new_bests = Map.add ruleset_info.Hash new_bests old_bests

            if new_bests <> old_bests then
                info.SaveData.PersonalBests <- new_bests
                pbs_updated_ev.Trigger()
        | _ -> ()

        scores_loaded_ev.Trigger()

    let score_loader =
        { new Async.CancelQueueSeq<LocalScoresLoadRequest, unit -> unit>() with
            member this.Process(req: LocalScoresLoadRequest) : seq<unit -> unit> =
                seq {
                    for score in req.ChartSaveData.Scores do
                        let score_info =
                            ScoreInfo.FromScore(req.ChartMeta, req.CurrentChart, req.RulesetInfo, score)

                        yield fun () -> load_score score_info

                    yield finish_loading
                }

            member this.Handle(action: unit -> unit) : unit = action()
        }

    do
        selected_chart.OnChartChangeStarted.Add(fun _ ->
            local_scores.Clear()
            score_loader.Cancel()
        )

        selected_chart.OnChartChangeFinished.Add(fun info ->
            score_loader.Request(
                {
                    RulesetInfo = rulesets.GetCurrent(info.ChartMeta)
                    ChartMeta = info.ChartMeta
                    CurrentChart = info.Chart
                    ChartSaveData = info.SaveData
                }
            )
        )

        selected_chart.WhenLoaded(fun info ->
            score_loader.Request(
                {
                    RulesetInfo = rulesets.GetCurrent(info.ChartMeta)
                    ChartMeta = info.ChartMeta
                    CurrentChart = info.Chart
                    ChartSaveData = info.SaveData
                }
            )
        )

        rulesets.OnChanged.Add(fun () ->
            for score_info in local_scores do
                score_info.RulesetInfo <- rulesets.GetCurrent(selected_chart.ChartMeta)
        )

        // todo: this assumes scores set are always for the current chart - remove this assumption?
        user_db.OnScoreSaved.Add(load_score)

        user_db.OnScoreDeleted.Add(fun (_, timestamp) ->
            local_scores.RemoveAll(fun score_info -> score_info.TimePlayed = timestamp) |> ignore
        )

    member this.OnScoreLoaded = score_loaded_ev.Publish
    member this.OnScoresFinishedLoading = scores_loaded_ev.Publish
    member this.OnPersonalBestsUpdated = pbs_updated_ev.Publish

    member this.Scores: ResizeArray<ScoreInfo> = local_scores
    member internal this.Update() : unit = score_loader.Join()
