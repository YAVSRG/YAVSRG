namespace Prelude.Data

open Prelude
open Prelude.Gameplay.Rulesets
open Prelude.Data.UserDatabase
open Prelude.Data

type AutomaticLeaderboardSync =

    static member Init
        (
            selected_chart: SelectedChart,
            local_scores: LocalScores,
            online_scores: OnlineScores,
            leaderboard_network: LeaderboardNetwork
        ) : unit =
        let mutable online_scores_loaded = false
        let mutable local_scores_loaded = false
        let mutable synced = false

        let should_sync () =
            not synced && online_scores_loaded && local_scores_loaded

        let sync () =
            let best_eligible_score =
                match selected_chart.Info with
                | Some info ->
                    match info.SaveData.PersonalBests |> Bests.ruleset_best_above SC_J4.Hash _.Accuracy 1.0f<rate> with
                    | Some(_, _, timestamp) ->
                        match local_scores.Scores |> Seq.tryFind(fun s -> s.TimePlayed = timestamp) with
                        | Some local_score when not local_score.ImportedFromOsu -> Some(local_score, timestamp)
                        | _ -> None
                    | None -> None
                | None -> None

            match best_eligible_score with
            | None -> ()
            | Some(local_score, timestamp) ->
                let leaderboard_has_room =
                    online_scores.Scores |> Seq.exists(fun s -> s.TimePlayed = timestamp) |> not
                    && online_scores.Scores.Count < 20

                if leaderboard_has_room then
                    leaderboard_network.TrySubmitScore(local_score)

            synced <- true

        selected_chart.OnChartChangeStarted.Add(fun _ ->
            online_scores_loaded <- false
            local_scores_loaded <- false
            synced <- false
        )

        online_scores.OnLeaderboardFinishedLoading.Add(fun () ->
            online_scores_loaded <- online_scores.State = OnlineScoresState.Loaded

            if should_sync() then
                sync()
        )

        local_scores.OnScoresFinishedLoading.Add(fun () ->
            local_scores_loaded <- true

            if should_sync() then
                sync()
        )
