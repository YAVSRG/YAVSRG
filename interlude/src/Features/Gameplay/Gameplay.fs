namespace Interlude.Features.Gameplay

open Percyqaz.Common
open Percyqaz.Flux.Input
open Percyqaz.Flux.Windowing
open Prelude
open Prelude.Mods
open Prelude.Gameplay.Replays
open Prelude.Gameplay.Scoring
open Prelude.Gameplay.Rulesets
open Prelude.Calculator
open Prelude.Data
open Prelude.Data.UserDatabase
open Prelude.Data.Stats
open Interlude
open Interlude.Options
open Interlude.Features.Online
open Interlude.Features.Gameplay
open Interlude.Web.Shared.Requests

// todo: push score saved/deleted events down into UserDatabase
// todo: ideally push everything here down into Prelude

module Gameplay =

    let private score_saved_ev = Event<ScoreInfo>()
    let score_saved = score_saved_ev.Publish

    let private score_deleted_ev = Event<int64>()
    let score_deleted = score_deleted_ev.Publish

    let private leaderboard_rank_changed_ev = Event<ScoreInfo>()
    let leaderboard_rank_changed = leaderboard_rank_changed_ev.Publish

    let upload_score (score_info: ScoreInfo) : unit =
        Charts.Scores.Save.post(
            {
                ChartId = score_info.ChartMeta.Hash
                Replay = score_info.Replay.ToBase64String()
                Rate = score_info.Rate
                Mods = score_info.Mods
                Timestamp = score_info.TimePlayed
            },
            (function
            | None ->
                Logging.Error
                    "Error submitting score (%s on %s)"
                    score_info.Scoring.FormattedAccuracy
                    score_info.ChartMeta.Title
            | Some None -> ()
            | Some(Some leaderboard_result) ->

            match leaderboard_result.LeaderboardPosition with
            | Some new_position ->
                Logging.Info
                    "New leaderboard rank! (%s on %s) is #%i"
                    score_info.Scoring.FormattedAccuracy
                    score_info.ChartMeta.Title
                    new_position

                GameThread.defer(fun () -> leaderboard_rank_changed_ev.Trigger(score_info))
            | None -> ())
        )

    let score_info_from_gameplay
        (info: LoadedChartInfo)
        (scoring: ScoreProcessor)
        (replay: Replay)
        (failed: bool)
        : ScoreInfo =
        {
            ChartMeta = info.ChartMeta
            Chart = info.Chart
            WithMods = info.WithMods

            PlayedBy = ScorePlayedBy.You
            TimePlayed = Timestamp.now()
            Rate = SelectedChart.Rate

            Replay = replay
            Scoring = scoring
            Lamp = Lamp.calculate scoring.Ruleset.Lamps scoring.JudgementCounts scoring.ComboBreaks
            Grade = Grade.calculate scoring.Ruleset.Grades scoring.Accuracy

            Rating = info.Difficulty
            Performance = Performance.calculate info.Difficulty scoring

            ImportedFromOsu = false
            IsFailed = failed
        }

    let set_score
        (quit_out: bool)
        (score_info: ScoreInfo)
        (save_data: ChartSaveData)
        : ImprovementFlags * SessionXPGain option =
        let mod_status = score_info.ModStatus

        if mod_status < ModStatus.Unstored then
            if mod_status = ModStatus.Ranked then

                let standardised_score =
                    if score_info.RulesetInfo.Hash <> SC_J4.Hash then score_info.WithRuleset(SC_J4) else score_info

                if Network.status = Network.Status.LoggedIn && not standardised_score.IsFailed then
                    upload_score standardised_score

                let new_bests, improvement_flags =
                    match Map.tryFind score_info.RulesetInfo.Hash save_data.PersonalBests with
                    | Some existing_bests -> Bests.update score_info existing_bests
                    | None -> Bests.create score_info, ImprovementFlags.New

                let xp_gain =
                    if quit_out then
                        Content.Stats.HandleQuit()
                    else
                        Content.Stats.HandleScore(standardised_score, improvement_flags)

                if
                    (options.QuitOutBehaviour.Value = QuitOutBehaviour.SaveAndShow || not quit_out)
                    && (not options.OnlySaveNewRecords.Value || improvement_flags <> ImprovementFlags.None)
                then
                    Content.UserData.SaveScore(score_info)
                    score_saved_ev.Trigger(score_info)
                    save_data.PersonalBests <- Map.add score_info.RulesetInfo.Hash new_bests save_data.PersonalBests

                    if score_info.RulesetInfo.Hash <> SC_J4.Hash then
                        let new_standard_bests =
                            match Map.tryFind SC_J4.Hash save_data.PersonalBests with
                            | Some existing_bests -> Bests.update standardised_score existing_bests |> fst
                            | None -> Bests.create standardised_score

                        save_data.PersonalBests <- Map.add SC_J4.Hash new_standard_bests save_data.PersonalBests

                    Content.UserData.SaveChanges()

                improvement_flags, Some xp_gain

            elif (options.QuitOutBehaviour.Value = QuitOutBehaviour.SaveAndShow || not quit_out) then
                Content.UserData.SaveScore(score_info)
                score_saved_ev.Trigger(score_info)
                ImprovementFlags.None, None

            else
                ImprovementFlags.None, None
        else
            ImprovementFlags.None, None

    let delete_score (score_info: ScoreInfo) : bool =
        if Content.UserData.DeleteScore(score_info) then
            score_deleted_ev.Trigger(score_info.TimePlayed)
            true
        else
            Logging.Debug("Couldn't find score matching timestamp to delete")
            false

    let mutable watch_replay: ScoreInfo -> unit = ignore
    let mutable continue_endless_mode: unit -> bool = fun () -> false
    let mutable retry: unit -> unit = ignore

    let change_rate_hotkeys (change_rate_by: Rate -> unit) =
        if (%%"uprate_small").Pressed() then
            change_rate_by(0.01f<rate>)
        elif (%%"uprate_half").Pressed() then
            change_rate_by(0.05f<rate>)
        elif (%%"uprate_big").Pressed() then
            change_rate_by(0.25f<rate>)
        elif (%%"uprate").Pressed() then
            change_rate_by(0.1f<rate>)
        elif (%%"downrate_small").Pressed() then
            change_rate_by(-0.01f<rate>)
        elif (%%"downrate_half").Pressed() then
            change_rate_by(-0.05f<rate>)
        elif (%%"downrate_big").Pressed() then
            change_rate_by(-0.25f<rate>)
        elif (%%"downrate").Pressed() then
            change_rate_by(-0.1f<rate>)
