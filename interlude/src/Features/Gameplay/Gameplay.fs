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
open Prelude.State
open Prelude.State.UserDatabase
open Prelude.State.Stats
open Interlude
open Interlude.Options
open Interlude.Features.Online
open Interlude.Web.Shared.Requests

// todo: ideally push everything here down into Prelude

type ScoreScreenInfo =
    {
        ScoreInfo: ScoreInfo
        Improvements: ImprovementFlags
        XP: SessionXPGain option
    }

    member this.PlayedJustNow = this.XP.IsSome

    static member FromExistingScore(score_info: ScoreInfo) : ScoreScreenInfo =
        { ScoreInfo = score_info; Improvements = ImprovementFlags.None; XP = None }

module Gameplay =

    let private leaderboard_rank_changed_ev = Event<ScoreInfo>()
    let leaderboard_rank_changed = leaderboard_rank_changed_ev.Publish

    // todo: move to OnlineScores as soon as Network logic is also pushed down to Prelude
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
            Rate = info.Rate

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
        // Usually = score_info.IsFailed
        // Except if you click 'Save Score' when failed out on pacemaker, then this is false but IsFailed is true
        (treat_as_quit_out: bool)
        (score_info: ScoreInfo)
        (save_data: ChartSaveData)
        : ScoreScreenInfo =
        let mod_status = score_info.ModStatus

        let standardised_score =
            if score_info.RulesetInfo.Hash <> SC_J4.Hash then score_info.WithRuleset(SC_J4) else score_info

        let xp_gain (improvements: ImprovementFlags) =
            if treat_as_quit_out then
                Game.Stats.HandleQuit()
            else
                Game.Stats.HandleScore(standardised_score, improvements)

        if mod_status = ModStatus.Ranked then

            if Network.status = Network.Status.LoggedIn && not standardised_score.IsFailed then
                upload_score standardised_score

            let new_bests, improvement_flags =
                match Map.tryFind score_info.RulesetInfo.Hash save_data.PersonalBests with
                | Some existing_bests -> Bests.update score_info existing_bests
                | None -> Bests.create score_info, ImprovementFlags.New

            if
                (options.QuitOutBehaviour.Value = QuitOutBehaviour.SaveAndShow || not treat_as_quit_out)
                && (not options.OnlySaveNewRecords.Value || improvement_flags <> ImprovementFlags.None)
            then
                Game.UserData.SaveUserScore(score_info)
                save_data.PersonalBests <- Map.add score_info.RulesetInfo.Hash new_bests save_data.PersonalBests

                if score_info.RulesetInfo.Hash <> SC_J4.Hash then
                    let new_standard_bests =
                        match Map.tryFind SC_J4.Hash save_data.PersonalBests with
                        | Some existing_bests -> Bests.update standardised_score existing_bests |> fst
                        | None -> Bests.create standardised_score

                    save_data.PersonalBests <- Map.add SC_J4.Hash new_standard_bests save_data.PersonalBests

                Game.UserData.SaveChanges()

            { ScoreInfo = score_info; Improvements = improvement_flags; XP = Some(xp_gain(improvement_flags)) }

        else
            if
                mod_status < ModStatus.Unstored
                && (options.QuitOutBehaviour.Value = QuitOutBehaviour.SaveAndShow || not treat_as_quit_out)
            then
                Game.UserData.SaveUserScore(score_info)

            { ScoreInfo = score_info; Improvements = ImprovementFlags.None; XP = Some(xp_gain(ImprovementFlags.None)) }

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
