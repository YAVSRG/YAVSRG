namespace Interlude.Features.Pacemaker

open Prelude
open Prelude.Mods
open Prelude.Gameplay.Replays
open Prelude.Gameplay.Rulesets
open Prelude.Gameplay.Scoring
open Prelude.State
open Prelude.State.Localisation
open Prelude.State.UserDatabase
open Interlude
open Interlude.Options
open Interlude.UI

[<RequireQualifiedAccess>]
type PacemakerCreationContext =
    | None
    | FromScore of ScoreInfo
    | FromUserSetting

[<RequireQualifiedAccess>]
type PacemakerState =
    | None
    | Accuracy of float * float
    | Replay of float * float * ScoreProcessor
    | Judgement of judgement: int * target_max_count: int
    | ComboBreaks of target_max_count: int

    member this.Description(can_fail_midway: bool, scoring: ScoreProcessor) : string =
        let acc_threshold_warning (threshold: float) =
            if can_fail_midway then
                " (" + [ sprintf "%.3g%%" (threshold * 100.0) ] %> "pacemaker.fail_threshold_tip" + ")"
            else
                ""

        match this with
        | PacemakerState.None -> ""

        | PacemakerState.Accuracy(accuracy, threshold) ->
            sprintf "%s %s: %s" Icons.FLAG (%"pacemaker.accuracy") (scoring.Ruleset.FormatAccuracy(accuracy))
            + acc_threshold_warning(threshold)

        | PacemakerState.Replay(accuracy, threshold, _) ->
            sprintf "%s %s: %s" Icons.FLAG (%"pacemaker.vs_score") (scoring.Ruleset.FormatAccuracy(accuracy))
            + acc_threshold_warning(threshold)

        | PacemakerState.Judgement(judgement, target_max_count) ->
            let judgement_name = scoring.Ruleset.JudgementName(judgement)

            if target_max_count = 0 then
                sprintf "%s %s" Icons.FLAG ([ judgement_name ] %> "pacemaker.zero_judgements")
            else
                sprintf "%s %s" Icons.FLAG ([ target_max_count.ToString(); judgement_name ] %> "pacemaker.n_judgements")

        | PacemakerState.ComboBreaks target_max_count ->
            if target_max_count = 0 then
                sprintf "%s %s" Icons.FLAG (%"pacemaker.full_combo")
            else
                sprintf "%s %s" Icons.FLAG ([ target_max_count.ToString() ] %> "pacemaker.n_combo_breaks")

    member this.IsFailedMidway(chart_time: Time, scoring: ScoreProcessor) : bool =
        let acc_threshold_grace_period () =
            scoring.MaxPossiblePoints >= 50.0 || chart_time > 10000.0f<ms>

        match this with
        | PacemakerState.None -> false

        | PacemakerState.Accuracy(target, threshold) ->
            acc_threshold_grace_period() && target - scoring.Accuracy > threshold

        | PacemakerState.Replay(_, threshold, replay) ->
            acc_threshold_grace_period() && replay.Accuracy - scoring.Accuracy > threshold

        | PacemakerState.Judgement(judgement, target_max_count) ->
            let inline has_worse_judgement () : bool =
                let rec loop (index: int) =
                    if index >= scoring.JudgementCounts.Length then false
                    elif scoring.JudgementCounts.[index] > 0 then true
                    else loop(index + 1)

                loop(judgement + 1)

            let actual_count = scoring.JudgementCounts.[judgement]
            (actual_count > target_max_count) || has_worse_judgement()

        | PacemakerState.ComboBreaks target_max_count -> scoring.ComboBreaks > target_max_count

    member this.IsFailedAtEnd(scoring: ScoreProcessor) : bool =
        match this with
        | PacemakerState.None -> false
        | PacemakerState.Accuracy(x, _) -> scoring.Accuracy < x

        | PacemakerState.Replay(_, _, vs_score) ->
            vs_score.ProcessEntireReplay()
            scoring.Accuracy < vs_score.Accuracy

        | PacemakerState.Judgement(judgement, target_max_count) ->
            let inline has_worse_judgement () : bool =
                let rec loop (index: int) =
                    if index >= scoring.JudgementCounts.Length then false
                    elif scoring.JudgementCounts.[index] > 0 then true
                    else loop(index + 1)

                loop(judgement + 1)

            let actual_count = scoring.JudgementCounts.[judgement]
            (actual_count > target_max_count) || has_worse_judgement()

        | PacemakerState.ComboBreaks target_max_count -> scoring.ComboBreaks > target_max_count

    static member Create(info: LoadedChartInfo, ctx: PacemakerCreationContext) : PacemakerState =

        let ruleset_info = Game.Rulesets.GetCurrent(info.ChartMeta)
        let ruleset = ruleset_info.Ruleset
        let ruleset_hash = ruleset_info.Hash

        let inline create_from_score (pacemaker_settings: PacemakerSettings, score_info: ScoreInfo) =
            let replay_scoring =
                ScoreProcessor.Create(ruleset_info, score_info.Replay, score_info.WithMods, score_info.Rate)

            PacemakerState.Replay(score_info.Accuracy, pacemaker_settings.FailThreshold, replay_scoring)

        let inline create_from_accuracy (pacemaker_settings: PacemakerSettings) : PacemakerState =
            let personal_best_accuracy =
                Bests.ruleset_best_above ruleset_hash _.Accuracy info.Rate info.SaveData.PersonalBests

            let inline should_use_personal_best (best_accuracy: float) : bool =
                pacemaker_settings.PersonalBest = PacemakerPersonalBestMode.Always
                || (pacemaker_settings.PersonalBest = PacemakerPersonalBestMode.IfBetter
                    && best_accuracy > pacemaker_settings.Accuracy)

            let inline use_score (final_accuracy: float, score: Score) =
                let with_mods = ModState.apply score.Mods info.Chart
                let replay = Replay.FromByteArray(score.Replay)
                let scoring = ScoreProcessor.Create(ruleset_info, replay, with_mods, score.Rate)
                PacemakerState.Replay(final_accuracy, pacemaker_settings.FailThreshold, scoring)

            let inline use_accuracy (accuracy: float) =
                PacemakerState.Accuracy(accuracy, pacemaker_settings.FailThreshold)

            match personal_best_accuracy with
            | Some(best_accuracy, _, timestamp) when should_use_personal_best(best_accuracy) ->
                match info.SaveData.ScoreByTimestamp(timestamp) with
                | Some score -> use_score(best_accuracy, score)
                | _ -> use_accuracy(best_accuracy)

            | _ -> use_accuracy(pacemaker_settings.Accuracy)

        let inline create_from_lamp (pacemaker_settings: PacemakerSettings) : PacemakerState =
            let personal_best_lamp =
                Bests.ruleset_best_above ruleset_hash _.Lamp Game.SelectedChart.Rate info.SaveData.PersonalBests

            let inline should_use_personal_best (best_lamp: int) : bool =
                pacemaker_settings.PersonalBest = PacemakerPersonalBestMode.Always
                || (pacemaker_settings.PersonalBest = PacemakerPersonalBestMode.IfBetter
                    && best_lamp > pacemaker_settings.Lamp)

            let target_lamp =
                match personal_best_lamp with
                | Some(best_lamp, _, _) when should_use_personal_best(best_lamp) -> best_lamp
                | _ -> pacemaker_settings.Lamp
                |> max 0
                |> min(ruleset.Lamps.Length - 1)

            match ruleset.Lamps.[target_lamp].Requirement with
            | LampRequirement.ComboBreaksAtMost n -> PacemakerState.ComboBreaks(n)
            | LampRequirement.JudgementAtMost(j, n) -> PacemakerState.Judgement(j, n)

        match ctx with
        | PacemakerCreationContext.None -> PacemakerState.None
        | PacemakerCreationContext.FromScore score_info ->
            let pacemaker_settings = options.GetPacemakerOptions()
            create_from_score(pacemaker_settings, score_info)

        | PacemakerCreationContext.FromUserSetting ->
            let pacemaker_settings = options.GetPacemakerOptions()

            match pacemaker_settings.Mode with
            | PacemakerMode.Accuracy -> create_from_accuracy(pacemaker_settings)
            | PacemakerMode.Lamp -> create_from_lamp(pacemaker_settings)
