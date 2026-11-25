namespace Interlude.Features.Import.Osu

open Percyqaz.Common
open Percyqaz.Flux.UI
open Prelude
open Prelude.Charts
open Prelude.Data.UserDatabase
open Prelude.Data.Library
open Prelude.Data.Imports
open Prelude.Data.OsuClientInterop
open Interlude.Content
open Interlude.UI
open Interlude.Features.Gameplay
open Interlude.Features.Score

type ImportReplayPage(replay: OsuScoreDatabase_Score, chart: Chart, show_replay: Score -> unit) =
    inherit Page()

    let info =
        CalloutCard(
            Callout.Normal
                .Icon(Icons.ALERT_OCTAGON)
                .Title(%"osu_replay_import.missing_map.title")
                .Body(%"osu_replay_import.missing_map.body_i")
                .Body(%"osu_replay_import.missing_map.body_ii"),
            Colors.red_accent,
            Colors.red.O3
        )

    let detected_rate =
        RateFiltering.detect_rate_mod replay.FilePath.Value |> Option.defaultValue 1.0f<rate>

    let rate = Setting.rate detected_rate

    let import () : unit =
        match OsuReplay.to_score replay chart chart.FirstNote rate.Value with
        | Ok score -> show_replay score
        | Error reason -> Notifications.Error(%"osu_replay_import.failed", reason)

    override this.Content() : Widget =
        page_container()
            .With(
                PageSetting(%"osu_replay_import.rate", Slider(Setting.uom rate)).Pos(0),
                PageButton(%"osu_replay_import.import", import).Pos(3),
                info.Pos(6, 9, PageWidth.Custom((info :> IWidth).Width))
            )
        :> Widget

    override this.Title = %"osu_replay_import.missing_map"

module Replay =

    let show_replay (played_by: string) (chart_meta: ChartMeta) (chart: Chart) (score: Score) : unit =
        let score_info =
            { ScoreInfo.CreateFromScore(chart_meta, chart, Content.Rulesets.GetCurrent(chart_meta), score) with
                PlayedBy = ScorePlayedBy.Username(played_by)
            }

        SelectedChart.Change(chart_meta, LibraryContext.None, true)

        SelectedChart.when_loaded
            true
            (fun _ ->
                if
                    Screen.change_new
                        (fun () -> ScoreScreen(score_info, (ImprovementFlags.None, None), false))
                        ScreenType.Score
                        Transitions.EnterGameplayNoFadeAudio
                then
                    Menu.Exit()
            )

    let figure_out_replay (replay: OsuReplay) : unit =

        // Strategy 1: Scan chart database for a chart that was imported from this .osu's md5
        let database_match =
            Content.Charts.Entries
            |> Seq.tryPick(fun chart_meta ->
                match
                    chart_meta.Origins
                    |> Seq.tryPick(
                        function
                        | ChartOrigin.Osu osu when osu.Md5 = replay.BeatmapHash ->
                            Some(osu.SourceRate, osu.FirstNoteOffset)
                        | _ -> None
                    )
                with
                | None -> None
                | Some(rate, first_note) ->
                    match Content.Charts.GetChart(chart_meta.Hash) with
                    | Error reason ->
                        Logging.Error "Failed to load chart matching replay: %s" reason
                        None
                    | Ok chart -> Some(chart, chart_meta, rate, first_note)
            )

        match database_match with
        | Some(chart, chart_meta, rate, first_note) ->
            match OsuReplay.to_score replay chart first_note rate with
            | Ok score -> show_replay replay.Player chart_meta chart score
            | Error reason -> Notifications.Error(%"osu_replay_import.failed", reason)
        | None ->

        // Strategy 2: Ask the user some details then assume it's the chart they have selected
        Logging.Info "No chart in the database matched MD5 hash '%s' for dropped replay" replay.BeatmapHash

        match SelectedChart.CACHE_DATA, SelectedChart.CHART with
        | Some chart_meta, Some chart ->
            Menu.Exit()
            ImportReplayPage(replay, chart, show_replay replay.Player chart_meta chart).Show()
        | _ -> ()
