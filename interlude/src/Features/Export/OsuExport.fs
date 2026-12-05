namespace Interlude.Features.Export

open Percyqaz.Common
open Prelude
open Prelude.Charts
open Prelude.Mods
open Prelude.State.Localisation
open Prelude.State.Library
open Prelude.State.Exports
open Interlude.UI

module OsuExport =

    let export_chart_without_mods (chart: Chart) (chart_meta: ChartMeta) (od: float) (hp: float) : unit =
        match ExportToOsz.Export(od, hp, chart, chart_meta, (get_game_folder "Exports")) with
        | Ok _ ->
            open_directory(get_game_folder "Exports")
            Notifications.Result(%"notification.song_exported.title")
        | Error err ->
            Notifications.Error(%"notification.song_export_failed.title", %"notification.song_export_failed.body")
            Logging.Error "Error exporting '%s' as osz: %O" chart_meta.Title err

    let export_chart_with_mods (chart: ModdedChart) (chart_meta: ChartMeta) (od: float) (hp: float) : unit =
        let mod_string =
            chart.ModsApplied
            |> ModState.in_priority_order
            |> Seq.map(fun (id, _, state) -> %(Mods.name_key id (Some state)))
            |> String.concat ", "

        let chart_with_mods: Chart =
            {
                Keys = chart.Keys
                Notes = chart.Notes
                SV = chart.SV
                BPM = chart.BPM
            }

        let meta_with_mods =
            { chart_meta with DifficultyName = chart_meta.DifficultyName.Trim() + sprintf " (+%s)" mod_string }

        match ExportToOsz.Export(od, hp, chart_with_mods, meta_with_mods, (get_game_folder "Exports")) with
        | Ok _ ->
            open_directory(get_game_folder "Exports")
            Notifications.Result(%"notification.song_exported.title")
        | Error err ->
            Notifications.Error(%"notification.song_export_failed.title", %"notification.song_export_failed.body")
            Logging.Error "Error exporting '%s' as osz: %O" chart_meta.Title err

    let bulk_export (charts: (Result<Chart, string> * ChartMeta) seq) (od: float) (hp: float) : unit =
        try
            let export_path =
                System.IO.Path.Combine(get_game_folder "Exports", sprintf "export-%i" (Timestamp.now()))

            System.IO.Directory.CreateDirectory(export_path) |> ignore

            open_directory export_path

            let mutable ok = 0
            let mutable failed = 0

            for maybe_chart, chart_meta in charts do
                match maybe_chart with
                | Ok chart ->
                    match ExportToOsz.Export(od, hp, chart, chart_meta, export_path) with
                    | Ok _ -> ok <- ok + 1
                    | Error err ->
                        failed <- failed + 1
                        Logging.Error "Error exporting '%s' as osz: %O" chart_meta.Title err
                | Error reason ->
                    failed <- failed + 1
                    Logging.Error "Error fetching chart for '%s' to export: %s" chart_meta.Hash reason

            Notifications.Result(
                %"notification.bulk_exported.title",
                [ ok.ToString(); failed.ToString() ] %> "notification.bulk_exported.body"
            )
        with err ->
            Logging.Error "Unexpected error bulk exporting charts: %O" err
