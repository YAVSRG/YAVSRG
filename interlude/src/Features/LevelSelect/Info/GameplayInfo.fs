namespace Interlude.Features.LevelSelect

open Percyqaz.Common
open Percyqaz.Flux.Graphics
open Percyqaz.Flux.UI
open Prelude
open Prelude.Calculator
open Prelude.Charts
open Prelude.Mods
open Interlude.UI
open Interlude.Features.Gameplay

module GameplayInfo =

    let mutable notecounts = ""
    let mutable bpm = "120"
    let mutable duration = "0:00"

    let refresh (info: LoadedChartInfo) =
        // todo: this should be part of ChartMeta(.Patterns) so it doesn't need to calculate every time and lag spike on main thread
        let notes, lnotes = Chart.notecount info.WithMods

        let hold_count =
            let pc = (100.0f * float32 lnotes / float32 notes)

            let lnotes_suffix =
                if lnotes <> 1 then %"levelselect.holds" else %"levelselect.hold"

            if pc < 0.5f then sprintf "%i %s" lnotes lnotes_suffix else sprintf "%i %s (%.0f%%)" lnotes lnotes_suffix pc

        notecounts <- sprintf "%iK | %i %s | %s" info.WithMods.Keys notes %"levelselect.notes" hold_count

        let rate = SelectedChart.rate.Value

        bpm <- float32 info.ChartMeta.BPM * float32 rate |> round |> int |> sprintf "%i"

        duration <-
            info.ChartMeta.Length
            |> fun x -> x / rate
            |> fun x -> (x / 1000.0f / 60.0f |> int, (x / 1000f |> int) % 60)
            |> fun (x, y) -> sprintf "%i:%02i" x y

    let init () : unit =
        SelectedChart.on_chart_update_or_change_finished.Add(refresh)
        SelectedChart.if_loaded(refresh)

type GameplayInfo() =
    inherit Container(NodeType.None)

    let never_played = %"levelselect.last_played.never"

    let mutable rating = 0.0f
    let mutable last_played = K never_played
    let mutable mod_string = "--"
    let mutable mod_status = ModStatus.Ranked

    do GameplayInfo.init()

    let refresh (info: LoadedChartInfo) =
        rating <- info.Difficulty.Overall

        last_played <-
            let mutable ts = info.SaveData.LastPlayed

            let text (ts: int64) =
                if ts <= 0L then
                    never_played
                else
                    [ Timestamp.since info.SaveData.LastPlayed |> format_timespan ] %> "levelselect.last_played"

            let mutable t = text ts

            fun () ->
                if info.SaveData.LastPlayed <> ts then
                    ts <- info.SaveData.LastPlayed
                    t <- text ts

                t

        mod_string <- ModState.format(SelectedChart.rate.Value, SelectedChart.selected_mods.Value)
        mod_status <- info.WithMods.Status

    static member HEIGHT = 230.0f

    override this.Init(parent: Widget) : unit =
        SelectedChart.on_chart_update_or_change_finished.Add(refresh)
        SelectedChart.if_loaded(refresh)

        this.Add(GameplayInfoBoxes().Position(Position.SliceT(100.0f).Shrink(10.0f)))

        base.Init(parent)

    override this.Draw() : unit =

        let play_info = this.Bounds.SliceT(90.0f, 40.0f).ShrinkX(15.0f)
        let mod_string_ap = mod_string + (if SelectedChart.autoplay then ", AP" else "")
        Text.fill_b(Style.font, mod_string_ap, play_info, Colors.text, Alignment.LEFT)
        Text.fill_b(Style.font, last_played(), play_info, Colors.text, Alignment.RIGHT)

        if mod_status <> ModStatus.Ranked then
            let text, color =
                match mod_status with
                | ModStatus.Unstored -> Icons.X_CIRCLE + " " + %"mods.mod_status.unstored", Colors.text_red
                | ModStatus.Offline -> Icons.CLOUD_OFF + " " + %"mods.mod_status.offline", Colors.text_yellow_2
                | ModStatus.Unranked -> Icons.CLOUD_OFF + " " + %"mods.mod_status.unranked", Colors.text_yellow_2
                | ModStatus.Ranked -> failwith "impossible"

            let x = Text.measure(Style.font, mod_string_ap) * play_info.Height * 0.6f + 10.0f
            Text.fill_b(Style.font, text, play_info.ShrinkL(x).ShrinkY(2.0f), color, Alignment.LEFT)

        let chart_info = this.Bounds.SliceT(130.0f, 30.0f).ShrinkX(15.0f)

        Text.fill_b(
            Style.font,
            (match SelectedChart.CACHE_DATA with
             | Some chart_meta -> chart_meta.DifficultyName
             | None -> ""),
            chart_info.SlicePercentL(0.5f),
            Colors.text_subheading,
            Alignment.LEFT
        )

        Text.fill_b(Style.font, GameplayInfo.notecounts, chart_info, Colors.text_subheading, Alignment.RIGHT)

        let three_icon_infos = this.Bounds.SliceT(155.0f, 70.0f).ShrinkX(15.0f)

        Text.fill_b(
            Style.font,
            sprintf "%s %.2f" Icons.STAR rating,
            three_icon_infos,
            (Colors.white, Difficulty.color rating),
            Alignment.LEFT
        )

        Text.fill_b(
            Style.font,
            sprintf "%s %s" Icons.MUSIC GameplayInfo.bpm,
            three_icon_infos,
            Colors.text,
            Alignment.CENTER
        )

        Text.fill_b(
            Style.font,
            sprintf "%s %s" Icons.CLOCK GameplayInfo.duration,
            three_icon_infos,
            Colors.text,
            Alignment.RIGHT
        )

        base.Draw()
