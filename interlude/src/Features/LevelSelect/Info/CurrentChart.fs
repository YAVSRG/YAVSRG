namespace Interlude.Features.LevelSelect

open Percyqaz.Flux.Graphics
open Percyqaz.Flux.UI
open Prelude.State.Localisation
open Interlude
open Interlude.UI

type CurrentChart() =
    inherit StaticWidget(NodeType.None)

    override this.Draw() : unit =

        Render.rect (this.Bounds.ShrinkX(10.0f).ShrinkT(10.0f)) Colors.shadow_2.O2

        let title_text =
            match Game.SelectedChart.ChartMeta with
            | None -> %"jukebox.no_chart_selected"
            | Some c -> c.Title

        Text.fill_b(
            Style.font,
            title_text,
            this.Bounds.Shrink(20.0f, 10.0f).SliceT(80.0f),
            Colors.text,
            Alignment.CENTER
        )

        let diff_text =
            match Game.SelectedChart.ChartMeta with
            | None -> "--"
            | Some c -> if c.Audio.IsAbsolute then Icons.LINK + " " + c.OriginString else c.OriginString

        Text.fill_b(
            Style.font,
            diff_text,
            this.Bounds.Shrink(20.0f, 10.0f).SliceB(50.0f),
            Colors.text,
            Alignment.CENTER
        )
