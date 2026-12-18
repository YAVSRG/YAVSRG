namespace Interlude.Features.Play.HUD

open System
open Percyqaz.Flux.Graphics
open Percyqaz.Flux.UI
open Prelude
open Prelude.Gameplay.Scoring
open Prelude.Skins.HudLayouts
open Interlude.Content
open Interlude.Features.Play
open Interlude.Features.Gameplay

type SDMean(ctx: HudContext) =
    inherit StaticWidget(NodeType.None)

    let mutable cumul_sum = 0.0f
    let mutable cumul_square_sum = 0.0f
    let mutable mean = 0.0f
    let mutable sd = 0.0f
    let mutable note_count = 0

    let text_type = ctx.Config.SDMeanTextType
    let colorized = ctx.Config.SDMeanGradients

    let reset () =
        mean <- 0.0f
        sd <- 0.0f
        cumul_square_sum <- 0.0f
        cumul_sum <- 0.0f
        note_count <- 0

    let calc_mean_sd () =
        mean <- cumul_sum / (float32) note_count
        sd <- sqrt((cumul_square_sum / (max 1.0f (float32 note_count))) - (mean * mean))

    let sd_col (sd: float32) : Color =
        if colorized then
            Color.FromHsv(
                Math.Clamp((180.0f - 0.96f * MathF.Pow(MathF.Abs(sd), 1.54f)) / 360.0f, 0.0f, 1.0f),
                1.0f,
                1.0f
            )
        else
            Color.White

    let mean_col (mean: float32) : Color =
        if colorized then
            Color.FromHsv(
                Math.Clamp((180.0f - 35.0f * MathF.Pow(MathF.Abs(mean), 0.8f)) / 360.0f, 0.0f, 1.0f),
                1.0f,
                1.0f
            )
        else
            Color.White

    override this.Init(parent: Widget) =
        ctx.State.Subscribe(fun ev ->

            let accumulate (delta) =
                cumul_sum <- cumul_sum + (float32) delta
                cumul_square_sum <- cumul_square_sum + (float32 delta * float32 delta)
                note_count <- note_count + 1
                calc_mean_sd()

            match ev.Inner with
            | Hit e
            | Hold e when not e.Missed ->
                match e.Judgement with
                | Some(_) -> accumulate e.Delta
                | None -> ()
            | Release e when not e.Missed ->
                match e.Judgement with
                | Some(_) -> accumulate e.Delta
                | None -> ()
            | _ -> ()

        )
        |> ignore

        ctx.State.OnScoringChanged(fun () -> reset()) |> ignore

        base.Init(parent)

    override this.Draw() =

        let draw_one (left_str: string, value: float32, col: Color, bound: Rect) =

            Text.fill_b(Style.font, left_str, bound.SlicePercentL 0.35f, Colors.text, Alignment.LEFT)

            Text.fill_b(
                Style.font,
                sprintf "%.2f" value,
                bound.SlicePercentR 0.55f,
                (col, Colors.shadow_1),
                Alignment.RIGHT
            )

        match text_type with
        | SDMeanTextType.SD -> draw_one("SD:", sd, sd_col(sd), this.Bounds)
        | SDMeanTextType.Mean -> draw_one("M:", sd, mean_col(mean), this.Bounds)
        | SDMeanTextType.SD_Mean ->
            draw_one("SD:", sd, sd_col(sd), this.Bounds.SlicePercentT 0.5f)
            draw_one("M:", mean, mean_col(mean), this.Bounds.SlicePercentB 0.5f)
        | _ -> ()
