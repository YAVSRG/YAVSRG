namespace Interlude.Features.Play.HUD

open System
open Percyqaz.Flux.Graphics
open Percyqaz.Flux.UI
open Prelude
open Prelude.Gameplay.Scoring
open Prelude.Skins.HudLayouts
open Interlude
open Interlude.Content
open Interlude.Features.Play

type EarlyLate(ctx: HudContext) =
    inherit StaticWidget(NodeType.None)
    let duration = ctx.Config.EarlyLateMeterDuration * Game.SelectedChart.Rate
    let fadetext = ctx.Config.EarlyLateFadeText
    let mutable early = false
    let mutable time = -Time.infinity

    let texture = SpriteCache.Get("early-late")

    override this.Init(parent: Widget) : unit =
        ctx.State.Subscribe(fun ev ->
            let x =
                match ev.Inner with
                | Hit e when not e.Missed ->
                    match e.Judgement with
                    | Some(j, _) -> ValueSome(j, e.Delta)
                    | None -> ValueNone
                | Hold e when not e.Missed ->
                    match e.Judgement with
                    | Some(j, _) -> ValueSome(j, e.Delta)
                    | None -> ValueNone
                | Release e when not e.Missed ->
                    match e.Judgement with
                    | Some(j, _) -> ValueSome(j, e.Delta)
                    | None -> ValueNone
                | _ -> ValueNone

            match x with
            | ValueSome(judge, delta) when judge > 0 ->
                early <- delta < 0.0f<ms / rate>
                time <- ev.Time
            | _ -> ()
        )
        |> ignore

        base.Init(parent)

    override this.Draw() : unit =
        if time > -Time.infinity then

            let time_ago = ctx.State.CurrentChartTime() - time

            if time_ago < duration then
                let opacity = 
                    if fadetext then Math.Clamp(int(255.0f - time_ago / duration * 255.0f), 0, 255)
                    else 255

                if ctx.Config.EarlyLateMeterUseTexture then
                    Render.tex_quad
                        (Sprite.fill this.Bounds texture).AsQuad
                        (Color.White.O4a(opacity).AsQuad)
                        (Sprite.pick_texture
                            (time_ago / ctx.Config.EarlyLateMeterFrameTime / Game.SelectedChart.Rate |> floor |> int,
                             if early then 0 else 1)
                            texture)
                else

                    Text.fill(
                        Style.font,
                        (if early then ctx.Config.EarlyLateMeterEarlyText else ctx.Config.EarlyLateMeterLateText),
                        this.Bounds,
                        (if early then
                             ctx.Config.EarlyLateMeterEarlyColor.O4a(opacity)
                         else
                             ctx.Config.EarlyLateMeterLateColor.O4a(opacity)),
                        Alignment.CENTER
                    )
