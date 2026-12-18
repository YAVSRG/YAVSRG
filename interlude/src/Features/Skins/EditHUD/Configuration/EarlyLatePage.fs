namespace Interlude.Features.Skins.EditHUD

open Percyqaz.Common
open Percyqaz.Flux.UI
open Prelude
open Prelude.State.Localisation
open Interlude
open Interlude.UI

type EarlyLatePage() =
    inherit Page()

    let config = Game.HUD

    let duration =
        config.EarlyLateMeterDuration |> Setting.bounded(100.0f<ms / rate>, 2000.0f<ms / rate>)

    let fadetext = Setting.simple config.EarlyLateFadeText

    let frame_time =
        config.EarlyLateMeterFrameTime |> Setting.bounded(2.0f<ms / rate>, 500.0f<ms / rate>)

    let use_texture = Setting.simple config.EarlyLateMeterUseTexture

    let early_text = Setting.simple config.EarlyLateMeterEarlyText
    let late_text = Setting.simple config.EarlyLateMeterLateText
    let early_color = Setting.simple config.EarlyLateMeterEarlyColor
    let late_color = Setting.simple config.EarlyLateMeterLateColor

    member this.SaveChanges() : unit =
        Game.Skins.SaveHUDConfig(
            { Game.HUD with
                EarlyLateMeterDuration = duration.Value
                EarlyLateFadeText = fadetext.Value
                EarlyLateMeterUseTexture = use_texture.Value
                EarlyLateMeterEarlyText = early_text.Value
                EarlyLateMeterEarlyColor = early_color.Value
                EarlyLateMeterLateText = late_text.Value
                EarlyLateMeterLateColor = late_color.Value
            }
        )

    override this.Content() : Widget =
        this.OnClose(this.SaveChanges)

        page_container()
            .With(
                PageSetting(%"hud.early_late.duration", Slider(duration |> Setting.uom, Step = 5f))
                    .Help(Help.Info("hud.early_late.duration"))
                    .Pos(0),
                PageSetting(%"hud.early_late.fadetext", Checkbox fadetext)
                    .Help(Help.Info("hud.early_late.fadetext"))
                    .Pos(2),
                PageSetting(%"hud.early_late.usetexture", Checkbox use_texture)
                    .Help(Help.Info("hud.early_late.usetexture"))
                    .Pos(4)
            )
            .WithConditional(
                use_texture.Get,

                PageSetting(%"hud.early_late.frametime", Slider(frame_time |> Setting.uom, Step = 5f))
                    .Help(Help.Info("hud.early_late.frametime"))
                    .Pos(6)
            )
            .WithConditional(
                use_texture.Get >> not,

                PageTextEntry(%"hud.early_late.earlytext", early_text)
                    .Help(Help.Info("hud.early_late.earlytext"))
                    .Pos(6),
                PageSetting(
                    %"hud.early_late.earlycolor",
                    ColorPicker(%"hud.early_late.earlycolor", early_color, false).Preview(early_text.get_Value)
                )
                    .Help(Help.Info("hud.early_late.earlycolor"))
                    .Pos(8),
                PageTextEntry(%"hud.early_late.latetext", late_text).Help(Help.Info("hud.early_late.latetext")).Pos(11),
                PageSetting(
                    %"hud.early_late.latecolor",
                    ColorPicker(%"hud.early_late.latecolor", late_color, false).Preview(late_text.get_Value)
                )
                    .Help(Help.Info("hud.early_late.latecolor"))
                    .Pos(13)
            )

    override this.Title = %"hud.early_late"
