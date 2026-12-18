namespace Interlude.Features.Skins.EditHUD

open Percyqaz.Common
open Percyqaz.Flux.UI
open Prelude
open Prelude.Skins.HudLayouts
open Prelude.State.Localisation
open Interlude
open Interlude.UI

type SDMeanPage() =
    inherit Page()

    let config = Game.HUD

    let text_type = Setting.simple config.SDMeanTextType
    let show_gradients = Setting.simple config.SDMeanGradients

    member this.SaveChanges() : unit =
        Game.Skins.SaveHUDConfig(
            { Game.HUD with SDMeanTextType = text_type.Value; SDMeanGradients = show_gradients.Value }
        )

    override this.Content() =
        this.OnClose(this.SaveChanges)

        page_container()
            .With(
                PageSetting(
                    %"hud.sdmean.textformat",
                    SelectDropdown(
                        [|
                            SDMeanTextType.SD_Mean, %"hud.sdmean.sd_mean"
                            SDMeanTextType.SD, %"hud.sdmean.sd"
                            SDMeanTextType.Mean, %"hud.sdmean.mean"
                        |],
                        text_type
                    )
                )
                    .Help(Help.Info("hud.sdmean.textformat"))
                    .Pos(0),
                PageSetting(%"hud.sdmean.gradients", Checkbox show_gradients)
                    .Help(Help.Info("hud.sdmean.gradients"))
                    .Pos(2)
            )

    override this.Title = %"hud.sdmean"
