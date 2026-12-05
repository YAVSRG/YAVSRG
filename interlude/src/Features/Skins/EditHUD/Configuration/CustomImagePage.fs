namespace Interlude.Features.Skins.EditHUD

open Percyqaz.Common
open Percyqaz.Flux.UI
open Prelude
open Prelude.State.Localisation
open Interlude
open Interlude.UI

type CustomImagePage() =
    inherit Page()

    let config = Game.HUD

    let frame_time =
        config.CustomImageFrameTime |> Setting.bounded(10.0f<ms / rate>, 2000.0f<ms / rate>)

    member this.SaveChanges() : unit =
        Game.Skins.SaveHUDConfig({ Game.HUD with CustomImageFrameTime = frame_time.Value })

    override this.Content() : Widget =
        page_container()
            .With(PageSetting(%"hud.custom_image.frame_time", Slider(frame_time |> Setting.uom, Step = 1f)).Pos(0))

    override this.Title = %"hud.custom_image"
