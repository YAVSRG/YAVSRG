namespace Interlude.Features.Skins.EditHUD

open Percyqaz.Common
open Percyqaz.Flux.UI
open Prelude
open Prelude.Skins.HudLayouts
open Prelude.State.Localisation
open Interlude
open Interlude.UI

type ErrorBarPage() =
    inherit Page()

    let config = Game.HUD

    let show_non_judgements = Setting.simple config.TimingDisplayShowNonJudgements

    let thickness = config.TimingDisplayThickness |> Setting.bounded(1.0f, 25.0f)

    let release_thickness =
        config.TimingDisplayReleasesExtraHeight |> Setting.bounded(-20.0f, 20.0f)

    let half_scale_releases = Setting.simple config.TimingDisplayHalfScaleReleases

    let animation_time =
        config.TimingDisplayFadeTime |> Setting.bounded(100.0f<ms / rate>, 2000.0f<ms / rate>)

    let moving_average_type = Setting.simple config.TimingDisplayMovingAverageType

    let moving_average_sensitivity =
        config.TimingDisplayMovingAverageSensitivity |> Setting.bounded(0.01f, 1.0f)

    let moving_average_color = Setting.simple config.TimingDisplayMovingAverageColor


    member this.SaveChanges() : unit =
        Game.Skins.SaveHUDConfig(
            { Game.HUD with
                TimingDisplayShowNonJudgements = show_non_judgements.Value
                TimingDisplayThickness = thickness.Value
                TimingDisplayReleasesExtraHeight = release_thickness.Value
                TimingDisplayHalfScaleReleases = half_scale_releases.Value
                TimingDisplayFadeTime = animation_time.Value
                TimingDisplayMovingAverageType = moving_average_type.Value
                TimingDisplayMovingAverageSensitivity = moving_average_sensitivity.Value
                TimingDisplayMovingAverageColor = moving_average_color.Value
            }
        )

    override this.Content() : Widget =
        this.OnClose(this.SaveChanges)

        page_container()
            .With(
                PageSetting(%"hud.error_bar.shownonjudgements", Checkbox show_non_judgements)
                    .Help(Help.Info("hud.error_bar.shownonjudgements"))
                    .Pos(0),
                PageSetting(%"hud.error_bar.halfscalereleases", Checkbox half_scale_releases)
                    .Help(Help.Info("hud.error_bar.halfscalereleases"))
                    .Pos(2),
                PageSetting(%"hud.error_bar.thickness", Slider(thickness, Step = 1f))
                    .Help(Help.Info("hud.error_bar.thickness"))
                    .Pos(4),
                PageButton(%"hud.error_bar.guide_page", fun () -> ErrorBarGuidePage().Show())
                    .Help(Help.Info("hud.error_bar.guide_page"))
                    .Pos(6),
                PageSetting(%"hud.error_bar.releasesextraheight", Slider(release_thickness, Step = 1f))
                    .Help(Help.Info("hud.error_bar.releasesextraheight"))
                    .Pos(8),
                PageSetting(%"hud.error_bar.animationtime", Slider(Setting.uom animation_time, Step = 5f))
                    .Help(Help.Info("hud.error_bar.animationtime"))
                    .Pos(10),
                PageButton(%"hud.error_bar.timing_windows_settings", fun () -> ErrorBarWindowPage().Show())
                    .Help(Help.Info("hud.error_bar.timing_windows_settings"))
                    .Pos(12),
                PageSetting(
                    %"hud.error_bar.moving_average_type",
                    SelectDropdown(
                        [|
                            ErrorBarMovingAverageType.None, %"hud.error_bar.moving_average_type.none"
                            ErrorBarMovingAverageType.Arrow, %"hud.error_bar.moving_average_type.arrow"
                            ErrorBarMovingAverageType.ReplaceBars, %"hud.error_bar.moving_average_type.replace_bars"
                        |],
                        moving_average_type
                    )
                )
                    .Help(Help.Info("hud.error_bar.moving_average_type"))
                    .Pos(14)
            )
            .WithConditional(
                (fun () -> moving_average_type.Value <> ErrorBarMovingAverageType.None),

                PageSetting(
                    %"hud.error_bar.moving_average_sensitivity",
                    Slider.Percent(moving_average_sensitivity, Step = 0.05f)
                )
                    .Help(Help.Info("hud.error_bar.moving_average_sensitivity"))
                    .Pos(16),
                PageSetting(
                    %"hud.error_bar.moving_average_color",
                    ColorPicker(%"hud.error_bar.moving_average_color", moving_average_color, true)
                )
                    .Help(Help.Info("hud.error_bar.moving_average_color"))
                    .Pos(18)
            )

    override this.Title = %"hud.error_bar"
