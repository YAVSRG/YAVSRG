namespace Interlude.Features.Skins.EditHUD

open System.Runtime.CompilerServices
open Percyqaz.Common
open Percyqaz.Flux.UI
open Prelude.Skins.HudLayouts
open Prelude.State.Localisation
open Interlude
open Interlude.Features.Play
open Interlude.Features.Play.HUD

type HudElementExtensions =

    static let show_pacemaker = Setting.simple false
    static let show_skip_button = Setting.simple true
    static let show_multiplayer_scores = Setting.simple false

    [<Extension>]
    static member Name(element: HudElement) : string =
        match element with
        | HudElement.Accuracy -> %"hud.accuracy"
        | HudElement.ErrorBar -> %"hud.error_bar"
        | HudElement.ColumnErrorBars -> %"hud.column_error_bars"
        | HudElement.Combo -> %"hud.combo"
        | HudElement.SkipButton -> %"hud.skip_button"
        | HudElement.Judgement -> %"hud.judgement"
        | HudElement.EarlyLate -> %"hud.early_late"
        | HudElement.SDMean -> %"hud.sdmean"
        | HudElement.ProgressPie -> %"hud.progress_pie"
        | HudElement.JudgementCounter -> %"hud.judgement_counter"
        | HudElement.RateMods -> %"hud.ratemodmeter"
        | HudElement.BPM -> %"hud.bpm"
        | HudElement.Pacemaker -> %"hud.pacemaker"
        | HudElement.InputMeter -> %"hud.input_meter"
        | HudElement.KeysPerSecond -> %"hud.kps_meter"
        | HudElement.CustomImage -> %"hud.custom_image"
        | HudElement.MultiplayerScores -> %"hud.multiplayer_scores"

    [<Extension>]
    static member CanConfigure(element: HudElement) : bool =
        match element with
        | HudElement.BPM -> false
        | HudElement.Pacemaker -> false
        | HudElement.MultiplayerScores -> false
        | _ -> true

    [<Extension>]
    static member Constructor(element: HudElement) : HudContext -> Widget =
        let inline cast (f: ^T -> ^U) = fun x -> f x :> Widget

        match element with
        | HudElement.Accuracy -> cast Accuracy
        | HudElement.ErrorBar -> cast ErrorBar
        | HudElement.ColumnErrorBars -> cast ColumnErrorBars
        | HudElement.Combo -> cast Combo
        | HudElement.SkipButton -> cast SkipButton
        | HudElement.SDMean -> cast SDMean
        | HudElement.Judgement -> cast Judgement
        | HudElement.EarlyLate -> cast EarlyLate
        | HudElement.ProgressPie -> cast ProgressPie
        | HudElement.JudgementCounter -> cast JudgementCounter
        | HudElement.RateMods -> cast RateMods
        | HudElement.BPM -> cast BPM
        | HudElement.Pacemaker -> cast Pacemaker
        | HudElement.InputMeter -> cast InputMeter
        | HudElement.KeysPerSecond -> cast KeysPerSecond
        | HudElement.CustomImage -> cast CustomImage
        | HudElement.MultiplayerScores -> cast MultiplayerScores

    [<Extension>]
    static member Constructor(element: HudElement, ctx: HudContext) : Widget =
        let constructor = element.Constructor()
        constructor(ctx)

    [<Extension>]
    static member EnabledSetting(element: HudElement) : Setting<bool> =
        match element with
        | HudElement.Accuracy ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with AccuracyEnabled = v }))
                (fun () -> Game.HUD.AccuracyEnabled)
        | HudElement.ErrorBar ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with TimingDisplayEnabled = v }))
                (fun () -> Game.HUD.TimingDisplayEnabled)
        | HudElement.ColumnErrorBars ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with ColumnErrorBarsEnabled = v }))
                (fun () -> Game.HUD.ColumnErrorBarsEnabled)
        | HudElement.Combo ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with ComboEnabled = v }))
                (fun () -> Game.HUD.ComboEnabled)
        | HudElement.SkipButton -> show_skip_button
        | HudElement.Judgement ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with JudgementMeterEnabled = v }))
                (fun () -> Game.HUD.JudgementMeterEnabled)
        | HudElement.EarlyLate ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with EarlyLateMeterEnabled = v }))
                (fun () -> Game.HUD.EarlyLateMeterEnabled)
        | HudElement.SDMean ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with SDMeanEnabled = v }))
                (fun () -> Game.HUD.SDMeanEnabled)
        | HudElement.ProgressPie ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with ProgressMeterEnabled = v }))
                (fun () -> Game.HUD.ProgressMeterEnabled)
        | HudElement.JudgementCounter ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with JudgementCounterEnabled = v }))
                (fun () -> Game.HUD.JudgementCounterEnabled)
        | HudElement.RateMods ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with RateModMeterEnabled = v }))
                (fun () -> Game.HUD.RateModMeterEnabled)
        | HudElement.BPM ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with BPMMeterEnabled = v }))
                (fun () -> Game.HUD.BPMMeterEnabled)
        | HudElement.Pacemaker -> show_pacemaker
        | HudElement.InputMeter ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with InputMeterEnabled = v }))
                (fun () -> Game.HUD.InputMeterEnabled)
        | HudElement.KeysPerSecond ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with KeysPerSecondMeterEnabled = v }))
                (fun () -> Game.HUD.KeysPerSecondMeterEnabled)
        | HudElement.CustomImage ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with CustomImageEnabled = v }))
                (fun () -> Game.HUD.CustomImageEnabled)
        | HudElement.MultiplayerScores -> show_multiplayer_scores

    [<Extension>]
    static member PositionSetting(element: HudElement) : Setting<HudPosition> =
        match element with
        | HudElement.Accuracy ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with AccuracyPosition = v }))
                (fun () -> Game.HUD.AccuracyPosition)
        | HudElement.ErrorBar ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with TimingDisplayPosition = v }))
                (fun () -> Game.HUD.TimingDisplayPosition)
        | HudElement.ColumnErrorBars ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with ColumnErrorBarsPosition = v }))
                (fun () -> Game.HUD.ColumnErrorBarsPosition)
        | HudElement.Combo ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with ComboPosition = v }))
                (fun () -> Game.HUD.ComboPosition)
        | HudElement.SkipButton ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with SkipButtonPosition = v }))
                (fun () -> Game.HUD.SkipButtonPosition)
        | HudElement.SDMean ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with SDMeanPosition = v }))
                (fun () -> Game.HUD.SDMeanPosition)
        | HudElement.Judgement ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with JudgementMeterPosition = v }))
                (fun () -> Game.HUD.JudgementMeterPosition)
        | HudElement.EarlyLate ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with EarlyLateMeterPosition = v }))
                (fun () -> Game.HUD.EarlyLateMeterPosition)
        | HudElement.ProgressPie ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with ProgressMeterPosition = v }))
                (fun () -> Game.HUD.ProgressMeterPosition)
        | HudElement.JudgementCounter ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with JudgementCounterPosition = v }))
                (fun () -> Game.HUD.JudgementCounterPosition)
        | HudElement.RateMods ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with RateModMeterPosition = v }))
                (fun () -> Game.HUD.RateModMeterPosition)
        | HudElement.BPM ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with BPMMeterPosition = v }))
                (fun () -> Game.HUD.BPMMeterPosition)
        | HudElement.Pacemaker ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with PacemakerPosition = v }))
                (fun () -> Game.HUD.PacemakerPosition)
        | HudElement.InputMeter ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with InputMeterPosition = v }))
                (fun () -> Game.HUD.InputMeterPosition)
        | HudElement.KeysPerSecond ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with KeysPerSecondMeterPosition = v }))
                (fun () -> Game.HUD.KeysPerSecondMeterPosition)
        | HudElement.CustomImage ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with CustomImagePosition = v }))
                (fun () -> Game.HUD.CustomImagePosition)
        | HudElement.MultiplayerScores ->
            Setting.make
                (fun v -> Game.Skins.SaveHUDConfig({ Game.HUD with MultiplayerScoresPosition = v }))
                (fun () -> Game.HUD.MultiplayerScoresPosition)

    [<Extension>]
    static member DefaultPosition(element: HudElement) : HudPosition =
        let all_defaults = HudConfig.Default

        match element with
        | HudElement.Accuracy -> all_defaults.AccuracyPosition
        | HudElement.ErrorBar -> all_defaults.TimingDisplayPosition
        | HudElement.ColumnErrorBars -> all_defaults.ColumnErrorBarsPosition
        | HudElement.Combo -> all_defaults.ComboPosition
        | HudElement.SkipButton -> all_defaults.SkipButtonPosition
        | HudElement.SDMean -> all_defaults.SDMeanPosition
        | HudElement.Judgement -> all_defaults.JudgementMeterPosition
        | HudElement.EarlyLate -> all_defaults.EarlyLateMeterPosition
        | HudElement.ProgressPie -> all_defaults.ProgressMeterPosition
        | HudElement.JudgementCounter -> all_defaults.JudgementCounterPosition
        | HudElement.RateMods -> all_defaults.RateModMeterPosition
        | HudElement.BPM -> all_defaults.BPMMeterPosition
        | HudElement.Pacemaker -> all_defaults.PacemakerPosition
        | HudElement.InputMeter -> all_defaults.InputMeterPosition
        | HudElement.KeysPerSecond -> all_defaults.KeysPerSecondMeterPosition
        | HudElement.CustomImage -> all_defaults.CustomImagePosition
        | HudElement.MultiplayerScores -> all_defaults.MultiplayerScoresPosition

    [<Extension>]
    static member ShowMenu(element: HudElement, on_close: unit -> unit) : unit =
        match element with
        | HudElement.Accuracy -> AccuracyPage() :> Interlude.UI.Page
        | HudElement.ErrorBar -> ErrorBarPage()
        | HudElement.ColumnErrorBars -> ColumnErrorBarsPage()
        | HudElement.Combo -> ComboPage()
        | HudElement.SkipButton -> SkipButtonPage()
        | HudElement.SDMean -> SDMeanPage()
        | HudElement.Judgement -> JudgementPage()
        | HudElement.EarlyLate -> EarlyLatePage()
        | HudElement.ProgressPie -> ProgressPiePage()
        | HudElement.JudgementCounter -> JudgementCounterPage()
        | HudElement.RateMods -> RateModsPage()
        | HudElement.BPM -> BPMPage()
        | HudElement.InputMeter -> InputMeterPage()
        | HudElement.Pacemaker -> PacemakerPage()
        | HudElement.KeysPerSecond -> KeysPerSecondPage()
        | HudElement.CustomImage -> CustomImagePage()
        | HudElement.MultiplayerScores -> MultiplayerScoresPage()
        |> _.WithOnClose(on_close).Show()
