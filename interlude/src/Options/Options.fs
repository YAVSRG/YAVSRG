namespace Interlude.Options

open System.IO
open System.Collections.Generic
open Percyqaz.Common
open Percyqaz.Data
open Percyqaz.Flux.Input
open Percyqaz.Flux.Input.Bind
open Percyqaz.Flux.Windowing
open Prelude
open Prelude.Data.Options
open Prelude.Mods
open Prelude.Data.Imports
open Interlude
open Interlude.Resources
open Interlude.Content

[<Json.AutoCodec>]
[<RequireQualifiedAccess>]
type PacemakerMode =
    | Accuracy
    | Lamp

[<Json.AutoCodec>]
[<RequireQualifiedAccess>]
type PacemakerPersonalBestMode =
    | Never
    | IfBetter
    | Always

[<Json.AutoCodec>]
[<RequireQualifiedAccess>]
type QuitOutBehaviour =
    | SaveAndShow
    | Show
    | Ignore

[<Json.AutoCodec(false)>]
[<RequireQualifiedAccess>]
type PacemakerSettings =
    {
        Accuracy: float
        Lamp: int
        PersonalBest: PacemakerPersonalBestMode
        Mode: PacemakerMode
    }

    static member Default =
        {
            Accuracy = 0.95
            Lamp = 0
            PersonalBest = PacemakerPersonalBestMode.IfBetter
            Mode = PacemakerMode.Accuracy
        }

type ScoreGraphLineMode =
    | None = 0
    | Combo = 1
    | Mean = 2
    | StandardDeviation = 3
    | Accuracy = 4
    | MA = 5
    | PA = 6

type ScoreGraphLineColor =
    | White = 0
    | Lamp = 1
    | Grade = 2

[<Json.AutoCodec(false)>]
type LanecoverPresetOptions =
    {
        Enabled: bool
        DrawUnderReceptors: bool
        Sudden: float32
        Hidden: float32
        FadeLength: float32
        Color: Color
    }

[<Json.AutoCodec(false)>]
type LanecoverOptions =
    {
        Enabled: Setting<bool>
        DrawUnderReceptors: Setting<bool>
        Sudden: Setting.Bounded<float32>
        Hidden: Setting.Bounded<float32>
        FadeLength: Setting.Bounded<float32>
        Color: Setting<Color>
    }

    member this.LoadPreset(p: LanecoverPresetOptions) : unit =
        this.Enabled.Set(p.Enabled)
        this.DrawUnderReceptors.Set(p.DrawUnderReceptors)
        this.Sudden.Set(p.Sudden)
        this.Hidden.Set(p.Hidden)
        this.FadeLength.Set(p.FadeLength)
        this.Color.Set(p.Color)

    member this.ToPreset: LanecoverPresetOptions =
        {
            Enabled = this.Enabled.Value
            DrawUnderReceptors = this.DrawUnderReceptors.Value
            Sudden = this.Sudden.Value
            Hidden = this.Hidden.Value
            FadeLength = this.FadeLength.Value
            Color = this.Color.Value
        }

    static member Default =
        {
            Enabled = Setting.simple false
            DrawUnderReceptors = Setting.simple false
            Sudden = Setting.percentf 0.0f
            Hidden = Setting.percentf 0.45f
            FadeLength = Setting.bounded (0f, 500f) 200f
            Color = Setting.simple Color.Black
        }

[<Json.AutoCodec>]
[<RequireQualifiedAccess>]
type PresetMode =
    | Unlocked
    | Locked
    | Autosave

[<Json.AutoCodec(false)>]
type Preset =
    {
        Name: string
        Mode: PresetMode

        VisualOffset: GameplayTime
        ScrollSpeed: float32<rate / ms>
        HitPosition: float32
        Upscroll: bool
        LaneCover: LanecoverPresetOptions
        Noteskin: string
        HUD: string
    }

[<Json.AutoCodec(false)>]
type GameOptions =
    {
        Language: Setting<string>
        CurrentChart: Setting<string>
        Theme: Setting<string>

        VisualOffset: Setting.Bounded<GameplayTime>
        AudioOffset: Setting.Bounded<GameplayTime>
        AudioVolume: Setting.Bounded<float>
        AudioPitchRatesDown: Setting<bool>
        AudioPitchRatesUp: Setting<bool>
        MenusMuffleSong: Setting<bool>
        AudioCrossfadeEnabled: Setting<bool>

        ScrollSpeed: Setting.Bounded<float32<rate / ms>>
        HitPosition: Setting.Bounded<float32>
        Upscroll: Setting<bool>
        BackgroundDim: Setting.Bounded<float32>
        LaneCover: LanecoverOptions
        Noteskin: Setting<string>
        SelectedHUD: Setting<string>
        Ruleset: Setting<RulesetSelection>
        AutomaticOsuOD: Setting.Bounded<float32>

        Pacemaker: Dictionary<string, PacemakerSettings>
        EnablePacemaker: Setting<bool>
        EnablePacemakerFailMidway: Setting<bool>
        QuitOutBehaviour: Setting<QuitOutBehaviour>
        OnlySaveNewRecords: Setting<bool>
        SelectedMods: Setting<ModState>

        OsuMount: Setting<MountedChartSource option>
        QuaverMount: Setting<MountedChartSource option>
        StepmaniaMount: Setting<MountedChartSource option>
        EtternaMount: Setting<MountedChartSource option>

        ChartSortMode: Setting<string>
        ChartSortReverse: Setting<bool>
        ChartGroupMode: Setting<string>
        ChartGroupReverse: Setting<bool>
        ScoreSortMode: Setting<int>
        TreeShowGradesOnly: Setting<bool>
        TreeShowTimestamps: Setting<bool>
        TreeAlwaysShowCollections: Setting<bool>
        TreeShowNativeText: Setting<bool>
        Table: Setting<string option>
        SuggestionsMinRate: Setting.Bounded<Rate>
        SuggestionsMaxRate: Setting.Bounded<Rate>
        SuggestionsEnableRates: Setting<bool>
        SuggestionsOnlyNew: Setting<bool>

        EnableExperiments: Setting<bool>
        EnableConsole: Setting<bool>
        Hotkeys: Dictionary<Hotkey, Bind>
        GameplayBinds: Bind array array

        Preset1: Setting<Preset option>
        Preset2: Setting<Preset option>
        Preset3: Setting<Preset option>
        SelectedPreset: Setting<int option>
        KeymodePreferredPresets: int option array

        VanishingNotes: Setting<bool>
        AutoCalibrateOffset: Setting<bool>
        ScoreGraphLineMode: Setting<ScoreGraphLineMode>
        ScoreGraphLineColor: Setting<ScoreGraphLineColor>
        ScoreGraphLineOnTop: Setting<bool>
        ScoreGraphWindowBackground: Setting<bool>
        HoldToGiveUp: Setting<bool>
    }

    static member Default =
        {
            Language = Setting.simple "en_GB"
            CurrentChart = Setting.simple ""
            Theme = Themes.selected_id

            VisualOffset =
                0.0f<ms / rate> |> Setting.bounded(-500.0f<ms / rate>, 500.0f<ms / rate>) |> Setting.roundf_uom 0
            AudioOffset =
                0.0f<ms / rate> |> Setting.bounded(-500.0f<ms / rate>, 500.0f<ms / rate>) |> Setting.roundf_uom 0
            AudioVolume = Setting.bounded (0.0, 1.0) 0.05
            AudioPitchRatesDown = Setting.simple true
            AudioPitchRatesUp = Setting.simple true
            MenusMuffleSong = Setting.simple true
            AudioCrossfadeEnabled = Setting.simple true

            ScrollSpeed = 2.05f<rate / ms> |> Setting.bounded(0.5f<rate / ms>, 5.0f<rate / ms>) |> Setting.roundf_uom 2
            HitPosition = 0.0f |> Setting.bounded(-300.0f, 600.0f)
            Upscroll = Setting.simple false
            BackgroundDim = Setting.percentf 0.5f
            LaneCover = LanecoverOptions.Default
            Noteskin = Setting.make Content.Skins.SelectNoteskin Content.Skins.get_SelectedNoteskin
            SelectedHUD = Setting.make Content.Skins.SelectHUD Content.Skins.get_SelectedHUD
            Ruleset = Setting.make Content.Rulesets.Select Content.Rulesets.get_Selected
            AutomaticOsuOD = 8.0f |> Setting.bounded(0.0f, 10.0f)

            Pacemaker = Dictionary<string, PacemakerSettings>()
            EnablePacemaker = Setting.simple false
            EnablePacemakerFailMidway = Setting.simple true
            QuitOutBehaviour = Setting.simple QuitOutBehaviour.SaveAndShow
            OnlySaveNewRecords = Setting.simple false
            SelectedMods = Setting.simple Map.empty

            OsuMount = Setting.simple None
            QuaverMount = Setting.simple None
            StepmaniaMount = Setting.simple None
            EtternaMount = Setting.simple None

            ChartSortMode = Setting.simple "title"
            ChartSortReverse = Setting.simple false
            ChartGroupMode = Setting.simple "pack"
            ChartGroupReverse = Setting.simple false
            ScoreSortMode = Setting.simple 0
            TreeShowGradesOnly = Setting.simple true
            TreeShowTimestamps = Setting.simple false
            TreeAlwaysShowCollections = Setting.simple false
            TreeShowNativeText = Setting.simple false
            Table = Content.Tables.SelectedId
            SuggestionsMinRate = Setting.rate 1.0f<rate>
            SuggestionsMaxRate = Setting.rate 1.5f<rate>
            SuggestionsEnableRates = Setting.simple true
            SuggestionsOnlyNew = Setting.simple true

            EnableExperiments = Setting.simple false
            EnableConsole = Setting.simple false
            Hotkeys = Dictionary<Hotkey, Bind>()
            GameplayBinds =
                [|
                    [| mk Keys.Left; mk Keys.Down; mk Keys.Right |]
                    [| mk Keys.Z; mk Keys.X; mk Keys.Period; mk Keys.Slash |]
                    [| mk Keys.Z; mk Keys.X; mk Keys.Space; mk Keys.Period; mk Keys.Slash |]
                    [|
                        mk Keys.Z
                        mk Keys.X
                        mk Keys.C
                        mk Keys.Comma
                        mk Keys.Period
                        mk Keys.Slash
                    |]
                    [|
                        mk Keys.Z
                        mk Keys.X
                        mk Keys.C
                        mk Keys.Space
                        mk Keys.Comma
                        mk Keys.Period
                        mk Keys.Slash
                    |]
                    [|
                        mk Keys.Z
                        mk Keys.X
                        mk Keys.C
                        mk Keys.V
                        mk Keys.Comma
                        mk Keys.Period
                        mk Keys.Slash
                        mk Keys.RightShift
                    |]
                    [|
                        mk Keys.Z
                        mk Keys.X
                        mk Keys.C
                        mk Keys.V
                        mk Keys.Space
                        mk Keys.Comma
                        mk Keys.Period
                        mk Keys.Slash
                        mk Keys.RightShift
                    |]
                    [|
                        mk Keys.CapsLock
                        mk Keys.Q
                        mk Keys.W
                        mk Keys.E
                        mk Keys.V
                        mk Keys.Space
                        mk Keys.K
                        mk Keys.L
                        mk Keys.Semicolon
                        mk Keys.Apostrophe
                    |]
                |]

            Preset1 = Setting.simple None
            Preset2 = Setting.simple None
            Preset3 = Setting.simple None
            SelectedPreset = Setting.simple None
            KeymodePreferredPresets = [| None; None; None; None; None; None; None; None |]

            VanishingNotes = Setting.simple true
            AutoCalibrateOffset = Setting.simple false
            ScoreGraphLineMode = Setting.simple ScoreGraphLineMode.Combo
            ScoreGraphLineColor = Setting.simple ScoreGraphLineColor.Lamp
            ScoreGraphLineOnTop = Setting.simple false
            ScoreGraphWindowBackground = Setting.simple false
            HoldToGiveUp = Setting.simple false
        }

    member this.GetPacemakerOptions() : PacemakerSettings =
        let pacemaker_options_key =
            match this.Ruleset.Value with
            | OsuAutomatic _ -> "osu"
            | FileId file_id -> file_id.Split('-').[0].Trim()

        if this.Pacemaker.ContainsKey(pacemaker_options_key) then
            this.Pacemaker.[pacemaker_options_key]
        else
            PacemakerSettings.Default

    member this.SavePacemakerOptions(options: PacemakerSettings) : unit =
        let pacemaker_options_key =
            match this.Ruleset.Value with
            | OsuAutomatic _ -> "osu"
            | FileId file_id -> file_id.Split('-').[0].Trim()

        this.Pacemaker.[pacemaker_options_key] <- options

    member this.CreatePreset(name: string) : Preset =
        {
            Name = name
            Mode = PresetMode.Autosave

            VisualOffset = this.VisualOffset.Value
            ScrollSpeed = this.ScrollSpeed.Value
            HitPosition = this.HitPosition.Value
            Upscroll = this.Upscroll.Value
            LaneCover = this.LaneCover.ToPreset
            Noteskin = this.Noteskin.Value
            HUD = this.SelectedHUD.Value
        }

    member this.UpdatePreset(preset: Preset) : Preset =
        { preset with
            VisualOffset = this.VisualOffset.Value
            ScrollSpeed = this.ScrollSpeed.Value
            HitPosition = this.HitPosition.Value
            Upscroll = this.Upscroll.Value
            LaneCover = this.LaneCover.ToPreset
            Noteskin = this.Noteskin.Value
            HUD = this.SelectedHUD.Value
        }

    member this.GetPreset(id: int) : Setting<Preset option> =
        [| this.Preset1; this.Preset2; this.Preset3 |].[id - 1]

    member this.LoadPreset(id: int) : string option =
        match this.SelectedPreset.Value with
        | None -> ()
        | Some i ->
            let setting = this.GetPreset(i)

            match setting.Value with
            | Some preset when preset.Mode = PresetMode.Autosave -> setting.Set(Some(this.UpdatePreset(preset)))
            | _ -> ()

        match this.GetPreset(id).Value with
        | Some loaded_preset ->
            this.SelectedPreset.Value <- Some id

            this.VisualOffset.Set(loaded_preset.VisualOffset)
            this.ScrollSpeed.Set(loaded_preset.ScrollSpeed)
            this.HitPosition.Set(loaded_preset.HitPosition)
            this.Upscroll.Set(loaded_preset.Upscroll)
            this.LaneCover.LoadPreset(loaded_preset.LaneCover)

            if Content.Skins.NoteskinExists(loaded_preset.Noteskin) then
                this.Noteskin.Set(loaded_preset.Noteskin)
            else
                Logging.Debug
                    "Noteskin '%s' used in this preset has been renamed or isn't available"
                    loaded_preset.Noteskin

            if Content.Skins.HUDExists(loaded_preset.HUD) then
                this.SelectedHUD.Set(loaded_preset.HUD)
            else
                Logging.Debug "HUD '%O' used in this preset has been renamed or isn't available" loaded_preset.HUD

            Some loaded_preset.Name
        | None -> None

    static member val private LastSeenKeymode: int option = None with get, set

    member this.HandleKeymodeChange(base_keys: int, mods: ModState) : unit =
        // todo: push down into Prelude
        let keys =
            if mods.ContainsKey("column_swap") then ColumnSwap.keys mods.["column_swap"] else base_keys

        if GameOptions.LastSeenKeymode <> Some keys then

            match this.KeymodePreferredPresets.[keys - 3] with
            | Some preference -> this.LoadPreset(preference) |> ignore
            | None -> ()

            GameOptions.LastSeenKeymode <- Some keys

[<AutoOpen>]
module StaticOptions =

    let mutable internal config: WindowSettings = Unchecked.defaultof<_>
    let mutable options: GameOptions = Unchecked.defaultof<_>

module Options =

    let private CONFIG_PATH = Path.GetFullPath("config.json")

    let EMBEDDED_LOCALES: Map<string, string> = Map.ofList [ "en_GB", "English" ]
    let mutable available_locales = Set.empty<string>

    let load_window_config (instance: int) () : WindowOptions =
        // Register decoding rules for Percyqaz.Flux config
        JSON.WithAutoCodec<FullscreenVideoMode>().WithAutoCodec<Bind>() |> ignore

        config <- load_important_json_file "Config" CONFIG_PATH true

        if config.WorkingDirectory <> "" then
            Directory.SetCurrentDirectory(config.WorkingDirectory)

        if instance > 0 then
            let new_path = (Directory.GetCurrentDirectory() + "-instance" + instance.ToString())
            Directory.CreateDirectory(new_path) |> ignore
            Directory.SetCurrentDirectory(new_path)
            Logging.Info "DEV MODE MULTIPLE INSTANCE: %s" (Directory.GetCurrentDirectory())

        config.ToOptions

    open System.Diagnostics

    let init () : unit =
        options <- load_important_json_file "Options" (Path.Combine(get_game_folder "Data", "options.json")) true
        options <- { options with Hotkeys = Hotkeys.init options.Hotkeys }

        let detect_locales () =
            let locale_dir_path =
                Path.Combine(Path.GetDirectoryName(Process.GetCurrentProcess().MainModule.FileName), "Locale")

            let locales =
                try
                    Directory.GetFiles(locale_dir_path)
                with :? DirectoryNotFoundException ->
                    [||]
                |> Seq.where(fun x -> Path.GetExtension(x).ToLower() = ".txt")
                |> Seq.map(fun x -> Path.GetFileNameWithoutExtension(x))

            available_locales <- Set.union (Set.ofSeq EMBEDDED_LOCALES.Keys) (Set.ofSeq locales)
            Logging.Debug "%i available locales" available_locales.Count

        let get_locale_file (id: string) =
            let locale_path =
                Path.Combine(
                    Path.GetDirectoryName(Process.GetCurrentProcess().MainModule.FileName),
                    "Locale",
                    id + ".txt"
                )

            if EMBEDDED_LOCALES.ContainsKey(id) then
                EmbeddedResource.GetLocale(id) |> Some
            elif File.Exists(locale_path) then
                File.OpenRead(locale_path) :> Stream |> Some
            else
                Logging.Error "Locale not found '%s': It is not built in and there is no file @ %s" id locale_path
                None

        Localisation.init(options.Language.Value, get_locale_file)
        detect_locales()

    let deinit () : unit =
        try
            save_important_json_file CONFIG_PATH config
            save_important_json_file (Path.Combine(get_game_folder "Data", "options.json")) options
        with err ->
            Logging.Critical "Failed to write options/config to file.\n%O" err
