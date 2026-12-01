namespace Interlude.UI

open Percyqaz.Common
open Percyqaz.Flux.Audio
open Percyqaz.Flux.Windowing
open Prelude
open Prelude.Mods
open Prelude.Data
open Interlude
open Interlude.Options
open Interlude.Content
open Interlude.Features.Gameplay
open Interlude.Features.MainMenu
open Interlude.Features.Mounts
open Interlude.Features.LevelSelect
open Interlude.Features.Multiplayer
open Interlude.Features.Printerlude
open Interlude.Features.Import
open Interlude.Features.Toolbar
open Interlude.Features.Online
open Interlude.Features.Stats
open Interlude.Features.Skins

module Startup =

    let mutable private deinit_required = false
    let mutable private deinit_once = false

    let loading_screen_init (instance: int) : unit =
        Game.LoadData()
        Printerlude.init(instance)
        StatsSync.init()
        SelectedChart.SelectStartupSong(options.CurrentChart.Value, 1.0f<rate>, options.SelectedMods.Value)
        Mounts.init()
        Network.init()
        DiscordRPC.init()
        Updates.check_for_updates()
        WindowThread.on_file_drop.Add(FileDrop.handle_many)
        deinit_required <- true

    let post_window_init (instance: int) : Screen.ScreenRoot =
        Options.init()
        Themes.init()
        Game.Init()

        let options_dep =
            { new OptionsDependency with
                override this.HandleKeymodeChange(original_chart_keys: int, mods: ModState) : unit =
                    options.HandleKeymodeChange(original_chart_keys, mods)
            }

        SelectedChart <- new SelectedChart(Game, options_dep, FluxBackgroundLoader(), FluxSongLoader())

        Screen.init
            [|
                LoadingScreen(fun () -> loading_screen_init(instance))
                MainMenuScreen()
                LobbyScreen()
                LevelSelectScreen()
            |]

        Audio.change_volume(options.AudioVolume.Value, options.AudioVolume.Value)
        Song.DownRatesChangePitch <- options.AudioPitchRatesDown.Value
        Song.UpRatesChangePitch <- options.AudioPitchRatesUp.Value

        Gameplay.watch_replay <- LevelSelect.watch_replay
        Gameplay.continue_endless_mode <- LevelSelect.continue_endless_mode
        Gameplay.retry <- fun () -> SelectedChart.IfLoaded(LevelSelect.play)

        SkinHotReload.init SelectSkinsPage EditNoteskin.EditNoteskinPage

        Screen.ScreenRoot(Toolbar())

    type ShutdownType =
        | Normal
        | InternalCrash
        | ExternalCrash

    let deinit (shutdown_type: ShutdownType) (show_crash_splash: unit -> unit) : unit =
        if deinit_once then
            ()
        else
            deinit_once <- true

            if deinit_required then
                Game.Deinit()
                SelectedChart.CACHE_DATA |> Option.iter(fun cc -> options.CurrentChart.Set(cc.Hash))
                options.SelectedMods.Set(SelectedChart.SelectedMods)
                Options.deinit()
                Network.deinit()
                Printerlude.deinit()
                DiscordRPC.deinit()

            match shutdown_type with
            | Normal -> Logging.Info("Thank you for playing")
            | InternalCrash ->
                show_crash_splash()
                Logging.Shutdown()
                Option.iter open_directory Logging.LogFile
            | ExternalCrash ->
                show_crash_splash()
                Logging.Critical("The game was abnormally force-quit, but was able to shut down correctly")
                Logging.Shutdown()
