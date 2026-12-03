namespace Interlude.UI

open Percyqaz.Common
open Percyqaz.Flux.Audio
open Percyqaz.Flux.Windowing
open Prelude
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

        SelectedChart <- new SelectedChart(Game, FluxBackgroundLoader(), FluxSongLoader())
        SelectedChart.OnKeymodeChanged.Add(options.HandleKeymodeChange)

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
        if not deinit_once then
            deinit_once <- true

            if deinit_required then
                match SelectedChart.Selection() with
                | None -> ()
                | Some selected ->
                    options.CurrentChart.Set(selected.ChartMeta.Hash)
                    options.SelectedMods.Set(selected.SelectedMods)

                Game.Deinit()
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
