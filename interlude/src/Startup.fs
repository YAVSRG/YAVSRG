namespace Interlude.UI

open Percyqaz.Common
open Percyqaz.Flux.Audio
open Percyqaz.Flux.Windowing
open Prelude
open Prelude.Charts
open Prelude.Web.Requests
open Prelude.State
open Prelude.State.Localisation
open Prelude.State.ChartDatabase
open Prelude.State.UserDatabase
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

type FluxSongLoader() =

    interface SongLoader with
        override this.LoadSongGameThread
            (play_audio: bool, chart_meta: ChartMeta, chart: Chart, save_data: ChartSaveData, rate: Rate)
            : unit =
            let after_load =
                if play_audio then
                    if Screen.current_type = ScreenType.MainMenu then
                        SongLoadAction.PlayFromBeginning
                    else
                        SongLoadAction.PlayFromPreview
                else
                    SongLoadAction.Wait

            Song.LoadSong(
                {
                    Path = chart_meta.Audio.Path
                    AfterLoad = after_load
                    PreviewPoint = chart_meta.PreviewTime
                    LastNote = chart.LastNote
                    LocalOffset = save_data.Offset
                },
                rate
            )

        override this.SetRate(rate: Rate) : unit = Song.SetRate(rate)

        override this.IsLoading = Song.IsLoading
        override this.OnLoaded = Song.OnLoaded

type FluxBackgroundLoader() =
    interface BackgroundLoader with
        override this.LoadBackgroundAnyThread(path: string option) : unit = Background.load(path)

type OnlineLeaderboardNetwork() =
    interface LeaderboardNetwork with
        member this.IsLoggedIn = Network.status = Network.Status.LoggedIn

        member this.GetOnlineScores(chart_id: string, callback: LeaderboardScore array option -> unit) : Async<unit> =
            Charts.Scores.Leaderboard.get_async(chart_id, fun reply -> reply |> Option.map _.Scores |> callback)

        member this.TrySubmitScore(score_info: ScoreInfo) : unit = Gameplay.upload_score(score_info)
        member this.OnLeaderboardRankChanged = Gameplay.leaderboard_rank_changed

module Startup =

    let mutable private deinit_required = false
    let mutable private deinit_once = false

    let loading_screen_init (instance: int) : unit =
        Game.LoadData(
            options.CurrentChart.Value,
            options.SelectedMods.Value,
            FluxBackgroundLoader(),
            FluxSongLoader(),
            OnlineLeaderboardNetwork()
        )

        Printerlude.init(instance)
        StatsSync.init()
        Game.SelectedChart.OnKeymodeChanged.Add(options.HandleKeymodeChange)
        Mounts.init()
        Network.init()
        NetworkEvents.disconnected.Add(fun reason -> Notifications.Error(%"notification.network.disconnected", reason))

        NetworkEvents.registration_failed.Add(fun reason ->
            Notifications.Error(%"notification.network.registrationfailed", reason)
        )

        DiscordRPC.init()
        Updates.check_for_updates()
        WindowThread.on_file_drop.Add(FileDrop.handle_many)
        deinit_required <- true

    let post_window_init (instance: int) : Screen.ScreenRoot =
        Options.init()
        Themes.init()
        Game.Init()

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
        Gameplay.retry <- fun () -> Game.SelectedChart.IfLoaded(LevelSelect.play)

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
                match Game.SelectedChart.Selection() with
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
