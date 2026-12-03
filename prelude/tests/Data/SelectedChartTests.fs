namespace Prelude.Tests.Data

open System.IO
open NUnit.Framework
open Percyqaz.Common
open Percyqaz.Data.Sqlite
open Prelude
open Prelude.Charts
open Prelude.Data
open Prelude.Data.ChartDatabase
open Prelude.Data.Library
open Prelude.Data.Options
open Prelude.Data.UserDatabase
open Prelude.Mods
open Prelude.Skins.Noteskins
open Prelude.Tests.Helpers

type SelectedChartTestFramework(library: Library) =

    let mutable song_loading = false
    let song_loaded = Event<unit>()

    member val BackgroundLoads = CallbackCollector<string option>()
    member val SongLoads = CallbackCollector<_>()
    member val SongRates = CallbackCollector<Rate>()
    member val Rulesets = RulesetLibrary(Directory.CreateTempSubdirectory().FullName)

    member this.FinishLoadingSong() : unit =
        if not song_loading then
            failwith "Song was not loading!"

        song_loading <- false
        song_loaded.Trigger()

    member private this.BackgroundLoader: BackgroundLoader =
        { new BackgroundLoader with
            member _.LoadBackgroundAnyThread(path: string option) : unit = this.BackgroundLoads.Add(path)
        }

    member private this.SongLoader: SongLoader =
        { new SongLoader with
            member _.LoadSongGameThread
                (play_audio: bool, chart_meta: ChartMeta, chart: Chart, save_data: ChartSaveData, rate: Rate)
                : unit =
                song_loading <- true
                this.SongLoads.Add(play_audio, chart_meta, chart, save_data, rate)

            member _.SetRate(rate: Rate) : unit = this.SongRates.Add(rate)
            member _.OnLoaded = song_loaded.Publish
            member _.IsLoading = song_loading
        }

    member private this.GameState: GameState =
        { new GameState with
            member _.Library = library
            member _.Rulesets = this.Rulesets
            member _.NoteskinConfig = NoteskinConfig.Default
        }

    static member Create(library: Library) : _ * SelectedChart =
        let framework = SelectedChartTestFramework(library)
        framework.Rulesets.Load()
        framework, SelectedChart(framework.GameState, framework.BackgroundLoader, framework.SongLoader)

    static member Create(library: Library, chart_hash: string) : _ * SelectedChart =
        let framework = SelectedChartTestFramework(library)
        framework.Rulesets.Load()

        let instance =
            SelectedChart(framework.GameState, framework.BackgroundLoader, framework.SongLoader)

        let mutable second_wait_needed = true
        instance.OnChartChangeFailed.Add(fun () -> second_wait_needed <- false)

        instance.SelectStartupSong(chart_hash, 1.0f<rate>, Map.empty)
        instance.WaitOne()

        if second_wait_needed then
            instance.WaitOne()
            framework.FinishLoadingSong()

        framework.BackgroundLoads.Clear()
        framework.SongLoads.Clear()

        framework, instance


module SelectedChartTests =

    let create_empty_library (db: Database) : Library =
        {
            Charts = ChartDatabase.CreateFullyLoaded(db)
            UserData = UserDatabase.CreateFullyLoaded(db)
            Collections = Collections.Default
        }

    let create_one_song_library (db: Database) : Library =
        let library = create_empty_library(db)
        library.Charts.Import([ ChartFuzzer.GenerateImportChart(7, 123456) ])
        library

    let song_a = ChartFuzzer.GenerateImportChart(7, 111)
    let song_a_hash = song_a.Chart.Hash()

    let song_b = ChartFuzzer.GenerateImportChart(4, 222)
    let song_b_hash = song_b.Chart.Hash()

    let create_two_song_library (db: Database) : Library =
        let library = create_empty_library(db)
        library.Charts.Import([ song_a; song_b ])
        library

    [<Test>]
    let InitialState () =
        let db, conn = InMemoryDatabase.CreateIsolated()
        let library = create_empty_library(db)
        let _, instance = SelectedChartTestFramework.Create(library)

        Assert.AreEqual(None, instance.Selection())
        Assert.AreEqual(false, instance.Autoplay)
        Assert.AreEqual(1.0f<rate>, instance.Rate)
        Assert.AreEqual((Map.empty: ModState), instance.SelectedMods)
        Assert.AreEqual(None, instance.Info)

        conn.Dispose()

    [<Test>]
    let SelectStartupSong_ClearsBackground_WhenNoChartsInstalled () =
        let db, conn = InMemoryDatabase.CreateIsolated()
        let library = create_empty_library(db)
        let framework, instance = SelectedChartTestFramework.Create(library)

        Assert.False(framework.BackgroundLoads.Any())

        instance.SelectStartupSong("", 1.0f<rate>, Map.empty)

        Assert.AreEqual(None, instance.Selection())
        Assert.AreEqual(false, instance.Autoplay)
        Assert.AreEqual(1.0f<rate>, instance.Rate)
        Assert.AreEqual((Map.empty: ModState), instance.SelectedMods)

        Assert.AreEqual(1, framework.BackgroundLoads.Count)
        Assert.AreEqual(None, framework.BackgroundLoads.Latest)

        conn.Dispose()

    [<Test>]
    let SelectStartupSong_ClampsRate () =
        let db, conn = InMemoryDatabase.CreateIsolated()
        let library = create_empty_library(db)
        let _, instance = SelectedChartTestFramework.Create(library)

        instance.SelectStartupSong("", 5.0f<rate>, Map.empty)
        Assert.AreNotEqual(5.0f<rate>, instance.Rate)
        Assert.AreEqual(HIGHEST_SUPPORTED_RATE, instance.Rate)

        instance.SelectStartupSong("", -1.0f<rate>, Map.empty)
        Assert.AreNotEqual(-1.0f<rate>, instance.Rate)
        Assert.AreEqual(LOWEST_SUPPORTED_RATE, instance.Rate)

        conn.Dispose()

    [<Test>]
    let SelectStartupSong_SelectsRandomSong_WhenSongNotFound () =
        let db, conn = InMemoryDatabase.CreateIsolated()
        let library = create_one_song_library(db)
        let _, instance = SelectedChartTestFramework.Create(library)

        instance.SelectStartupSong("", 1.1f<rate>, Map.empty)

        Assert.AreNotEqual(None, instance.Selection())
        Assert.AreEqual(1.1f<rate>, instance.Rate)
        Assert.AreEqual((Map.empty: ModState), instance.SelectedMods)

        conn.Dispose()

    [<Test>]
    let SelectStartupSong_LoadingStages () =
        let db, conn = InMemoryDatabase.CreateIsolated()
        let library = create_one_song_library(db)
        let framework, instance = SelectedChartTestFramework.Create(library)

        Assert.AreEqual(None, instance.Selection())

        // Immediately after: SelectedChart knows what chart is requested, but not loaded
        instance.SelectStartupSong("", 1.1f<rate>, Map.empty)
        Assert.AreNotEqual(None, instance.Selection())
        Assert.AreEqual(None, instance.Info)
        Assert.False(framework.SongLoads.Any())

        // Next: background thread loads Chart + SaveData, loads song
        instance.WaitOne()
        Assert.AreNotEqual(None, instance.Selection())
        Assert.AreEqual(None, instance.Info)
        Assert.AreEqual(1, framework.SongLoads.Count)
        Assert.AreEqual(1, framework.BackgroundLoads.Count)

        // Next: background thread loads everything else, making LoadedInfo available
        instance.WaitOne()
        Assert.AreNotEqual(None, instance.Selection())
        Assert.AreNotEqual(None, instance.Info)
        Assert.AreEqual(1, framework.SongLoads.Count)
        Assert.AreEqual(1, framework.BackgroundLoads.Count)

        conn.Dispose()

    [<Test>]
    let Change_LoadingStages () =
        let db, conn = InMemoryDatabase.CreateIsolated()
        let library = create_two_song_library(db)
        let framework, instance = SelectedChartTestFramework.Create(library, song_a_hash)

        // Immediately after: SelectedChart knows what chart is requested, but not loaded
        instance.Change(library.Charts.GetChartMeta(song_b_hash).Value, LibraryContext.None, true)
        Assert.AreNotEqual(None, instance.Selection())
        Assert.AreEqual(None, instance.Info)
        Assert.False(framework.SongLoads.Any())

        // Next: background thread loads Chart + SaveData, loads song
        instance.WaitOne()
        Assert.AreNotEqual(None, instance.Selection())
        Assert.AreEqual(None, instance.Info)
        Assert.True(framework.SongLoads.Any())
        Assert.True(framework.BackgroundLoads.Any())

        // Next: background thread loads everything else, making LoadedInfo available
        instance.WaitOne()
        Assert.AreNotEqual(None, instance.Selection())
        Assert.AreNotEqual(None, instance.Info)
        Assert.True(framework.SongLoads.Any())
        Assert.True(framework.BackgroundLoads.Any())

        conn.Dispose()

    [<Test>]
    let Change_FailedChartStages () =
        let db, conn = InMemoryDatabase.CreateIsolated()
        let library = create_two_song_library(db)
        let framework, instance = SelectedChartTestFramework.Create(library, song_a_hash)

        let chart_meta = library.Charts.GetChartMeta(song_b_hash).Value
        library.Charts.Delete(chart_meta)
        let fails = instance.OnChartChangeFailed.Collect()

        // Immediately after: Same as normal loading stage
        instance.Change(chart_meta, LibraryContext.None, true)
        Assert.AreEqual(Some chart_meta, instance.Selection() |> Option.map _.ChartMeta)
        Assert.AreEqual(None, instance.Info)
        Assert.False(fails.Any())

        // Next: Load fails, fail event triggers
        instance.WaitOne()
        Assert.AreEqual(None, instance.Info)
        Assert.True(fails.Any())
        Assert.True(framework.BackgroundLoads.Any())
        Assert.AreEqual(None, framework.BackgroundLoads.Latest)

        conn.Dispose()

    [<Test>]
    let Change_AppliesPlaylistInfo_SetRateAndMods_UpdatesPlaylistInfo () =
        let db, conn = InMemoryDatabase.CreateIsolated()
        let library = create_two_song_library(db)
        let _, instance = SelectedChartTestFramework.Create(library, song_a_hash)

        let playlist_info: PlaylistEntryInfo =
            { Mods = Setting.simple Map.empty; Rate = Setting.rate 1.2f<rate> }

        let playlist_ctx = LibraryContext.Playlist(0, "playlist_example", playlist_info)

        let mods = ModState.cycle_fd "mirror" Map.empty

        instance.Change(library.Charts.GetChartMeta(song_b_hash).Value, playlist_ctx, false)
        Assert.AreEqual(1.2f<rate>, instance.Rate)
        instance.WaitOne()
        instance.WaitOne()

        instance.SetRateAndMods(1.25f<rate>, mods)
        Assert.AreEqual(1.25f<rate>, playlist_info.Rate.Value)
        Assert.AreEqual(mods, playlist_info.Mods.Value)

        conn.Dispose()

    [<Test>]
    let Change_EventsUninterrupted_SongAfter () =
        let db, conn = InMemoryDatabase.CreateIsolated()
        let library = create_two_song_library(db)
        let framework, instance = SelectedChartTestFramework.Create(library, song_a_hash)

        let changes_started = instance.OnChartChangeStarted.Collect()
        let changes_finished = instance.OnChartChangeFinished.Collect()
        let updates = instance.OnChartUpdateFinished.Collect()

        let mutable without_song_event = false
        let mutable with_song_event = false

        Assert.False(changes_started.Any())

        instance.Change(library.Charts.GetChartMeta(song_b_hash).Value, LibraryContext.None, true)
        instance.WhenLoaded(fun _ -> without_song_event <- true)
        instance.WhenLoadedWithSong(fun _ -> with_song_event <- true)
        Assert.True(changes_started.Any())
        Assert.False(changes_finished.Any())
        Assert.False(updates.Any())
        Assert.False(without_song_event)
        Assert.False(with_song_event)

        instance.WaitOne()
        Assert.False(changes_finished.Any())
        Assert.False(updates.Any())
        Assert.False(without_song_event)
        Assert.False(with_song_event)

        instance.WaitOne()
        Assert.True(changes_finished.Any())
        Assert.True(updates.Any())
        Assert.True(without_song_event)
        Assert.False(with_song_event)

        framework.FinishLoadingSong()
        Assert.True(with_song_event)

        conn.Dispose()

    [<Test>]
    let Change_EventsUninterrupted_SongBefore () =
        let db, conn = InMemoryDatabase.CreateIsolated()
        let library = create_two_song_library(db)
        let framework, instance = SelectedChartTestFramework.Create(library, song_a_hash)

        let changes_started = instance.OnChartChangeStarted.Collect()
        let changes_finished = instance.OnChartChangeFinished.Collect()
        let updates = instance.OnChartUpdateFinished.Collect()

        let mutable without_song_event = false
        let mutable with_song_event = false

        Assert.False(changes_started.Any())

        instance.Change(library.Charts.GetChartMeta(song_b_hash).Value, LibraryContext.None, true)
        instance.WhenLoaded(fun _ -> without_song_event <- true)
        instance.WhenLoadedWithSong(fun _ -> with_song_event <- true)
        Assert.True(changes_started.Any())
        Assert.False(changes_finished.Any())
        Assert.False(updates.Any())
        Assert.False(without_song_event)
        Assert.False(with_song_event)

        instance.WaitOne()
        Assert.False(changes_finished.Any())
        Assert.False(updates.Any())
        Assert.False(without_song_event)
        Assert.False(with_song_event)
        framework.FinishLoadingSong()

        instance.WaitOne()
        Assert.True(changes_finished.Any())
        Assert.True(updates.Any())
        Assert.True(without_song_event)
        Assert.True(with_song_event)

        conn.Dispose()

    [<Test>]
    let SetRate_EventsInterrupted_Immediate () =
        let db, conn = InMemoryDatabase.CreateIsolated()
        let library = create_two_song_library(db)
        let framework, instance = SelectedChartTestFramework.Create(library, song_a_hash)

        let changes_started = instance.OnChartChangeStarted.Collect()
        let changes_finished = instance.OnChartChangeFinished.Collect()
        let updates = instance.OnChartUpdateFinished.Collect()

        let mutable without_song_event = None
        let mutable with_song_event = None

        Assert.False(changes_started.Any())

        instance.Change(library.Charts.GetChartMeta(song_b_hash).Value, LibraryContext.None, true)
        instance.WhenLoaded(fun info -> without_song_event <- Some info)
        instance.WhenLoadedWithSong(fun info -> with_song_event <- Some info)
        Assert.True(changes_started.Any())
        Assert.False(changes_finished.Any())
        Assert.False(updates.Any())
        Assert.False(without_song_event.IsSome)
        Assert.False(with_song_event.IsSome)

        instance.SetRate(1.25f<rate>)
        Assert.False(changes_finished.Any())
        Assert.False(updates.Any())
        Assert.False(without_song_event.IsSome)
        Assert.False(with_song_event.IsSome)

        instance.WaitOne()
        Assert.False(changes_finished.Any())
        Assert.False(updates.Any())
        Assert.False(without_song_event.IsSome)
        Assert.False(with_song_event.IsSome)
        framework.FinishLoadingSong()

        instance.WaitOne()
        Assert.True(changes_finished.Any())
        Assert.True(updates.Any())
        Assert.True(without_song_event.IsSome)
        Assert.True(with_song_event.IsSome)
        Assert.True(with_song_event.Value.Rate = 1.25f<rate>)

        conn.Dispose()

    [<Test>]
    let SetRate_EventsInterrupted_AfterOne () =
        let db, conn = InMemoryDatabase.CreateIsolated()
        let library = create_two_song_library(db)
        let framework, instance = SelectedChartTestFramework.Create(library, song_a_hash)

        let changes_started = instance.OnChartChangeStarted.Collect()
        let changes_finished = instance.OnChartChangeFinished.Collect()
        let updates = instance.OnChartUpdateFinished.Collect()

        let mutable without_song_event = None
        let mutable with_song_event = None

        Assert.False(changes_started.Any())

        instance.Change(library.Charts.GetChartMeta(song_b_hash).Value, LibraryContext.None, true)
        instance.WhenLoaded(fun info -> without_song_event <- Some info)
        instance.WhenLoadedWithSong(fun info -> with_song_event <- Some info)
        Assert.True(changes_started.Any())
        Assert.False(changes_finished.Any())
        Assert.False(updates.Any())
        Assert.False(without_song_event.IsSome)
        Assert.False(with_song_event.IsSome)

        instance.WaitOne()
        instance.SetRate(1.25f<rate>)
        Assert.False(changes_finished.Any())
        Assert.False(updates.Any())
        Assert.False(without_song_event.IsSome)
        Assert.False(with_song_event.IsSome)
        framework.FinishLoadingSong()

        instance.WaitOne()
        Assert.False(changes_finished.Any())
        Assert.False(updates.Any())
        Assert.False(without_song_event.IsSome)
        Assert.False(with_song_event.IsSome)

        instance.WaitOne()
        Assert.True(changes_finished.Any())
        Assert.True(updates.Any())
        Assert.True(without_song_event.IsSome)
        Assert.True(with_song_event.IsSome)
        Assert.True(with_song_event.Value.Rate = 1.25f<rate>)

        conn.Dispose()

    [<Test>]
    let SetRate_TriggersUpdate_And_SongRateChange () =
        let db, conn = InMemoryDatabase.CreateIsolated()
        let library = create_two_song_library(db)
        let framework, instance = SelectedChartTestFramework.Create(library, song_a_hash)

        let updates = instance.OnChartUpdateFinished.Collect()

        Assert.False(framework.SongRates.Any())
        Assert.False(instance.Info.Value.Rate = 1.3f<rate>)

        instance.SetRate(1.3f<rate>)
        instance.WaitOne()
        Assert.True(updates.Any())
        Assert.True(framework.SongRates.Any())
        Assert.AreEqual(1.3f<rate>, framework.SongRates.Latest)
        Assert.AreEqual(1.3f<rate>, instance.Info.Value.Rate)

        conn.Dispose()
