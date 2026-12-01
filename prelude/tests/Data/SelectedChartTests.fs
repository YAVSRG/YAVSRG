namespace Prelude.Tests.Data

open NUnit.Framework
open Percyqaz.Data.Sqlite
open Prelude
open Prelude.Charts
open Prelude.Data
open Prelude.Data.ChartDatabase
open Prelude.Data.Library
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
            member this.OnLoaded = song_loaded.Publish
            member this.IsLoading = song_loading
        }

    member private this.GameState: GameState =
        { new GameState with
            member this.Library = library
            member this.Rulesets = failwith "Not used by SelectedChart"
            member this.NoteskinConfig = NoteskinConfig.Default
        }

    static member Create(library: Library) : _ * SelectedChart =
        let framework = SelectedChartTestFramework(library)
        framework, SelectedChart(framework.GameState, framework.BackgroundLoader, framework.SongLoader)

module SelectedChartTests =

    let create_empty_library (db: Database) : Library =
        {
            Charts = ChartDatabase.CreateFullyLoaded(db)
            UserData = UserDatabase.CreateFullyLoaded(db)
            Collections = Collections.Default
        }

    [<Test>]
    let InitialState () =
        let db, conn = InMemoryDatabase.CreateIsolated()
        let library = create_empty_library(db)
        let _, instance = SelectedChartTestFramework.Create(library)

        Assert.AreEqual(None, instance.CACHE_DATA)
        Assert.AreEqual(false, instance.Autoplay)
        Assert.AreEqual(1.0f<rate>, instance.Rate)
        Assert.AreEqual((Map.empty: ModState), instance.SelectedMods)

        instance.IfExists(fun arg -> Assert.Fail(sprintf "this should not fire: %A" arg))
        instance.IfLoaded(fun arg -> Assert.Fail(sprintf "this should not fire: %A" arg))

        conn.Dispose()
