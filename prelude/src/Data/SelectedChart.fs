namespace Prelude.Data

open Percyqaz.Common
open Percyqaz.Common.Async
open Prelude
open Prelude.Charts
open Prelude.Mods
open Prelude.Calculator
open Prelude.Calculator.Patterns
open Prelude.Skins.Noteskins
open Prelude.Data.UserDatabase
open Prelude.Data.Library
open Prelude.Data

type SelectedChartInfo =
    {
        ChartMeta: ChartMeta
        LibraryContext: LibraryContext

        SelectedMods: ModState
        Rate: Rate
        ColorConfig: ColorConfig
    }

type LoadedChartInfo =
    {
        // Synchronously known
        ChartMeta: ChartMeta
        LibraryContext: LibraryContext

        // vv Recalculated on change of: chart
        Chart: Chart
        SaveData: ChartSaveData

        // vv Recalculated on change of: chart, mods
        SelectedMods: ModState
        WithMods: ModdedChart

        // vv Recalculated on change of: chart, mods, rate
        Rate: Rate
        Difficulty: Difficulty
        Patterns: PatternReport

        // vv Recalculated on change of: chart, mods, noteskin colors
        ColorConfig: ColorConfig
        WithColors: ColoredChart
    }

    member this.ModsApplied = this.WithMods.ModsApplied

type BackgroundLoader =
    abstract member LoadBackgroundAnyThread: path: string option -> unit

type SongLoader =
    abstract member LoadSongGameThread:
        play_audio: bool * chart_meta: ChartMeta * chart: Chart * save_data: ChartSaveData * rate: Rate -> unit

    abstract member SetRate: Rate -> unit
    abstract member IsLoading: bool
    abstract member OnLoaded: IEvent<unit>

type private LoadRequest =
    | Load of info: SelectedChartInfo * play_audio: bool
    | Update of info: SelectedChartInfo * current: LoadedChartInfo

type SelectedChart(game_state: GameState, background_loader: BackgroundLoader, song_loader: SongLoader) =

    // Synchronous data: Known instantly after user's choice
    let mutable selected_chart_meta: ChartMeta option = None
    let mutable library_ctx = LibraryContext.None
    let mutable auto_play_audio: bool = false
    let rate = Setting.rate 1.0f<rate>
    let selected_mods = Setting.simple Map.empty

    // Asynchronous data: Loaded in a background thread
    let mutable loaded_info: LoadedChartInfo option = None

    let mutable on_load_succeeded: (bool * (LoadedChartInfo -> unit)) list = []
    let mutable on_song_load_succeeded: (LoadedChartInfo -> unit) list = []

    let keymode_changed = Event<int>()
    let chart_change_started = Event<SelectedChartInfo>()
    let chart_change_finished = Event<LoadedChartInfo>()
    let chart_change_failed = Event<unit>()
    let chart_updated = Event<LoadedChartInfo>()

    let chart_loader =
        { new CancelQueueSeq<LoadRequest, unit -> unit>() with
            override this.Process(req: LoadRequest) : (unit -> unit) seq =

                let inline handle_load_actions (loaded_info: LoadedChartInfo) =
                    if not song_loader.IsLoading then
                        for _, action in on_load_succeeded do
                            action(loaded_info)
                    else
                        on_song_load_succeeded <-
                            on_load_succeeded
                            |> List.choose(
                                function
                                | true, action -> Some action
                                | false, action ->
                                    action(loaded_info)
                                    None
                            )

                    on_load_succeeded <- []

                match req with
                | Load(info, play_audio) ->
                    seq {
                        match game_state.Library.Charts.GetChart(info.ChartMeta.Hash) with
                        | Error reason ->

                            Logging.Error "Couldn't load chart: %s" reason
                            background_loader.LoadBackgroundAnyThread(None)

                            yield
                                fun () ->
                                    on_load_succeeded <- []
                                    on_song_load_succeeded <- []
                                    chart_change_failed.Trigger()
                        | Ok chart ->

                        background_loader.LoadBackgroundAnyThread(info.ChartMeta.Background.Path)
                        let save_data = game_state.Library.UserData.GetChartData(info.ChartMeta.Hash)

                        yield
                            fun () ->
                                song_loader.LoadSongGameThread(play_audio, info.ChartMeta, chart, save_data, info.Rate)
                        // if chart is loaded we can safely restart from this point for different rates and mods

                        let with_mods = ModState.apply info.SelectedMods chart
                        let with_colors = NoteColors.apply info.ColorConfig with_mods
                        let difficulty = Difficulty.calculate(info.Rate, with_mods.ToNoteData())
                        let patterns = PatternReport.from_chart(difficulty, with_mods.AsChart)

                        yield
                            fun () ->
                                loaded_info <-
                                    Some
                                        {
                                            ChartMeta = info.ChartMeta
                                            LibraryContext = info.LibraryContext
                                            Chart = chart
                                            SaveData = save_data
                                            SelectedMods = info.SelectedMods
                                            WithMods = with_mods
                                            Rate = info.Rate
                                            Difficulty = difficulty
                                            Patterns = patterns
                                            ColorConfig = info.ColorConfig
                                            WithColors = with_colors
                                        }

                                chart_change_finished.Trigger(loaded_info.Value)
                                chart_updated.Trigger(loaded_info.Value)
                                handle_load_actions(loaded_info.Value)
                    }
                | Update(info, existing_data) ->
                    seq {
                        assert (info.ChartMeta = existing_data.ChartMeta)

                        let mutable with_mods = existing_data.WithMods
                        let mutable difficulty = existing_data.Difficulty
                        let mutable patterns = existing_data.Patterns
                        let mutable with_colors = existing_data.WithColors

                        let mods_changed = info.SelectedMods <> existing_data.SelectedMods
                        let rate_changed = info.Rate <> existing_data.Rate
                        let colors_changed = info.ColorConfig <> existing_data.ColorConfig

                        if mods_changed then
                            Logging.Debug "Recalculating mods for '%s'" info.ChartMeta.Title
                            with_mods <- ModState.apply info.SelectedMods existing_data.Chart

                        if mods_changed || rate_changed then
                            Logging.Debug "Recalculating difficulty, patterns for '%s'" info.ChartMeta.Title
                            difficulty <- Difficulty.calculate(info.Rate, with_mods.ToNoteData())
                            patterns <- PatternReport.from_chart(difficulty, with_mods.AsChart)

                        if mods_changed || colors_changed then
                            Logging.Debug "Recalculating colors for '%s'" info.ChartMeta.Title
                            with_colors <- NoteColors.apply info.ColorConfig with_mods

                        yield
                            fun () ->
                                loaded_info <-
                                    Some
                                        {
                                            ChartMeta = existing_data.ChartMeta
                                            LibraryContext = existing_data.LibraryContext
                                            Chart = existing_data.Chart
                                            SaveData = existing_data.SaveData
                                            SelectedMods = info.SelectedMods
                                            WithMods = with_mods
                                            Rate = info.Rate
                                            Difficulty = difficulty
                                            Patterns = patterns
                                            ColorConfig = info.ColorConfig
                                            WithColors = with_colors
                                        }

                                chart_updated.Trigger(loaded_info.Value)
                                handle_load_actions(loaded_info.Value)
                    }

            override this.Handle(action: unit -> unit) : unit = action()
        }

    let trigger_update () : unit =
        if selected_chart_meta.IsSome then
            let info: SelectedChartInfo =
                {
                    ChartMeta = selected_chart_meta.Value
                    LibraryContext = library_ctx
                    SelectedMods = selected_mods.Value
                    Rate = rate.Value
                    ColorConfig = game_state.NoteskinConfig.NoteColors
                }

            match loaded_info with
            | Some existing_data ->
                loaded_info <- None
                chart_loader.Request(Update(info, existing_data))
            | None -> chart_loader.Request(Load(info, auto_play_audio))

    let collections_on_rate_changed (library_ctx: LibraryContext) (v: Rate) : unit =
        match library_ctx with
        | LibraryContext.Playlist(_, _, d) -> d.Rate.Value <- v
        | _ -> ()

    let collections_on_mods_changed (library_ctx: LibraryContext) (mods: ModState) : unit =
        match library_ctx with
        | LibraryContext.Playlist(_, _, d) -> d.Mods.Value <- mods
        | _ -> ()

    let collections_on_chart_changed
        (library_ctx: LibraryContext)
        (rate: Setting.Bounded<Rate>)
        (mods: Setting<ModState>)
        : unit =
        match library_ctx with
        | LibraryContext.Playlist(_, _, d) ->
            rate.Value <- d.Rate.Value
            mods.Value <- d.Mods.Value
        | _ -> ()

    let mutable last_seen_keymode: int option = None

    let check_keymode_changed (original_keys: int, mods: ModState) : unit =
        let keys =
            match mods.TryFind("column_swap") with
            | Some enabled_data -> ColumnSwap.keys enabled_data
            | None -> original_keys

        if Some keys <> last_seen_keymode then
            keymode_changed.Trigger(keys)
            last_seen_keymode <- Some keys

    let selection_info () : SelectedChartInfo option =
        match selected_chart_meta with
        | None -> None
        | Some chart_meta ->
            Some
                {
                    ChartMeta = chart_meta
                    LibraryContext = library_ctx
                    Rate = rate.Value
                    SelectedMods = selected_mods.Value
                    ColorConfig = game_state.NoteskinConfig.NoteColors
                }

    do
        song_loader.OnLoaded.Add(fun () ->
            match loaded_info with
            | Some info ->
                for action in on_song_load_succeeded do
                    action(info)
            | None -> ()

            on_song_load_succeeded <- []
        )

    member val Autoplay = false with get, set

    member this.CACHE_DATA = selected_chart_meta

    member this.CHART = loaded_info |> Option.map _.Chart
    // can be set, certain collection operations will update the context of the selected chart for correctness
    member this.LIBRARY_CTX
        with get (): LibraryContext = library_ctx
        and set (v: LibraryContext) = library_ctx <- v

    member this.SAVE_DATA = loaded_info |> Option.map _.SaveData

    member this.Keymode() : Keymode =
        match selected_chart_meta with
        | Some chart_meta -> chart_meta.Keys |> enum
        | None -> Keymode.``4K``

    member this.Rate = rate.Value
    member this.SelectedMods = selected_mods.Value

    member internal this.SetRateNoUpdate(new_rate: Rate) : unit = rate.Set(new_rate)

    member internal this.SetModsNoUpdate(new_mods: ModState) : unit = selected_mods.Set(new_mods)

    member this.SetRate(new_rate: Rate) : unit =
        this.SetRateNoUpdate(new_rate)

        match selection_info() with
        | None -> ()
        | Some info ->
            collections_on_rate_changed info.LibraryContext rate.Value
            song_loader.SetRate(rate.Value)
            trigger_update()

    member this.RateAsSetting: Setting.Bounded<Rate> =
        Setting.make this.SetRate this.get_Rate |> Setting.bound(LOWEST_SUPPORTED_RATE, HIGHEST_SUPPORTED_RATE)

    member this.SetMods(new_mods: ModState) : unit =
        this.SetModsNoUpdate(new_mods)

        match selection_info() with
        | None -> ()
        | Some info ->
            collections_on_mods_changed info.LibraryContext selected_mods.Value
            check_keymode_changed(info.ChartMeta.Keys, selected_mods.Value)
            trigger_update()

    member this.SetRateAndMods(rate: Rate, mods: ModState) : unit =
        this.SetRateNoUpdate(rate)
        this.SetModsNoUpdate(mods)

        match selection_info() with
        | None -> ()
        | Some info ->
            collections_on_rate_changed info.LibraryContext rate
            song_loader.SetRate(rate)

            collections_on_mods_changed info.LibraryContext mods
            check_keymode_changed(info.ChartMeta.Keys, selected_mods.Value)

            trigger_update()

    member this.Change(chart_meta: ChartMeta, ctx: LibraryContext, _auto_play_audio: bool) : unit =
        // todo: show a one-time warning if chart loading takes over 1 second
        selected_chart_meta <- Some chart_meta
        library_ctx <- ctx
        auto_play_audio <- _auto_play_audio

        loaded_info <- None
        let info = selection_info().Value

        chart_change_started.Trigger(info)
        collections_on_chart_changed library_ctx rate selected_mods
        check_keymode_changed(chart_meta.Keys, selected_mods.Value)

        on_song_load_succeeded <- []

        chart_loader.Request(Load(info, auto_play_audio))

    member this.Change(chart_meta: ChartMeta, ctx: LibraryContext, auto_play_audio: bool, rate: Rate) : unit =
        this.SetRateNoUpdate(rate)
        this.Change(chart_meta, ctx, auto_play_audio)

    member this.Change
        (chart_meta: ChartMeta, ctx: LibraryContext, auto_play_audio: bool, rate: Rate, mods: ModState)
        : unit =
        this.SetModsNoUpdate(mods)
        this.Change(chart_meta, ctx, auto_play_audio, rate)

    member this.Recolor() : unit = trigger_update()

    member this.Selected() : SelectedChartInfo option = selection_info()

    member this.Info: LoadedChartInfo option = loaded_info

    member this.IfLoaded(action: LoadedChartInfo -> unit) : unit =
        match loaded_info with
        | Some info -> action info
        | None -> ()

    member private this.WhenLoaded(action: LoadedChartInfo -> unit, also_require_song: bool) : unit =
        match loaded_info with
        | Some info -> action info
        | None -> on_load_succeeded <- (also_require_song, action) :: on_load_succeeded

    member this.WhenLoaded(action: LoadedChartInfo -> unit) : unit = this.WhenLoaded(action, false)

    member this.WhenLoadedWithSong(action: LoadedChartInfo -> unit) : unit = this.WhenLoaded(action, true)

    member this.OnChartChangeStarted = chart_change_started.Publish
    member this.OnChartChangeFinished = chart_change_finished.Publish
    member this.OnChartChangeFailed = chart_change_failed.Publish
    member this.OnChartUpdateFinished = chart_updated.Publish
    member this.OnKeymodeChanged = keymode_changed.Publish

    member this.Update() : unit = chart_loader.Join()
    member this.WaitOne() : unit = chart_loader.WaitOne()

    member this.SelectStartupSong(chart_hash: string, rate: Rate, mods: ModState) : unit =
        this.SetRateAndMods(rate, mods)

        match game_state.Library.Charts.GetChartMeta(chart_hash) with
        | Some chart_meta -> this.Change(chart_meta, LibraryContext.None, true)
        | None ->
            match
                Suggestion.get_random
                    LibraryFilter.Empty
                    {
                        Rate = 1.0f<rate>
                        RulesetProvider = game_state.Rulesets.RulesetProvider()
                        Library = game_state.Library
                    }
            with
            | Some chart_meta -> this.Change(chart_meta, LibraryContext.None, true)
            | None ->
                Logging.Debug("No charts installed (or loading failed twice)")
                background_loader.LoadBackgroundAnyThread(None)
