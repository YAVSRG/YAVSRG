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

type LoadingChartInfo = { ChartMeta: ChartMeta; LibraryContext: LibraryContext }

type LoadedChartInfo =
    {
        ChartMeta: ChartMeta
        LibraryContext: LibraryContext

        Chart: Chart
        SaveData: ChartSaveData

        WithMods: ModdedChart
        Difficulty: Difficulty
        Patterns: PatternReport

        WithColors: ColoredChart
        Rate: Rate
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
    | Load of ChartMeta * play_audio: bool * rate: Rate * mods: ModState
    | Update of bool * rate: Rate * mods: ModState
    | Recolor

type SelectedChart(game_state: GameState, background_loader: BackgroundLoader, song_loader: SongLoader) =

    // Synchronous data: Known instantly after user's choice
    let mutable _CACHE_DATA: ChartMeta option = None
    let mutable _LIBRARY_CTX = LibraryContext.None
    let mutable AUTOPLAY_AUDIO: bool = false
    let rate = Setting.rate 1.0f<rate>
    let selected_mods = Setting.simple Map.empty

    // Asynchronous data: Loaded in a background thread
    //  Recalculated on change of: chart
    let mutable _CHART: Chart option = None
    let mutable _SAVE_DATA: ChartSaveData option = None
    //  Recalculated on change of: chart, mods
    let mutable _WITH_MODS: ModdedChart option = None
    let mutable PATTERNS: PatternReport option = None
    //  Recalculated on change of: chart, mods, rate
    let mutable _DIFFICULTY: Difficulty option = None
    //  Recalculated on change of: chart, mods, noteskin config
    let mutable WITH_COLORS: ColoredChart option = None

    let create_loaded_chart_info () : LoadedChartInfo =
        {
            ChartMeta = _CACHE_DATA.Value
            LibraryContext = _LIBRARY_CTX

            Chart = _CHART.Value
            SaveData = _SAVE_DATA.Value
            WithMods = _WITH_MODS.Value
            Difficulty = _DIFFICULTY.Value
            Patterns = PATTERNS.Value
            WithColors = WITH_COLORS.Value
        }

    let mutable on_load_succeeded: (bool * (unit -> unit)) list = []
    let mutable on_song_load_succeeded: (unit -> unit) list = []

    let keymode_changed = Event<int>()
    let chart_change_started = Event<LoadingChartInfo>()
    let chart_change_finished = Event<LoadedChartInfo>()
    let chart_change_failed = Event<unit>()

    let chart_update_finished = Event<LoadedChartInfo>()

    let chart_update_or_change_finished =
        let ev = Event<LoadedChartInfo>()
        chart_update_finished.Publish.Add(ev.Trigger)
        chart_change_finished.Publish.Add(ev.Trigger)
        ev

    let chart_loader =
        { new CancelQueueSeq<LoadRequest, unit -> unit>() with
            override this.Process(req: LoadRequest) : (unit -> unit) seq =

                let inline handle_load_actions () =
                    if not song_loader.IsLoading then
                        for _, action in on_load_succeeded do
                            action()
                    else
                        on_song_load_succeeded <-
                            on_load_succeeded
                            |> List.choose(
                                function
                                | true, action -> Some action
                                | false, action ->
                                    action()
                                    None
                            )

                    on_load_succeeded <- []

                match req with
                | Load(chart_meta, play_audio, rate, mods) ->
                    seq {
                        match game_state.Library.Charts.GetChart(chart_meta.Hash) with
                        | Error reason ->

                            Logging.Error "Couldn't load chart: %s" reason
                            background_loader.LoadBackgroundAnyThread(None)

                            yield
                                fun () ->
                                    on_load_succeeded <- []
                                    on_song_load_succeeded <- []
                                    chart_change_failed.Trigger()
                        | Ok chart ->

                        background_loader.LoadBackgroundAnyThread(chart_meta.Background.Path)
                        let save_data = game_state.Library.UserData.GetChartData(chart_meta.Hash)

                        yield fun () -> song_loader.LoadSongGameThread(play_audio, chart_meta, chart, save_data, rate)
                        // if chart is loaded we can safely restart from this point for different rates and mods

                        let with_mods = ModState.apply mods chart
                        let with_colors = NoteColors.apply game_state.NoteskinConfig.NoteColors with_mods
                        let rating = Difficulty.calculate(rate, with_mods.ToNoteData())
                        let patterns = PatternReport.from_chart(rating, with_mods.AsChart)

                        yield
                            fun () ->
                                _CHART <- Some chart
                                _SAVE_DATA <- Some save_data
                                _WITH_MODS <- Some with_mods
                                _DIFFICULTY <- Some rating
                                PATTERNS <- Some patterns
                                WITH_COLORS <- Some with_colors
                                chart_change_finished.Trigger(create_loaded_chart_info())
                                handle_load_actions()
                    }
                | Update(is_interrupted_load, rate, mods) ->
                    seq {
                        match _CHART with
                        | None -> ()
                        | Some chart ->

                        let with_mods = ModState.apply mods chart
                        let with_colors = NoteColors.apply game_state.NoteskinConfig.NoteColors with_mods
                        let rating = Difficulty.calculate(rate, with_mods.ToNoteData())
                        let patterns = PatternReport.from_chart(rating, with_mods.AsChart)

                        yield
                            fun () ->
                                _WITH_MODS <- Some with_mods
                                WITH_COLORS <- Some with_colors
                                _DIFFICULTY <- Some rating
                                PATTERNS <- Some patterns

                                if is_interrupted_load then
                                    chart_change_finished.Trigger(create_loaded_chart_info())
                                else
                                    chart_update_finished.Trigger(create_loaded_chart_info())

                                handle_load_actions()
                    }
                | Recolor ->
                    seq {
                        match _WITH_MODS with
                        | None -> ()
                        | Some with_mods ->

                        let with_colors = NoteColors.apply game_state.NoteskinConfig.NoteColors with_mods

                        yield
                            fun () ->
                                WITH_COLORS <- Some with_colors
                                handle_load_actions()
                    }

            override this.Handle(action: unit -> unit) : unit = action()
        }

    let trigger_update () : unit =
        if _CHART.IsSome then
            // todo: this can be wrong: in one instant two things call update()
            // todo: the second interrupts the first but intended effect overall is update not load
            let is_interrupted = _WITH_MODS.IsNone

            _WITH_MODS <- None
            _DIFFICULTY <- None

            WITH_COLORS <- None

            chart_loader.Request(Update(is_interrupted, rate.Value, selected_mods.Value))
        elif _CACHE_DATA.IsSome then
            chart_loader.Request(Load(_CACHE_DATA.Value, AUTOPLAY_AUDIO, rate.Value, selected_mods.Value))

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

    do
        song_loader.OnLoaded.Add(fun () ->
            for action in on_song_load_succeeded do
                action()

            on_song_load_succeeded <- []
        )

    member val Autoplay = false with get, set

    member this.CACHE_DATA = _CACHE_DATA
    member this.CHART = _CHART
    // can be set, certain collection operations will update the context of the selected chart for correctness
    member this.LIBRARY_CTX
        with get (): LibraryContext = _LIBRARY_CTX
        and set (v: LibraryContext) = _LIBRARY_CTX <- v

    member this.SAVE_DATA = _SAVE_DATA

    member this.Keymode() : Keymode =
        match _CACHE_DATA with
        | Some chart_meta -> chart_meta.Keys |> enum
        | None -> Keymode.``4K``

    member this.Rate = rate.Value
    member this.SelectedMods = selected_mods.Value

    member internal this.SetRateNoUpdate(new_rate: Rate) : unit = rate.Set(new_rate)

    member internal this.SetModsNoUpdate(new_mods: ModState) : unit = selected_mods.Set(new_mods)

    member this.SetRate(new_rate: Rate) : unit =
        this.SetRateNoUpdate(new_rate)

        this.IfExists(fun info ->
            collections_on_rate_changed info.LibraryContext rate.Value
            song_loader.SetRate(rate.Value)
            trigger_update()
        )

    member this.RateAsSetting: Setting.Bounded<Rate> =
        Setting.make this.SetRate this.get_Rate |> Setting.bound(LOWEST_SUPPORTED_RATE, HIGHEST_SUPPORTED_RATE)

    member this.SetMods(new_mods: ModState) : unit =
        this.SetModsNoUpdate(new_mods)

        this.IfExists(fun info ->
            collections_on_mods_changed info.LibraryContext selected_mods.Value
            check_keymode_changed(info.ChartMeta.Keys, selected_mods.Value)
            trigger_update()
        )

    member this.SetRateAndMods(rate: Rate, mods: ModState) : unit =
        this.SetRateNoUpdate(rate)
        this.SetModsNoUpdate(mods)

        this.IfExists(fun info ->
            collections_on_rate_changed info.LibraryContext rate
            song_loader.SetRate(rate)

            collections_on_mods_changed info.LibraryContext mods
            check_keymode_changed(info.ChartMeta.Keys, selected_mods.Value)

            trigger_update()
        )

    member this.Change(chart_meta: ChartMeta, ctx: LibraryContext, auto_play_audio: bool) : unit =
        // todo: show a one-time warning if chart loading takes over 1 second
        _CACHE_DATA <- Some chart_meta
        _LIBRARY_CTX <- ctx
        AUTOPLAY_AUDIO <- auto_play_audio

        _CHART <- None
        _SAVE_DATA <- None

        _WITH_MODS <- None
        _DIFFICULTY <- None

        WITH_COLORS <- None

        chart_change_started.Trigger({ ChartMeta = chart_meta; LibraryContext = _LIBRARY_CTX })
        collections_on_chart_changed _LIBRARY_CTX rate selected_mods
        check_keymode_changed(chart_meta.Keys, selected_mods.Value)

        on_song_load_succeeded <- []

        chart_loader.Request(Load(chart_meta, auto_play_audio, rate.Value, selected_mods.Value))

    member this.Change(chart_meta: ChartMeta, ctx: LibraryContext, auto_play_audio: bool, rate: Rate) : unit =
        this.SetRateNoUpdate(rate)
        this.Change(chart_meta, ctx, auto_play_audio)

    member this.Change
        (chart_meta: ChartMeta, ctx: LibraryContext, auto_play_audio: bool, rate: Rate, mods: ModState)
        : unit =
        this.SetModsNoUpdate(mods)
        this.Change(chart_meta, ctx, auto_play_audio, rate)

    member this.Recolor() : unit =
        if _WITH_MODS.IsSome then
            WITH_COLORS <- None
            chart_loader.Request(Recolor)

    member this.IfExists(action: LoadingChartInfo -> unit) : unit =
        if _CACHE_DATA.IsSome then
            action { ChartMeta = _CACHE_DATA.Value; LibraryContext = _LIBRARY_CTX }

    member this.IfLoaded(action: LoadedChartInfo -> unit) : unit =
        if WITH_COLORS.IsSome then
            action(create_loaded_chart_info())

    member private this.WhenLoaded(action: LoadedChartInfo -> unit, also_require_song: bool) : unit =
        if WITH_COLORS.IsSome then
            action(create_loaded_chart_info())
        else
            on_load_succeeded <- (also_require_song, fun () -> action(create_loaded_chart_info())) :: on_load_succeeded

    member this.WhenLoaded(action: LoadedChartInfo -> unit) : unit = this.WhenLoaded(action, false)

    member this.WhenLoadedWithSong(action: LoadedChartInfo -> unit) : unit = this.WhenLoaded(action, true)

    member this.OnChartChangeStarted = chart_change_started.Publish
    member this.OnChartChangeFinished = chart_change_finished.Publish
    member this.OnChartChangeFailed = chart_change_failed.Publish

    // todo: this.OnChartUpdateStarted
    member this.OnChartUpdateFinished = chart_update_finished.Publish
    // todo: can update and change be combined ultimately into just this event without consequence?
    member this.OnChartUpdateOrChangeFinished = chart_update_or_change_finished.Publish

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
