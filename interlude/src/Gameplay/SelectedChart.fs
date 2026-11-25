namespace Interlude.Features.Gameplay

open Percyqaz.Common
open Prelude
open Prelude.Charts
open Prelude.Mods
open Prelude.Calculator
open Prelude.Calculator.Patterns
open Prelude.Skins.Noteskins
open Prelude.Data.UserDatabase
open Prelude.Data.Library
open Interlude.Content
open Interlude.Options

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
    }

[<AbstractClass>]
type BackgroundLoader() =
    abstract member LoadBackgroundAnyThread: path: string option -> unit

[<AbstractClass>]
type SongLoader() =
    abstract member LoadSongGameThread:
        play_audio: bool * chart_meta: ChartMeta * chart: Chart * save_data: ChartSaveData * rate: Rate -> unit

    abstract member SetRate: Rate -> unit
    abstract member IsLoading: bool
    abstract member OnLoaded: IEvent<unit>

type private LoadRequest =
    | Load of ChartMeta * play_audio: bool * rate: Rate * mods: ModState
    | Update of bool * rate: Rate * mods: ModState
    | Recolor

type SelectedChart() =

    let mutable ABSTRACTION_LOAD_BACKGROUND: BackgroundLoader = Unchecked.defaultof<_>
    let mutable ABSTRACTION_LOAD_SONG: SongLoader = Unchecked.defaultof<_>
    let mutable on_load_succeeded: (bool * (unit -> unit)) list = []
    let mutable on_song_load_succeeded: (unit -> unit) list = []

    let _rate = Setting.rate 1.0f<rate>
    let _selected_mods = options.SelectedMods

    let mutable _CACHE_DATA: ChartMeta option = None

    let mutable _LIBRARY_CTX = LibraryContext.None

    let mutable _CHART: Chart option = None
    let mutable _SAVE_DATA: ChartSaveData option = None

    let mutable _WITH_MODS: ModdedChart option = None
    let mutable _DIFFICULTY: Difficulty option = None
    let mutable PATTERNS: PatternReport option = None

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

    let chart_update_finished = Event<LoadedChartInfo>()

    let chart_change_started = Event<LoadingChartInfo>()
    let chart_change_finished = Event<LoadedChartInfo>()

    let chart_change_failed = Event<unit>()

    let chart_loader =
        { new Async.CancelQueueSeq<LoadRequest, unit -> unit>() with
            override this.Process(req: LoadRequest) : (unit -> unit) seq =

                let inline handle_load_actions () =
                    if not ABSTRACTION_LOAD_SONG.IsLoading then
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
                        match Content.Charts.GetChart(chart_meta.Hash) with
                        | Error reason ->

                            Logging.Error "Couldn't load chart: %s" reason
                            ABSTRACTION_LOAD_BACKGROUND.LoadBackgroundAnyThread(None)

                            yield
                                fun () ->
                                    on_load_succeeded <- []
                                    on_song_load_succeeded <- []
                                    chart_change_failed.Trigger()
                        | Ok chart ->

                        ABSTRACTION_LOAD_BACKGROUND.LoadBackgroundAnyThread(chart_meta.Background.Path)
                        let save_data = Content.UserData.GetChartData(chart_meta.Hash)

                        yield
                            fun () ->
                                _CHART <- Some chart
                                _SAVE_DATA <- Some save_data
                                ABSTRACTION_LOAD_SONG.LoadSongGameThread(play_audio, chart_meta, chart, save_data, rate)
                        // if chart is loaded we can safely restart from this point for different rates and mods

                        let with_mods = ModState.apply mods chart
                        let with_colors = NoteColors.apply Content.NoteskinConfig.NoteColors with_mods
                        let rating = Difficulty.calculate(rate, with_mods.ToNoteData())
                        let patterns = PatternReport.from_chart(rating, with_mods.AsChart)

                        yield
                            fun () ->
                                _WITH_MODS <- Some with_mods
                                WITH_COLORS <- Some with_colors
                                _DIFFICULTY <- Some rating
                                PATTERNS <- Some patterns
                                chart_change_finished.Trigger(create_loaded_chart_info())
                                handle_load_actions()
                    }
                | Update(is_interrupted_load, rate, mods) ->
                    seq {
                        match _CHART with
                        | None -> ()
                        | Some chart ->

                        let with_mods = ModState.apply mods chart
                        let with_colors = NoteColors.apply Content.NoteskinConfig.NoteColors with_mods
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

                        let with_colors = NoteColors.apply Content.NoteskinConfig.NoteColors with_mods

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

            chart_loader.Request(Update(is_interrupted, _rate.Value, _selected_mods.Value))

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

    member val autoplay = false with get, set

    member this.CACHE_DATA = _CACHE_DATA
    member this.CHART = _CHART
    // can be set, certain collection operations will update the context of the selected chart for correctness
    member this.LIBRARY_CTX
        with get (): LibraryContext = _LIBRARY_CTX
        and set (v: LibraryContext) = _LIBRARY_CTX <- v

    member this.SAVE_DATA = _SAVE_DATA
    member this.DIFFICULTY = _DIFFICULTY
    member this.WITH_MODS = _WITH_MODS

    member this.keymode() : Keymode =
        match _CACHE_DATA with
        | Some chart_meta -> chart_meta.Keys |> enum
        | None -> Keymode.``4K``

    member this.change(chart_meta: ChartMeta, ctx: LibraryContext, auto_play_audio: bool) : unit =
        // todo: show a one-time warning if chart loading takes over 1 second
        _CACHE_DATA <- Some chart_meta
        _LIBRARY_CTX <- ctx
        options.CurrentChart.Value <- chart_meta.Hash

        _CHART <- None
        _SAVE_DATA <- None

        _WITH_MODS <- None
        _DIFFICULTY <- None

        WITH_COLORS <- None

        chart_change_started.Trigger({ ChartMeta = chart_meta; LibraryContext = _LIBRARY_CTX })

        on_song_load_succeeded <- []

        chart_loader.Request(Load(chart_meta, auto_play_audio, _rate.Value, _selected_mods.Value))

    member this.change(chart_meta: ChartMeta, ctx: LibraryContext, auto_play_audio: bool, rate: Rate) : unit =
        _rate.Set(rate)
        this.change(chart_meta, ctx, auto_play_audio)

    member this.change
        (chart_meta: ChartMeta, ctx: LibraryContext, auto_play_audio: bool, rate: Rate, mods: ModState)
        : unit =
        _selected_mods.Set(mods)
        this.change(chart_meta, ctx, auto_play_audio, rate)

    member this.recolor() : unit =
        if _WITH_MODS.IsSome then
            WITH_COLORS <- None
            chart_loader.Request(Recolor)

    member this.if_loading_or_loaded(action: LoadingChartInfo -> unit) : unit =
        if _CACHE_DATA.IsSome then
            action { ChartMeta = _CACHE_DATA.Value; LibraryContext = _LIBRARY_CTX }

    member this.if_loaded(action: LoadedChartInfo -> unit) : unit =
        if WITH_COLORS.IsSome then
            action(create_loaded_chart_info())

    member this.when_loaded (also_require_song: bool) (action: LoadedChartInfo -> unit) : unit =
        if WITH_COLORS.IsSome then
            action(create_loaded_chart_info())
        else
            on_load_succeeded <- (also_require_song, fun () -> action(create_loaded_chart_info())) :: on_load_succeeded

    // todo: not member
    member this.rate: Setting.Bounded<float32<rate>> =
        _rate
        |> Setting.trigger(fun v ->
            this.if_loading_or_loaded(fun info ->
                collections_on_rate_changed info.LibraryContext v
                ABSTRACTION_LOAD_SONG.SetRate(v)
                trigger_update()
            )
        )

    // todo: not member
    member this.selected_mods: Setting<ModState> =
        _selected_mods
        |> Setting.trigger(fun mods ->
            this.if_loading_or_loaded(fun info ->
                collections_on_mods_changed info.LibraryContext mods
                Presets.check_for_keymode_change(info.ChartMeta.Keys, _selected_mods.Value)
                trigger_update()
            )
        )

    member this.set_rate_and_mods(rate: Rate, mods: ModState) =
        _rate.Set(rate)
        _selected_mods.Set(mods)

        this.if_loading_or_loaded(fun info ->
            collections_on_mods_changed info.LibraryContext mods
            collections_on_rate_changed info.LibraryContext rate
            ABSTRACTION_LOAD_SONG.SetRate(rate)
            Presets.check_for_keymode_change(info.ChartMeta.Keys, _selected_mods.Value)
            trigger_update()
        )

    member this.on_chart_update_finished = chart_update_finished.Publish
    member this.on_chart_change_started = chart_change_started.Publish

    member this.on_chart_change_finished = chart_change_finished.Publish
    member this.on_chart_change_failed = chart_change_failed.Publish

    member this.on_chart_update_or_change_finished =
        let ev = Event<LoadedChartInfo>()
        this.on_chart_change_finished.Add(ev.Trigger)
        this.on_chart_update_finished.Add(ev.Trigger)
        ev.Publish

    member this.init(background: BackgroundLoader, song: SongLoader) =

        ABSTRACTION_LOAD_BACKGROUND <- background
        ABSTRACTION_LOAD_SONG <- song

        match Content.Charts.GetChartMeta(options.CurrentChart.Value) with
        | Some chart_meta -> this.change(chart_meta, LibraryContext.None, true)
        | None ->
            match
                Suggestion.get_random
                    LibraryFilter.Empty
                    { Rate = _rate.Value; RulesetProvider = rulesets.RulesetProvider(); Library = Content.Library }
            with
            | Some chart_meta -> this.change(chart_meta, LibraryContext.None, true)
            | None ->
                Logging.Debug("No charts installed (or loading failed twice)")
                ABSTRACTION_LOAD_BACKGROUND.LoadBackgroundAnyThread(None)

        this.on_chart_change_started.Add(fun info ->
            collections_on_chart_changed info.LibraryContext _rate _selected_mods
        )

        this.on_chart_change_started.Add(fun info ->
            Presets.check_for_keymode_change(info.ChartMeta.Keys, _selected_mods.Value)
        )

        ABSTRACTION_LOAD_SONG.OnLoaded.Add(fun () ->
            for action in on_song_load_succeeded do
                action()

            on_song_load_succeeded <- []
        )

    member this.update() : unit = chart_loader.Join()

[<AutoOpen>]
module SelectedChartInstance =

    let SelectedChart = SelectedChart()
