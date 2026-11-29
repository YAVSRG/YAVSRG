namespace Interlude.Features.LevelSelect

open Interlude
open Percyqaz.Flux.UI
open Prelude
open Prelude.Data.UserDatabase
open Prelude.Data.Library
open Interlude.UI
open Interlude.Content
open Interlude.Options
open Interlude.Features.Pacemaker
open Interlude.Features.Play
open Interlude.Features.Play.Replay
open Interlude.Features.Online
open Interlude.Features.Collections
open Interlude.Features.Gameplay

module LevelSelect =

    let private refresh_all_event = Event<unit>()
    let private refresh_details_event = Event<unit>()

    let refresh_all () =
        refresh_all_event.Trigger.DeferGameThread()

    let refresh_details () =
        refresh_details_event.Trigger.DeferGameThread()

    let on_refresh_all = refresh_all_event.Publish
    let on_refresh_details = refresh_details_event.Publish

    do
        Content.Charts.OnChartsAdded.AddGameThread(fun imported_charts ->
            if Screen.current_type = ScreenType.LevelSelect then
                refresh_all()

                if not(Transitions.in_progress()) && not(Dialog.exists()) then
                    match Content.Charts.GetChartMeta(imported_charts.[0]) with
                    | Some chart_meta -> SelectedChart.Change(chart_meta, LibraryContext.None, true)
                    | None -> ()
        )

        Content.Charts.OnChartsRemoved.AddGameThread(fun () ->
            if Screen.current_type = ScreenType.LevelSelect then
                refresh_all()
        )

        CollectionActions.collection_modified.Add(fun () ->
            if
                options.ChartGroupMode.Value = "collection"
                || (options.ChartGroupMode.Value <> "level" && options.TreeAlwaysShowCollections.Value)
            then
                refresh_all()
        )

        CollectionActions.likes_modified.Add(fun () ->
            match SelectedChart.LIBRARY_CTX with
            | LibraryContext.Likes -> refresh_all()
            | _ -> refresh_details()
        )

        SelectedChart.OnChartChangeFailed.Add(fun () ->
            Notifications.Error(%"notification.chart_load_failed.title", %"notification.chart_load_failed.body")
        )

    let mutable filter: LibrarySearch = LibrarySearch.Empty

    let private state: EndlessModeState = EndlessModeState.create()
    let mutable private suggestion_ctx: SuggestionContext option = None

    let private enter_gameplay (ctx: LibraryContext) : unit =
        match ctx with
        | LibraryContext.Playlist(index, playlist_id, _) ->
            match Content.Library.Collections.GetPlaylist(playlist_id) with
            | Some playlist ->
                EndlessModeState.queue_playlist (index + 1) playlist_id playlist Content.Library filter state
            | None -> ()
        | _ -> ()

    let play (info: LoadedChartInfo) : unit =
        if
            Screen.change_new
                (fun () ->
                    PlayScreen.Create(
                        info,
                        if options.EnablePacemaker.Value then
                            PacemakerCreationContext.FromUserSetting
                        else
                            PacemakerCreationContext.None
                    )
                )
                ScreenType.Play
                Transitions.EnterGameplayFadeAudio
        then
            enter_gameplay info.LibraryContext

    let continue_endless_mode () : bool =
        if Transitions.in_progress() then
            false
        else

        let ctx =
            match suggestion_ctx with
            | None ->
                {
                    BaseChart = SelectedChart.CACHE_DATA.Value, SelectedChart.Rate
                    MinimumRate =
                        if options.SuggestionsEnableRates.Value then
                            options.SuggestionsMinRate.Value
                        else
                            SelectedChart.Rate
                    MaximumRate =
                        if options.SuggestionsEnableRates.Value then
                            options.SuggestionsMaxRate.Value
                        else
                            SelectedChart.Rate
                    OnlyNewCharts = options.SuggestionsOnlyNew.Value
                    Filter = filter.WithoutSearchTerms
                    Mods = SelectedChart.SelectedMods
                    RulesetProvider = Content.Rulesets.RulesetProvider()
                    Library = Content.Library
                }
            | Some ctx -> ctx

        match EndlessModeState.next ctx state with
        | Some next ->
            LevelSelectHistory.append_current()
            SelectedChart.Change(next.ChartMeta, next.LibraryContext, false, next.Rate, next.Mods)
            SelectedChart.when_loaded true (fun info -> play info)
            suggestion_ctx <- Some next.NextContext
            true
        | None ->
            Notifications.Error(%"notification.suggestion_failed", "")
            false

    let start_playlist (playlist_id: string, playlist: Playlist) : unit =
        EndlessModeState.queue_playlist 0 playlist_id playlist Content.Library filter state
        continue_endless_mode() |> ignore

    let start_playlist_shuffled (playlist_id: string, playlist: Playlist) : unit =
        EndlessModeState.queue_shuffled_playlist playlist_id playlist Content.Library filter state
        continue_endless_mode() |> ignore

    let exit_gameplay () : unit =
        suggestion_ctx <- None
        EndlessModeState.clear_queue state

    let random_chart () : unit =
        let true_random_chart () =
            let ctx =
                {
                    Rate = SelectedChart.Rate
                    RulesetProvider = Content.Rulesets.RulesetProvider()
                    Library = Content.Library
                }

            match Suggestion.get_random filter.Filter ctx with
            | Some chart_meta ->
                LevelSelectHistory.append_current()
                SelectedChart.Change(chart_meta, LibraryContext.None, true)
            | None -> ()

        if not(Transitions.in_progress()) then
            match SelectedChart.CACHE_DATA with
            | Some chart_meta ->
                let ctx =
                    {
                        BaseChart = chart_meta, SelectedChart.Rate
                        MinimumRate =
                            if options.SuggestionsEnableRates.Value then
                                options.SuggestionsMinRate.Value
                            else
                                SelectedChart.Rate
                        MaximumRate =
                            if options.SuggestionsEnableRates.Value then
                                options.SuggestionsMaxRate.Value
                            else
                                SelectedChart.Rate
                        OnlyNewCharts = false
                        Filter = filter
                        Mods = SelectedChart.SelectedMods
                        RulesetProvider = Content.Rulesets.RulesetProvider()
                        Library = Content.Library
                    }

                match Suggestion.get_suggestion ctx with
                | Some(chart_meta, rate) ->
                    LevelSelectHistory.append_current()
                    SelectedChart.Change(chart_meta, LibraryContext.None, true, rate)
                | None -> true_random_chart()
            | None -> true_random_chart()

    let choose_this_chart () : unit =
        SelectedChart.when_loaded
            true
            (fun info ->
                match Network.lobby with
                | Some lobby ->
                    if Screen.change ScreenType.Lobby Transitions.Default then
                        lobby.SelectChart(info.ChartMeta, SelectedChart.Rate, SelectedChart.SelectedMods)
                | None ->
                    if SelectedChart.Autoplay then
                        Screen.change_new
                            (fun () -> ReplayScreen.Create(info, ReplayMode.Auto))
                            ScreenType.Replay
                            Transitions.EnterGameplayFadeAudio
                        |> ignore
                    else
                        play info
            )

    let challenge_score (score_info: ScoreInfo) : unit =
        SelectedChart.SetRateAndMods(score_info.Rate, score_info.Mods)

        SelectedChart.when_loaded
            true
            (fun info ->

                if
                    score_info.ChartMeta.Hash = info.ChartMeta.Hash
                    && Screen.change_new
                        (fun () -> PlayScreen.Create(info, PacemakerCreationContext.FromScore(score_info)))
                        ScreenType.Play
                        Transitions.EnterGameplayFadeAudio
                then
                    enter_gameplay info.LibraryContext
            )

    let watch_replay (score_info: ScoreInfo) : unit =
        SelectedChart.SetRateAndMods(score_info.Rate, score_info.Mods)

        SelectedChart.when_loaded
            true
            (fun info ->

                if score_info.ChartMeta.Hash = info.ChartMeta.Hash then
                    Screen.change_new
                        (fun () -> ReplayScreen.Create(info, ReplayMode.Replay(score_info)))
                        ScreenType.Replay
                        Transitions.EnterGameplayFadeAudio
                    |> ignore
            )
