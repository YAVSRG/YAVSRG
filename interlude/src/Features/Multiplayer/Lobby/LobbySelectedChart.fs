namespace Interlude.Features.Multiplayer

open Percyqaz.Common
open Percyqaz.Flux.Audio
open Percyqaz.Flux.Graphics
open Percyqaz.Flux.Windowing
open Percyqaz.Flux.UI
open Prelude
open Prelude.Data.Library
open Prelude.Mods
open Interlude.Web.Shared
open Interlude.Content
open Interlude.UI
open Interlude.Features.Gameplay
open Interlude.Features.Collections
open Interlude.Features.Online
open Interlude.Features.Play.Spectate

// todo: find out when this shows up? if it doesnt then make it do so
type MultiplayerChartContextMenu(chart_meta: ChartMeta) =
    inherit Page()

    override this.Content() : Widget =
        FlowContainer
            .Vertical(PAGE_ITEM_HEIGHT)
            .With(
                PageButton(
                    %"chart.add_to_collection",
                    fun () -> SelectCollectionsPage.AddToCollection(chart_meta).Show()
                )
                    .Icon(Icons.FOLDER_PLUS)
            )
            .Position(Position.Shrink(100.0f, 200.0f))
        :> Widget

    override this.Title = chart_meta.Title

module LobbySelectedChart =

    let mutable private last_seen_lobby_chart: LobbyChart option = None
    let mutable private last_seen_loaded_chart: LoadedChartInfo option = None
    let mutable private is_loading = false

    let info_if_selected () : LoadedChartInfo option =
        match last_seen_loaded_chart, last_seen_lobby_chart with
        | Some real_chart, Some expected_chart ->
            if real_chart.ChartMeta.Hash = expected_chart.Hash then Some real_chart else None
        | _ -> None

    let is_loaded_or_loading () = is_loading || info_if_selected().IsSome

    let attempt_match_lobby_chart (lobby: Lobby) =
        last_seen_lobby_chart <- lobby.Chart

        match lobby.Chart with
        | None -> ()
        | Some chart ->

        match info_if_selected() with
        | Some _ ->
            SelectedChart.set_rate_and_mods(
                chart.Rate,
                chart.Mods |> Map.ofArray |> Map.filter(fun id _ -> Mods.AVAILABLE_MODS.ContainsKey(id))
            )
        | None ->
            match Content.Charts.GetChartMeta(chart.Hash) with
            | None ->
                is_loading <- true
                Logging.Debug("Multiplayer chart not found, downloading")

                Backbeat.download_missing_chart.Request(
                    (chart.Hash, "Multiplayer"),
                    function
                    | false ->
                        Logging.Debug("Multiplayer chart not found on the server either")
                        lobby.ReportMissingChart()
                        is_loading <- false

                        Notifications.Error(
                            %"notification.multiplayer_chart_not_found.title",
                            %"notification.multiplayer_chart_not_found.body"
                        )
                    | true ->
                        let newly_installed = Content.Charts.GetChartMeta(chart.Hash).Value
                        Notifications.Task(Icons.DOWNLOAD, %"notification.install_song", newly_installed.Title)

                        GameThread.defer(fun () ->
                            SelectedChart.change(newly_installed, LibraryContext.None, true)
                            SelectedChart.rate.Set(chart.Rate)

                            SelectedChart.selected_mods.Set(
                                chart.Mods
                                |> Map.ofArray
                                |> Map.filter(fun id _ -> Mods.AVAILABLE_MODS.ContainsKey(id))
                            )
                        )
                )
            | Some chart_meta ->
                SelectedChart.change(chart_meta, LibraryContext.None, true)

                SelectedChart.set_rate_and_mods(
                    chart.Rate,
                    chart.Mods |> Map.ofArray |> Map.filter(fun id _ -> Mods.AVAILABLE_MODS.ContainsKey(id))
                )

    let on_screen_enter (lobby: Lobby) =
        SelectedChart.if_loaded(fun info ->
            is_loading <- false
            last_seen_loaded_chart <- Some info
        )

        attempt_match_lobby_chart(lobby)

    do
        SelectedChart.on_chart_change_finished.Add(fun info ->
            is_loading <- false
            last_seen_loaded_chart <- Some info
        )

        Content.OnChartsAdded.Add(fun _ ->
            match Network.lobby with
            | Some lobby ->
                if Screen.current_type = ScreenType.Lobby && not(is_loaded_or_loading()) then
                    attempt_match_lobby_chart(lobby)
            | None -> ()
        )

type LobbySelectedChart(lobby: Lobby) =
    inherit Container(NodeType.None)

    override this.Init(parent: Widget) : unit =

        this.Add(
            Text(fun () ->
                match lobby.Chart with
                | Some c -> c.Title
                | None -> %"lobby.no_song_selected"
            )
                .Align(Alignment.LEFT)
                .Position(Position.SliceT(40.0f).Shrink(10.0f, 0.0f)),
            Text(fun () ->
                match lobby.Chart with
                | Some c -> c.Artist + "  •  " + c.Creator
                | None -> ""
            )
                .Color(Colors.text_subheading)
                .Align(Alignment.LEFT)
                .Position(Position.ShrinkT(40.0f).SliceT(30.0f).Shrink(10.0f, 0.0f)),
            Text(fun () ->
                match LobbySelectedChart.info_if_selected() with
                | Some info -> info.ChartMeta.DifficultyName
                | None -> "???"
            )
                .Color(Colors.text_subheading)
                .Align(Alignment.LEFT)
                .Position(Position.ShrinkT(70.0f).SliceT(30.0f).Shrink(10.0f, 0.0f)),

            Text(fun () ->
                match LobbySelectedChart.info_if_selected() with
                | Some info -> sprintf "%s %.2f" Icons.STAR info.Difficulty.Overall
                | None -> ""
            )
                .Align(Alignment.LEFT)
                .Position(Position.ShrinkT(100.0f).SliceT(60.0f)),
            Text(fun () ->
                match LobbySelectedChart.info_if_selected() with
                | Some info -> Icons.CLOCK + " " + info.ChartMetaStats.Duration
                | None -> ""
            )
                .Align(Alignment.CENTER)
                .Position(Position.ShrinkT(100.0f).SliceT(60.0f)),
            Text(fun () ->
                match LobbySelectedChart.info_if_selected() with
                | Some info -> Icons.MUSIC + " " + info.ChartMetaStats.BPM
                | None -> ""
            )
                .Align(Alignment.RIGHT)
                .Position(Position.ShrinkT(100.0f).SliceT(60.0f)),
            Text(fun () ->
                match LobbySelectedChart.info_if_selected() with
                | Some _ -> ModState.format(SelectedChart.rate.Value, SelectedChart.selected_mods.Value)
                | None -> ""
            )
                .Align(Alignment.LEFT)
                .Position(Position.ShrinkT(160.0f).SliceT(40.0f)),
            Text(fun () ->
                match LobbySelectedChart.info_if_selected() with
                | Some info ->
                    let hold_count =
                        let lnotes_suffix =
                            if info.ChartStats.HoldNotes <> 1 then %"levelselect.holds" else %"levelselect.hold"

                        if info.ChartStats.HoldPercentage < 0.5f then
                            sprintf "%i %s" info.ChartStats.HoldNotes lnotes_suffix
                        else
                            sprintf
                                "%i %s (%.0f%%)"
                                info.ChartStats.HoldNotes
                                lnotes_suffix
                                info.ChartStats.HoldPercentage

                    sprintf "%iK | %i %s | %s" info.Chart.Keys info.ChartStats.Notes %"levelselect.notes" hold_count
                | None -> ""
            )
                .Align(Alignment.RIGHT)
                .Position(Position.ShrinkT(160.0f).SliceT(40.0f)),
            Text(fun () -> if LobbySelectedChart.is_loaded_or_loading() then "" else %"lobby.missing_chart")
                .Align(Alignment.CENTER)
                .Position(Position.ShrinkT(100.0f).SliceT(60.0f)),

            MouseListener()
                .OnLeftClick(fun () ->
                    if lobby.YouAreHost then
                        Screen.change ScreenType.LevelSelect Transitions.Default |> ignore
                )
                .Position(Position.SliceT(100.0f)),

            AngledButton(
                (fun () ->
                    if lobby.Spectate then
                        sprintf "%s %s" Icons.EYE (%"lobby.spectator")
                    else
                        sprintf "%s %s" Icons.PLAY (%"lobby.player")
                ),
                (fun () -> lobby.Spectate <- not lobby.Spectate),
                Palette.MAIN_100
            )
                .Position(Position.SliceB(AngledButton.HEIGHT).SlicePercentL(0.5f).ShrinkR(AngledButton.LEAN_AMOUNT))
                .Conditional(fun () ->
                    LobbySelectedChart.info_if_selected().IsSome
                    && not lobby.GameInProgress
                    && lobby.ReadyStatus = ReadyFlag.NotReady
                ),

            AngledButton(
                sprintf "%s %s" Icons.EYE (%"lobby.spectate"),
                (fun () ->
                    match lobby.Replays |> Seq.tryHead with
                    | Some(KeyValue(username, replay_info)) ->
                        match LobbySelectedChart.info_if_selected() with
                        | Some info ->
                            Screen.change_new
                                (fun () -> SpectateScreen.Create(info, username, replay_info, lobby))
                                ScreenType.Replay
                                Transitions.Default
                            |> ignore
                        | None -> ()
                    | None -> Logging.Debug("Couldn't find anyone with replay data to spectate")
                ),
                Palette.DARK_100
            )
                .Position(Position.SliceB(AngledButton.HEIGHT).SlicePercentR(0.5f))
                .LeanRight(false)
                .Conditional(fun () -> LobbySelectedChart.info_if_selected().IsSome && lobby.GameInProgress),

            AngledButton(
                (fun () ->
                    match lobby.ReadyStatus with
                    | ReadyFlag.NotReady ->
                        if lobby.Spectate then
                            sprintf "%s %s" Icons.EYE (%"lobby.ready")
                        else
                            sprintf "%s %s" Icons.CHECK (%"lobby.ready")
                    | _ -> sprintf "%s %s" Icons.X (%"lobby.not_ready")
                ),
                (fun () ->
                    lobby.SetReadyStatus(
                        match lobby.ReadyStatus with
                        | ReadyFlag.NotReady -> if lobby.Spectate then ReadyFlag.Spectate else ReadyFlag.Play
                        | _ -> ReadyFlag.NotReady
                    )
                ),
                Palette.DARK_100
            )
                .LeanRight(false)
                .Position(Position.SliceB(AngledButton.HEIGHT).SlicePercentR(0.5f))
                .Conditional(fun () ->
                    LobbySelectedChart.info_if_selected().IsSome && not Song.IsLoading && not lobby.GameInProgress
                ),

            AngledButton(
                (fun () ->
                    if lobby.Countdown then
                        sprintf "%s %s" Icons.SLASH (%"lobby.cancel_game")
                    else
                        sprintf "%s %s" Icons.PLAY (%"lobby.start_game")
                ),
                (fun () -> if lobby.Countdown then lobby.CancelRound() else lobby.StartRound()),
                Palette.MAIN_100
            )
                .Position(Position.SliceB(AngledButton.HEIGHT).SlicePercentL(0.5f).ShrinkR(AngledButton.LEAN_AMOUNT))
                .Conditional(fun () ->
                    lobby.YouAreHost && lobby.ReadyStatus <> ReadyFlag.NotReady && not lobby.GameInProgress
                )
        )

        lobby.OnChartChanged.Add(fun _ ->
            if Screen.current_type = ScreenType.Lobby then
                LobbySelectedChart.attempt_match_lobby_chart lobby
        )

        base.Init(parent)

    override this.Draw() : unit =
        let is_loaded = LobbySelectedChart.is_loaded_or_loading()

        Render.rect
            (this.Bounds.SliceT(70.0f))
            (if is_loaded then (!*Palette.DARK).O4a 180 else Color.FromArgb(180, 100, 100, 100))

        Render.rect
            (this.Bounds.SliceT(100.0f).SliceB(30.0f))
            (if is_loaded then (!*Palette.DARKER).O4a 180 else Color.FromArgb(180, 50, 50, 50))

        Render.rect (this.Bounds.SliceT(100.0f).SliceL(5.0f)) (if is_loaded then !*Palette.MAIN else Colors.white)

        base.Draw()
