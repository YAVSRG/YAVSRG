namespace Interlude.Features.Score

open Percyqaz.Flux.UI
open Prelude.State
open Prelude.State.Localisation
open Prelude.State.UserDatabase
open Interlude
open Interlude.UI
open Interlude.Features.Play
open Interlude.Features.Collections
open Interlude.Features.Export

#nowarn "40"

type ScoreChartContextMenu(score_info: ScoreInfo) =
    inherit Page()

    let rec like_button =
        PageButton(
            %"chart.add_to_likes",
            fun () ->
                CollectionActions.toggle_liked score_info.ChartMeta
                like_button_swap.Current <- unlike_button
        )
            .Icon(Icons.HEART)
            .Hotkey("like")

    and unlike_button =
        PageButton(
            %"chart.remove_from_likes",
            fun () ->
                CollectionActions.toggle_liked score_info.ChartMeta
                like_button_swap.Current <- like_button
        )
            .Icon(Icons.FOLDER_MINUS)
            .Hotkey("like")

    and like_button_swap: SwapContainer =
        SwapContainer(if CollectionActions.is_liked score_info.ChartMeta then unlike_button else like_button)

    override this.Content() : Widget =
        let content =
            FlowContainer
                .Vertical<Widget>(PAGE_ITEM_HEIGHT)
                .Position(Position.Shrink(PAGE_MARGIN_X, PAGE_MARGIN_Y))
                .With(
                    like_button_swap,
                    PageButton(
                        %"chart.add_to_collection",
                        fun () -> SelectCollectionsPage.AddToCollection(score_info.ChartMeta).Show()
                    )
                        .Icon(Icons.FOLDER_PLUS),
                    PageButton(
                        %"chart.change_offset",
                        fun () ->
                            match Game.SelectedChart.Info with
                            | None -> ()
                            | Some info ->
                                LocalOffsetPage(
                                    LocalOffset.get_recent_suggestion info.Chart info.SaveData,
                                    LocalOffset.offset_setting info.SaveData
                                )
                                    .Show()
                    )
                        .Icon(Icons.SPEAKER),
                    PageButton(
                        %"chart.delete",
                        fun () ->
                            let chart_name =
                                sprintf "%s [%s]" score_info.ChartMeta.Title score_info.ChartMeta.DifficultyName

                            ConfirmPage(
                                [ chart_name ] %> "misc.confirmdelete",
                                fun () -> Game.Charts.Delete(score_info.ChartMeta)
                            )
                                .Show()
                    )
                        .TextColor(Colors.red_accent)
                        .Icon(Icons.TRASH)
                        .Hotkey("delete"),
                    PageButton
                        .Once(
                            %"chart.export_osz",
                            fun () ->
                                OsuExportOptionsPage(
                                    %"chart.export_osz",
                                    score_info.WithMods.ModsApplied,
                                    function
                                    | true ->
                                        fun (od, hp) ->
                                            OsuExport.export_chart_with_mods
                                                score_info.WithMods
                                                score_info.ChartMeta
                                                od
                                                hp
                                    | false ->
                                        fun (od, hp) ->
                                            OsuExport.export_chart_without_mods
                                                score_info.Chart
                                                score_info.ChartMeta
                                                od
                                                hp
                                )
                                    .Show()
                        )
                        .Icon(Icons.UPLOAD)
                )

        content

    override this.Title = score_info.ChartMeta.Title
