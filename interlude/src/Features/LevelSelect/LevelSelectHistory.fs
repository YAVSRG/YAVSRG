namespace Interlude.Features.LevelSelect

open Prelude
open Prelude.State.Library
open Interlude.UI
open Interlude

module LevelSelectHistory =

    let mutable private history: (ChartMeta * Rate) list = []
    let mutable private forward_history: (ChartMeta * Rate) list = []

    let append_current () =
        match Game.SelectedChart.Selection() with
        | Some selected ->
            forward_history <- []
            history <- (selected.ChartMeta, selected.Rate) :: history
        | None -> ()

    let back () =
        if not(Transitions.in_progress()) then
            match history with
            | (chart_meta, rate) :: xs ->

                match Game.SelectedChart.Selection() with
                | Some selected -> forward_history <- (selected.ChartMeta, selected.Rate) :: forward_history
                | None -> ()

                history <- xs
                Game.SelectedChart.Change(chart_meta, LibraryContext.None, true, rate)
            | _ -> ()

    let can_go_back () = (List.isEmpty >> not) history

    let forward () =
        if not(Transitions.in_progress()) then
            match forward_history with
            | (chart_meta, rate) :: xs ->

                match Game.SelectedChart.Selection() with
                | Some selected -> history <- (selected.ChartMeta, selected.Rate) :: history
                | None -> ()

                forward_history <- xs
                Game.SelectedChart.Change(chart_meta, LibraryContext.None, true, rate)
            | _ -> ()

    let can_go_forward () = (List.isEmpty >> not) forward_history
