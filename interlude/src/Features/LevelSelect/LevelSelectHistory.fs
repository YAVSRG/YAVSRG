namespace Interlude.Features.LevelSelect

open Prelude
open Prelude.Data.Library
open Interlude.UI
open Interlude

module LevelSelectHistory =

    let mutable private history: (ChartMeta * Rate) list = []
    let mutable private forward_history: (ChartMeta * Rate) list = []

    let append_current () =
        match SelectedChart.Selected() with
        | Some info ->
            forward_history <- []
            history <- (info.ChartMeta, info.Rate) :: history
        | None -> ()

    let back () =
        if not(Transitions.in_progress()) then
            match history with
            | (chart_meta, rate) :: xs ->

                match SelectedChart.Selected() with
                | Some info -> forward_history <- (info.ChartMeta, info.Rate) :: forward_history
                | None -> ()

                history <- xs
                SelectedChart.Change(chart_meta, LibraryContext.None, true, rate)
            | _ -> ()

    let can_go_back () = (List.isEmpty >> not) history

    let forward () =
        if not(Transitions.in_progress()) then
            match forward_history with
            | (chart_meta, rate) :: xs ->

                match SelectedChart.Selected() with
                | Some info -> history <- (info.ChartMeta, info.Rate) :: history
                | None -> ()

                forward_history <- xs
                SelectedChart.Change(chart_meta, LibraryContext.None, true, rate)
            | _ -> ()

    let can_go_forward () = (List.isEmpty >> not) forward_history
