namespace Interlude.Features.Gameplay

open Prelude.Data

[<AutoOpen>]
module SelectedChartInstance =

    let mutable SelectedChart = Unchecked.defaultof<SelectedChart>
