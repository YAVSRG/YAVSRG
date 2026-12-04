namespace Interlude.Features.LevelSelect

open Prelude.Data
open Interlude

[<AutoOpen>]
module DonkeyBridge =

    let LocalScores = LocalScores(Game.SelectedChart, Game.Rulesets, Game.UserData)
