namespace Interlude.Features.LevelSelect

open Prelude.Data.UserDatabase
open Prelude.Data
open Interlude
open Interlude.Features.Online
open Interlude.Features.Gameplay
open Interlude.Web.Shared.Requests

[<AutoOpen>]
module DonkeyBridge =

    let OnlineScores =

        let network =
            { new LeaderboardNetwork with
                member this.IsLoggedIn = Network.status = Network.Status.LoggedIn

                member this.GetOnlineScores(chart_id: string, callback: _ array option -> unit) : Async<unit> =
                    Charts.Scores.Leaderboard.get_async(chart_id, fun reply -> reply |> Option.map _.Scores |> callback)

                member this.TrySubmitScore(score_info: ScoreInfo) : unit = Gameplay.upload_score(score_info)
                member this.OnLeaderboardRankChanged = Gameplay.leaderboard_rank_changed
            }

        OnlineScores(Game.SelectedChart, Game.Rulesets, network)
