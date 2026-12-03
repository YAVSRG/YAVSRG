namespace Interlude.Features.LevelSelect

open Interlude.Features.Online
open Percyqaz.Common
open Prelude.Charts
open Prelude.Calculator
open Prelude.Data.Options
open Prelude.Mods
open Prelude.Gameplay.Replays
open Prelude.Gameplay.Scoring
open Prelude.Gameplay.Rulesets
open Prelude.Data.UserDatabase
open Prelude.Data.Library
open Prelude.Data
open Interlude
open Interlude.Features.Gameplay
open Interlude.Web.Shared.Requests

type LeaderboardScore = Charts.Scores.Leaderboard.Score

type LeaderboardNetwork =
    abstract member IsLoggedIn: bool
    abstract member GetOnlineScores: string * (LeaderboardScore array option -> unit) -> Async<unit>

type OnlineScoresState =
    | Offline = -2
    | NoLeaderboard = -1
    | Unloaded = 0
    | Loading = 1
    | Loaded = 2

type private OnlineScoresLoadRequest =
    {
        RulesetInfo: RulesetInfo
        ChartMeta: ChartMeta
        CurrentChart: Chart
    }

    override this.ToString() : string = "<leaderboard loader>"

type OnlineScores(selected_chart: SelectedChart, rulesets: RulesetLibrary, leaderboard_network: LeaderboardNetwork) =

    // Can be accessed from the UI thread at any time
    // Contains scores for the current loaded leaderboard, calculated for current ruleset
    let leaderboard_scores: ResizeArray<ScoreInfo> = ResizeArray()
    let mutable state = OnlineScoresState.Unloaded

    let leaderboard_score_loaded_ev = Event<LeaderboardScore * ScoreInfo>()
    let leaderboard_loaded_ev = Event<bool>()

    let load_score (score: LeaderboardScore, score_info: ScoreInfo) : unit =
        // score_info was loaded on a background thread, the user could have changed the ruleset since then
        // if so, set it to that ruleset on the main thread
        let current_ruleset = Game.Rulesets.GetCurrent(score_info.ChartMeta)

        if score_info.RulesetInfo <> current_ruleset then
            score_info.RulesetInfo <- current_ruleset

        leaderboard_scores.Add(score_info)
        leaderboard_score_loaded_ev.Trigger(score, score_info)

    let finish_loading (new_state: OnlineScoresState) : unit =
        state <- new_state
        leaderboard_loaded_ev.Trigger(state <> OnlineScoresState.NoLeaderboard)

    let score_loader =
        { new Async.CancelQueueSeq<OnlineScoresLoadRequest, unit -> unit>() with
            member this.Process(req: OnlineScoresLoadRequest) : seq<unit -> unit> =
                seq {
                    let mutable scores: LeaderboardScore array = [||]
                    let mutable new_state = OnlineScoresState.Offline

                    leaderboard_network.GetOnlineScores(
                        req.ChartMeta.Hash,
                        function
                        | Some reply ->
                            new_state <- OnlineScoresState.Loaded
                            scores <- reply
                        | None -> new_state <- OnlineScoresState.NoLeaderboard
                    )
                    |> Async.RunSynchronously

                    for score in scores do
                        let with_mods = ModState.apply score.Mods req.CurrentChart
                        let replay = Replay.FromBase64String(score.Replay)

                        let scoring =
                            ScoreProcessor.ProcessEntireReplay(req.RulesetInfo, replay, with_mods, score.Rate)

                        let rating = Difficulty.calculate(score.Rate, with_mods.ToNoteData())

                        let score_info: ScoreInfo =
                            {
                                ChartMeta = req.ChartMeta
                                Chart = req.CurrentChart
                                WithMods = with_mods

                                PlayedBy = ScorePlayedBy.Username(score.Username)
                                TimePlayed = score.Timestamp
                                Rate = score.Rate

                                Replay = replay
                                Scoring = scoring
                                Lamp =
                                    Lamp.calculate
                                        req.RulesetInfo.Ruleset.Lamps
                                        scoring.JudgementCounts
                                        scoring.ComboBreaks
                                Grade = Grade.calculate req.RulesetInfo.Ruleset.Grades scoring.Accuracy

                                Rating = rating
                                Performance = Performance.calculate rating scoring

                                ImportedFromOsu = false
                                IsFailed = false
                            }

                        yield fun () -> load_score(score, score_info)

                    yield fun () -> finish_loading new_state
                }

            member this.Handle(action: unit -> unit) : unit = action()
        }

    do
        selected_chart.OnChartChangeStarted.Add(fun _ ->
            leaderboard_scores.Clear()
            state <- OnlineScoresState.Unloaded
            score_loader.Cancel()
        )

        rulesets.OnChanged.Add(fun () ->
            for score_info in leaderboard_scores do
                score_info.RulesetInfo <- rulesets.GetCurrent(selected_chart.ChartMeta)
        )

        Gameplay.leaderboard_rank_changed.Add(fun info ->
            if state = OnlineScoresState.Loaded then
                score_loader.Request(
                    {
                        RulesetInfo = rulesets.GetCurrent(info.ChartMeta)
                        ChartMeta = info.ChartMeta
                        CurrentChart = info.Chart
                    }
                )
        )

    member this.OnLeaderboardScoreLoaded = leaderboard_score_loaded_ev.Publish
    member this.OnLeaderboardLoaded = leaderboard_loaded_ev.Publish

    member this.Load(info: LoadedChartInfo) : unit =
        if not leaderboard_network.IsLoggedIn then
            state <- OnlineScoresState.Offline
        elif state = OnlineScoresState.Unloaded then
            score_loader.Request(
                {
                    RulesetInfo = Game.Rulesets.GetCurrent(info.ChartMeta)
                    ChartMeta = info.ChartMeta
                    CurrentChart = info.Chart
                }
            )

            state <- OnlineScoresState.Loading

    member this.Scores: ResizeArray<ScoreInfo> = leaderboard_scores
    member this.State: OnlineScoresState = state
    member this.Update() : unit = score_loader.Join()

[<AutoOpen>]
module DonkeyBridge =

    let OnlineScores =
        let network =
            { new LeaderboardNetwork with
                member this.IsLoggedIn = Network.status = Network.Status.LoggedIn

                member this.GetOnlineScores(chart_id: string, callback: _ array option -> unit) : Async<unit> =
                    Charts.Scores.Leaderboard.get_async(chart_id, fun reply -> reply |> Option.map _.Scores |> callback)
            }

        OnlineScores(Game.SelectedChart, Game.Rulesets, network)
