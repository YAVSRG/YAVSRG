namespace Prelude.State

open Percyqaz.Common
open Prelude
open Prelude.Charts
open Prelude.Calculator
open Prelude.State.Options
open Prelude.Mods
open Prelude.Gameplay.Replays
open Prelude.Gameplay.Scoring
open Prelude.Gameplay.Rulesets
open Prelude.Web.Requests
open Prelude.State
open Prelude.State.UserDatabase
open Prelude.State.Library
open Prelude.State.Network

type LeaderboardScore = Charts.Scores.Leaderboard.Score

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

type OnlineScores(selected_chart: SelectedChart, rulesets: RulesetLibrary, network: Network, game_thread: IGameThread) =

    // Can be accessed from the UI thread at any time
    // Contains scores for the current loaded leaderboard, calculated for current ruleset
    let leaderboard_scores: ResizeArray<ScoreInfo> = ResizeArray()
    let mutable state = OnlineScoresState.Unloaded

    let leaderboard_score_loaded_ev = Event<LeaderboardScore * ScoreInfo>()
    let leaderboard_loaded_ev = Event<unit>()
    let leaderboard_rank_changed_ev = Event<unit>()

    let load_score (score: LeaderboardScore, score_info: ScoreInfo) : unit =
        // score_info was loaded on a background thread, the user could have changed the ruleset since then
        // if so, set it to that ruleset on the main thread
        let current_ruleset = rulesets.GetCurrent(score_info.ChartMeta)

        if score_info.RulesetInfo <> current_ruleset then
            score_info.RulesetInfo <- current_ruleset

        leaderboard_scores.Add(score_info)
        leaderboard_score_loaded_ev.Trigger(score, score_info)

    let finish_loading (new_state: OnlineScoresState) : unit =
        state <- new_state
        leaderboard_loaded_ev.Trigger()

    let score_loader =
        { new Async.CancelQueueSeq<OnlineScoresLoadRequest, unit -> unit>() with
            member this.Process(req: OnlineScoresLoadRequest) : seq<unit -> unit> =
                seq {
                    let mutable scores: LeaderboardScore array = [||]
                    let mutable new_state = OnlineScoresState.Offline

                    Charts.Scores.Leaderboard.get_async(
                        req.ChartMeta.Hash,
                        function
                        | Some reply ->
                            new_state <- OnlineScoresState.Loaded
                            scores <- reply.Scores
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

    member this.Load(info: LoadedChartInfo) : unit =
        if not network.IsLoggedIn then
            state <- OnlineScoresState.Offline
        elif state = OnlineScoresState.Unloaded then
            score_loader.Request(
                {
                    RulesetInfo = rulesets.GetCurrent(info.ChartMeta)
                    ChartMeta = info.ChartMeta
                    CurrentChart = info.Chart
                }
            )

            state <- OnlineScoresState.Loading

    member this.TrySubmitScore(score_info: ScoreInfo) : unit =
        Charts.Scores.Save.post(
            {
                ChartId = score_info.ChartMeta.Hash
                Replay = score_info.Replay.ToBase64String()
                Rate = score_info.Rate
                Mods = score_info.Mods
                Timestamp = score_info.TimePlayed
            },
            (function
            | None ->
                Logging.Error
                    "Error submitting score (%s on %s)"
                    score_info.Scoring.FormattedAccuracy
                    score_info.ChartMeta.Title
            | Some None -> ()
            | Some(Some leaderboard_result) ->

            match leaderboard_result.LeaderboardPosition with
            | Some new_position ->
                Logging.Info
                    "New leaderboard rank! (%s on %s) is #%i"
                    score_info.Scoring.FormattedAccuracy
                    score_info.ChartMeta.Title
                    new_position

                game_thread.Defer(fun () ->
                    let chart_still_selected = selected_chart.ChartMeta = Some score_info.ChartMeta

                    if chart_still_selected && state = OnlineScoresState.Loaded then
                        score_loader.Request(
                            {
                                RulesetInfo = rulesets.GetCurrent(score_info.ChartMeta)
                                ChartMeta = score_info.ChartMeta
                                CurrentChart = score_info.Chart
                            }
                        )

                        state <- OnlineScoresState.Loading
                        leaderboard_rank_changed_ev.Trigger()
                )
            | None -> ())
        )

    member this.OnScoreLoaded = leaderboard_score_loaded_ev.Publish
    member this.OnScoresFinishedLoading = leaderboard_loaded_ev.Publish
    /// Fires only if an uploaded score changes your leaderboard rank, AND this chart is still selected
    member this.OnLeaderboardRankChanged = leaderboard_rank_changed_ev.Publish

    member this.Scores: ResizeArray<ScoreInfo> = leaderboard_scores
    member this.State: OnlineScoresState = state
    member internal this.Update() : unit = score_loader.Join()
