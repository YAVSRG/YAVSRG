namespace Interlude.Features.LevelSelect

open Percyqaz.Common
open Prelude.Charts
open Prelude.Calculator
open Prelude.Mods
open Prelude.Gameplay.Replays
open Prelude.Gameplay.Scoring
open Prelude.Gameplay.Rulesets
open Prelude.Data.UserDatabase
open Prelude.Data.Library
open Prelude.Data
open Interlude
open Interlude.Features.Gameplay
open Interlude.Features.Online
open Interlude.Web.Shared.Requests

type LeaderboardScore = Charts.Scores.Leaderboard.Score

module OnlineScores =

    type State =
        | Offline = -2
        | NoLeaderboard = -1
        | Unloaded = 0
        | Loading = 1
        | Loaded = 2

    type Request =
        {
            RulesetInfo: RulesetInfo
            ChartMeta: ChartMeta
            CurrentChart: Chart
        }

        override this.ToString() : string = "<leaderboard loader>"

    // Can be accessed from the UI thread at any time
    // Contains scores for the current loaded leaderboard, calculated for current ruleset
    let leaderboard_scores: ResizeArray<ScoreInfo> = ResizeArray()
    let mutable state = State.Unloaded

    let private leaderboard_score_loaded_ev = Event<LeaderboardScore * ScoreInfo>()
    let leaderboard_score_loaded = leaderboard_score_loaded_ev.Publish

    let private leaderboard_loaded_ev = Event<bool>()
    let leaderboard_loaded = leaderboard_loaded_ev.Publish

    let private load_score (score: LeaderboardScore, score_info: ScoreInfo) : unit =
        // score_info was loaded on a background thread, the user could have changed the ruleset since then
        // if so, set it to that ruleset on the main thread
        let current_ruleset = Game.Rulesets.GetCurrent(score_info.ChartMeta)

        if score_info.RulesetInfo <> current_ruleset then
            score_info.RulesetInfo <- current_ruleset

        leaderboard_scores.Add(score_info)
        leaderboard_score_loaded_ev.Trigger(score, score_info)

    let private finish_loading (new_state: State) : unit =
        state <- new_state
        leaderboard_loaded_ev.Trigger(state <> State.NoLeaderboard)

    let score_loader =
        { new Async.CancelQueueSeq<Request, unit -> unit>() with
            member this.Process(req: Request) : seq<unit -> unit> =
                seq {
                    let mutable scores: LeaderboardScore array = [||]
                    let mutable new_state = State.Offline

                    Charts.Scores.Leaderboard.get_async(
                        req.ChartMeta.Hash,
                        function
                        | Some reply ->
                            new_state <- State.Loaded
                            scores <- reply.Scores
                        | None -> new_state <- State.NoLeaderboard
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

    let load (info: LoadedChartInfo) : unit =
        if Network.status <> Network.Status.LoggedIn then
            state <- State.Offline
        elif state = State.Unloaded then
            score_loader.Request(
                {
                    RulesetInfo = Game.Rulesets.GetCurrent(info.ChartMeta)
                    ChartMeta = info.ChartMeta
                    CurrentChart = info.Chart
                }
            )

            state <- State.Loading

    do
        Game.SelectedChart.OnChartChangeStarted.Add(fun _ ->
            leaderboard_scores.Clear()
            state <- State.Unloaded
            score_loader.Cancel()
        )

        Game.Rulesets.OnChanged.Add(fun () ->
            for score_info in leaderboard_scores do
                score_info.RulesetInfo <- Game.Rulesets.GetCurrent(Game.SelectedChart.ChartMeta)
        )

        Gameplay.leaderboard_rank_changed.Add(fun info ->
            if state = State.Loaded then
                score_loader.Request(
                    {
                        RulesetInfo = Game.Rulesets.GetCurrent(info.ChartMeta)
                        ChartMeta = info.ChartMeta
                        CurrentChart = info.Chart
                    }
                )
        )
