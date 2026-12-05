namespace Interlude.Features.Stats

open Percyqaz.Common
open Percyqaz.Flux.UI
open Prelude.State.Localisation
open Interlude.UI

type LeaderboardsTab =

    static member Create() : Container =

        let keymodes = KeymodesLeaderboard()
        let activity = ActivityLeaderboard()

        let content_panel = SwapContainer(activity)

        let options =
            NavigationContainer
                .Column()
                .With(
                    PageSetting(
                        %"stats.leaderboards.leaderboard_type",
                        Selector(
                            [| activity :> Widget, %"stats.leaderboards.activity" |],
                            Setting.make content_panel.set_Current content_panel.get_Current
                        )
                    )
                        .Pos(0, 2, PageWidth.Full)
                )
                .WithConditional(
                    (fun () -> content_panel.Current = activity),

                    PageSetting(
                        %"stats.leaderboards.time",
                        Selector(
                            [|
                                false, %"stats.leaderboards.time.all"
                                true, %"stats.leaderboards.time.monthly"
                            |],
                            activity.MonthlyLeaderboard
                        )
                    )
                        .Pos(3, 2, PageWidth.Full)
                )
                .WithConditional(
                    (fun () -> content_panel.Current = keymodes),

                    PageSetting(
                        %"stats.leaderboards.time",
                        Selector(
                            [|
                                false, %"stats.leaderboards.time.all"
                                true, %"stats.leaderboards.time.monthly"
                            |],
                            keymodes.MonthlyLeaderboard
                        )
                    )
                        .Pos(3, 2, PageWidth.Full)
                    :> Widget,

                    PageSetting(%"generic.keymode", Selector([| 4, "4K"; 7, "7K" |], keymodes.Keymode))
                        .Conditional(fun () -> content_panel.Current = keymodes)
                        .Pos(5, 2, PageWidth.Full)
                )

        Container(NodeType.Leaf)
            .With(
                options.Position(Position.SlicePercentL(0.4f).ShrinkT(150.0f).ShrinkX(40.0f)),
                content_panel.Position(Position.SlicePercentR(0.6f).Shrink(40.0f, 40.0f))
            )
