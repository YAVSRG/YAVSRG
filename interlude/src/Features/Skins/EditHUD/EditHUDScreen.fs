namespace Interlude.Features.Skins.EditHUD

open Percyqaz.Flux.Audio
open Percyqaz.Flux.Input
open Percyqaz.Flux.UI
open Prelude
open Prelude.Gameplay.Replays
open Prelude.Gameplay.Scoring
open Prelude.Data
open Interlude.Options
open Interlude.UI
open Interlude
open Interlude.Features.Gameplay
open Interlude.Features.Online
open Interlude.Features.Play
open Interlude.Features.Pacemaker

module EditHUDScreen =

    let rec edit_hud_screen (info: LoadedChartInfo, on_exit: unit -> unit) =

        let replay = WavyAutoplay.CreateReplay(info.WithColors)
        let ruleset = Content.Rulesets.GetCurrent(info.ChartMeta)

        let scoring =
            ScoreProcessor.Create(ruleset, replay, info.WithColors, SelectedChart.Rate)

        let mutable time = -Time.infinity

        let seek_backwards (screen: IPlayScreen) =
            screen.State.ChangeScoring(screen.State.Scoring.Recreate())

        let mutable ctx: PositionerContext = Unchecked.defaultof<_>

        let hot_reload () =
            if not(Transitions.in_progress()) then
                Content.Skins.ReloadCurrentHUD()

                Screen.change_new (fun () -> edit_hud_screen(info, on_exit)) ScreenType.EditHud Transitions.Instant
                |> ignore

        { new IPlayScreen(info, PacemakerState.None, scoring, HudContextInner.Editor) with
            override this.Init(parent: Widget) : unit =

                ctx <-
                    {
                        Screen = Container(NodeType.None)
                        Playfield = this.Playfield
                        State = this.State
                        Selected = None
                        Positioners = Map.empty
                        CreatePositioner = fun (element, ctx) -> Positioner(element, ctx)
                        UndoHistory = []
                        OnElementMoved = Event<unit>()
                        HotReload = hot_reload
                        HudContext = this.HudContext
                    }

                ctx.CreateAll()

                this.Add(ctx.Screen, HUDEditorControls(ctx))

                base.Init(parent)

            override this.OnEnter p =
                DiscordRPC.in_menus(%"discord_status.edit_hud")
                Dialog.close()
                Background.dim(float32 options.BackgroundDim.Value)
                Toolbar.hide()
                Song.OnFinish(SongFinishAction.LoopFromBeginning)
                Song.Resume()
                Input.remove_listener()

            override this.OnExit s =
                base.OnExit(s)

                if s <> ScreenType.Play && s <> ScreenType.EditHud then
                    on_exit()

            override this.Update(elapsed_ms: float, moved: bool) : unit =
                let chart_time = this.State.CurrentChartTime()

                if chart_time < time then
                    seek_backwards this

                time <- chart_time

                base.Update(elapsed_ms, moved)

                if Mouse.left_clicked() then
                    ctx.ClearSelection()

                this.State.Scoring.Update(chart_time)
        }
