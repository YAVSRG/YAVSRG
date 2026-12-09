namespace Interlude.Features.Play

open Percyqaz.Common
open Percyqaz.Flux.Audio
open Percyqaz.Flux.Input
open Percyqaz.Flux.Graphics
open Percyqaz.Flux.UI
open Prelude
open Prelude.State
open Prelude.State.Localisation
open Prelude.Gameplay.Replays
open Prelude.Gameplay.Scoring
open Interlude
open Interlude.Options
open Interlude.UI
open Interlude.Features.Pacemaker
open Interlude.Features.Gameplay
open Interlude.Features.Online
open Interlude.Features.Score

[<RequireQualifiedAccess>]
type ExitReason =
    | Complete
    | Retry
    | Quit

type PlayScreen =

    static let SHOW_START_OVERLAY = true

    static member Create(info: LoadedChartInfo, pacemaker_ctx: PacemakerCreationContext) : Screen =

        let ruleset = Game.Rulesets.GetCurrent(info.ChartMeta)
        let first_note = info.WithMods.FirstNote
        let liveplay = GameplayReplaySource first_note

        let scoring =
            ScoreProcessor.Create(ruleset, liveplay, info.WithMods, Game.SelectedChart.Rate)

        let binds = options.GameplayBinds.[info.WithMods.Keys - 3]
        let mutable key_state = Bitmask.Empty
        let mutable liveplay_position = -Time.infinity

        let mutable stats_play_time = 0.0
        let mutable stats_notes_hit = 0
        let mutable stats_exit_reason = ExitReason.Complete

        scoring.OnEvent.Add(fun h ->
            match h.Inner with
            | Hit d
            | Hold d when not d.Missed -> stats_notes_hit <- stats_notes_hit + 1
            | _ -> ()
        )

        let pacemaker_state = PacemakerState.Create(info, pacemaker_ctx)

        let mutable offset_manually_changed = false
        let offset_setting = LocalOffset.offset_setting info.SaveData

        let retry () =
            if
                Screen.change_new
                    (fun () -> PlayScreen.Create(info, pacemaker_ctx))
                    ScreenType.Play
                    Transitions.EnterGameplayFadeAudio
            then
                stats_exit_reason <- ExitReason.Retry

        let fade_in = Animation.Fade(if SHOW_START_OVERLAY then 0.0f else 1.0f)

        let start_overlay =
            StartOverlay(
                info,
                pacemaker_state.Description(options.EnablePacemakerFailMidway.Value, scoring),
                fun () ->
                    fade_in.Target <- 1.0f
                    Background.dim(float32 options.BackgroundDim.Value)
                    Background.set_parallax_amount 40.0f
            )

        let skip_song () =
            if Gameplay.continue_endless_mode() then
                stats_exit_reason <- ExitReason.Quit

        let give_up () =
            let is_giving_up_play =
                not (liveplay :> ReplaySource).Finished
                && (Song.Time - first_note) / Game.SelectedChart.Rate > 15000f<ms / rate>

            if is_giving_up_play then
                liveplay.Finish()
                scoring.ProcessEntireReplay()

                match options.QuitOutBehaviour.Value with
                | QuitOutBehaviour.SaveAndShow
                | QuitOutBehaviour.Show ->
                    Screen.change_new
                        (fun () ->
                            let score_info =
                                Gameplay.score_info_from_gameplay
                                    info
                                    scoring
                                    ((liveplay :> ReplaySource).GetFullReplay())
                                    true

                            ScoreScreen(Gameplay.set_score true score_info info.SaveData)
                        )
                        ScreenType.Score
                        Transitions.LeaveGameplay

                | QuitOutBehaviour.Ignore ->
                    let score_info =
                        Gameplay.score_info_from_gameplay info scoring ((liveplay :> ReplaySource).GetFullReplay()) true

                    Gameplay.set_score true score_info info.SaveData |> ignore
                    Screen.back Transitions.LeaveGameplay
            else
                Screen.back Transitions.LeaveGameplay
            |> function
                | false -> ()
                | true -> stats_exit_reason <- ExitReason.Quit

        let fail_midway (this: IPlayScreen) =
            liveplay.Finish()

            let view_score () =
                if
                    Screen.change_new
                        (fun () ->
                            scoring.ProcessEntireReplay()

                            let score_info =
                                Gameplay.score_info_from_gameplay
                                    info
                                    scoring
                                    ((liveplay :> ReplaySource).GetFullReplay())
                                    true

                            ScoreScreen(Gameplay.set_score false score_info info.SaveData)
                        )
                        ScreenType.Score
                        Transitions.EnterGameplayNoFadeAudio
                then
                    stats_exit_reason <- ExitReason.Quit

            fade_in.Target <- 0.5f

            this.Add(
                FailOverlay(
                    pacemaker_state.Description(options.EnablePacemakerFailMidway.Value, scoring),
                    retry,
                    view_score,
                    skip_song
                )
            )

        let finish_play (this: IPlayScreen) =
            liveplay.Finish()

            let view_score () =
                if
                    Screen.change_new
                        (fun () ->
                            let score_info =
                                Gameplay.score_info_from_gameplay
                                    info
                                    scoring
                                    ((liveplay :> ReplaySource).GetFullReplay())
                                    false

                            ScoreScreen(Gameplay.set_score false score_info info.SaveData)
                        )
                        ScreenType.Score
                        Transitions.EnterGameplayNoFadeAudio
                then
                    stats_exit_reason <- ExitReason.Complete

            if pacemaker_state.IsFailedAtEnd(scoring) then
                fade_in.Target <- 0.5f

                this.Add(
                    FailOverlay(
                        pacemaker_state.Description(options.EnablePacemakerFailMidway.Value, scoring),
                        retry,
                        view_score,
                        skip_song
                    )
                )
            else
                view_score()

        let change_offset (state: PlayState) =
            Song.Pause()
            liveplay.Finish()
            offset_manually_changed <- true
            LocalOffsetPage(LocalOffset.get_automatic state info.SaveData, offset_setting).WithOnClose(retry).Show()

        { new IPlayScreen(info, pacemaker_state, scoring, HudContextInner.Play) with
            override this.Init(parent: Widget) : unit =

                this.Add(
                    HotkeyHoldAction(
                        "retry",
                        (if options.HoldToGiveUp.Value then ignore else retry),
                        (if options.HoldToGiveUp.Value then retry else ignore)
                    ),
                    HotkeyHoldAction(
                        "next_song",
                        (if options.HoldToGiveUp.Value then ignore else skip_song),
                        (if options.HoldToGiveUp.Value then skip_song else ignore)
                    ),
                    HotkeyHoldAction(
                        "exit",
                        (if options.HoldToGiveUp.Value then ignore else give_up),
                        (if options.HoldToGiveUp.Value then give_up else ignore)
                    ),
                    HotkeyListener(
                        "offset",
                        fun () ->
                            if not (liveplay :> ReplaySource).Finished then
                                change_offset this.State
                    )
                )

                base.Init(parent)
                start_overlay.Init(this)

            override this.OnEnter(previous: ScreenType) : unit =
                Game.Stats.StartOrContinueSession()
                info.SaveData.LastPlayed <- Timestamp.now()
                Toolbar.hide_cursor()

                base.OnEnter(previous)

                if SHOW_START_OVERLAY then
                    Background.dim 0.6f
                    Background.set_parallax_amount 240.0f

                DiscordRPC.playing_timed(
                    %"discord_status.play",
                    info.ChartMeta.Title,
                    info.ChartMeta.Length / Game.SelectedChart.Rate
                )

            override this.OnExit(next: ScreenType) : unit =
                match stats_exit_reason with
                | ExitReason.Complete -> Game.Stats.CompletePlay(info.WithMods.Keys, stats_play_time, stats_notes_hit)
                | ExitReason.Retry -> Game.Stats.RetryPlay(info.WithMods.Keys, stats_play_time, stats_notes_hit)
                | ExitReason.Quit -> Game.Stats.QuitOutOfPlay(info.WithMods.Keys, stats_play_time, stats_notes_hit)

                if not offset_manually_changed then
                    LocalOffset.automatic this.State info.SaveData options.AutoCalibrateOffset.Value

                Toolbar.show_cursor()
                Background.set_parallax_amount 40.0f
                Song.RemoveLowPassFilter()

                base.OnExit(next)

            override this.Update(elapsed_ms: float, moved: bool) : unit =
                stats_play_time <- stats_play_time + elapsed_ms
                base.Update(elapsed_ms, moved)
                let now = Song.TimeWithOffset
                let chart_time = now - first_note

                if not (liveplay :> ReplaySource).Finished && fade_in.Target = 1.0f then
                    // todo: reduce repetition of this in all play screen implementations
                    Input.pop_gameplay
                        now
                        binds
                        (fun column time is_release ->
                            if is_release then
                                key_state <- key_state.Remove(column)
                            else
                                key_state <- key_state.Add(column)

                            liveplay.AddFrame(time, key_state)
                            liveplay_position <- max liveplay_position (time - first_note)
                        )

                    this.State.Scoring.Update(liveplay_position)
                    liveplay_position <- max liveplay_position chart_time

                    if
                        options.EnablePacemakerFailMidway.Value && pacemaker_state.IsFailedMidway(chart_time, scoring)
                    then
                        fail_midway this

                    if this.State.Scoring.Finished then
                        finish_play this

                if fade_in.Value < 1.0f then
                    start_overlay.Update(elapsed_ms, moved)
                    fade_in.Update(elapsed_ms)

            override this.Draw() : unit =

                if fade_in.Value < 1.0f then
                    let old_m = Render.alpha_multiplier_begin fade_in.Value
                    base.Draw()
                    Render.alpha_multiplier_restore old_m
                    start_overlay.Draw()
                else
                    base.Draw()

                if this.State.CurrentChartTime() < 0.0f<ms> && Song.IsPlaying then
                    Text.draw_b(
                        Style.font,
                        ([ (%%"offset").ToString(); sprintf "%.0fms" offset_setting.Value ] %> "play.localoffset.hint"),
                        20.0f,
                        this.Bounds.Left + 20.0f,
                        this.Bounds.Top + 20.0f,
                        Colors.text_subheading
                    )
        }
