namespace Interlude.Features.Skins.EditNoteskin

open Percyqaz.Common
open Percyqaz.Flux.Graphics
open Percyqaz.Flux.UI
open Prelude
open Prelude.Skins.Noteskins
open Prelude.State.Localisation
open Interlude
open Interlude.Content
open Interlude.Options
open Interlude.UI
open Interlude.Features.Skins

type HoldNoteSettingsPage() =
    inherit Page()

    let data = Game.NoteskinConfig

    let hold_note_trim =
        data.HoldNoteTrim |> Setting.bounded(-1.0f, 2.0f) |> Setting.roundf 2

    let minimum_hold_note_length = Setting.simple data.MinimumHoldNoteLength
    let use_tail_texture = Setting.simple data.UseHoldTailTexture
    let flip_hold_tail = Setting.simple data.FlipHoldTail
    let dropped_color = Setting.simple data.DroppedHoldColor

    let head = SpriteCache.Get("holdhead")
    let body = SpriteCache.Get("holdbody")
    let tail = SpriteCache.Get("holdtail")
    let animation = Animation.Counter(float data.AnimationFrameTime)

    member this.SaveChanges() : unit =
        Game.Skins.SaveNoteskinConfig(
            { Game.NoteskinConfig with
                HoldNoteTrim = hold_note_trim.Value
                MinimumHoldNoteLength = minimum_hold_note_length.Value
                UseHoldTailTexture = use_tail_texture.Value
                FlipHoldTail = flip_hold_tail.Value
                DroppedHoldColor = dropped_color.Value
            }
        )

    override this.Content() : Widget =
        this.OnClose(this.SaveChanges)

        page_container()
            .With(
                PageSetting(%"noteskin.holdnotetrim", Slider.Percent(hold_note_trim))
                    .Help(Help.Info("noteskin.holdnotetrim"))
                    .Pos(0),
                PageSetting(%"noteskin.minimum_hold_note_length", Checkbox minimum_hold_note_length)
                    .Help(Help.Info("noteskin.minimum_hold_note_length"))
                    .Pos(2),
                PageSetting(%"noteskin.usetailtexture", Checkbox use_tail_texture)
                    .Help(Help.Info("noteskin.usetailtexture"))
                    .Pos(5),
                PageSetting(%"noteskin.flipholdtail", Checkbox flip_hold_tail)
                    .Help(Help.Info("noteskin.flipholdtail"))
                    .Conditional(use_tail_texture.Get)
                    .Pos(7),
                PageSetting(
                    %"noteskin.droppedholdcolor",
                    ColorPicker(%"noteskin.droppedholdcolor", dropped_color, false)
                )
                    .Help(Help.Info("noteskin.droppedholdcolor"))
                    .Pos(10),
                HotkeyListener("reload_content", fun () -> SkinHotReload.hot_reload_noteskin(Some HoldNoteSettingsPage))
            )

    override this.Draw() : unit =
        base.Draw()

        let COLUMN_WIDTH = 120.0f
        let mutable left = this.Bounds.Right - 50.0f - COLUMN_WIDTH
        let bottom = this.Bounds.Bottom - 100.0f
        let top = this.Bounds.CenterY - 100.0f

        let draw_ln_preview (label: string, color: Color, downscroll: bool) =

            Render.rect_edges left top (left + COLUMN_WIDTH) bottom Colors.black.O2

            let headpos = if downscroll then bottom - COLUMN_WIDTH else top

            let tailpos =
                if downscroll then
                    top + hold_note_trim.Value * COLUMN_WIDTH
                else
                    bottom - COLUMN_WIDTH - hold_note_trim.Value * COLUMN_WIDTH

            Render.tex_quad
                (Rect
                    .FromEdges(
                        left,
                        min headpos tailpos + COLUMN_WIDTH * 0.5f - 1f,
                        left + COLUMN_WIDTH,
                        max headpos tailpos + COLUMN_WIDTH * 0.5f + 1f
                    )
                    .AsQuad)
                color.AsQuad
                (Sprite.pick_texture (animation.Loops, 0) body)

            Render.tex_quad
                (Rect.FromSize(left, headpos, COLUMN_WIDTH, COLUMN_WIDTH).AsQuad)
                color.AsQuad
                (Sprite.pick_texture (animation.Loops, 0) head)

            Render.tex_quad
                (Rect.FromSize(left, tailpos, COLUMN_WIDTH, COLUMN_WIDTH)
                 |> if flip_hold_tail.Value && downscroll && use_tail_texture.Value then
                        fun (r: Rect) -> r.ShrinkY(r.Height)
                    else
                        id)
                    .AsQuad
                color.AsQuad
                (Sprite.pick_texture (animation.Loops, 0) (if use_tail_texture.Value then tail else head))

            Text.fill_b(
                Style.font,
                label,
                Rect.FromSize(left, bottom, COLUMN_WIDTH, 30.0f),
                Colors.text,
                Alignment.CENTER
            )

            left <- left - COLUMN_WIDTH - 50.0f

        draw_ln_preview(%"noteskin.holdnotes.upscroll", Color.White, false)
        draw_ln_preview(%"noteskin.holdnotes.dropped", dropped_color.Value, not options.Upscroll.Value)
        draw_ln_preview(%"noteskin.holdnotes.downscroll", Color.White, true)

    override this.Update(elapsed_ms: float, moved: bool) : unit =
        base.Update(elapsed_ms, moved)
        animation.Update(elapsed_ms)

    override this.Title = %"noteskin.holdnotes"
