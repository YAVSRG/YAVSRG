namespace Interlude.Features.Skins

open Percyqaz.Flux.UI
open Prelude.Skins
open Prelude.State.Localisation
open Interlude.UI

type TextureActions =

    static member Create
        (source: Storage, texture_id: string, texture_editor: TextureEditGrid)
        : FlowContainer.Vertical<_> =
        FlowContainer
            .Vertical(45.0f)
            .Spacing(Style.PADDING * 3.0f)
            .Position(Position.SliceR(400.0f).Shrink(50.0f))
            .With(
                Button(
                    Icons.ROTATE_CW + " " + %"texture_editor.rotate_cw",
                    fun () ->
                        for col, row in texture_editor.SelectedTextures do
                            source.RotateClockwise((col, row), texture_id) |> ignore

                        source.Reload()
                        texture_editor.Refresh()
                )
                    .Disabled(fun () -> texture_editor.SelectedTextures |> Seq.isEmpty),

                Button(
                    Icons.ROTATE_CCW + " " + %"texture_editor.rotate_ccw",
                    fun () ->
                        for col, row in texture_editor.SelectedTextures do
                            source.RotateAnticlockwise((col, row), texture_id) |> ignore

                        source.Reload()
                        texture_editor.Refresh()
                )
                    .Disabled(fun () -> texture_editor.SelectedTextures |> Seq.isEmpty),

                Button(
                    Icons.CORNER_LEFT_UP + " " + %"texture_editor.flip_v",
                    fun () ->
                        for col, row in texture_editor.SelectedTextures do
                            source.VerticalFlipTexture((col, row), texture_id) |> ignore

                        source.Reload()
                        texture_editor.Refresh()
                )
                    .Disabled(fun () -> texture_editor.SelectedTextures |> Seq.isEmpty),

                Button(
                    Icons.CORNER_DOWN_LEFT + " " + %"texture_editor.flip_h",
                    fun () ->
                        for col, row in texture_editor.SelectedTextures do
                            source.HorizontalFlipTexture((col, row), texture_id) |> ignore

                        source.Reload()
                        texture_editor.Refresh()
                )
                    .Disabled(fun () -> texture_editor.SelectedTextures |> Seq.isEmpty),

                Button(
                    Icons.REFRESH_CW + " " + %"texture_editor.cycle_selection",
                    fun () ->
                        if source.CycleTextures(texture_editor.SelectedTextures |> Array.ofSeq, texture_id) then
                            source.Reload()
                            texture_editor.Refresh()
                )
                    .Disabled(fun () -> texture_editor.SelectedTextures |> Seq.isEmpty)
            )
