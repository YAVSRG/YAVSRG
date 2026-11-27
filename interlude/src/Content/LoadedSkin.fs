namespace Interlude.Content

open System
open Percyqaz.Flux.Graphics
open Prelude.Skins

type private LoadedSkin =
    {
        Skin: Skin
        Icon: Sprite option
    }

    static member Create(skin: Skin) : LoadedSkin =
        let sprite =
            match skin.GetIcon() with
            | TextureOk(img, columns, rows) ->
                Sprite.upload_one
                    false
                    LinearSampling
                    {
                        Label = skin.Metadata.Name + "_icon"
                        Rows = rows
                        Columns = columns
                        Image = img
                        DisposeImageAfter = true
                    }
                |> Some
            | TextureNotRequired
            | TextureError _ -> None

        { Skin = skin; Icon = sprite }

    interface IDisposable with
        member this.Dispose() : unit =
            match this.Icon with
            | Some s -> Sprite.destroy s |> ignore
            | None -> ()
