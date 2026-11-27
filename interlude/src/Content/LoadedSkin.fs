namespace Interlude.Content

open System
open Percyqaz.Flux.Graphics
open Prelude.Skins.Noteskins
open Prelude.Skins

type private LoadedSkin =
    {
        Skin: Skin
        Icon: Sprite option
    }

    static member Create(skin: Skin, noteskin: Noteskin option) : LoadedSkin =
        let sprite =
            match noteskin |> Option.map(_.GetIcon()) with
            | Some(TextureOk(img, columns, rows)) ->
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
            | _ -> None

        { Skin = skin; Icon = sprite }

    interface IDisposable with
        member this.Dispose() : unit =
            match this.Icon with
            | Some s -> Sprite.destroy s |> ignore
            | None -> ()
