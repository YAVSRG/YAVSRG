namespace Interlude.Content

open System
open Percyqaz.Flux.Graphics
open Prelude.Skins.HudLayouts
open Prelude.Skins.Noteskins
open Prelude.Skins

type private LoadedSkin =
    {
        Skin: Skin
        Icon: Sprite option
        Noteskin: LoadedNoteskin option
        HUD: LoadedHUD option
    }

    static member Create(skin: Skin, noteskin: Noteskin option, hud: HudLayout option) : LoadedSkin =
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

        {
            Skin = skin
            Icon = sprite
            Noteskin = noteskin |> Option.map LoadedNoteskin.Create
            HUD = hud |> Option.map LoadedHUD.Create
        }

    interface IDisposable with
        member this.Dispose() : unit =
            this.Noteskin |> Option.iter(fun noteskin -> (noteskin :> IDisposable).Dispose())
            this.HUD |> Option.iter(fun hud -> (hud :> IDisposable).Dispose())

            match this.Icon with
            | Some s -> Sprite.destroy s |> ignore
            | None -> ()
