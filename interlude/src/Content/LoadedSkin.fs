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
        LoadedNoteskin: LoadedNoteskin option
        mutable LoadedHUD: LoadedHUD option
    }

    member this.Noteskin = this.LoadedNoteskin |> Option.map _.Noteskin
    member this.HUD = this.LoadedHUD |> Option.map _.HUD

    member this.MakeNoteskinActive(force_reload: bool) : unit =
        match this.LoadedNoteskin with
        | Some noteskin -> noteskin.MakeActive(this.Skin.Metadata.Name, force_reload)
        | None -> failwithf "Skin '%s' does not have a noteskin to make active" this.Skin.Metadata.Name

    member this.MakeNoteskinInactive() : unit =
        match this.LoadedNoteskin with
        | Some noteskin -> noteskin.MakeInactive()
        | None -> ()

    member this.MakeHUDActive(force_reload: bool) : unit =
        match this.LoadedHUD with
        | Some hud -> hud.MakeActive(this.Skin.Metadata.Name, force_reload)
        | None -> failwithf "Skin '%s' does not have a HUD to make active" this.Skin.Metadata.Name

    member this.MakeHUDInactive() : unit =
        match this.LoadedHUD with
        | Some hud -> hud.MakeInactive()
        | None -> ()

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
            LoadedNoteskin = noteskin |> Option.map LoadedNoteskin.Create
            LoadedHUD = hud |> Option.map LoadedHUD.Create
        }

    interface IDisposable with
        member this.Dispose() : unit =
            this.LoadedNoteskin |> Option.iter(fun noteskin -> (noteskin :> IDisposable).Dispose())
            this.LoadedHUD |> Option.iter(fun hud -> (hud :> IDisposable).Dispose())

            match this.Icon with
            | Some s -> Sprite.destroy s |> ignore
            | None -> ()

    interface ILoadedSkin<Sprite> with
        member this.Noteskin = this.LoadedNoteskin |> Option.map _.Noteskin

        member this.HUD
            with get () = this.LoadedHUD |> Option.map _.HUD
            and set (TEMPORARY_HACK: HudLayout option) =
                assert this.LoadedHUD.IsNone
                this.LoadedHUD <- Some(LoadedHUD.Create(TEMPORARY_HACK.Value))

        member this.Icon = this.Icon
        member this.Skin = this.Skin

        member this.Metadata
            with get () = this.Skin.Metadata
            and set (meta: SkinMetadata) = this.Skin.Metadata <- meta

        member this.MakeNoteskinActive(force_reload: bool) : unit =
            match this.LoadedNoteskin with
            | Some noteskin -> noteskin.MakeActive(this.Skin.Metadata.Name, force_reload)
            | None -> failwithf "Skin '%s' does not have a noteskin to make active" this.Skin.Metadata.Name

        member this.MakeNoteskinInactive() : unit =
            match this.LoadedNoteskin with
            | Some noteskin -> noteskin.MakeInactive()
            | None -> ()

        member this.MakeHUDActive(force_reload: bool) : unit =
            match this.LoadedHUD with
            | Some hud -> hud.MakeActive(this.Skin.Metadata.Name, force_reload)
            | None -> failwithf "Skin '%s' does not have a HUD to make active" this.Skin.Metadata.Name

        member this.MakeHUDInactive() : unit =
            match this.LoadedHUD with
            | Some hud -> hud.MakeInactive()
            | None -> ()
