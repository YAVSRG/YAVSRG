namespace Interlude.Content

open System
open Percyqaz.Common
open Percyqaz.Flux.Graphics
open Prelude.Skins
open Prelude.Skins.Noteskins

/// Once a noteskin's textures have been loaded once, they stay in memory
///  Allows swapping skin textures in the next time fast instead of slowly reading it all again
/// Useful because presets can change skins when a chart is selected, this hugely reduces a lag spike when that happens
type private LoadedNoteskin =
    {
        Noteskin: Noteskin
        mutable Textures: (Texture * (string * Sprite) array) option
    }

    member this.ReloadAtlas(name: string) : Texture * (string * Sprite) array =
        match this.Textures with
        | Some(existing_atlas, existing_sprites) ->
            Texture.unclaim_texture_unit existing_atlas

            for _, s in existing_sprites do
                Sprite.destroy s |> ignore
        | None -> ()

        let missing_textures = ResizeArray()
        let available_textures = ResizeArray()

        let required_textures = Set.ofSeq this.Noteskin.RequiredTextures

        for texture_id in NoteskinTextureRules.list() do
            match this.Noteskin.GetTexture(texture_id) with
            | TextureOk(img, columns, rows) ->
                available_textures.Add(
                    {
                        Label = texture_id
                        Image = img
                        Rows = rows
                        Columns = columns
                        DisposeImageAfter = true
                    }
                )
            | TextureError reason ->
                if required_textures.Contains(texture_id) then
                    Logging.Error
                        "Problem with noteskin texture '%s' in '%s': %s\nIt will appear as a white square ingame."
                        texture_id
                        name
                        reason

                missing_textures.Add(texture_id)
            | TextureNotRequired -> missing_textures.Add(texture_id)

        let atlas, sprites =
            Sprite.upload_many
                (name + "::Noteskin")
                false
                (if this.Noteskin.Config.LinearSampling then LinearSamplingFixEdges else NoSampling)
                (available_textures.ToArray())

        let sprites =
            Array.concat
                [
                    sprites
                    missing_textures |> Seq.map(fun id -> (id, Texture.create_default_sprite atlas)) |> Array.ofSeq
                ]

        this.Textures <- Some(atlas, sprites)
        (atlas, sprites)

    /// `force_reload` false: Load textures from disk if not loaded, otherwise fast-swap the existing data in
    /// `force_reload` true: Always reload textures from disk
    member this.MakeActive(name: string, force_reload: bool) : unit =
        let atlas, sprites =
            match this.Textures with
            | Some(atlas, sprites) when not force_reload -> (atlas, sprites)
            | _ -> this.ReloadAtlas(name)

        Texture.claim_texture_unit atlas |> ignore

        for texture_id, sprite in sprites do
            Sprites.cache.Add(texture_id, sprite, false)

    member this.MakeInactive() : unit =
        match this.Textures with
        | None -> ()
        | Some(atlas, _) -> Texture.unclaim_texture_unit atlas

    static member Create(noteskin: Noteskin) : LoadedNoteskin =
        { Noteskin = noteskin; Textures = None }

    interface IDisposable with
        member this.Dispose() : unit =
            if not this.Noteskin.IsEmbedded then
                (this.Noteskin :> IDisposable).Dispose()

                match this.Textures with
                | Some(atlas, sprites) ->
                    Texture.unclaim_texture_unit atlas
                    sprites |> Array.iter(snd >> Sprite.destroy >> ignore)
                | None -> ()
