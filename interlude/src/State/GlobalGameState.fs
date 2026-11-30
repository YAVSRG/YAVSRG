namespace Interlude

open Prelude.Data.Options
open Prelude.Skins
open Prelude.Skins.HudLayouts
open Prelude.Skins.Noteskins
open Prelude.Data
open Percyqaz.Flux.Graphics
open Interlude.Resources
open Interlude.Content

[<AutoOpen>]
module GlobalGameState =

    let Content =
        let skin_defaults =
            {
                DefaultNoteskin = "chocolate.zip" |> EmbeddedResource.GetStream |> Noteskin.FromZipStream
                DefaultNoteskinMeta = { Name = "Chocolate"; Author = "Percyqaz"; Editor = None }
                DefaultHudMeta = { Name = "User"; Author = "Interlude"; Editor = None }
            }

        let skin_loader =
            { new SkinLoader<Sprite> with
                member this.Create(skin: Skin, noteskin: Noteskin option, hud: HudLayout option) : ILoadedSkin<Sprite> =
                    LoadedSkin.Create(skin, noteskin, hud)
            }

        GameState<Sprite>(skin_loader, skin_defaults)

    let mutable SelectedChart = Unchecked.defaultof<SelectedChart>
