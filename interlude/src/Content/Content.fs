namespace Interlude.Content

open Percyqaz.Flux.Windowing
open Percyqaz.Flux.Graphics
open Prelude
open Prelude.Data.Options
open Prelude.Skins
open Prelude.Skins.HudLayouts
open Prelude.Skins.Noteskins
open Prelude.Skins.Themes
open Prelude.Data.ChartDatabase
open Prelude.Data.Library
open Prelude.Data.UserDatabase
open Prelude.Data.Stats
open Interlude.Resources

type Game<'SkinIcon>(skin_loader: SkinLoader<'SkinIcon>, skin_defaults: SkinLibraryDefaults) =
    let mutable library: Library = Unchecked.defaultof<_>
    let mutable stats: Stats = Unchecked.defaultof<_>
    let rulesets = RulesetLibrary(get_game_folder("Rulesets"))
    let tables = TablesLibrary()
    let skins = SkinLibrary(skin_loader, skin_defaults)

    let charts_added_ev = Event<string>()
    let charts_removed_ev = Event<unit>()

    member this.Init() : unit =
        Themes.init()
        skins.Init()

    member this.LoadData() : unit =
        tables.Init()
        rulesets.Load()
        library <- Library.Load()
        library.Charts.OnChartsRemoved.Add(fun () -> GameThread.on_game_thread(fun () -> charts_removed_ev.Trigger()))

        library.Charts.OnChartsAdded.Add(fun hashes ->
            GameThread.on_game_thread(fun () -> charts_added_ev.Trigger(hashes.[0]))
        )

        stats <- Stats.FromUserDatabase(library.UserData)

    member this.Deinit() : unit =
        if not(isNull(stats :> obj)) then
            stats.Save()

        if not(isNull(library :> obj)) then
            library.Save()

    member this.Library: Library = library
    member this.UserData: UserDatabase = library.UserData
    member this.Charts: ChartDatabase = library.Charts
    member this.Collections: Collections = library.Collections
    member this.Stats: Stats = stats

    member this.Tables: TablesLibrary = tables
    member this.ThemeConfig: ThemeConfig = Themes.current_config
    member this.Skins: SkinLibrary<'SkinIcon> = skins
    member this.NoteskinConfig: NoteskinConfig = skins.CurrentNoteskin.Config
    member this.Noteskin: Noteskin = skins.CurrentNoteskin
    member this.NoteskinMeta: SkinMetadata = skins.CurrentNoteskinMeta
    member this.HUD: HudConfig = skins.CurrentHUD.Config
    member this.HUDMeta: SkinMetadata = skins.CurrentHUDMeta
    member this.Texture(id: string) : Sprite = Sprites.cache.Get(id)
    member this.Rulesets: RulesetLibrary = rulesets

    member this.OnChartsAdded = charts_added_ev.Publish
    member this.OnChartsRemoved = charts_removed_ev.Publish

[<AutoOpen>]
module Content =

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

        Game<Sprite>(skin_loader, skin_defaults)
