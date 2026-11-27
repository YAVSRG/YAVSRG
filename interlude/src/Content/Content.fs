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

type Content =
    static let mutable library: Library = Unchecked.defaultof<_>
    static let mutable stats: Stats = Unchecked.defaultof<_>
    static let rulesets = RulesetLibrary(get_game_folder("Rulesets"))
    static let tables = TablesLibrary()

    static let skins =
        let defaults =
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

        SkinLibrary(skin_loader, defaults)

    static let charts_added_ev = Event<string>()
    static let charts_removed_ev = Event<unit>()

    static member Init() : unit =
        Themes.init()
        skins.Init()

    static member LoadData() : unit =
        tables.Init()
        rulesets.Load()
        library <- Library.Load()
        library.Charts.OnChartsRemoved.Add(fun () -> GameThread.on_game_thread(fun () -> charts_removed_ev.Trigger()))

        library.Charts.OnChartsAdded.Add(fun hashes ->
            GameThread.on_game_thread(fun () -> charts_added_ev.Trigger(hashes.[0]))
        )

        stats <- Stats.FromUserDatabase(library.UserData)

    static member Deinit() : unit =
        if not(isNull(stats :> obj)) then
            stats.Save()

        if not(isNull(library :> obj)) then
            library.Save()

    static member Library: Library = library
    static member UserData: UserDatabase = library.UserData
    static member Charts: ChartDatabase = library.Charts
    static member Collections: Collections = library.Collections
    static member Stats: Stats = stats

    static member Tables: TablesLibrary = tables
    static member ThemeConfig: ThemeConfig = Themes.current_config
    static member Skins: SkinLibrary<Sprite> = skins
    static member NoteskinConfig: NoteskinConfig = skins.CurrentNoteskin.Config
    static member Noteskin: Noteskin = skins.CurrentNoteskin
    static member NoteskinMeta: SkinMetadata = skins.CurrentNoteskinMeta
    static member HUD: HudConfig = skins.CurrentHUD.Config
    static member HUDMeta: SkinMetadata = skins.CurrentHUDMeta
    static member Texture(id: string) : Sprite = Sprites.cache.Get(id)
    static member Rulesets: RulesetLibrary = rulesets

    static member OnChartsAdded = charts_added_ev.Publish
    static member OnChartsRemoved = charts_removed_ev.Publish
