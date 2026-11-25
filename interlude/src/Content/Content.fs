namespace Interlude.Content

open Percyqaz.Flux.Windowing
open Percyqaz.Flux.Graphics
open Prelude
open Prelude.Data.Options
open Prelude.Skins
open Prelude.Skins.HudLayouts
open Prelude.Skins.Noteskins
open Prelude.Skins.Themes
open Prelude.Backbeat
open Prelude.Data.ChartDatabase
open Prelude.Data.Library
open Prelude.Data.UserDatabase
open Prelude.Data.Stats

type Content =
    static let mutable library: Library = Unchecked.defaultof<_>
    static let mutable stats: Stats = Unchecked.defaultof<_>
    static let rulesets = RulesetLibrary(get_game_folder("Rulesets"))
    static let tables = TablesLibrary()

    static let charts_added_ev = Event<string>()
    static let charts_removed_ev = Event<unit>()

    static member Init() : unit =
        Themes.init()
        Skins.init()
        Sounds.init()

    static member LoadData() : unit =
        tables.Init()
        rulesets.Load()
        library <- Library.Load()
        stats <- Stats.FromUserDatabase(library.UserData)

        library.Charts.OnChartsAdded.Add(fun hashes ->
            GameThread.on_game_thread(fun () -> charts_added_ev.Trigger(hashes.[0]))
        )

        library.Charts.OnChartsRemoved.Add(fun () -> GameThread.on_game_thread(fun () -> charts_removed_ev.Trigger()))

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

    static member Table: Table option = tables.Current
    static member Tables = tables
    static member ThemeConfig: ThemeConfig = Themes.current_config
    static member Theme: Theme = Themes.current
    static member NoteskinConfig: NoteskinConfig = Skins.current_noteskin.Config
    static member Noteskin: Noteskin = Skins.current_noteskin
    static member NoteskinMeta: SkinMetadata = Skins.current_noteskin_meta
    static member HUD: HudConfig = Skins.current_hud.Config
    static member HUDMeta: SkinMetadata = Skins.current_hud_meta
    static member Texture(id: string) : Sprite = Sprites.get(id)
    static member Rulesets = rulesets

    static member OnChartsAdded = charts_added_ev.Publish
    static member OnChartsRemoved = charts_removed_ev.Publish
