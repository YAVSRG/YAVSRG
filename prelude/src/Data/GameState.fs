namespace Prelude.Data

open Prelude
open Prelude.Skins
open Prelude.Skins.HudLayouts
open Prelude.Skins.Noteskins
open Prelude.Data.ChartDatabase
open Prelude.Data.Library
open Prelude.Data.Options
open Prelude.Data.UserDatabase
open Prelude.Data.Stats

type GameState =
    abstract member Library: Library
    abstract member Rulesets: RulesetLibrary
    abstract member NoteskinConfig: NoteskinConfig

type GameState<'SkinIcon>(skin_loader: SkinLoader<'SkinIcon>, skin_defaults: SkinLibraryDefaults) =
    let mutable library: Library = Unchecked.defaultof<_>
    let mutable stats: Stats = Unchecked.defaultof<_>
    let rulesets = RulesetLibrary(get_game_folder("Rulesets"))
    let tables = TablesLibrary()
    let skins = SkinLibrary(get_game_folder("Skins"), skin_loader, skin_defaults)

    member this.Init() : unit = skins.Init()

    member this.LoadData() : unit =
        tables.Init()
        rulesets.Load()
        library <- Library.Load()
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
    member this.Rulesets: RulesetLibrary = rulesets

    member this.Skins: SkinLibrary<'SkinIcon> = skins
    member this.NoteskinConfig: NoteskinConfig = skins.CurrentNoteskin.Config
    member this.Noteskin: Noteskin = skins.CurrentNoteskin
    member this.NoteskinMeta: SkinMetadata = skins.CurrentNoteskinMeta
    member this.HUD: HudConfig = skins.CurrentHUD.Config
    member this.HUDMeta: SkinMetadata = skins.CurrentHUDMeta

    interface GameState with
        member this.Library = this.Library
        member this.Rulesets = this.Rulesets
        member this.NoteskinConfig = this.NoteskinConfig
