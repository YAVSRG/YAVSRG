namespace Prelude.State

open Prelude
open Prelude.Mods
open Prelude.Skins
open Prelude.Skins.HudLayouts
open Prelude.Skins.Noteskins
open Prelude.State.ChartDatabase
open Prelude.State.Library
open Prelude.State.Options
open Prelude.State.UserDatabase
open Prelude.State.Stats
open Prelude.Web.Network

type GameState<'SkinIcon>(skin_loader: SkinLoader<'SkinIcon>, skin_defaults: SkinLibraryDefaults) =
    let mutable library: Library = Unchecked.defaultof<_>
    let mutable stats: Stats = Unchecked.defaultof<_>
    let rulesets = RulesetLibrary(get_game_folder("Rulesets"))
    let tables = TablesLibrary()
    let skins = SkinLibrary(get_game_folder("Skins"), skin_loader, skin_defaults)
    let mutable network: Network = Unchecked.defaultof<_>
    let mutable selected_chart: SelectedChart = Unchecked.defaultof<_>
    let mutable local_scores: LocalScores = Unchecked.defaultof<_>
    let mutable online_scores: OnlineScores = Unchecked.defaultof<_>
    let mutable initialised = false

    member this.Init() : unit = skins.Init()

    member this.LoadData
        (
            chart_hash: string,
            selected_mods: ModState,
            background_loader: BackgroundLoader,
            song_loader: SongLoader,
            game_thread: IGameThread,
            leaderboard: LeaderboardNetwork
        ) : unit =
        tables.Init()
        rulesets.Load()
        library <- Library.Load()
        stats <- Stats.FromUserDatabase(library.UserData)

        network <- Network(game_thread)
        network.Init()
        let note_colors = skins.CurrentNoteskin.Config.NoteColors
        selected_chart <- SelectedChart(library, rulesets, note_colors, background_loader, song_loader)
        local_scores <- LocalScores(selected_chart, rulesets, library.UserData)
        online_scores <- OnlineScores(selected_chart, rulesets, leaderboard)
        AutomaticLeaderboardSync.Init(selected_chart, local_scores, online_scores, leaderboard)
        selected_chart.SelectStartupSong(chart_hash, 1.0f<rate>, selected_mods)

        initialised <- true

    member this.Deinit() : unit =
        if initialised then
            stats.Save()
            library.Save()
            network.Deinit()

    member this.Initialised: bool = initialised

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

    member this.Network: Network = network
    member this.SelectedChart: SelectedChart = selected_chart
    member this.LocalScores: LocalScores = local_scores
    member this.OnlineScores: OnlineScores = online_scores

    member this.Update() : unit =
        if this.Initialised then
            this.SelectedChart.Update()
            this.LocalScores.Update()
            this.OnlineScores.Update()
