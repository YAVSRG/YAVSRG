namespace Interlude.Features.OptionsMenu.Library

open Percyqaz.Flux.UI
open Percyqaz.Flux.Windowing
open Prelude.State.Localisation
open Interlude.UI
open Interlude.Features.Mounts
open Interlude.Features.Import
open Interlude.Features.Import.Osu
open Interlude.Features.Import.Etterna
open Interlude.Features.Tables.Browser
open Interlude.Features.Skins.Browser
open Interlude.Features.Rulesets
open Interlude.Features.Tables

type ImportsPage() =
    inherit Page()

    static member GetOsuSongs() : PageButton =
        PageButton(%"beatmap_browser", fun () -> BeatmapBrowserPage().Show())

    static member GetEtternaPacks() : PageButton =
        PageButton(%"etterna_pack_browser", fun () -> EtternaPacksBrowserPage().Show())

    static member GetSkins() : PageButton =
        PageButton(%"skins.browser", fun () -> SkinsBrowserPage().Show())

    static member GetTables() : PageButton =
        PageButton(%"tables.browser", fun () -> TableBrowserPage().Show())

    static member ImportOsuSkins() : PageButton =
        PageButton(%"skins.import_from_osu", fun () -> OsuSkinsListPage(FileDrop.import_osu_skin_folder).Show())

    static member ImportFromFile() : PageButton =
        PageButton(
            %"imports.from_file",
            fun () ->
                FileDialog.pick_files(
                    null,
                    "osz,osu,qp,qua,zip,sm,osk,isk,osr,ruleset",
                    function
                    | FileDialogMultipleResult.Ok paths ->
                        if Screen.current_type = ScreenType.LevelSelect then
                            Menu.Exit()

                        FileDrop.handle_many(paths)
                    | FileDialogMultipleResult.Cancelled -> ()
                    | FileDialogMultipleResult.Error -> () // error toast
                )
        )
            .Icon(Icons.FILE_PLUS)

    static member ImportFromFolder() : PageButton =
        PageButton(
            %"imports.from_folder",
            fun () ->
                FileDialog.pick_folder(
                    null,
                    function
                    | FileDialogResult.Ok path -> FileDrop.handle(path)
                    | FileDialogResult.Cancelled -> ()
                    | FileDialogResult.Error -> () // error toast
                )
        )
            .Icon(Icons.FOLDER_PLUS)

    override this.Content() : Widget =
        let lhs_actions =
            NavigationContainer
                .Column()
                .WrapNavigation(false)
                .With(
                    ImportsPage.ImportFromFile().Pos(0, 2, PageWidth.Full),
                    ImportsPage.ImportFromFolder().Pos(2, 2, PageWidth.Full),

                    ImportsPage.GetOsuSongs().Pos(5, 2, PageWidth.Full),
                    ImportsPage.GetEtternaPacks().Pos(7, 2, PageWidth.Full),
                    ImportsPage.GetSkins().Pos(9, 2, PageWidth.Full),
                    ImportsPage.GetTables().Pos(11, 2, PageWidth.Full),
                    ImportsPage.ImportOsuSkins().Pos(14, 2, PageWidth.Full),

                    PageButton(%"rulesets", fun () -> SelectRulesetPage().Show()).Pos(17, 2, PageWidth.Full),
                    PageButton(%"library.tables", fun () -> SelectTablePage(ignore).Show()).Pos(19, 2, PageWidth.Full)
                )

        NavigationContainer
            .Row()
            .With(
                lhs_actions.Position(Position.Shrink(PAGE_MARGIN_X, PAGE_MARGIN_Y).SlicePercentL(0.5f)),
                MountDisplay
                    .CreateAll()
                    .Position(Position.Shrink(PAGE_MARGIN_X).SliceR(MountDisplay.WIDTH).SliceY(MountDisplay.ALL_HEIGHT))
            )

    override this.Footer() : Widget =
        Container
            .Create(base.Footer())
            .With(
                Text(Icons.INFO + " " + %"imports.drag_and_drop_hint")
                    .Align(Alignment.RIGHT)
                    .Position(Position.SliceB(80.0f).SliceY(55.0f).ShrinkR(40.0f).ShrinkL(300.0f))
            )

    override this.Title = sprintf "%s %s" Icons.DOWNLOAD (%"menu.import")
