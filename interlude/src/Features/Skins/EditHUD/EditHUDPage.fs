namespace Interlude.Features.Skins.EditHUD

open Percyqaz.Common
open Percyqaz.Flux.Graphics
open Percyqaz.Flux.UI
open Prelude
open Interlude.Content
open Interlude.UI
open Interlude.Features.Skins
open Prelude.Skins.HudLayouts

type EditHUDPage(ctx: PositionerContext) =
    inherit Page()

    let hud_id = Content.Skins.SelectedHUD
    let hud = Content.Skins.CurrentHUD
    let meta = Content.HUDMeta

    let name = Setting.simple meta.Name
    let author = Setting.simple meta.Author
    let editor = Setting.simple(meta.Editor |> Option.defaultValue "")

    let preview =
        new SkinPreview(SkinPreview.RIGHT_HAND_SIDE(0.35f).TranslateY(-100.0f))

    let textures_tab = TextureGrid.HUD(hud)
    let problems_tab = ProblemList.HUD(hud)

    let general_tab =
        NavigationContainer
            .Column(WrapNavigation = false)
            .With(
                PageTextEntry(%"skin.name", name).Pos(0),
                PageTextEntry(%"skin.author", author).Help(Help.Info("skin.author")).Pos(2),
                PageTextEntry(%"skin.editor", editor).Help(Help.Info("skin.editor")).Pos(4),
                PageButton(
                    %"skins.export",
                    fun () ->
                        if not(Content.Skins.Export(hud_id)) then
                            Notifications.Error(
                                %"notification.export_skin_failure.title",
                                %"notification.export_skin_failure.body"
                            )
                )
                    .Icon(Icons.UPLOAD)
                    .Help(Help.Info("skins.export"))
                    .Pos(8, 2, PageWidth.Full),
                PageButton(%"skins.open_folder", fun () -> Content.Skins.OpenHUDFolder(hud_id) |> ignore)
                    .Icon(Icons.FOLDER)
                    .Pos(10, 2, PageWidth.Full),
                PageButton(
                    %"skins.delete",
                    fun () ->
                        ConfirmPage(
                            [ meta.Name ] %> "hud.delete.confirm",
                            fun () ->
                                if Content.Skins.DeleteHUD(hud_id) then
                                    Menu.Back()
                        )
                            .Show()
                )
                    .TextColor(Colors.red_accent)
                    .Icon(Icons.TRASH)
                    .Pos(12, 2, PageWidth.Full)
            )

    let elements_tab =
        let columns =
            let w = Render.width()

            if w < 1600.0f then 3
            elif w < 1760.0f then 4
            else 5

        let grid = GridFlowContainer(100.0f, columns, Spacing = (20.0f, 20.0f))

        for element in HudElement.LIST_ORDER do
            grid.Add(
                ElementCard(
                    element,
                    fun () ->
                        element.EnabledSetting().Set(true)
                        ctx.Select(element)
                        Menu.Exit()
                )
            )

        grid

    let refresh () =
        textures_tab.Refresh()
        problems_tab.Refresh()

    member this.SaveChanges() : unit =
        Content.Skins.SaveSkinMeta(
            hud_id,
            {
                Name = name.Value.Trim()
                Author = author.Value.Trim()
                Editor = let e = editor.Value.Trim() in if e = "" then None else Some e
            }
        )

        ctx.CreateAll()

    override this.Content() : Widget =
        this.OnClose(this.SaveChanges)
        this.DisposeOnDestroy(preview)

        refresh()

        let tab_view_container = SwapContainer(elements_tab)

        let tab_options: (Widget * string) array =
            [|
                elements_tab, %"hud.elements"
                general_tab, %"skins.general"
                textures_tab.Container, %"skins.textures"
                problems_tab.Container, %"skins.problems"
            |]

        NavigationContainer
            .Column()
            .With(
                TabButtons
                    .Create(tab_options, tab_view_container)
                    .Position(Position.SliceT(40.0f, 60.0f).ShrinkR(PAGE_MARGIN_X).ShrinkL(PAGE_MARGIN_X + 480.0f)),
                tab_view_container.Position(Position.Shrink(PAGE_MARGIN_X, PAGE_MARGIN_Y).ExpandB(80.0f))
            )
        |> Container.Create
        |> _.With(preview.Conditional(fun () -> tab_view_container.Current <> elements_tab))
        :> Widget

    override this.Update(elapsed_ms: float, moved: bool) : unit =
        base.Update(elapsed_ms, moved)
        ProblemList.Loader.Join()

    override this.Title = meta.Name

    override this.OnReturnFromNestedPage() : unit =
        refresh()
        preview.Refresh()
