namespace Interlude.Features.OptionsMenu

open Percyqaz.Common
open Percyqaz.Flux.UI
open Prelude.State.Localisation
open Interlude.UI
open Interlude
open Interlude.Content
open Interlude.Features.Skins

type OptionsPage() =
    inherit Page()

    let page_body = SwapContainer()
    let mutable current_tab = OptionsTab.Gameplay
    let mutable on_destroy_current_tab = ignore
    let mutable on_return_current_tab = ignore

    let content_setting: Setting<OptionsTab> =
        Setting.make
            (fun new_tab ->
                if
                    current_tab = new_tab
                    && (
                        match page_body.Current with
                        | :? Dummy -> false
                        | _ -> true
                    )
                then
                    ()
                else

                on_destroy_current_tab()
                current_tab <- new_tab

                match new_tab with
                | OptionsTab.System ->
                    let p = System.SystemPage()
                    on_destroy_current_tab <- p.HandleClose
                    on_return_current_tab <- p.OnReturnFromNestedPage
                    page_body.Current <- p.Content()
                    OptionsTab.MostRecent <- new_tab
                | OptionsTab.Gameplay ->
                    let p = Gameplay.GameplayPage()
                    on_destroy_current_tab <- p.HandleDestroy
                    on_return_current_tab <- p.OnReturnFromNestedPage
                    page_body.Current <- p.Content()
                    OptionsTab.MostRecent <- new_tab
                | OptionsTab.Library ->
                    let p = Library.LibraryPage()
                    on_destroy_current_tab <- p.HandleDestroy
                    on_return_current_tab <- p.OnReturnFromNestedPage
                    page_body.Current <- p.Content()
                    OptionsTab.MostRecent <- new_tab
                | OptionsTab.Noteskins ->
                    let p = SelectSkinsPage()
                    on_destroy_current_tab <- p.HandleDestroy
                    on_return_current_tab <- p.OnReturnFromNestedPage
                    page_body.Current <- p.Content()
                    OptionsTab.MostRecent <- new_tab
                | OptionsTab.SearchResults contents ->
                    on_destroy_current_tab <- ignore
                    on_return_current_tab <- ignore
                    page_body.Current <- contents
            )
            (fun () -> current_tab)

    do content_setting.Set(OptionsTab.MostRecent)

    let header = OptionsPageHeader(content_setting)

    override this.Init(parent: Widget) : unit =
        this.OnClose(fun () ->
            on_destroy_current_tab()
            header.Hide()
        )

        base.Init(parent)
        header.Focus(false)

    override this.Header() : Widget = header |> OverlayContainer :> Widget

    override this.Footer() : Widget =
        OptionsPageFooter()
            .With(
                HotkeyListener(
                    "reload_content",
                    fun () ->
                        Menu.Exit()
                        Themes.reload_current()
                        Game.Skins.Load()
                        Game.Rulesets.Load()
                        Notifications.Result(%"notification.reload_content")
                        OptionsPage().Show()
                        SkinPreview.RefreshAll()
                )
            )
        |> OverlayContainer
        :> Widget

    override this.Content() : Widget =
        content_setting.Set(OptionsTab.MostRecent)
        page_body

    override this.Title = sprintf "%s %s" Icons.SETTINGS (%"options")
    override this.OnEnterNestedPage() : unit = header.Hide()

    override this.OnReturnFromNestedPage() : unit =
        on_return_current_tab()
        header.Show()
