namespace Interlude.Features.Collections

open Percyqaz.Common
open Percyqaz.Flux.UI
open Prelude.State.Localisation
open Prelude.State.UserDatabase
open Interlude
open Interlude.UI

type EditPlaylistPage(name: string, playlist: Playlist) =
    inherit Page()

    let new_name = Setting.simple name |> Setting.alphanumeric

    member this.SaveChanges() : unit =
        if new_name.Value <> name && new_name.Value.Length > 0 then
            if Game.Collections.RenamePlaylist(name, new_name.Value) then
                CollectionActions.collection_modified_ev.Trigger()
            else
                Notifications.Error(
                    %"notification.collection_rename_failed.title",
                    %"notification.collection_rename_failed.body"
                )

                Logging.Debug("Rename failed, maybe that name already exists?")

    override this.Content() : Widget =

        this.OnClose(this.SaveChanges)

        page_container()
            .With(
                PageTextEntry(%"collections.edit.playlist_name", new_name).Pos(0),
                PageSetting(%"collections.edit.icon", SelectDropdown(CreatePlaylistPage.Icons, playlist.Icon)).Pos(2),
                PageButton(
                    %"collections.edit.delete",
                    fun () ->
                        ConfirmPage(
                            [ name ] %> "misc.confirmdelete",
                            fun () ->
                                if Game.Collections.Delete(name) then
                                    CollectionActions.collection_modified_ev.Trigger()
                                    Menu.Back()
                        )
                            .Show()
                )
                    .TextColor(Colors.red_accent)
                    .Icon(Icons.TRASH)
                    .Pos(5)
            )

    override this.Title = name
