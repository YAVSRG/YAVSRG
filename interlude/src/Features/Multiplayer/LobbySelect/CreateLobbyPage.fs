namespace Interlude.Features.Multiplayer

open Percyqaz.Common
open Percyqaz.Flux.UI
open Prelude.State.Localisation
open Interlude.UI
open Interlude

type CreateLobbyPage() =
    inherit Page()

    let name =
        Setting.simple(Game.Network.Username + "'s lobby") |> Setting.alphanumeric

    let submit () = Game.Network.CreateLobby(name.Value)

    override this.Content() : Widget =
        page_container()
            .With(
                PageTextEntry(%"create_lobby.name", name).Pos(0),
                PageButton(
                    %"confirm.yes",
                    (fun () ->
                        submit()
                        Menu.Back()
                    ),
                    Disabled = fun () -> name.Value = ""
                )
                    .Pos(3)
            )
        :> Widget

    override this.Title = %"create_lobby"
