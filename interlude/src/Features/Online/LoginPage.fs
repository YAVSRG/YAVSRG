namespace Interlude.Features.Online

open Percyqaz.Flux.UI
open Prelude.State.Localisation
open Interlude.UI
open Interlude

type LoginPage() =
    inherit Page()

    let mutable waiting_for_browser = false

    let login () : unit =
        if not waiting_for_browser then
            waiting_for_browser <- true
            Game.Network.BeginLogin()

    let info = Callout.Small.Icon(Icons.GLOBE).Title(%"login.waiting_for_discord")

    override this.Content() : Widget =

        this.DisposeOnClose(
            Game.Network.OnLoginSucceeded.Subscribe(fun _ -> Menu.Back()),

            Game.Network.OnWaitingRegistration.Subscribe(fun discord_tag ->
                waiting_for_browser <- false
                RegisterPage(discord_tag).Show()
            ),

            Game.Network.OnLoginFailed.Subscribe(fun _ -> waiting_for_browser <- false),
            Game.Network.OnRegistrationFailed.Subscribe(fun reason ->
                Notifications.Error(%"notification.network.registrationfailed", reason)
                waiting_for_browser <- false
            )
        )

        page_container()
            .With(
                PageButton(%"login.login_with_discord", login).Pos(0),
                CalloutCard(info)
                    .Position(fun (_, h) -> Position.SliceT(400.0f, h))
                    .Conditional(fun () -> waiting_for_browser)
            )

    override this.Title = %"login"
