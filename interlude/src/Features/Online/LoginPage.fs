namespace Interlude.Features.Online

open Percyqaz.Flux.UI
open Prelude.State.Localisation
open Interlude.UI

type LoginPage() =
    inherit Page()

    let mutable waiting_for_browser = false

    let login () : unit =
        if not waiting_for_browser then
            waiting_for_browser <- true
            Network.BeginLogin()

    let info = Callout.Small.Icon(Icons.GLOBE).Title(%"login.waiting_for_discord")

    override this.Content() : Widget =

        this.DisposeOnClose(
            Network.OnLoginSucceeded.Subscribe(fun _ -> Menu.Back()),

            Network.OnWaitingRegistration.Subscribe(fun discord_tag ->
                waiting_for_browser <- false
                RegisterPage(discord_tag).Show()
            ),

            Network.OnLoginFailed.Subscribe(fun _ -> waiting_for_browser <- false),
            Network.OnRegistrationFailed.Subscribe(fun reason ->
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
