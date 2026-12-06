namespace Interlude.Features.Score

open Percyqaz.Flux.Graphics
open Percyqaz.Flux.UI
open Prelude.State.Localisation
open Interlude.UI
open Interlude.Features.Online

type Username() =
    inherit StaticWidget(NodeType.None)

    override this.Draw() : unit =
        let area = this.Bounds.Shrink(30.0f, 0.0f).ShrinkB(15.0f)

        let username =
            if Network.Credentials.Username <> "" then
                Network.Credentials.Username
            else
                %"network.connection.not_logged_in"

        let icon, color =
            match Network.Status with
            | NetworkStatus.NotConnected
            | NetworkStatus.Connecting
            | NetworkStatus.ConnectionFailed -> Icons.USER_X, Colors.grey_2
            | NetworkStatus.Connected
            | NetworkStatus.LoggedIn -> Icons.GLOBE, Colors.green_accent

        Render.rect area Colors.shadow_1.O2

        Text.fill_b(
            Style.font,
            icon + "  " + username,
            area.Shrink(10.0f, 5.0f),
            (color, Colors.shadow_1),
            Alignment.CENTER
        )
