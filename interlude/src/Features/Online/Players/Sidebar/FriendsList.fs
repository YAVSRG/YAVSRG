namespace Interlude.Features.Online.Players

open Percyqaz.Flux.Windowing
open Percyqaz.Flux.UI
open Prelude.State.Localisation
open Interlude.UI
open Prelude.Web.Requests
open Interlude.Features.Online

type private FriendsList(ctx: PlayerListContext) =
    inherit
        WebRequestContainer<Friends.List.Response>(
            fun this ->
                if Network.status = Network.Status.LoggedIn then
                    Friends.List.get(fun response ->
                        GameThread.defer(fun () ->
                            match response with
                            | Some result -> this.SetData(result)
                            | None -> this.ServerError()
                        )
                    )
                else
                    this.Offline()
            , fun _ data ->
                FlowContainer
                    .Vertical<PlayerButton>(PlayerButton.HEIGHT)
                    .Spacing(Style.PADDING)
                    .With(
                        seq {
                            for player in data.Friends do
                                yield
                                    PlayerButton(ctx, player.Username, player.Color)
                                        .With(
                                            Text(
                                                if player.Online then
                                                    %"online.players.status.online"
                                                else
                                                    %"online.players.status.offline"
                                            )
                                                .Color(
                                                    if player.Online then Colors.text_green_2 else Colors.text_greyout
                                                )
                                                .Align(Alignment.RIGHT)
                                                .Position(Position.Shrink(20.0f, 10.0f))
                                        )
                        }
                    )
                |> ScrollContainer
                :> Widget
        )

    override this.Init(parent: Widget) : unit =
        base.Init(parent)
        ctx.OnFriendsChanged.Add(this.Reload)
