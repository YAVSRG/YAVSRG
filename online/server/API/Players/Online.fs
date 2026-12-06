namespace Interlude.Web.Server.API.Players

open NetCoreServer
open Prelude.Web
open Prelude.Web.Requests
open Interlude.Web.Server.API
open Interlude.Web.Server.Online
open Interlude.Web.Server.Domain.Core

module Online =

    open Players.Online

    let handle
        (_body: string, _query_params: Map<string, string array>, headers: Map<string, string>, response: HttpResponse)
        =
        async {
            let _, _ = authorize headers

            let online = Session.list_online_users()
            let users = User.by_ids(online |> Array.map fst)

            response.ReplyJson(
                { Players = users |> Array.map(fun (_, x) -> { Username = x.Username; Color = x.Color }) }: Response
            )
        }
