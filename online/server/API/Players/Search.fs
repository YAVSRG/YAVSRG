namespace Interlude.Web.Server.API.Players

open NetCoreServer
open Prelude.Web
open Prelude.Web.Requests
open Interlude.Web.Server.API
open Interlude.Web.Server.Domain.Core

module Search =

    open Players.Search

    let handle
        (_body: string, query_params: Map<string, string array>, headers: Map<string, string>, response: HttpResponse)
        =
        async {
            require_query_parameter query_params "query"
            let _, _ = authorize headers

            let matches = User.search_by_username query_params.["query"].[0]
            let users = User.by_ids(matches |> Array.map fst)

            response.ReplyJson(
                { Matches = users |> Array.map(fun (_, x) -> { Username = x.Username; Color = x.Color }) }: Response
            )
        }
