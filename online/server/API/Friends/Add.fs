namespace Interlude.Web.Server.API.Friends

open NetCoreServer
open Prelude
open Prelude.Web
open Prelude.Web.Requests
open Interlude.Web.Server.API
open Interlude.Web.Server.Domain.Core

module Add =

    open Friends.Add

    let handle
        (body: string, _query_params: Map<string, string array>, headers: Map<string, string>, response: HttpResponse)
        =
        async {
            let user_id, _ = authorize headers

            match JSON.FromString(body) with
            | Error _ -> raise(BadRequestException None)
            | Ok(request: Request) ->

            match User.by_username request.User with
            | Some(id, _) ->
                match Friends.add(user_id, id) with
                | Ok() -> response.ReplyJson(true)
                | Error _ -> response.ReplyJson(false) // todo: get this reason back to the user
            | None -> response.ReplyJson(false)
        }
