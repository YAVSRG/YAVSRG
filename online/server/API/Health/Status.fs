namespace Interlude.Web.Server.API.Health

open NetCoreServer
open Prelude.Web
open Prelude.Web.Requests

module Status =

    open Health.Status

    let mutable private request_counter = 0

    let handle
        (_body: string, _query_params: Map<string, string array>, _headers: Map<string, string>, response: HttpResponse)
        =
        async {
            request_counter <- request_counter + 1

            response.ReplyJson(
                {
                    Status =
                        sprintf
                            "Everything will be ok. This endpoint has been called %i times since last restart."
                            request_counter
                }
                : Response
            )
        }
