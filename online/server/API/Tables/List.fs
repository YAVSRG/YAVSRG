namespace Interlude.Web.Server.API.Tables

open NetCoreServer
open Prelude.Web
open Prelude.Web.Requests
open Interlude.Web.Server.API
open Interlude.Web.Server.Domain.Backbeat
open Interlude.Web.Server.Domain.Services

module List =

    open Tables.List

    let mutable cached_response: Response option = None
    let LOCK_OBJ = obj()

    let handle
        (_body: string, _query_params: Map<string, string array>, _headers: Map<string, string>, response: HttpResponse)
        =
        async {
            let generate_response () : Response =
                let tables: Table array =
                    Backbeat.Tables.TABLES
                    |> Map.toArray
                    |> Array.map(fun (id, info) ->
                        {
                            Id = id
                            Info = info
                            LastUpdated = TableLevel.get_time_last_changed id |> Option.defaultValue 0L
                        }
                    )

                { Tables = tables }

            let data =
                lock
                    LOCK_OBJ
                    (fun () ->
                        match cached_response with
                        | Some response -> response
                        | None ->
                            let response = generate_response()
                            cached_response <- Some(response)
                            response
                    )

            response.ReplyJson(data)
        }
