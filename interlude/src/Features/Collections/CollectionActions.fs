namespace Interlude.Features.Collections

open Prelude.State.Localisation
open Prelude.State.UserDatabase
open Prelude.State.Library
open Interlude
open Interlude.UI

module CollectionActions =

    let internal collection_modified_ev = Event<unit>()
    let collection_modified = collection_modified_ev.Publish

    let private likes_modified_ev = Event<unit>()
    let likes_modified = likes_modified_ev.Publish

    let is_liked (chart_meta: ChartMeta) : bool =
        Game.Library.Collections.IsLiked(chart_meta.Hash)

    let toggle_liked (chart_meta: ChartMeta) : unit =
        if is_liked chart_meta then
            Game.Library.Collections.Unlike(chart_meta.Hash)
            likes_modified_ev.Trigger()
            Notifications.Result([ chart_meta.Title ] %> "collections.unliked")
        else
            Game.Library.Collections.Like(chart_meta.Hash)
            likes_modified_ev.Trigger()
            Notifications.Result([ chart_meta.Title ] %> "collections.liked")

    let add_to (name: string, collection: Collection, chart_meta: ChartMeta) : bool =
        if
            match collection with
            | Folder c -> c.Add(chart_meta)
            | Playlist p -> p.Add(chart_meta, Game.SelectedChart.Rate, Game.SelectedChart.SelectedMods)
        then
            collection_modified_ev.Trigger()
            Notifications.Result([ chart_meta.Title; name ] %> "collections.added")
            true
        else
            false

    let remove_from (name: string, collection: Collection, chart_meta: ChartMeta, context: LibraryContext) : bool =
        if
            match collection with
            | Folder c -> c.Remove(chart_meta)
            | Playlist p ->
                match context with
                | LibraryContext.Playlist(i, in_name, _) when name = in_name -> p.RemoveAt(i)
                | _ -> p.RemoveSingle(chart_meta)
        then
            collection_modified_ev.Trigger()
            Notifications.Result([ chart_meta.Title; name ] %> "collections.removed")

            if Game.SelectedChart.LibraryContext.Matches(context) then
                Game.SelectedChart.LibraryContext <- LibraryContext.None

            true
        else
            false

    let reorder_up (context: LibraryContext) : bool =
        match context with
        | LibraryContext.Playlist(index, id, data) ->
            if Game.Collections.GetPlaylist(id).Value.MoveChartUp index then
                if Game.SelectedChart.LibraryContext.Matches(context) then
                    Game.SelectedChart.LibraryContext <- LibraryContext.Playlist(index - 1, id, data)

                collection_modified_ev.Trigger()
                true
            else
                false
        | _ -> false

    let reorder_down (context: LibraryContext) : bool =
        match context with
        | LibraryContext.Playlist(index, id, data) ->
            if Game.Collections.GetPlaylist(id).Value.MoveChartDown index then
                if Game.SelectedChart.LibraryContext.Matches(context) then
                    Game.SelectedChart.LibraryContext <- LibraryContext.Playlist(index + 1, id, data)

                collection_modified_ev.Trigger()
                true
            else
                false
        | _ -> false
