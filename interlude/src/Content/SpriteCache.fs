namespace Interlude.Content

open System.Collections.Generic
open System.Runtime.CompilerServices
open Percyqaz.Flux.Graphics

type SpriteCache =

    static let entries = Dictionary<string, Sprite>()

    static member Get(id: string) : Sprite =
        if entries.ContainsKey(id) then entries.[id] else failwithf "No such loaded sprite '%s'" id

    static member Remove(id: string) : unit =
        if entries.ContainsKey(id) then
            Sprite.destroy(entries.[id]) |> ignore
            entries.Remove(id) |> ignore

    static member Add(id: string, sprite: Sprite, destroy_existing: bool) : unit =
        if destroy_existing then
            SpriteCache.Remove(id)

        entries.[id] <- sprite

    static member RemoveAll() : unit =
        for sprite in entries.Values do
            Sprite.destroy sprite |> ignore

        entries.Clear()

    [<Extension>]
    static member CacheWithId(sprite: Sprite, id: string, destroy_existing: bool) : unit =
        SpriteCache.Add(id, sprite, destroy_existing)
