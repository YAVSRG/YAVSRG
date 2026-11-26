namespace Interlude.Content

open System.Collections.Generic
open Percyqaz.Flux.Graphics

type SpriteCache() =

    let entries = Dictionary<string, Sprite>()

    member this.Get(id: string) : Sprite =
        if entries.ContainsKey(id) then entries.[id] else failwithf "No such loaded sprite '%s'" id

    member this.Remove(id: string) : unit =
        if entries.ContainsKey(id) then
            Sprite.destroy(entries.[id]) |> ignore
            entries.Remove(id) |> ignore

    member this.Add(id: string, sprite: Sprite, destroy_existing: bool) : unit =
        if destroy_existing then
            this.Remove(id)

        entries.[id] <- sprite

    member this.RemoveAll() : unit =
        for sprite in entries.Values do
            Sprite.destroy sprite |> ignore

        entries.Clear()

module Sprites =

    let cache = SpriteCache()

    let private entries = Dictionary<string, Sprite>()

    let get (id: string) : Sprite = cache.Get(id)

    let remove (id: string) : unit = cache.Remove(id)

    let add (destroy_existing: bool) (id: string) (s: Sprite) : unit = cache.Add(id, s, destroy_existing)
