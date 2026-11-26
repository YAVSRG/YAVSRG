namespace Interlude.Content

open System.Collections.Generic
open Percyqaz.Flux.Audio

module Sounds =

    let private entries = Dictionary<string, SoundEffect>()

    let get (id: string) : SoundEffect =
        if entries.ContainsKey(id) then entries.[id] else failwithf "No such loaded sound: %s" id

    let add (id: string) (sound: SoundEffect) : unit =
        if entries.ContainsKey(id) then
            entries.[id].Free()
            entries.Remove(id) |> ignore

        entries.Add(id, sound)

    let init () =
        Audio.current_device_changed.Add(fun () ->
            for fx in entries.Keys do
                entries.[fx].ChangeDevice()
        )
