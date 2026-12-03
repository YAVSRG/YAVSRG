namespace Percyqaz.Flux.Audio

open System.Collections.Generic
open Percyqaz.Flux.Audio

module LoadedSoundEffects =

    let private entries = Dictionary<string, SoundEffect>()

    let get (id: string) : SoundEffect =
        if entries.ContainsKey(id) then entries.[id] else failwithf "No such loaded sound: %s" id

    let add (id: string) (sound: SoundEffect) : unit =
        if entries.ContainsKey(id) then
            entries.[id].Free()
            entries.Remove(id) |> ignore

        entries.Add(id, sound)

    let device_changed () : unit =
        for fx in entries.Keys do
            entries.[fx].ChangeDevice()
