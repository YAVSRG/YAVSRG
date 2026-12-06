namespace Interlude.Features.Play

open System.Collections.Generic
open Percyqaz.Flux.UI
open Prelude.Skins.HudLayouts
open Prelude.State.UserDatabase
open Prelude.Web.Network
open Interlude.Features.Play

[<RequireQualifiedAccess>]
type HudContextInner =
    | Play
    | Practice
    | Replay of auto: bool * overlay_shown: (unit -> bool)
    | Spectate of replays: Dictionary<string, LobbyPlayerReplayInfo<ScoreInfo>>
    | Multiplayer of replays: Dictionary<string, LobbyPlayerReplayInfo<ScoreInfo>>
    | Editor

type HudContext =
    {
        Screen: IContainer<Widget>
        Playfield: Playfield
        State: PlayState
        Config: HudConfig
        Inner: HudContextInner
    }
