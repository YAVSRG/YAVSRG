namespace Interlude.Features.Online

open Prelude.State.UserDatabase
open Prelude.Web.Network
open Percyqaz.Flux.Windowing

[<AutoOpen>]
module Network__DonkeyBridge =

    let Network =
        let game_thread =
            { new IGameThread with
                override this.Defer(action: unit -> unit) : unit = GameThread.defer(action)
                override this.IsCurrent() : bool = GameThread.is_game_thread()
            }

        Network<ScoreInfo>(game_thread)
