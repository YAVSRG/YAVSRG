namespace Prelude.State.Stats

open System
open Percyqaz.Common

[<AutoOpen>]
module StatsHelpers =

    let SESSION_TIMEOUT = 2L * 60L * 60L * 1000L // 2 hours
    let STREAK_TIMEOUT = 60L * 1000L // 1 minute
    let QUIT_PENALTY = -100L

    let safe_stat_max (original: float) (incoming: float) : float =
        if Double.IsFinite(incoming) then
            max original incoming
        else
            Logging.Error "Incoming sync value was %f, ignoring" incoming
            original

    let safe_stat_max32 (original: float32) (incoming: float32) : float32 =
        if Single.IsFinite(incoming) then
            max original incoming
        else
            Logging.Error "Incoming sync value was %f, ignoring" incoming
            original

    let combine_playtimes
        (op: float -> float -> float)
        (total: Map<int, float>)
        (session: Map<int, float>)
        : Map<int, float> =
        Map.fold
            (fun (playtimes: Map<int, float>) (keymode: int) (incoming_time: float) ->
                playtimes.Change(
                    keymode,
                    function
                    | None -> Some incoming_time
                    | Some existing_time -> Some(op existing_time incoming_time)
                )
            )
            total
            session

    let add_playtimes = combine_playtimes (+)
