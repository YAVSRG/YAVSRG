namespace Prelude.State.Stats

[<AutoOpen>]
module StatsHelpers =

    let SESSION_TIMEOUT = 2L * 60L * 60L * 1000L // 2 hours
    let STREAK_TIMEOUT = 60L * 1000L // 1 minute
    let QUIT_PENALTY = -100L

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
