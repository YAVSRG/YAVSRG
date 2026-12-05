namespace Prelude

open System
open System.IO
open System.Diagnostics
open Percyqaz.Common

[<AutoOpen>]
module Helpers =

#if DEBUG
    let DEV_MODE = true
#else
    let DEV_MODE = false
#endif

    /// Takes a function and returns an equivalent function BUT if given the same input repeatedly it will reuse the previous value instead of recalculating
    /// Used to optimise repeated calls to chart calculations where you are likely to make several for one selected chart before changing to another
    let internal cached (f: 'A -> 'B) : 'A -> 'B =
        let LOCK_OBJ = obj()
        let mutable previous: ('A * 'B) option = None

        fun (x: 'A) ->
            match
                lock
                    LOCK_OBJ
                    (fun () ->
                        match previous with
                        | Some(_x, _y) when x = _x -> Some _y
                        | _ -> None
                    )
            with
            | Some cached_calculation -> cached_calculation
            | None ->
                let res = f x
                lock LOCK_OBJ (fun () -> previous <- Some(x, res))
                res

    let open_directory (path: string) : unit =
        ProcessStartInfo("file://" + Path.GetFullPath(path), UseShellExecute = true) |> Process.Start |> ignore

    let open_url (url: string) : unit =
        try
            Process.Start(ProcessStartInfo(url, UseShellExecute = true)) |> ignore
        with err ->
            Logging.Debug "Failed to open url '%s' in browser: %O" url err

    let get_game_folder (name: string) : string =
        let p = Path.Combine(Directory.GetCurrentDirectory(), name)
        Directory.CreateDirectory(p) |> ignore
        p

    let inline format_duration_ms (ms: 'T) : string =
        let ms = float32 ms

        if ms > 3600_000f then
            sprintf
                "%i:%02i:%02i"
                (ms / 3600_000f |> floor |> int)
                ((ms / 60_000f) % 60f |> floor |> int)
                ((ms / 1_000f) % 60f |> floor |> int)
        else
            sprintf "%i:%02i" ((ms / 60_000f) % 60f |> floor |> int) ((ms / 1_000f) % 60f |> floor |> int)

    let format_timespan (ts: TimeSpan) : string =

        if ts < TimeSpan.Zero then "IN THE FUTURE?"
        elif ts.TotalDays > 365.0 then sprintf "%.0fy" (ts.TotalDays / 365.0)
        elif ts.TotalDays > 30.0 then sprintf "%.0fmo" (ts.TotalDays / 30.0)
        elif ts.TotalDays > 7.0 then sprintf "%.0fw" (ts.TotalDays / 7.0)
        elif ts.TotalDays > 1.0 then sprintf "%.0fd" ts.TotalDays
        elif ts.TotalHours > 1.0 then sprintf "%.0fh" ts.TotalHours
        elif ts.TotalMinutes > 1.0 then sprintf "%.0fm" ts.TotalMinutes
        else sprintf "%.0fs" ts.TotalSeconds

    let format_long_time (time: float) : string =
        let seconds = time / 1000.0
        let minutes = seconds / 60.0
        let hours = minutes / 60.0

        if hours > 1 then
            sprintf "%ih %02im" (floor hours |> int) (floor(minutes % 60.0) |> int)
        else
            sprintf "%im %02is" (floor minutes |> int) (floor(seconds % 60.0) |> int)

    let format_short_time (time: float) : string =
        let seconds = time / 1000.0
        let minutes = seconds / 60.0
        let hours = minutes / 60.0

        if hours >= 1 then
            sprintf "%i:%02i:%02i" (floor hours |> int) (floor(minutes % 60.0) |> int) (floor(seconds % 60.0) |> int)
        else
            sprintf "%02i:%02i" (floor(minutes % 60.0) |> int) (floor(seconds % 60.0) |> int)

    let current_level (xp: int64) : int =
        (float xp / 999.0 |> sqrt |> floor |> int) + 1

    let xp_for_level (level: int) : int64 =
        int64(level - 1) * int64(level - 1) * 999L

    /// The local "rhythm game calendar day" is a term I made up
    /// It is the date this timestamp falls on relative to the user (i.e. respects the timezone of the machine)
    /// BUT the next day starts at 4am instead of midnight
    /// Example: A timestamp for 2am on the 2nd of January your time = "1st of January" as a rhythm game calendar day
    /// Example: A timestamp for 11pm on the 1st of January your time = "1st of January" as well
    /// Used to partition sessions into a calendar for stats viewing purposes
    let timestamp_to_rg_calendar_day (ts: int64) : DateTime =
        Timestamp.to_datetime(ts).Subtract(TimeSpan.FromHours(4.0)).ToLocalTime().Date

    /// The global "rhythm game month" this timestamp falls into
    /// Used for global monthly leaderboards which should be timezone-independent
    /// The borders between months are exactly the standard borders in UTC
    let timestamp_to_leaderboard_month (ts: int64) : int =
        let utc_date = Timestamp.to_datetime(ts)
        let start = 2025 * 12
        utc_date.Month + utc_date.Year * 12 - start

    let start_of_leaderboard_month (month: int) : int64 =
        DateTime(2025 + month / 12, (month - 1) %% 12 + 1, 1, 0, 0, 0, DateTimeKind.Utc) |> Timestamp.from_datetime
        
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
