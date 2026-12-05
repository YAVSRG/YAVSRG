namespace Prelude.State.Tests.Helpers

open Prelude.State.Stats

type VirtualClock(start_time: int64) =
    inherit Clock()
    let mutable time = start_time
    override this.Now() : int64 = time

    member this.Add(milliseconds: int64) : unit = time <- time + milliseconds

    member inline this.AddSeconds(seconds: int64) : unit = this.Add(seconds * 1000L)

    member inline this.AddMinutes(minutes: int64) : unit = this.AddSeconds(minutes * 60L)
    member inline this.AddHours(hours: int64) : unit = this.AddMinutes(hours * 60L)
