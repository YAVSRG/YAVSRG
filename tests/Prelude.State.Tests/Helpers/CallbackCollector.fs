namespace Prelude.State.Tests.Helpers

open System.Runtime.CompilerServices

type CallbackCollector<'T>() =

    let events = ResizeArray<'T>()

    member this.Add(x: 'T) : unit = events.Add(x)

    member this.Clear() : unit = events.Clear()

    member this.Count: int = events.Count

    member this.Any() : bool = this.Count <> 0

    member this.Latest: 'T =
        if events.Count > 0 then events.[events.Count - 1] else failwith "No events have been added"

    [<Extension>]
    static member Collect(event: IEvent<'T>) : CallbackCollector<'T> =
        let collector = CallbackCollector<_>()
        event.Add(collector.Add)
        collector
