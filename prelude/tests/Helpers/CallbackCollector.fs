namespace Prelude.Tests.Helpers

type CallbackCollector<'T>() =

    let events = ResizeArray<'T>()

    member this.Add(x: 'T) : unit = events.Add(x)

    member this.Count = events.Count

    member this.Latest: 'T =
        if events.Count > 0 then events.[events.Count - 1] else failwith "No events have been added"
