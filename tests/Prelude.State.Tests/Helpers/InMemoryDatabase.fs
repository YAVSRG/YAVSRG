namespace Prelude.State.Tests.Helpers

open System.Runtime.CompilerServices
open System.Runtime.InteropServices
open Percyqaz.Data.Sqlite
open Prelude.State.UserDatabase
open Prelude.State.ChartDatabase

type InMemoryDatabase =

    static member Create() : Database * _ = Database.in_memory "interlude"

    static member CreateIsolated([<CallerMemberName; Optional; DefaultParameterValue("")>] id: string) : Database * _ =
        let db, conn = Database.in_memory("interlude_" + id)
        UserDatabase.CreateLazyLoaded(db) |> ignore
        ChartDatabase.CreateLazyLoaded(db) |> ignore
        db, conn
