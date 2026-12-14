namespace YAVSRG.CLI

module Play =

    let debug_run () : unit =
        Shell.At(INTERLUDE_SOURCE_PATH).Exec("dotnet", "run --configuration Debug -v q") |> ignore
