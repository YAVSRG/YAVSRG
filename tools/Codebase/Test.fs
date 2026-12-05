namespace YAVSRG.CLI

open System.IO

module Test =

    let private test_has_failures (project: string) : bool =
        Shell.At(Path.Combine(YAVSRG_PATH, "tests", project)).Exec("dotnet", "test --no-build -- NUnit.ConsoleOut=0")
        <> 0

    let run () : bool =
        if Shell.Exec("dotnet", "build") <> 0 then
            printfn "Everything must build!"
            false
        elif
            test_has_failures("Prelude.Tests")
            || test_has_failures("Prelude.State.Tests")
            || test_has_failures("Interlude.Web.Tests.Domain")
        then
            printfn "All tests must pass!"
            false
        else
            true
