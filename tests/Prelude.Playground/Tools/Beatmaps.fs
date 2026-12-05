module Beatmaps

open System.IO
open Prelude.State.Imports
open Prelude.Formats.Osu

let main() =
    for folder in Directory.EnumerateDirectories(MountedChartSource.DEFAULT_OSU_SONGS_LOCATION) do
        for file in Directory.EnumerateFiles(folder) do
            if file.ToLowerInvariant().EndsWith(".osu") then
                File.Copy(file, "C:/Users/percy/Desktop/compare_original.osu", true)
                match Beatmap.TryReadFromFile(file) with
                | Ok b ->
                    b.WriteToFile("C:/Users/percy/Desktop/compare_new.osu")
                    printfn "Converted %s.\nCheck files for correctness" file
                    System.Console.ReadLine() |> ignore
                | Error reason -> failwithf "Failed to parse %s: %s" file reason