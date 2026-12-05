namespace Interlude.Options

open System.IO
open System.Diagnostics
open Percyqaz.Common
open Prelude.State.Localisation
open Interlude.Resources

module Localisation =

    let EMBEDDED_LOCALES: Map<string, string> = Map.ofList [ "en_GB", "English" ]
    let mutable available_locales = Set.empty<string>

    let init (selected_language: string) : unit =

        let detect_locales () =
            let locale_dir_path =
                Path.Combine(Path.GetDirectoryName(Process.GetCurrentProcess().MainModule.FileName), "Locale")

            let locales =
                try
                    Directory.GetFiles(locale_dir_path)
                with :? DirectoryNotFoundException ->
                    [||]
                |> Seq.where(fun x -> Path.GetExtension(x).ToLower() = ".txt")
                |> Seq.map(fun x -> Path.GetFileNameWithoutExtension(x))

            available_locales <- Set.union (Set.ofSeq EMBEDDED_LOCALES.Keys) (Set.ofSeq locales)
            Logging.Debug "%i available locales" available_locales.Count

        let get_locale_file (id: string) =
            let locale_path =
                Path.Combine(
                    Path.GetDirectoryName(Process.GetCurrentProcess().MainModule.FileName),
                    "Locale",
                    id + ".txt"
                )

            if EMBEDDED_LOCALES.ContainsKey(id) then
                EmbeddedResource.GetLocale(id) |> Some
            elif File.Exists(locale_path) then
                File.OpenRead(locale_path) :> Stream |> Some
            else
                Logging.Error "Locale not found '%s': It is not built in and there is no file @ %s" id locale_path
                None

        Localisation.init(selected_language, get_locale_file)
        detect_locales()
