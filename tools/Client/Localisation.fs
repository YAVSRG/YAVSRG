namespace YAVSRG.CLI

open System
open System.IO
open System.Text.RegularExpressions
open System.Collections.Generic
open Prelude.Mods
open Prelude.State
open Prelude.State.Localisation
open Prelude.State.Library

module Localisation =

    let private load_locale (file: string) : Localisation.LocaleFile =
        match
            Localisation.try_load_file(file, Path.Combine(INTERLUDE_SOURCE_PATH, "Resources", "Locale", file + ".txt"))
        with
        | Ok locale -> locale
        | Error reason -> failwith reason

    let private write_locale (locale: Localisation.LocaleFile, file: string) =
        Localisation.write_file(locale, Path.Combine(INTERLUDE_SOURCE_PATH, "Resources", "Locale", file + ".txt"))

    let locale_check (file: string) (cli_fix_issues: bool) =
        let locale = load_locale file

        let unused_check = Dictionary(locale.Entries)
        let new_locale = Dictionary(locale.Entries)

        let mutable sources = Map.empty<string, string>
        let mutable found = Set.empty<string>

        let find x source =
            if not(found.Contains(x)) then
                found <- Set.add x found
                sources <- Map.add x source sources

        let matches (reg: string) (input: string) =
            seq {
                for m in Regex(reg.Trim()).Matches(input) do
                    yield m.Index, m.Groups.[1].Value
            }

        let files_containing_localisation =
            seq {
                yield! SourceFiles.walk_fs_file_contents(INTERLUDE_SOURCE_PATH)
                yield! SourceFiles.walk_fs_file_contents(Path.Combine(YAVSRG_PATH, "prelude"))
            }

        for filename, file_contents in files_containing_localisation do

            for position, m in matches """ [^%]%"([a-z\-_\.]*)" """ file_contents do
                find m (sprintf "%s (position %i)" filename position)

            for position, m in matches """ %> "([a-z\-_\.]*)" """ file_contents do
                find m (sprintf "%s (position %i)" filename position)

            for position, m in matches """ Help\s*.Info\("([a-z\-_\.]*)" """ file_contents do
                find m (sprintf "%s (position %i)" filename position)
                find (sprintf "%s.tooltip" m) (sprintf "%s (position %i)" filename position)

            for position, m in matches """ localise\s*"([a-z\-_\.]*)" """ file_contents do
                find m (sprintf "%s (position %i)" filename position)

            for position, m in matches """ localise_with\s*\[.*\]\s*"([a-z\-_\.]*)" """ file_contents do
                find m (sprintf "%s (position %i)" filename position)

            for m in
                Seq.append
                    [ "exit"; "select"; "up"; "down"; "left"; "right" ]
                    (matches """ Hotkeys.register "([a-z0-9\-_\.]*)" """ file_contents |> Seq.map snd) do
                find (sprintf "hotkeys.%s" m) "Hotkeys"
                find (sprintf "hotkeys.%s.tooltip" m) "Hotkeys"

            for m in [ "auto"; "pacemaker" ] do
                find (sprintf "mod.%s" m) "Mods"
                find (sprintf "mod.%s.desc" m) "Mods"

            for m in Mods.AVAILABLE_MODS.Keys do
                find (sprintf "mod.%s" m) "Mods"
                find (sprintf "mod.%s.desc" m) "Mods"

                match Mods.AVAILABLE_MODS.[m].Type with
                | MultipleModes states ->
                    for i in 1L .. states - 1L do
                        find (sprintf "mod.%s.%i" m i) "Mods"
                        find (sprintf "mod.%s.%i.desc" m i) "Mods"
                | _ -> ()

            for i = 0 to 9 do
                find (sprintf "noteskin.notecolors.chord.%i" i) "Note color tooltips"
                find (sprintf "noteskin.notecolors.column.%i" i) "Note color tooltips"

                if i < 9 then
                    find (sprintf "noteskin.notecolors.ddr.%i" i) "Note color tooltips"

            for m in LibraryGrouping.modes.Keys do
                find (sprintf "levelselect.groupby.%s" m) "Level select grouping"

            for m in LibrarySorting.modes.Keys do
                find (sprintf "levelselect.sortby.%s" m) "Level select sorting"

        for m in found |> Seq.sort do
            if unused_check.ContainsKey(m) then
                unused_check.Remove(m) |> ignore
            else
                printfn "'%s' is missing!\nFound in %s" m sources.[m]

                if cli_fix_issues then
                    printf "Enter a value: (Leave blank to skip, enter a space to deliberately leave empty)\n> "

                    match Console.ReadLine() with
                    | "" -> ()
                    | new_value -> new_locale.Add(m, new_value.Trim())

        for m in unused_check.Keys do
            printfn "Unused locale key: %s" m

            if cli_fix_issues then
                printfn "Remove it? [Y/N]"

                match Console.ReadLine().ToLower() with
                | "y" -> new_locale.Remove(m) |> ignore
                | _ -> ()

        if cli_fix_issues then
            write_locale({ locale with Entries = new_locale.AsReadOnly() }, file)

    let locale_rename (file: string) (before: string) =
        let locale = load_locale file

        let to_rename =
            locale.Entries.Keys |> Seq.where(fun key -> key.StartsWith(before)) |> Array.ofSeq

        printfn "This will rename %i keys:" to_rename.Length

        for key in to_rename |> Array.truncate 5 do
            printfn "  %s" key

        if to_rename.Length > 5 then
            printfn "  ..."

        printf "Rename to > "
        let after = Console.ReadLine()

        let replaces (reg: string) (fmt: Printf.StringFormat<string -> string -> string>) (input: string) : string =
            let mutable result = input

            for m in Regex(reg.Trim()).Matches(input) do
                if m.Groups.[2].Value.StartsWith(before) then
                    let replace_from = m.Groups.[0].Value

                    let replace_with =
                        sprintf fmt m.Groups.[1].Value (after + m.Groups.[2].Value.Substring(before.Length))

                    result <- result.Replace(replace_from, replace_with)

            result

        for filename, file_contents in SourceFiles.walk_fs_file_contents INTERLUDE_SOURCE_PATH do
            let replaced_contents =
                file_contents
                |> replaces """ ([^%])%"([a-z\-_\.]*)" """ "%s%%\"%s\""
                |> replaces """ (%> )"([a-z\-_\.]*)" """ "%s\"%s\""
                |> replaces """ Help(\s*).Info\("([a-z\-_\.]*)" """ "Help%s.Info(\"%s\""

            if replaced_contents <> file_contents then
                File.WriteAllText(filename, replaced_contents)

        let new_locale = Dictionary(locale.Entries)

        for key in to_rename do
            new_locale.[after + key.Substring(before.Length)] <- new_locale.[key]
            new_locale.Remove(key) |> ignore

        write_locale({ locale with Entries = new_locale.AsReadOnly() }, file)
