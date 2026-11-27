namespace Prelude.Data.Options

open System
open System.IO
open System.IO.Compression
open System.Collections.Generic
open Percyqaz.Common
open Prelude
open Prelude.Skins
open Prelude.Skins.Noteskins
open Prelude.Skins.HudLayouts

type ILoadedSkin<'Icon> =
    inherit IDisposable

    abstract member Skin: Skin
    abstract member Metadata: SkinMetadata with get, set
    abstract member Noteskin: Noteskin option
    abstract member HUD: HudLayout option
    abstract member Icon: 'Icon option

    abstract member MakeNoteskinActive: force_reload: bool -> unit
    abstract member MakeHUDActive: force_reload: bool -> unit
    abstract member MakeNoteskinInactive: unit -> unit
    abstract member MakeHUDInactive: unit -> unit

type SkinLoader<'Icon> =

    abstract member Create: skin: Skin * noteskin: Noteskin option * hud: HudLayout option -> ILoadedSkin<'Icon>

type SkinLibraryDefaults =
    { DefaultNoteskin: Noteskin; DefaultNoteskinMeta: SkinMetadata; DefaultHudMeta: SkinMetadata }

type SkinLibrary<'Icon>(skin_loader: SkinLoader<'Icon>, defaults: SkinLibraryDefaults) =

    let mutable initialised = false

    let loaded_skins = Dictionary<string, ILoadedSkin<'Icon>>()

    /// Skin IDs are: *chocolate_default (represents embedded skin/noteskin), or the name of a folder under Skins
    /// Skins consist of a noteskin (optional) and a HUD (optional)
    /// Skin IDs can interchangeably refer to the Skin container folder, the Noteskin within it, or the HUD within it
    let DEFAULT_NOTESKIN_ID = "*chocolate_default"

    let DEFAULT_HUD_FOLDER = "User"

    /// Skin ID representing which skin's noteskin is selected
    let _selected_noteskin_id = Setting.simple DEFAULT_NOTESKIN_ID

    /// Skin ID representing which skin's HUD is selected
    let _selected_hud_id = Setting.simple DEFAULT_HUD_FOLDER

    let mutable current_noteskin = defaults.DefaultNoteskin
    let mutable current_hud = Unchecked.defaultof<HudLayout>
    let mutable current_noteskin_meta = defaults.DefaultNoteskinMeta
    let mutable current_hud_meta = defaults.DefaultHudMeta

    member this.CurrentNoteskin: Noteskin = current_noteskin

    member this.CurrentHUD: HudLayout = current_hud
    member this.CurrentNoteskinMeta: SkinMetadata = current_noteskin_meta
    member this.CurrentHUDMeta: SkinMetadata = current_hud_meta

    member this.NoteskinExists(id: string) : bool =
        loaded_skins.ContainsKey(id) && loaded_skins.[id].Noteskin.IsSome

    member this.HUDExists(id: string) : bool =
        loaded_skins.ContainsKey(id) && loaded_skins.[id].HUD.IsSome

    member this.Load() : unit =

        for skin in loaded_skins.Values do
            (skin :> IDisposable).Dispose()

        loaded_skins.Clear()

        loaded_skins.Add(
            DEFAULT_NOTESKIN_ID,
            skin_loader.Create(Skin.CreateVirtual(defaults.DefaultNoteskinMeta), Some defaults.DefaultNoteskin, None)
        )

        // migrate old noteskins folder
        let would_be_skins_folder = Path.Combine(Directory.GetCurrentDirectory(), "Skins")

        let would_be_noteskins_folder =
            Path.Combine(Directory.GetCurrentDirectory(), "Noteskins")

        if not(Directory.Exists(would_be_skins_folder)) && Directory.Exists(would_be_noteskins_folder) then
            Logging.Info("Relocating old Noteskins folder to 'Skins'")
            Directory.Move(would_be_noteskins_folder, would_be_skins_folder)

        // extract any .isk zips
        for zip in
            Directory.EnumerateFiles(get_game_folder "Skins")
            |> Seq.filter(fun p -> Path.GetExtension(p).ToLower() = ".isk") do
            let target = Path.ChangeExtension(zip, null)

            let target =
                if Directory.Exists(target) && Directory.EnumerateFileSystemEntries(target) |> Seq.isEmpty |> not then
                    sprintf "%s_%i" target (Timestamp.now())
                else
                    target

            try
                try
                    Directory.Delete(target)
                with _ ->
                    ()

                Logging.Info "Extracting %s to a folder" (Path.GetFileName(zip))
                ZipFile.ExtractToDirectory(zip, target)
                File.Delete(zip)
            with err ->
                Logging.Error "Error extracting noteskin '%s': %s" zip err.Message

        // migrate old noteskins
        for source in Directory.EnumerateDirectories(get_game_folder "Skins") do
            if NoteskinToSkinMigration.folder_should_migrate source then
                match NoteskinToSkinMigration.migrate_folder source with
                | Ok() -> Logging.Info "Migrating noteskin '%s' to new skin format" (Path.GetFileName(source))
                | Error err ->
                    Logging.Error "Error migrating noteskin '%s' to new skin format: %O" (Path.GetFileName(source)) err

        // load all skins and their parts
        for source in Directory.EnumerateDirectories(get_game_folder "Skins") |> Seq.where Skin.Exists do
            let id = Path.GetFileName(source)

            if id = DEFAULT_NOTESKIN_ID then
                failwith "How did we get here?"

            match Skin.FromPath(source) with
            | Ok skin ->

                let noteskin =
                    match skin.NoteskinFolder() with
                    | None -> None
                    | Some noteskin_path ->
                        match Noteskin.FromPath(noteskin_path) with
                        | Error err ->
                            Logging.Error "  Failed to load noteskin in '%s': %O" id err
                            None
                        | Ok noteskin -> Some noteskin

                let hud =
                    match skin.HudFolder() with
                    | None -> None
                    | Some hud_path ->
                        match HudLayout.FromPath(hud_path) with
                        | Error err ->
                            Logging.Error "  Failed to load HUD in '%s': %O" id err
                            None
                        | Ok hud -> Some hud

                loaded_skins.Add(id, skin_loader.Create(skin, noteskin, hud))

            | Error err -> Logging.Error "  Failed to load skin '%s': %O" id err

        // fallback HUD
        if not(loaded_skins.ContainsKey(DEFAULT_HUD_FOLDER)) then
            let hud, skin =
                Skin.CreateDefaultWithHUD(defaults.DefaultHudMeta, Path.Combine(get_game_folder "Skins", "User"))

            loaded_skins.Add(DEFAULT_HUD_FOLDER, skin_loader.Create(skin, None, Some hud))

        elif loaded_skins.[DEFAULT_HUD_FOLDER].HUD.IsNone then
            let hud, skin =
                Skin.CreateDefaultWithHUD(defaults.DefaultHudMeta, Path.Combine(get_game_folder "Skins", "User"))

            loaded_skins.[DEFAULT_HUD_FOLDER].Dispose()
            // todo: small bug where noteskin exists but not hud, on this load skin will not load
            loaded_skins.[DEFAULT_HUD_FOLDER] <- skin_loader.Create(skin, None, Some hud)

        // ensure selected IDs exist
        if not(this.NoteskinExists(_selected_noteskin_id.Value)) then
            Logging.Warn "Noteskin '%s' not found, switching to default" _selected_noteskin_id.Value
            _selected_noteskin_id.Value <- DEFAULT_NOTESKIN_ID

        current_noteskin <- loaded_skins.[_selected_noteskin_id.Value].Noteskin.Value
        current_noteskin_meta <- loaded_skins.[_selected_noteskin_id.Value].Metadata
        loaded_skins.[_selected_noteskin_id.Value].MakeNoteskinActive(false)

        if not(this.HUDExists(_selected_noteskin_id.Value)) then
            Logging.Warn "HUD '%s' not found, switching to default" _selected_hud_id.Value
            _selected_hud_id.Value <- DEFAULT_HUD_FOLDER

        current_hud <- loaded_skins.[_selected_hud_id.Value].HUD.Value
        current_hud_meta <- loaded_skins.[_selected_hud_id.Value].Metadata
        loaded_skins.[_selected_hud_id.Value].MakeHUDActive(false)

    member this.Init() : unit =
        this.Load()
        Logging.Debug "Loaded %i skins" loaded_skins.Count
        initialised <- true

    member this.ReloadCurrentNoteskin() : unit =
        current_noteskin <- loaded_skins.[_selected_noteskin_id.Value].Noteskin.Value
        current_noteskin_meta <- loaded_skins.[_selected_noteskin_id.Value].Metadata
        current_noteskin.ReloadFromDisk()
        loaded_skins.[_selected_noteskin_id.Value].MakeNoteskinActive(true)

    member this.ReloadCurrentHUD() : unit =
        current_hud <- loaded_skins.[_selected_hud_id.Value].HUD.Value
        current_hud_meta <- loaded_skins.[_selected_hud_id.Value].Metadata
        current_hud.ReloadFromDisk()
        loaded_skins.[_selected_hud_id.Value].MakeHUDActive(true)

    member this.SelectNoteskin(new_id: string) : unit =
        if initialised then
            let old_id = _selected_noteskin_id.Value

            if not(this.NoteskinExists(new_id)) then
                Logging.Warn "Noteskin '%s' not found, switching to default" new_id
                _selected_noteskin_id.Value <- DEFAULT_NOTESKIN_ID
            else
                _selected_noteskin_id.Value <- new_id

            current_noteskin <- loaded_skins.[_selected_noteskin_id.Value].Noteskin.Value
            current_noteskin_meta <- loaded_skins.[_selected_noteskin_id.Value].Metadata

            if _selected_noteskin_id.Value <> old_id then

                if this.NoteskinExists(old_id) then
                    loaded_skins.[old_id].MakeNoteskinInactive()

                loaded_skins.[_selected_noteskin_id.Value].MakeNoteskinActive(false)
        else
            _selected_noteskin_id.Value <- new_id

    member this.SelectHUD(new_id: string) : unit =
        if initialised then
            let old_id = _selected_hud_id.Value

            if not(this.HUDExists(new_id)) then
                Logging.Warn "HUD '%s' not found, switching to default" new_id
                _selected_hud_id.Value <- DEFAULT_HUD_FOLDER
            else
                _selected_hud_id.Value <- new_id

            current_hud <- loaded_skins.[_selected_hud_id.Value].HUD.Value
            current_hud_meta <- loaded_skins.[_selected_hud_id.Value].Metadata

            if _selected_hud_id.Value <> old_id then

                if this.HUDExists(old_id) then
                    loaded_skins.[old_id].MakeHUDInactive()

                loaded_skins.[_selected_hud_id.Value].MakeHUDActive(false)
        else
            _selected_hud_id.Value <- new_id

    member this.SelectedHUD = _selected_hud_id.Value

    member this.SelectedNoteskin = _selected_noteskin_id.Value

    member this.GetIcon(skin_id: string) : 'Icon option =
        if loaded_skins.ContainsKey(skin_id) then loaded_skins.[skin_id].Icon else None

    member this.SaveNoteskinConfig(new_config: NoteskinConfig) : unit =
        if not current_noteskin.IsEmbedded then
            current_noteskin.Config <- new_config

    member this.SaveHUDConfig(new_config: HudConfig) : unit = current_hud.Config <- new_config

    member this.SaveSkinMeta(id: string, new_meta: SkinMetadata) : unit =
        if loaded_skins.ContainsKey(id) then
            loaded_skins.[id].Metadata <- new_meta

            if id = _selected_noteskin_id.Value then
                current_noteskin_meta <- new_meta

            if id = _selected_hud_id.Value then
                current_hud_meta <- new_meta

    member this.CreateUserNoteskinFromDefault(username: string option) : bool =

        let noteskin_name =
            match username with
            | Some u -> sprintf "%s's skin" u
            | None -> "Your skin"

        let can_go_in_user_folder =
            loaded_skins.[DEFAULT_HUD_FOLDER].Skin.NoteskinFolder().IsNone

        let id =
            if can_go_in_user_folder then
                DEFAULT_HUD_FOLDER
            else
                Text.RegularExpressions.Regex(@"[^a-zA-Z0-9_\-'\s]").Replace(noteskin_name, "")
                + "-"
                + DateTime.Now.ToString("ddMMyyyyHHmmss")

        let target_skin_config = Path.Combine(get_game_folder "Skins", id, "skin.json")
        let target_noteskin_folder = Path.Combine(get_game_folder "Skins", id, "Noteskin")

        defaults.DefaultNoteskin.ExtractToFolder(target_noteskin_folder) |> ignore

        JSON.ToFile
            (target_skin_config, true)
            { defaults.DefaultNoteskinMeta with Editor = Option.defaultValue "Unknown" username |> Some }

        this.Load()
        this.SelectNoteskin(id)
        true

    member this.OpenNoteskinFolder(id: string) : bool =
        if this.NoteskinExists(id) then
            match loaded_skins.[id].Noteskin.Value.Source with
            | Embedded _ -> false
            | Folder f ->
                open_directory f
                true
        else
            false

    member this.OpenHUDFolder(id: string) : bool =
        if this.HUDExists(id) then
            match loaded_skins.[id].HUD.Value.Source with
            | Embedded _ -> false
            | Folder f ->
                open_directory f
                true
        else
            false

    member this.OpenSkinFolder(id: string) : bool =
        if loaded_skins.ContainsKey(id) then
            match loaded_skins.[id].Skin.Source with
            | Embedded _ -> false
            | Folder f ->
                open_directory f
                true
        else
            false

    member this.DeleteNoteskin(id: string) : bool =
        if this.NoteskinExists(id) then
            match loaded_skins.[id].Noteskin.Value.Source with
            | Embedded _ -> false
            | Folder f ->
                if _selected_noteskin_id.Value = id then
                    this.SelectNoteskin(DEFAULT_NOTESKIN_ID)

                try
                    Directory.Delete(f, true)

                    if not(this.HUDExists(id)) then
                        Directory.Delete(Path.Combine(get_game_folder "Skins", id), true)

                    this.Load()
                    true
                with
                | :? IOException as err ->
                    Logging.Error "IO error while deleting noteskin: %O" err
                    false
                | _ -> reraise()
        else
            false

    member this.DeleteHUD(id: string) : bool =
        if this.HUDExists(id) then
            match loaded_skins.[id].HUD.Value.Source with
            | Embedded _ -> false
            | Folder f ->
                if _selected_hud_id.Value = id then
                    this.SelectHUD(DEFAULT_NOTESKIN_ID)

                try
                    Directory.Delete(f, true)

                    if not(this.NoteskinExists(id)) then
                        Directory.Delete(Path.Combine(get_game_folder "Skins", id), true)

                    this.Load()
                    true
                with
                | :? IOException as err ->
                    Logging.Error "IO error while deleting hud: %O" err
                    false
                | _ -> reraise()
        else
            false

    member this.Export(id: string) : bool =
        if loaded_skins.ContainsKey(id) then
            let file_name =
                let original_name = loaded_skins.[id].Metadata.Name

                let file_safe_name =
                    Text.RegularExpressions.Regex(@"[^a-zA-Z0-9_\-'\s]").Replace(original_name, "")

                if file_safe_name = "" then id + ".isk" else file_safe_name + ".isk"

            match loaded_skins.[id].Skin.Source with
            | Embedded _ -> false
            | Folder _ ->
                let target = Path.Combine(get_game_folder "Exports", file_name)

                if loaded_skins.[id].Skin.CompressToZip target then
                    open_directory(get_game_folder "Exports")
                    true
                else
                    false
        else
            false

    /// Each skin ID (where that skin has a noteskin), its noteskin and the metadata of the containing skin, in no particular order
    member this.AvailableNoteskins() : (string * Noteskin * SkinMetadata) seq =
        seq {
            for skin in loaded_skins do
                match skin.Value.Noteskin with
                | Some noteskin -> yield (skin.Key, noteskin, skin.Value.Metadata)
                | None -> ()
        }

    /// Each skin ID (where that skin has a HUD), its HUD and the metadata of the containing skin, in no particular order
    member this.AvailableHUDs() : (string * HudLayout * SkinMetadata) seq =
        seq {
            for skin in loaded_skins do
                match skin.Value.HUD with
                | Some hud -> yield (skin.Key, hud, skin.Value.Metadata)
                | None -> ()
        }
