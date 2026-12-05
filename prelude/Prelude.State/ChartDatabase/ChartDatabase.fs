namespace Prelude.State.ChartDatabase

open System.IO
open System.Collections.Generic
open System.Collections.Concurrent
open Percyqaz.Common
open Percyqaz.Data.Sqlite
open Prelude
open Prelude.Charts

type ChartDatabase =
    internal
        {
            Database: Database
            Cache: ConcurrentDictionary<string, ChartMeta>
            LockObject: obj
            FastLoaded: bool
            AssetStorage: AssetStorage
            mutable RecalculationNeeded: bool
            ChartsAddedEvent: Event<string array>
            ChartsRemovedEvent: Event<unit>
        }

    member this.Entries = this.Cache.Values

    member this.OnChartsAdded = this.ChartsAddedEvent.Publish
    member this.OnChartsRemoved = this.ChartsRemovedEvent.Publish

    member this.GetChart(chart_id: string) : Result<Chart, string> =
        DbCharts.get_chart chart_id this.Database

    member this.TryGetCachedChartMeta(chart_id: string) : ChartMeta option =
        match this.Cache.TryGetValue(chart_id) with
        | true, v -> Some v
        | false, _ -> None

    member this.GetChartMeta(chart_id: string) : ChartMeta option =
        lock
            this.LockObject
            (fun () ->

                let inline fetch_chart_meta () : ChartMeta option =
                    match DbCharts.get_meta chart_id this.Database with
                    | Some chart_meta ->
                        this.Cache.[chart_id] <- chart_meta
                        Some chart_meta
                    | None -> None

                match this.TryGetCachedChartMeta(chart_id) with
                | Some existing -> Some existing
                | None -> if this.FastLoaded then None else fetch_chart_meta()
            )

    member this.Import(imported_charts: ImportChart seq) : unit =

        let already_moved = Dictionary<string, string>()

        let inline copy_asset (absolute_path: string) : AssetLocation =
            if already_moved.ContainsKey(absolute_path) then
                AssetLocation.Hash(already_moved.[absolute_path])

            elif File.Exists(absolute_path) then
                let hash = this.AssetStorage.Add(absolute_path)
                already_moved.[absolute_path] <- hash
                AssetLocation.Hash(hash)

            else
                AssetLocation.Missing

        let inline import_asset (asset: ImportAsset) : AssetLocation =
            match asset with
            | ImportAsset.Copy absolute_path -> copy_asset(absolute_path)

            | ImportAsset.Link absolute_path ->
                if File.Exists(absolute_path) then AssetLocation.Absolute(absolute_path) else AssetLocation.Missing

            | ImportAsset.Download hash -> AssetLocation.Hash(hash)
            | ImportAsset.Missing -> AssetLocation.Missing

        let inline merge_incoming_chart_with_existing
            (incoming_chart: Chart, incoming_meta: ChartMeta)
            : Chart * ChartMeta =
            match this.Cache.TryGetValue(incoming_meta.Hash) with
            | false, _ -> incoming_chart, incoming_meta
            | true, existing_meta ->

                let merged_meta, existing_takes_priority =
                    incoming_meta.MergeWithExisting(existing_meta)

                if existing_takes_priority then
                    match this.GetChart(incoming_meta.Hash) with
                    | Error _ -> incoming_chart, merged_meta
                    | Ok existing_chart -> existing_chart, merged_meta

                else
                    incoming_chart, merged_meta

        let inline store_original (loaded_from_path: string, hash: string) : unit =
            if File.Exists(loaded_from_path) then
                let extension = Path.GetExtension(loaded_from_path).ToLowerInvariant()

                let origins_folder =
                    Path.Combine(get_game_folder "Songs", ".origins", hash.Substring(0, 2))

                Directory.CreateDirectory(origins_folder) |> ignore

                let origin_path = Path.Combine(origins_folder, hash + extension)

                if not(File.Exists(origin_path)) then
                    File.Copy(loaded_from_path, origin_path)

        let now = Timestamp.now()

        let successful_hashes = ResizeArray<string>()

        lock
            this.LockObject
            (fun () ->
                seq {
                    for import_chart in imported_charts do
                        let incoming_meta = ChartMeta.CreateFromImport(now, import_chart, import_asset)
                        let incoming_chart = import_chart.Chart
                        store_original(import_chart.LoadedFromPath, incoming_meta.Hash)

                        let accepted_chart, accepted_meta =
                            merge_incoming_chart_with_existing(incoming_chart, incoming_meta)

                        this.Cache.[accepted_meta.Hash] <- accepted_meta
                        successful_hashes.Add(accepted_meta.Hash)
                        yield accepted_meta, accepted_chart
                }
                |> fun charts -> DbCharts.save_batch charts this.Database

                if successful_hashes.Count > 0 then
                    this.ChartsAddedEvent.Trigger(successful_hashes.ToArray())
            )

    member this.Delete(chart_meta: ChartMeta) : unit =
        lock
            this.LockObject
            (fun () ->
                this.Cache.Remove(chart_meta.Hash) |> ignore
                DbCharts.delete chart_meta.Hash this.Database |> ignore
                this.ChartsRemovedEvent.Trigger()
            )

    member this.Delete(chart_metas: ChartMeta seq) : unit =
        lock
            this.LockObject
            (fun () ->
                for chart_meta in chart_metas do
                    this.Cache.Remove(chart_meta.Hash) |> ignore

                DbCharts.delete_batch (Seq.map _.Hash chart_metas) this.Database |> ignore
                this.ChartsRemovedEvent.Trigger()
            )

    member this.DeleteBackground(chart_meta: ChartMeta) : unit =
        assert this.FastLoaded

        lock
            this.LockObject
            (fun () ->
                let remove_bg_file (hash: string) : unit =
                    if this.AssetStorage.Contains(hash) then
                        this.AssetStorage.Remove(hash) |> ignore

                let remove_bg_from_database (bg: AssetLocation) : unit =
                    assert bg.HasPath

                    let charts_sharing_bg =
                        this.Cache.Values |> Seq.filter(fun chart_meta -> chart_meta.Background = bg) |> Array.ofSeq

                    Logging.Debug "Deleting background from %i charts that use it" charts_sharing_bg.Length

                    for chart_meta in charts_sharing_bg do
                        this.Cache.[chart_meta.Hash] <- { chart_meta with Background = AssetLocation.Deleted }

                    DbCharts.update_background_batch
                        (charts_sharing_bg |> Seq.map(fun meta -> meta.Hash, AssetLocation.Deleted))
                        this.Database

                match chart_meta.Background with
                | AssetLocation.Deleted
                | AssetLocation.Missing -> ()
                | AssetLocation.Hash hash as bg_to_delete ->
                    remove_bg_file(hash)
                    remove_bg_from_database(bg_to_delete)
                | AssetLocation.Absolute _ as bg_to_delete -> remove_bg_from_database(bg_to_delete)
            )

    member private this.ChangePacks(chart_meta: ChartMeta, packs: Set<string>) : unit =
        lock
            this.LockObject
            (fun () ->

                if packs.IsEmpty then
                    this.Delete(chart_meta)
                else
                    this.Cache.[chart_meta.Hash] <- { chart_meta with Packs = packs }
                    DbCharts.update_packs_batch [ chart_meta.Hash, packs ] this.Database
            )

    member this.AddToPack(chart_meta: ChartMeta, pack: string) : unit =
        this.ChangePacks(chart_meta, chart_meta.Packs.Add(pack))

    member this.RemoveFromPack(chart_meta: ChartMeta, pack: string) : unit =
        this.ChangePacks(chart_meta, chart_meta.Packs.Remove(pack))

    member this.RemoveFromPack(chart_metas: ChartMeta seq, pack: string) : unit =
        lock
            this.LockObject
            (fun () ->

                let still_in_packs = ResizeArray<string * Set<string>>()
                let now_in_no_packs = ResizeArray<string>()

                for chart_meta in chart_metas do
                    let remaining_packs = chart_meta.Packs.Remove(pack)

                    if remaining_packs.IsEmpty then
                        this.Cache.Remove(chart_meta.Hash) |> ignore
                        now_in_no_packs.Add(chart_meta.Hash)

                    else
                        this.Cache.[chart_meta.Hash] <- { chart_meta with Packs = remaining_packs }
                        still_in_packs.Add(chart_meta.Hash, remaining_packs)

                DbCharts.update_packs_batch still_in_packs this.Database
                DbCharts.delete_batch now_in_no_packs this.Database |> ignore
            )

    member inline internal this.VacuumSqlite() : unit =
        lock this.LockObject (fun () -> Database.exec_raw "VACUUM;" this.Database |> ignore)

    static member CreateFullyLoaded(database: Database, asset_storage: AssetStorage) : ChartDatabase =

        let inline chart_has_pattern_data (chart_meta: ChartMeta) =
            chart_meta.Length > 0.0f<ms> && chart_meta.Patterns.Density90 <> 0.0f< / rate>

        let inline load_charts_into_cache (cache: ConcurrentDictionary<string, ChartMeta>) : bool =
            let mutable recalculation_needed = true

            for chart_meta in DbCharts.fast_load database do
                if recalculation_needed && chart_has_pattern_data(chart_meta) then
                    recalculation_needed <- false

                cache.[chart_meta.Hash] <- chart_meta

            if cache.Count = 0 then
                recalculation_needed <- false

            recalculation_needed

        let migrated_database = ChartDatabaseMigrations.migrate(database)
        let cache = ConcurrentDictionary()
        let recalculation_needed = load_charts_into_cache(cache)

        {
            Database = migrated_database
            Cache = cache
            LockObject = obj()
            FastLoaded = true
            AssetStorage = asset_storage
            RecalculationNeeded = recalculation_needed
            ChartsAddedEvent = Event<string array>()
            ChartsRemovedEvent = Event<unit>()
        }

    static member CreateFullyLoaded(database: Database) : ChartDatabase =
        let default_asset_storage =
            FileSystemAssetStorage(Path.Combine(get_game_folder "Songs", ".assets"))

        ChartDatabase.CreateFullyLoaded(database, default_asset_storage)

    static member CreateLazyLoaded(database: Database, asset_storage: AssetStorage) : ChartDatabase =
        let migrated_database = ChartDatabaseMigrations.migrate(database)

        {
            Database = migrated_database
            Cache = ConcurrentDictionary()
            LockObject = obj()
            FastLoaded = false
            AssetStorage = asset_storage
            RecalculationNeeded = false
            ChartsAddedEvent = Event<string array>()
            ChartsRemovedEvent = Event<unit>()
        }

    static member CreateLazyLoaded(database: Database) : ChartDatabase =
        let default_asset_storage =
            FileSystemAssetStorage(Path.Combine(get_game_folder "Songs", ".assets"))

        ChartDatabase.CreateLazyLoaded(database, default_asset_storage)
