namespace Prelude.State.Exports

open System.IO
open System.IO.Compression
open System.Runtime.CompilerServices
open Prelude.Charts
open Prelude.Formats.Osu
open Prelude.Formats.Conversions
open Prelude.State.ChartDatabase

type ExportToOsz =

    [<Extension>]
    static member ToOsuExportMetadata(chart_meta: ChartMeta, od: float, hp: float) : OsuExportMetadata =
        {
            OD = od
            HP = hp
            BackgroundFilename =
                match chart_meta.Background with
                | AssetLocation.Absolute s -> Path.GetFileName(s)
                | AssetLocation.Hash _
                | AssetLocation.Missing
                | AssetLocation.Deleted -> "bg.png"
            AudioFilename =
                match chart_meta.Audio with
                | AssetLocation.Absolute s -> Path.GetFileName(s)
                | AssetLocation.Hash _
                | AssetLocation.Missing
                | AssetLocation.Deleted -> "audio.mp3"
            PreviewTime = int chart_meta.PreviewTime
            MetadataHeader =
                { MetadataOsuHeader.Default with
                    Title = chart_meta.Title
                    TitleUnicode = Option.defaultValue chart_meta.Title chart_meta.TitleNative
                    Artist = chart_meta.Artist
                    ArtistUnicode = Option.defaultValue chart_meta.Artist chart_meta.ArtistNative
                    Creator = chart_meta.Creator
                    Version = chart_meta.DifficultyName
                }
        }

    /// Creates an .osz representation of the chart in the given folder `export_folder`
    /// If successful, the exported beatmap data + the filename of the .osz are returned
    static member Export
        (od: float, hp: float, chart: Chart, chart_meta: ChartMeta, export_folder: string)
        : Result<Beatmap * string, exn> =
        try
            let beatmap = OsuExporter.convert (chart_meta.ToOsuExportMetadata(od, hp)) chart

            let file_name = beatmap.Filename()
            let archive_file_name = file_name.Replace(".osu", ".osz")
            let archive_path = Path.Combine(export_folder, archive_file_name)

            use fs = File.Open(archive_path, FileMode.Create)
            use archive = new ZipArchive(fs, ZipArchiveMode.Create, false)

            do
                let osu_file_entry = archive.CreateEntry(file_name)
                use osu_file_stream = osu_file_entry.Open()
                beatmap.WriteToStream(osu_file_stream, false)

            do
                match chart_meta.Background.Path with
                | Some bg_path when File.Exists(bg_path) ->
                    use fs = File.Open(bg_path, FileMode.Open)

                    let bg_file_entry =
                        archive.CreateEntry(
                            beatmap.Events
                            |> Seq.pick(
                                function
                                | Background(bg, _, _) -> Some bg
                                | _ -> None
                            )
                        )

                    use bg_file_stream = bg_file_entry.Open()
                    fs.CopyTo(bg_file_stream)
                | _ -> ()

            do
                match chart_meta.Audio.Path with
                | Some audio_path when File.Exists(audio_path) ->
                    use fs =
                        File.Open(audio_path, FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite)

                    let audio_file_entry = archive.CreateEntry(beatmap.General.AudioFilename)
                    use audio_file_stream = audio_file_entry.Open()
                    fs.CopyTo(audio_file_stream)
                | _ -> ()

            Ok(beatmap, archive_file_name)
        with err ->
            Error err
