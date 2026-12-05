namespace Prelude.Formats.Osu

open System
open System.IO
open System.Text

[<Struct>]
type private BeatmapParserState =
    | Nothing
    | Header
    | Events
    | TimingPoints
    | Objects
    | Colors

//https://osu.ppy.sh/wiki/en/Client/File_formats/osu_(file_format)
//https://osu.ppy.sh/community/forums/topics/1869?start=12468#p12468

type Beatmap =
    {
        General: GeneralOsuHeader
        Editor: EditorOsuHeader
        Metadata: MetadataOsuHeader
        Difficulty: DifficultyOsuHeader
        Events: StoryboardEvent list
        Objects: HitObject list
        Timing: TimingPoint list
    }

    member this.BackgroundFilename() : string =
        let rec find_background_file (events: StoryboardEvent list) =
            match events with
            | Background(bg, _, _) :: _ -> bg
            | _ :: es -> find_background_file es
            | [] -> ""

        find_background_file(this.Events)

    member this.Filename() : string =
        let clean (s: string) =
            s
            |> String.filter(fun c -> c = ' ' || Char.IsAsciiLetterOrDigit(c))
            |> fun s -> s.Substring(0, min s.Length 200)

        sprintf
            "%s - %s (%s) [%s].osu"
            (clean this.Metadata.ArtistUnicode)
            (clean this.Metadata.TitleUnicode)
            (clean this.Metadata.Creator)
            (clean this.Metadata.Version)

    member this.ToLines() : string seq =
        seq {
            yield "osu file format v14"
            yield ""
            yield "[General]"

            for key, value in this.General.ToMap do
                yield sprintf "%s: %s" key value

            yield ""
            yield "[Editor]"

            for key, value in this.Editor.ToMap do
                yield sprintf "%s: %s" key value

            yield ""
            yield "[Metadata]"

            for key, value in this.Metadata.ToMap do
                yield sprintf "%s: %s" key value

            yield ""
            yield "[Difficulty]"

            for key, value in this.Difficulty.ToMap do
                yield sprintf "%s: %s" key value

            yield ""
            yield "[Events]"

            for object in this.Events do
                yield object.ToString()

            yield ""
            yield "[TimingPoints]"

            for object in this.Timing do
                yield object.ToString()

            yield ""
            yield "[HitObjects]"

            for object in this.Objects do
                yield object.ToString()

            yield ""
        }

    static member FromLines(lines: string seq) : Beatmap =
        let mutable state = Nothing
        let general = ref Map.empty
        let editor = ref Map.empty
        let metadata = ref Map.empty
        let difficulty = ref Map.empty
        let mutable section_ref = general

        let objects = ResizeArray<HitObject>()
        let timing = ResizeArray<TimingPoint>()
        let events = ResizeArray<StoryboardEvent>()

        for line in lines do
            let line = line.TrimEnd()

            match line with
            | "" -> ()
            | _ when line.StartsWith("//") -> ()
            | "[General]" ->
                state <- Header
                section_ref <- general
            | "[Editor]" ->
                state <- Header
                section_ref <- editor
            | "[Metadata]" ->
                state <- Header
                section_ref <- metadata
            | "[Difficulty]" ->
                state <- Header
                section_ref <- difficulty
            | "[Events]" -> state <- Events
            | "[TimingPoints]" -> state <- TimingPoints
            | "[HitObjects]" -> state <- Objects
            | "[Colours]" -> state <- Colors
            | _ ->

            match state with
            | Nothing -> ()
            | Header ->
                let parts = line.Split(':', 2, StringSplitOptions.TrimEntries)

                if parts.Length = 2 then
                    section_ref.Value <- Map.add parts.[0] parts.[1] section_ref.Value
            | Events -> Option.iter events.Add (StoryboardEvent.TryParse(line))
            | TimingPoints -> timing.Add(TimingPoint.FromString(line))
            | Objects -> objects.Add(HitObject.FromString(line))
            | Colors -> ()

        {
            General = GeneralOsuHeader.FromMap(general.Value)
            Editor = EditorOsuHeader.FromMap(editor.Value)
            Metadata = MetadataOsuHeader.FromMap(metadata.Value)
            Difficulty = DifficultyOsuHeader.FromMap(difficulty.Value)
            Events = List.ofSeq events
            Objects = objects |> Seq.sortBy _.Time |> List.ofSeq
            Timing = timing |> Seq.sortBy _.Time |> List.ofSeq
        }

    static member FromStream(stream: Stream) : Beatmap =
        use reader = new StreamReader(stream)

        Beatmap.FromLines(
            seq {
                while not reader.EndOfStream do
                    yield reader.ReadLine()
            }
        )

    static member TryReadFromFile(path: string) : Result<Beatmap, string> =
        try
            use stream = File.OpenRead(path)
            Ok(Beatmap.FromStream(stream))
        with err ->
            Error(err.Message)

    member this.WriteToFile(path: string) : unit =
        this.ToLines() |> fun contents -> File.WriteAllLines(path, contents, Encoding.UTF8)

    member this.WriteToStream(stream: Stream, leave_stream_open: bool) : unit =
        use writer = new StreamWriter(stream, Encoding.UTF8, leaveOpen = leave_stream_open)
        this.ToLines() |> Seq.iter writer.WriteLine

    /// The internal hash osu! uses for a .osu file
    static member Hash(stream: Stream) : string =
        let md5 = Security.Cryptography.MD5.Create()
        md5.ComputeHash(stream) |> Convert.ToHexString |> _.ToLower()

    member this.GenerateExportHash() : string =
        use ms = new MemoryStream()
        this.WriteToStream(ms, true)
        ms.Position <- 0
        Beatmap.Hash(ms)

    static member HashFromFile(path: string) : Result<string, string> =
        try
            use fs = File.OpenRead(path)
            Ok(Beatmap.Hash(fs))
        with err ->
            Error err.Message
