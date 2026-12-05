namespace Prelude.Formats.Conversions

open Prelude
open Prelude.Charts
open Prelude.Formats.Osu

type OsuExportMetadata =
    {
        OD: float
        HP: float
        BackgroundFilename: string
        AudioFilename: string
        MetadataHeader: MetadataOsuHeader
        PreviewTime: int
    }

    static member FromBeatmap(beatmap: Beatmap) : OsuExportMetadata =
        {
            OD = beatmap.Difficulty.OverallDifficulty
            HP = beatmap.Difficulty.HPDrainRate
            BackgroundFilename = beatmap.BackgroundFilename()
            AudioFilename = beatmap.General.AudioFilename
            PreviewTime = beatmap.General.PreviewTime
            MetadataHeader = beatmap.Metadata
        }

    static member Default: OsuExportMetadata =
        {
            OD = 8.0
            HP = 8.0
            BackgroundFilename = "bg.png"
            AudioFilename = "audio.mp3"
            PreviewTime = 0
            MetadataHeader = MetadataOsuHeader.Default
        }

module OsuExporter =

    let notes_to_hitobjects (notes: TimeArray<NoteRow>) (keys: int) : HitObject list =
        let rec ln_lookahead k (snaps: TimeItem<NoteRow> list) =
            match snaps with
            | { Time = offset; Data = nr } :: ss -> if nr.[k] = NoteType.HOLDTAIL then offset else ln_lookahead k ss
            | [] -> failwith "hold note has no end"

        let rec convert (snaps: TimeItem<NoteRow> list) =
            seq {
                match snaps with
                | { Time = offset; Data = nr } :: ss ->
                    for k = 0 to keys - 1 do
                        if nr.[k] = NoteType.NORMAL then
                            yield HitObject.CreateManiaNote(keys, k, offset)
                        elif nr.[k] = NoteType.HOLDHEAD then
                            yield HitObject.CreateManiaHold(keys, k, offset, ln_lookahead k ss)

                    yield! convert ss
                | [] -> ()
            }

        convert(notes |> Array.toList) |> List.ofSeq

    let convert_timing_points
        (bpm: TimeArray<BPM>)
        (sv: TimeArray<float32>)
        (most_common_mspb: float32<ms / beat>)
        : TimingPoint list =

        let result = ResizeArray<TimingPoint>()

        let mutable bpm_i = 0
        let mutable sv_i = 0

        let mutable bpm_multiplier = 1.0f
        let mutable intended_scroll_multiplier = 1.0f

        while bpm_i < bpm.Length && sv_i < sv.Length do

            let next_bpm = bpm.[bpm_i]
            let next_sv = sv.[sv_i]

            if next_bpm.Time <= next_sv.Time then
                bpm_multiplier <- most_common_mspb / next_bpm.Data.MsPerBeat
                bpm_i <- bpm_i + 1
                result.Add(TimingPoint.CreateBPM(next_bpm.Time, next_bpm.Data.MsPerBeat, next_bpm.Data.Meter))
                result.Add(TimingPoint.CreateSV(next_bpm.Time, intended_scroll_multiplier / bpm_multiplier))

            else
                sv_i <- sv_i + 1
                intended_scroll_multiplier <- next_sv.Data
                result.Add(TimingPoint.CreateSV(next_sv.Time, intended_scroll_multiplier / bpm_multiplier))

        // now we have run out of either svs or bpms

        while bpm_i < bpm.Length do

            let next_bpm = bpm.[bpm_i]
            bpm_multiplier <- most_common_mspb / next_bpm.Data.MsPerBeat
            bpm_i <- bpm_i + 1
            result.Add(TimingPoint.CreateBPM(next_bpm.Time, next_bpm.Data.MsPerBeat, next_bpm.Data.Meter))
            result.Add(TimingPoint.CreateSV(next_bpm.Time, intended_scroll_multiplier / bpm_multiplier))

        while sv_i < sv.Length do

            let next_sv = sv.[sv_i]
            sv_i <- sv_i + 1
            intended_scroll_multiplier <- next_sv.Data
            result.Add(TimingPoint.CreateSV(next_sv.Time, intended_scroll_multiplier / bpm_multiplier))

        List.ofSeq result

    let convert (options: OsuExportMetadata) (chart: Chart) : Beatmap =
        let general: GeneralOsuHeader =
            {
                AudioFilename = options.AudioFilename
                AudioLeadIn = 0
                PreviewTime = options.PreviewTime
                Countdown = Countdown.None
                SampleSet = SampleSet.Soft
                StackLeniency = 0.7
                Mode = Gamemode.OSU_MANIA
                LetterboxInBreaks = false
                UseSkinSprites = false
                OverlayPosition = OverlayPosition.NoChange
                SkinPreference = ""
                EpilepsyWarning = false
                CountdownOffset = 0
                SpecialStyle = false
                WidescreenStoryboard = false
                SamplesMatchPlaybackRate = false
            }

        let editor = EditorOsuHeader.Default

        let diff =
            {
                CircleSize = float chart.Keys
                OverallDifficulty = System.Math.Round(options.OD, 1) |> max 0.0 |> min 10.0
                HPDrainRate = System.Math.Round(options.HP, 1) |> max 0.0 |> min 10.0
                ApproachRate = 5.0
                SliderMultiplier = 1.4
                SliderTickRate = 1.0
            }

        {
            General = general
            Editor = editor
            Metadata = options.MetadataHeader
            Difficulty = diff
            Events = [ Background(options.BackgroundFilename, 0, 0) ]
            Objects = notes_to_hitobjects chart.Notes chart.Keys
            Timing = convert_timing_points chart.BPM chart.SV (Chart.find_most_common_bpm chart)
        }
