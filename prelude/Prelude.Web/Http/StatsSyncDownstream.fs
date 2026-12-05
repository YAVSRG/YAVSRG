namespace Prelude.State.Stats

open Percyqaz.Data

[<Json.AutoCodec>]
type StatsSyncDownstream =
    {
        NetworkId: int64

        PlayTime: float
        PracticeTime: float
        GameTime: float
        NotesHit: int

        XP: int64
        KeymodePlaytime: Map<int, float>
    }
