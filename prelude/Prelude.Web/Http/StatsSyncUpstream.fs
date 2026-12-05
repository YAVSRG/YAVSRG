namespace Prelude.State.Stats

open Percyqaz.Data

[<Json.AutoCodec>]
type StatsSyncUpstream =
    {
        Playtime: float
        PracticeTime: float
        GameTime: float
        NotesHit: int

        XP: int64
        KeymodePlaytime: Map<int, float>

        NetworkId: int64
        Month: int
        KeymodePlaytimeThisMonth: Map<int, float>
        PlaytimeThisMonth: float
        XPThisMonth: int64
    }
