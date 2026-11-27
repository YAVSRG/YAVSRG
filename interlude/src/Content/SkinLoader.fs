namespace Interlude.Content

open System
open Prelude.Skins
open Prelude.Skins.Noteskins
open Prelude.Skins.HudLayouts

type ILoadedSkin<'Icon> =
    inherit IDisposable

    abstract member Skin: Skin
    abstract member Metadata: SkinMetadata with get, set
    abstract member Noteskin: Noteskin option
    abstract member HUD: HudLayout option with get, set
    abstract member Icon: 'Icon option

    abstract member MakeNoteskinActive: force_reload: bool -> unit
    abstract member MakeHUDActive: force_reload: bool -> unit
    abstract member MakeNoteskinInactive: unit -> unit
    abstract member MakeHUDInactive: unit -> unit

type SkinLoader<'Icon> =

    abstract member Create: skin: Skin * noteskin: Noteskin option * hud: HudLayout option -> ILoadedSkin<'Icon>
