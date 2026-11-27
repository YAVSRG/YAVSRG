namespace Interlude.Content

open Prelude.Skins
open Prelude.Skins.Noteskins
open Prelude.Skins.HudLayouts

type ILoadedSkin<'Icon> =
    abstract member Metadata: SkinMetadata with get, set
    abstract member Noteskin: Noteskin option
    abstract member HUD: HudLayout option
    abstract member Icon: 'Icon option

    abstract member MakeNoteskinActive: force_reload: bool -> unit
    abstract member MakeHUDActive: force_reload: bool -> unit
    abstract member MakeNoteskinInactive: unit -> unit
    abstract member MakeHUDInactive: unit -> unit

type SkinLoader<'Icon> =

    abstract member Create: skin: Skin * noteskin: Noteskin option * hud: HudLayout -> ILoadedSkin<'Icon>
