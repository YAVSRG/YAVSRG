namespace Interlude.Features.Skins.EditHUD

open Percyqaz.Flux.UI
open Prelude.State.Localisation
open Interlude.UI

// currently unused
type MultiplayerScoresPage() =
    inherit Page()

    override this.Content() : Widget = Dummy()

    override this.Title = %"hud.multiplayer_scores"
