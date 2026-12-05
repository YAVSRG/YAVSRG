namespace Interlude.Features.Rulesets

open Percyqaz.Common
open Percyqaz.Flux.UI
open Prelude.Gameplay.Rulesets
open Prelude.State.Localisation
open Interlude.UI
open Interlude

type SCRulesetPage() =
    inherit Page()

    let judge = Setting.simple 4

    let create () =
        Game.Rulesets.Install(SC.create judge.Value) |> ignore
        Menu.Back()
        Menu.Back()

    override this.Content() : Widget =
        page_container()
            .With(
                PageSetting(
                    %"ruleset.sc_judge",
                    SelectDropdown(seq { 2..9 } |> Seq.map(fun j -> j, j.ToString()) |> Array.ofSeq, judge)
                )
                    .Pos(0, 2, PageWidth.Custom(PAGE_LABEL_WIDTH + 200.0f)),
                PageButton.Once(%"rulesets.create", create).Pos(3)
            )

    override this.Title = %"rulesets.create.sc"
