namespace Workflow.Editor

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Gui
open Workflow

/// The editor as a program for a host: the host gives what the platform does (keeping the flow, a download, the clipboard), the window's own messages are `Gui`, and a window of another size is told to
/// the model.
module App =

    let theme (size: Vec2) (_: Model) : Theme = if Shell.isCompact size then Theme.touch Theme.dark else Theme.dark

    let program (env: Env) : Program<Model, Msg> =
        { Update = Model.update env
          Lift = Gui
          Unlift = (function Gui u -> Some u | _ -> None)
          Focus = (fun before after -> if before.Sheet <> after.Sheet && after.Sheet = PaletteSheet then Some "palette/query" else None)
          Theme = theme
          Fit = (fun size m -> if size.X = m.Window.X && size.Y = m.Window.Y then None else Some(Fit size))
          View = fun ui size m -> View.view ui size m }

    /// The flow the last session kept, empty when that is what was kept, and the example when nothing was kept or what was kept is not a flow of this editor.
    let initial (env: Env) : Model =
        match Persist.ofJson (env.Recall ()) with
        | Some items -> Model.init items
        | None -> Model.init Model.example

    /// A host that runs the editor on a canvas.
    let start (text: ITextEngine) (env: Env) (clock: unit -> float) : Host<Model, Msg> = Host(text, program env, initial env, clock)
