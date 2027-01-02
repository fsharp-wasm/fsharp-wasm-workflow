/// The module that becomes WorkflowApp.wasm: the exports are what runtime/gfx.js (`mount`) calls, plus the counts and places that the page's tests read (a canvas has no DOM to read).
///   start()                         bind the canvas
///   onResize(w, h, ratio)           CSS size of the canvas and the device pixel ratio
///   onPointer(kind, x, y, button)   kind 0 down, 1 up, 2 move, 3 leave
///   onWheel(dx, dy)
///   onKey(kind)                     kind 0 down, 1 up; the key name is fetched with Gfx.pendingKey
///   onText()                        what the person typed (the character, as the platform made it), fetched with Gfx.pendingKey
///   frame(nowMs)                    build, resolve, draw (when the editor changed, an event was taken: see CanvasHost.Frame)
module Workflow.Browser.WorkflowApp

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.Canvas
open FSharp.Graphics.Interact
open FSharp.Gui
open Workflow
open Workflow.Editor

/// What the editor asks of the browser: the flow is kept in the page's local storage (the one place a flow lives until there is a server), a file is downloaded, text goes on the clipboard.
let private storageKey = "fsharp-wasm-workflow/flow"

/// Where an answer of the service goes back to: the editor, which does not exist yet when the env is made.
type private Back() =
    let mutable send : Msg -> unit = ignore
    member _.Send
        with get () = send
        and set (f: Msg -> unit) = send <- f

let private back = Back()

/// The token of the service is the page's own: it is kept in local storage under this key by whoever runs the page, it is put into the header of the request, and it does not pass through the editor's model, its
/// history or what it says.
let private tokenKey = "fsharp-wasm-workflow/token"

/// The runs of a flow at the service: the endpoint of the shared contract, called with the browser's fetch.  The answer goes back to the editor as `RunsLoaded`.
let private askForRuns (address: string) (flow: int) : unit =
    let token = Browser.Storage.Local.get tokenKey
    let client = FSharp.Wasm.Api.Client.create Browser.Stores.http address
    let client = if isNull token || token = "" then client else FSharp.Wasm.Api.Client.withHeader "authorization" ("Bearer " + token) client
    FSharp.Wasm.Api.Client.call client Workflow.Server.Contract.runs flow () (fun answer ->
        back.Send(
            RunsLoaded(
                match answer with
                | Ok(FSharp.Wasm.Data.JArr runs) -> Ok(runs |> List.map FSharp.Wasm.Data.Json.stringify)
                | Ok _ -> Error "that is not a list of runs"
                | Error fault -> Error(string fault.Status + " " + fault.Message))))

/// One run with its payloads (the list has none): the endpoint `run` of the contract.  The answer goes back to the editor as `RunLoaded`.
let private askForRun (address: string) (flow: int) (epoch: string) : unit =
    let token = Browser.Storage.Local.get tokenKey
    let client = FSharp.Wasm.Api.Client.create Browser.Stores.http address
    let client = if isNull token || token = "" then client else FSharp.Wasm.Api.Client.withHeader "authorization" ("Bearer " + token) client
    FSharp.Wasm.Api.Client.call client Workflow.Server.Contract.run (flow, epoch) () (fun answer ->
        back.Send(
            RunLoaded(
                match answer with
                | Ok run -> Ok(FSharp.Wasm.Data.Json.stringify run)
                | Error fault -> Error(string fault.Status + " " + fault.Message))))

/// The processes that a service has, as outlines: the endpoint of the shared contract, like the runs.
let private askForProcesses (address: string) : unit =
    let token = Browser.Storage.Local.get tokenKey
    let client = FSharp.Wasm.Api.Client.create Browser.Stores.http address
    let client = if isNull token || token = "" then client else FSharp.Wasm.Api.Client.withHeader "authorization" ("Bearer " + token) client
    FSharp.Wasm.Api.Client.call client Workflow.Server.Contract.processes () () (fun answer ->
        back.Send(
            ProcessesLoaded(
                match answer with
                | Ok(FSharp.Wasm.Data.JArr items) -> Ok(items |> List.choose Workflow.Server.Contract.Outline.ofJson)
                | Ok _ -> Error "that is not a list of processes"
                | Error fault -> Error(string fault.Status + " " + fault.Message))))

/// The client of the service with the page's own token in its header.
let private clientAt (address: string) =
    let token = Browser.Storage.Local.get tokenKey
    let client = FSharp.Wasm.Api.Client.create Browser.Stores.http address
    if isNull token || token = "" then client else FSharp.Wasm.Api.Client.withHeader "authorization" ("Bearer " + token) client

let private faultText (fault: FSharp.Wasm.Api.Fault) : string = string fault.Status + " " + fault.Message

/// The names of the credentials (never the values), and saving and removing one.  A value that is saved crosses to the service in the body of one request and is in no answer.
let private askForCredentials (address: string) : unit =
    FSharp.Wasm.Api.Client.call (clientAt address) Workflow.Server.Contract.credentials () () (fun answer ->
        back.Send(
            CredentialsLoaded(
                match answer with
                | Ok(FSharp.Wasm.Data.JArr names) -> Ok(names |> List.choose (fun n -> match n with FSharp.Wasm.Data.JStr t -> Some t | _ -> None))
                | Ok _ -> Error "that is not a list of names"
                | Error fault -> Error(faultText fault))))

let private saveCredential (address: string) (name: string) (origin: string) (value: string) : unit =
    FSharp.Wasm.Api.Client.call (clientAt address) Workflow.Server.Contract.saveCredential name (FSharp.Wasm.Data.JObj [ "value", FSharp.Wasm.Data.JStr value; "origin", FSharp.Wasm.Data.JStr origin ]) (fun answer ->
        back.Send(CredentialChanged(match answer with Ok _ -> Ok name | Error fault -> Error(faultText fault))))

let private removeCredential (address: string) (name: string) : unit =
    FSharp.Wasm.Api.Client.call (clientAt address) Workflow.Server.Contract.removeCredential name () (fun answer ->
        back.Send(CredentialChanged(match answer with Ok _ -> Ok name | Error fault -> Error(faultText fault))))

let private env : Env =
    { Remember = fun json -> Browser.Storage.Local.set storageKey json
      Recall = fun () -> (let v = Browser.Storage.Local.get storageKey in if isNull v then "" else v)
      Download = fun name text -> Browser.Files.download name "application/json" text
      Copy = fun text -> Browser.Clipboard.writeText text ignore ignore
      Runs = askForRuns
      Run = askForRun
      Token = fun t -> Browser.Storage.Local.set tokenKey t
      Processes = askForProcesses
      Credentials = askForCredentials
      SaveCredential = saveCredential
      RemoveCredential = removeCredential }

/// All mutable state of the page, in one object (a module-level `let mutable` is a wasm global; this keeps it together).
type Page() =
    let text = CanvasTextEngine() :> ITextEngine
    let host = CanvasHost text
    let app = App.start text env Gfx.now
    let mutable seen = -1

    member _.App = app
    member _.Resize(w: float32, h: float32, r: float32) = host.Resize(w, h, r)
    member _.Input(evt: InputEvent) = host.Input evt
    member _.Size = Vec2.create host.Width host.Height
    member _.Frame(nowMs: float) =
        // the editor changes in `app.Dispatch`, which a handler calls; this keeps the picture true whatever calls Dispatch
        if app.Version <> seen then
            seen <- app.Version
            host.Invalidate()
        host.Frame(nowMs, false, 0.0f, fun time size -> app.Build(time, size))

    /// The centre of the n-th element of a kind, as the scene is drawn now: where a test clicks.  The kinds: 0 a step of the flow, 1 an entry of the palette, 2 a tool of the toolbar,
    /// 3 the button that runs the flow in the toolbar, 4 a tab of the inspector, 5 a button of the Run tab (the three scenarios, then the run), 6 the button that deletes in the inspector, 7 the button that tests a step in the inspector, 8 the address field of the service, 9 its button that loads the runs, 10 the first run that it listed, 11 the token field, 12 its button that loads the processes, 13 the first process it listed, 14 the field for the name of a credential, 15 its field for the value, 16 the button that saves it.
    member this.ProbeBounds(kind: int, n: int) : Rect option =
        let scene = app.Build(0.0f, this.Size)
        let nodes = SemanticTree.collect (Resolve.resolve text 10000.0f scene)
        let wanted (s: Semantics) : bool =
            match kind with
            | 0 -> s.Id.StartsWith "node-"
            | 1 -> s.Id.StartsWith "add-"
            | 2 -> s.Id.StartsWith "tools/"
            | 3 -> s.Id = "run" || s.Id = "tools-run/run"
            | 4 -> s.Role = Role.Tab
            | 5 -> s.Id.StartsWith "run/"
            | 7 -> s.Id = "inspector/test"
            | 8 -> s.Id = "service/address"
            | 9 -> s.Id = "service/load"
            | 10 -> s.Id = "service/run-0"
            | 11 -> s.Id = "service/token"
            | 12 -> s.Id = "service/load-processes"
            | 13 -> s.Id = "service/process-0"
            | 14 -> s.Id = "service/cred-name"
            | 15 -> s.Id = "service/cred-value"
            | 16 -> s.Id = "service/cred-save"
            | 17 -> s.Id = "service/cred-origin"
            | _ -> s.Id = "inspector/delete"
        let found = nodes |> Array.filter (fun n -> wanted n.Info && n.Visible)
        if n < 0 || n >= found.Length then None else Some found.[n].Bounds

    /// The centre of the element `ProbeBounds` finds.
    member this.Probe(kind: int, n: int) : Vec2 option =
        this.ProbeBounds(kind, n) |> Option.map (fun b -> Vec2.create (b.X + b.W * 0.5f) (b.Y + b.H * 0.5f))

    /// Where a port of a step is on the screen: the pointer of a test presses an output and lets go over an input.
    member this.Port(id: int, output: bool, index: int) : Vec2 option =
        let m = app.Model
        match Graph.node (Model.graph m) id with
        | Some n ->
            let side = if output then Out else In
            Geo.portsOf n
            |> List.filter (fun (s, _, _) -> s = side)
            |> List.tryItem index
            |> Option.map (fun (_, _, p) ->
                let origin = Layout.canvas this.Size
                let s = Viewport.toScreen m.View p
                Vec2.create (origin.X + s.X) (origin.Y + s.Y))
        | None -> None

let private page = Page()

// the service's answers go to the editor
back.Send <- page.App.Dispatch

[<CompiledName("start")>]
let start () : unit = Gfx.init "gfx"

[<CompiledName("onResize")>]
let onResize (w: float) (h: float) (ratio: float) : unit = page.Resize(float32 w, float32 h, float32 ratio)

[<CompiledName("onPointer")>]
let onPointer (kind: int) (x: float) (y: float) (button: int) : unit =
    let p = Vec2.create (float32 x) (float32 y)
    let evt =
        match kind with
        | 0 -> PointerDown(p, button)
        | 1 -> PointerUp(p, button)
        | 2 -> PointerMove p
        | _ -> PointerLeave p
    page.Input evt |> ignore

[<CompiledName("onWheel")>]
let onWheel (dx: float) (dy: float) : unit = page.Input(Scroll(Vec2.create (float32 dx) (float32 dy))) |> ignore

[<CompiledName("onKey")>]
let onKey (kind: int) : unit =
    let key = Gfx.pendingKey ()
    page.Input(if kind = 0 then KeyDown key else KeyUp key) |> ignore

[<CompiledName("onText")>]
let onText () : unit = page.Input(TextInput(Gfx.pendingKey ())) |> ignore

[<CompiledName("frame")>]
let frame (nowMs: float) : unit = page.Frame nowMs

// ── what the page's tests read ─────────────────────────────────────────────

let private graph () : Graph = Model.graph page.App.Model

[<CompiledName("steps")>]
let steps () : int = (graph ()).Nodes.Length

[<CompiledName("wires")>]
let wires () : int = (graph ()).Edges.Length

/// How many things are selected, and the first of them.
[<CompiledName("selected")>]
let selected () : int = page.App.Model.Selected.Length

[<CompiledName("firstSelected")>]
let firstSelected () : int = match page.App.Model.Selected with id :: _ -> id | [] -> -1

[<CompiledName("faults")>]
let faults () : int = Model.problems page.App.Model |> List.filter (fun p -> p.Severity = Fault) |> List.length

[<CompiledName("cautions")>]
let cautions () : int = Model.problems page.App.Model |> List.filter (fun p -> p.Severity = Caution) |> List.length

[<CompiledName("canUndo")>]
let canUndo () : bool = FSharp.Wasm.Edit.History.canUndo page.App.Model.History

[<CompiledName("canRedo")>]
let canRedo () : bool = FSharp.Wasm.Edit.History.canRedo page.App.Model.History

/// The zoom in percent, and whether the hand tool is on.
[<CompiledName("zoomPercent")>]
let zoomPercent () : int = int (Scalar.round (page.App.Model.View.Zoom * 100.0f))

[<CompiledName("handOn")>]
let handOn () : bool = page.App.Model.Hand

/// The tab of the inspector (0 settings, 1 problems, 2 run) and the sheet of a narrow window (0 none, 1 steps, 2 inspector).
[<CompiledName("tabNumber")>]
let tabNumber () : int = match page.App.Model.Tab with Settings -> 0 | Problems -> 1 | Run -> 2

[<CompiledName("sheetNumber")>]
let sheetNumber () : int = match page.App.Model.Sheet with NoSheet -> 0 | PaletteSheet -> 1 | InspectorSheet -> 2

/// The scenario of a dry run (0 calm, 1 flaky, 2 refusing), how many steps ran in the last run (-1: no run), and the time it spent waiting.
[<CompiledName("scenarioNumber")>]
let scenarioNumber () : int = match page.App.Model.Scenario with Calm -> 0 | Flaky -> 1 | Refusing -> 2

[<CompiledName("stepsRan")>]
let stepsRan () : int =
    match page.App.Model.Report with
    | Some r -> r.Status |> List.filter (fun (_, s) -> match s with Succeeded | Retried _ | Replayed -> true | _ -> false) |> List.length
    | None -> -1

[<CompiledName("waitedMs")>]
let waitedMs () : int = match page.App.Model.Report with Some r -> r.WaitedMs | None -> -1

/// Whether the last run went out by the way for what is refused at a step: 1 when it did, 0 when it did not, -1 without a run.
[<CompiledName("tookDeadWay")>]
let tookDeadWay () : int =
    match page.App.Model.Report with
    | Some r -> if r.Taken |> List.exists (fun (_, port) -> port = "dead") then 1 else 0
    | None -> -1

/// How many characters the toast holds, and the name of the step that is the only one selected.
[<CompiledName("toastLength")>]
let toastLength () : int = match page.App.Model.Toast with Some t -> t.Length | None -> 0

[<CompiledName("titleLength")>]
let titleLength () : int = match Model.single page.App.Model with Some n -> n.Title.Length | None -> -1

/// Where a step is, in the space of the flow.
[<CompiledName("stepX")>]
let stepX (id: int) : float = match Graph.node (graph ()) id with Some n -> float n.X | None -> -1.0

[<CompiledName("stepY")>]
let stepY (id: int) : float = match Graph.node (graph ()) id with Some n -> float n.Y | None -> -1.0

/// How long the flow kept by the page is (what the next visit opens), 0 when nothing is kept.
[<CompiledName("keptLength")>]
let keptLength () : int = let v = Browser.Storage.Local.get storageKey in if isNull v then 0 else v.Length

/// Where the n-th element of a kind is (see `Page.Probe`): the x and the y of its centre, in canvas pixels, -1 when there is no such element.
[<CompiledName("probeX")>]
let probeX (kind: int) (n: int) : float = match page.Probe(kind, n) with Some p -> float p.X | None -> -1.0

[<CompiledName("probeH")>]
let probeH (kind: int) (n: int) : float = match page.ProbeBounds(kind, n) with Some b -> float b.H | None -> -1.0

[<CompiledName("probeY")>]
let probeY (kind: int) (n: int) : float = match page.Probe(kind, n) with Some p -> float p.Y | None -> -1.0

/// Where a port of a step is (see `Page.Port`).
[<CompiledName("portX")>]
let portX (id: int) (output: bool) (index: int) : float = match page.Port(id, output, index) with Some p -> float p.X | None -> -1.0

[<CompiledName("portY")>]
let portY (id: int) (output: bool) (index: int) : float = match page.Port(id, output, index) with Some p -> float p.Y | None -> -1.0

[<CompiledName("updateMs")>]
let updateMs () : float = page.App.LastUpdateMs

/// For the page's test: a process is handed to the editor as a host would hand one (its outline, as `Audit.outline` gives it): a budget that is drafted, approved or refused, and approved again when it was reopened.
[<CompiledName("showProcess")>]
let showProcess () : unit =
    page.App.Dispatch(
        ShowProcess
            { Name = "Budget"
              States = [ "Draft", true, false, false; "Submitted", false, false, false; "Approved", false, true, false; "Refused", false, true, false; "Archived", false, true, true ]
              Edges =
                [ "Draft", "Submitted", "submit", "owner", "Submit"
                  "Submitted", "Approved", "approve", "finance", "Approve"
                  "Submitted", "Refused", "refuse", "finance", "Refuse"
                  "Refused", "Draft", "reopen", "owner", "Reopen"
                  "Approved", "Archived", "archive", "finance", "Archive" ]
              Problems = [] })

[<CompiledName("processTab")>]
let processTab () : int = match page.App.Model.Tab with ProcessTab -> 1 | _ -> 0
