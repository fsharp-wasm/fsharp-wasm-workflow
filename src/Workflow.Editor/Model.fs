namespace Workflow.Editor

open FSharp.Math
open FSharp.Wasm.Data
open FSharp.Wasm.Edit
open FSharp.Graphics.Interact
open FSharp.Gui
open Workflow
open Workflow.Editor

type Tab =
    | Settings
    | Problems
    | Run
    /// a process beside the flow: its states and steps, as a host handed it over
    | ProcessTab

/// A narrow window shows one panel at a time over the canvas.
type Sheet =
    | NoSheet
    | PaletteSheet
    | InspectorSheet

/// A wire being dragged from an output: where the pointer is (in the space of the flow), and the input it would land on.
type Connecting = { From: int; Port: string; At: Vec2; Over: (int * string) option }

type Model =
    { Items: Item list
      History: History<Item>
      Selected: int list
      View: Viewport
      Window: Vec2
      Gesture: Gesture
      Live: Preview
      Connect: Connecting option
      /// the pointer at the press that began a pan, and the pan then
      Panning: (Vec2 * Vec2) option
      /// the hand tool: a drag of the empty canvas pans it, which is how a finger pans
      Hand: bool
      Shift: bool
      Focus: string option
      Pointer: Vec2
      Tab: Tab
      Sheet: Sheet
      Query: string
      PaletteScroll: float32
      InspectorScroll: float32
      Scenario: Scenario
      Report: Report option
      /// the last run that was made, kept through edits (the report is not): what a test of one step starts from
      Last: Report option
      /// the process that is shown in its tab (plain values: the editor holds no process type beyond this record)
      Outline: Workflow.Process.Outline option
      /// the address of the service that keeps the flows and their runs, and the number of the flow there (both as typed)
      Service: string
      ServiceFlow: string
      /// the token as typed, with its caret; it is drawn as dots unless `TokenShown`.  It is the person's own and goes to the host (`Env.Token`) and nowhere else
      Token: TextBuf
      TokenShown: bool
      /// the runs that the service gave, each one as text (one run of `GET /api/runs`)
      RunList: string list
      /// the processes that the service gave (outlines: names and words), to be shown in their tab
      ProcessList: Workflow.Process.Outline list
      /// the credentials screen: the name being written, the value being typed (dots; cleared the moment it is saved) and the names that the service has.  A value is never read back from the service
      CredName: string
      /// the origin a credential may be sent to: the host fills the header for requests to it and to no other
      CredOrigin: string
      CredValue: TextBuf
      CredShown: bool
      CredNames: string list
      Toast: string option
      Fitted: bool }

/// What the editor asks of the platform.  The model is pure and the application answers with these, so that the same program runs in a headless test (`Env.none`) and in the browser.
type Env =
    { /// keeps the flow between sessions; called after every change of it
      Remember: string -> unit
      /// the flow `Remember` kept, or ""
      Recall: unit -> string
      /// gives the person a file: its name and its text
      Download: string -> string -> unit
      /// puts text on the clipboard
      Copy: string -> unit
      /// asks the service at this address for the runs of the flow with this id; the answer comes later as `RunsLoaded`.  The token is the host's own and never passes through the model
      Runs: string -> int -> unit
      /// asks the service for ONE run of the flow with its payloads (address, flow, epoch); the answer comes later as `RunLoaded`.  The list of runs has none, so that it stays light.
      Run: string -> int -> string -> unit
      /// keeps the token of the service as it is typed (the host puts it into the header of its requests); the editor never passes it on
      Token: string -> unit
      /// asks the service at this address for the processes it has; the answer comes later as `ProcessesLoaded`
      Processes: string -> unit
      /// asks the service for the NAMES of its credentials (`CredentialsLoaded`)
      Credentials: string -> unit
      /// saves a credential at the service: address, name, the origin it may be sent to ("https://api.example.com"), value.  The value goes to the host and is not kept by the editor
      SaveCredential: string -> string -> string -> string -> unit
      /// removes a credential at the service: address, name
      RemoveCredential: string -> string -> unit }

module Env =
    let none : Env = { Remember = ignore; Recall = (fun () -> ""); Download = (fun _ _ -> ()); Copy = ignore; Runs = (fun _ _ -> ()); Run = (fun _ _ _ -> ()); Token = ignore; Processes = ignore; Credentials = ignore; SaveCredential = (fun _ _ _ _ -> ()); RemoveCredential = (fun _ _ -> ()) }

type Msg =
    | Gui of UiMsg
    /// the window is this size now
    | Fit of Vec2
    | Down of Vec2 * button: int
    | Moved of Vec2
    | Up of Vec2 * button: int
    | Left
    | Wheel of Vec2
    | Key of string
    | Typed of string
    | Add of kind: string
    | Select of int list
    | Delete
    | Undo
    | Redo
    | SelectAll
    | Arrange
    | FitView
    | Zoom of bool
    | ToggleHand
    | New
    | Example
    | SetParam of node: int * key: string * value: string
    | Rename of node: int * title: string
    | ShowTab of Tab
    | ShowSheet of Sheet
    | Query of string
    | PaletteScrolled of float32
    | InspectorScrolled of float32
    | Choose of Scenario
    | StartRun
    /// run the step again on what the last run gave it, and what follows
    | TestStep of int
    /// show a run of the server (one run of `GET /api/runs`, as text) on the canvas
    | ShowRun of string
    /// show a process (its outline, as `Audit.outline` gives it) in its own tab
    | ShowProcess of Workflow.Process.Outline
    | SetService of string
    | SetServiceFlow of string
    /// ask the service for the runs of the flow
    | LoadRuns
    /// show or hide the token that is typed
    | RevealToken
    /// what the service answered: the runs as text, or why not
    | RunsLoaded of Result<string list, string>
    /// a run of the list is opened: the service is asked for it with its payloads, unless the text already has them
    | OpenRun of string
    | RunLoaded of Result<string, string>
    /// ask the service for its processes
    | LoadProcesses
    | SetCredName of string
    | SetCredOrigin of string
    | RevealCredValue
    | LoadCredentials
    | CredentialsLoaded of Result<string list, string>
    | SaveCredential
    | RemoveCredential
    /// a credential was saved or removed at the service (its name), or was not (why)
    | CredentialChanged of Result<string, string>
    | ProcessesLoaded of Result<Workflow.Process.Outline list, string>
    | StopRun
    | SaveFile
    | CopyFlow
    | OpenFlow of string
    | ClearToast

/// Where things are in the window: the toolbar, the palette at the left, the inspector at the right, the status bar, and the canvas between them.  A window under `wideFrom` shows one panel over
/// the canvas instead of two beside it.
module Layout =
    let headerHeight : float32 = 52.0f
    let statusHeight : float32 = 28.0f
    let paletteWidth : float32 = 248.0f
    let inspectorWidth : float32 = 264.0f
    let wideFrom : float32 = 960.0f

    let isWide (win: Vec2) : bool = win.X >= wideFrom

    let private body (win: Vec2) : float32 = max 0.0f (win.Y - headerHeight - statusHeight)

    /// The canvas: its corner is where the pointer's coordinates start.
    let canvas (win: Vec2) : Rect =
        if isWide win then Rect.create paletteWidth headerHeight (win.X - paletteWidth - inspectorWidth) (body win)
        else Rect.create 0.0f headerHeight win.X (body win)

    let palette (win: Vec2) : Rect =
        if isWide win then Rect.create 0.0f headerHeight paletteWidth (body win)
        else Rect.create 0.0f headerHeight (min win.X 340.0f) (body win)

    let inspector (win: Vec2) : Rect =
        if isWide win then Rect.create (win.X - inspectorWidth) headerHeight inspectorWidth (body win)
        else
            let w = min win.X 360.0f
            Rect.create (win.X - w) headerHeight w (body win)

module Model =

    let private limit = 200

    // ── the flow the editor starts with ────────────────────────────────────────────────────────────

    /// An example that shows what the editor is for: orders are read, made into invoices and posted once each; what the ERP rejects is kept, and finance is told.
    let example : Item list =
        let n id kind x y ps = N { Id = id; Kind = kind; Title = ""; X = x; Y = y; Params = ps }
        let w id a ap b bp = E { Id = id; From = a; FromPort = ap; To = b; ToPort = bp }
        [ n 1 "schedule" 32.0f 96.0f []
          n 2 "query" 288.0f 96.0f []
          n 3 "invoice" 544.0f 96.0f []
          n 4 "erp" 800.0f 96.0f []
          n 5 "deadletter" 1056.0f 208.0f []
          n 6 "notify" 1056.0f 64.0f [ "to", "finance" ]
          w 7 1 "out" 2 "trigger"
          w 8 2 "out" 3 "in"
          w 9 3 "out" 4 "in"
          w 10 4 "dead" 5 "in"
          w 11 4 "dead" 6 "in" ]

    let init (items: Item list) : Model =
        { Items = items
          History = History.create limit
          Selected = []
          View = Viewport.identity
          Window = Vec2.zero
          Gesture = NoGesture
          Live = Gesture.none
          Connect = None
          Panning = None
          Hand = false
          Shift = false
          Focus = None
          Pointer = Vec2.zero
          Tab = Settings
          Sheet = NoSheet
          Query = ""
          PaletteScroll = 0.0f
          InspectorScroll = 0.0f
          Scenario = Calm
          Report = None
          Last = None
          Outline = None
          Service = ""
          ServiceFlow = "1"
          Token = TextBuf.create ""
          TokenShown = false
          RunList = []
          ProcessList = []
          CredName = ""
          CredOrigin = ""
          CredValue = TextBuf.create ""
          CredShown = false
          CredNames = []
          Toast = None
          Fitted = false }

    let graph (m: Model) : Graph = Graph.ofItems m.Items
    let problems (m: Model) : Problem list = Check.run (graph m)

    /// The step that is the only thing selected.
    let single (m: Model) : Node option =
        match m.Selected with
        | [ id ] -> Graph.node (graph m) id
        | _ -> None

    let canvasSize (m: Model) : Vec2 =
        let r = Layout.canvas m.Window
        Vec2.create r.W r.H

    // ── the editing of the flow: every change is an operation, done through the history ──────────

    let private keep (m: Model) : Model =
        // what is selected is still there after an edit, and a run belongs to the flow it ran: an edit ends it
        let ids = m.Items |> List.map Graph.idOf
        { m with Selected = m.Selected |> List.filter (fun id -> List.contains id ids) }

    let private commit (key: string) (op: Op<Item> option) (m: Model) : Model =
        match op with
        | None -> m
        | Some op ->
            match History.commit Doc.shape key op m.Items m.History with
            | Ok(items, h) -> keep { m with Items = items; History = h; Report = None }
            | Error why -> { m with Toast = Some why }

    let private replace (items: Item list) (m: Model) : Model =
        keep { m with Items = items; History = History.create limit; Selected = []; Report = None; Last = None; Connect = None; Gesture = NoGesture; Live = Gesture.none }

    let private say (text: string) (m: Model) : Model = { m with Toast = Some text }

    // ── the view of the flow ─────────────────────────────────────────────────────────────────────

    let private fitTo (m: Model) : Model =
        let size = canvasSize m
        if size.X < 32.0f || size.Y < 32.0f then m
        else { m with View = Viewport.fit size 48.0f (Geo.extent (graph m)) }

    /// The smallest zoom at which the text of a step can still be read.
    let private readable = 0.5f

    /// The view a flow is opened with: the whole flow when that stays readable, else readable at the left end of it (where a flow starts) to be panned from there.
    let private openTo (m: Model) : Model =
        let size = canvasSize m
        if size.X < 32.0f || size.Y < 32.0f then m
        else
            let content = Geo.extent (graph m)
            let whole = Viewport.fit size 48.0f content
            if whole.Zoom >= readable then { m with View = whole }
            else { m with View = Viewport.centred size readable (Vec2.create (content.X - (48.0f - size.X * 0.5f) / readable) (content.Y + content.H * 0.5f)) }

    /// The middle of what is seen, in the space of the flow.
    let private centre (m: Model) : Vec2 = Viewport.toWorld m.View (Vec2.scale 0.5f (canvasSize m))

    let private snapped (v: float32) : float32 = Scalar.round (v / Geo.grid) * Geo.grid

    /// A free place for a new step near the middle of the view: the places a step already holds are skipped.
    let private freeSpot (m: Model) (near: Vec2) : Vec2 =
        let g = graph m
        let taken (p: Vec2) = g.Nodes |> List.exists (fun n -> let f = Geo.frame n in p.X < f.X + f.W && p.X + Geo.nodeWidth > f.X && p.Y < f.Y + f.H && p.Y + 80.0f > f.Y)
        let rec find (p: Vec2) (k: int) = if k = 0 || not (taken p) then p else find (Vec2.create p.X (p.Y + Geo.grid * 5.0f)) (k - 1)
        find (Vec2.create (snapped (near.X - Geo.nodeWidth * 0.5f)) (snapped (near.Y - 40.0f))) 40

    /// A new step of this kind.  With one step selected the new one goes to its right and is wired to it when a wire is allowed; without, it goes to the middle of the view.
    let private add (kind: string) (m: Model) : Model =
        let at, from =
            match single m with
            | Some s -> Vec2.create (s.X + Geo.nodeWidth + 64.0f) s.Y, Some s
            | None -> freeSpot m (centre m), None
        match Doc.addNode kind at.X at.Y m.Items with
        | None -> say ("There is no step of the kind " + kind) m
        | Some(insert, id) ->
            let withNew = match Ops.apply Doc.shape insert m.Items with Ok items -> items | Error _ -> m.Items
            let g = Graph.ofItems withNew
            let wire =
                match from, Graph.node g id with
                | Some s, Some fresh ->
                    // the first way out of the selected step into the first input of the new one that takes it
                    let outs = match Graph.spec s with Some sp -> sp.Outputs | None -> []
                    let ins = match Graph.spec fresh with Some sp -> sp.Inputs | None -> []
                    [ for o in outs do for i in ins -> o.Name, i.Name ]
                    |> List.tryPick (fun (o, i) -> match Doc.connect s.Id o id i withNew with Ok op -> Some op | Error _ -> None)
                | _ -> None
            let op = match wire with Some w -> Many [ insert; w ] | None -> insert
            let m' = commit "" (Some op) m
            let placed = { m' with Selected = [ id ]; Sheet = NoSheet; Tab = Settings }
            // a step that lands outside the view is brought into it
            let f = match Graph.node (graph placed) id with Some n -> Geo.frame n | None -> Rect.create 0.0f 0.0f 0.0f 0.0f
            let seen = Viewport.visible (canvasSize placed) placed.View
            if f.X < seen.X || f.Y < seen.Y || f.X + f.W > seen.X + seen.W || f.Y + f.H > seen.Y + seen.H then
                { placed with View = Viewport.centred (canvasSize placed) placed.View.Zoom (Vec2.create (f.X + f.W * 0.5f) (f.Y + f.H * 0.5f)) }
            else placed

    let private remove (m: Model) : Model =
        match m.Selected with
        | [] -> m
        | ids -> commit "" (Doc.remove ids m.Items) m

    let private undo (m: Model) : Model =
        match History.undo Doc.shape m.Items m.History with
        | Some(items, h) -> keep { m with Items = items; History = h; Report = None }
        | None -> m

    let private redo (m: Model) : Model =
        match History.redo Doc.shape m.Items m.History with
        | Some(items, h) -> keep { m with Items = items; History = h; Report = None }
        | None -> m

    /// The layout of the layered diagram library: the steps in layers from the left to the right, as few wires crossing as it finds.  One step of undo.
    let private arrange (m: Model) : Model =
        let g = graph m
        if g.Nodes.IsEmpty then m
        else
            let boxes = g.Nodes |> List.map (fun n -> ({ Id = n.Id; W = Geo.nodeWidth; H = (Geo.frame n).H } : FSharp.Graphics.Diagrams.Box)) |> Array.ofList
            let links = g.Edges |> List.map (fun e -> ({ From = e.From; To = e.To } : FSharp.Graphics.Diagrams.Link)) |> Array.ofList
            let layout = FSharp.Graphics.Diagrams.Layered.layout FSharp.Graphics.Diagrams.LeftRight { FSharp.Graphics.Diagrams.Spacing.standard with Layer = 72.0f; Box = 32.0f } boxes links
            let to_ = layout.Boxes |> Array.toList |> List.map (fun b -> b.Id, snapped b.Rect.X, snapped b.Rect.Y)
            fitTo (commit "" (Doc.moveAll to_ m.Items) m)

    // ── the pointer ──────────────────────────────────────────────────────────────────────────────

    let private mods (m: Model) : Modifiers = { Shift = m.Shift; Ctrl = false; Alt = false }

    let private config (m: Model) : Gesture.Config = { Reach = Snap.reach m.View.Zoom; Grid = Geo.grid; MinSize = 8.0f; Targets = [] }

    let private world (m: Model) (p: Vec2) : Vec2 = Viewport.toWorld m.View p

    /// The input a wire from this output may land on at this point: the port under the pointer, when the wire is allowed.  The reason it is not is said while the wire is dragged.
    let private landing (m: Model) (from: int) (port: string) (at: Vec2) : (int * string) option =
        match Geo.probe (graph m) m.View.Zoom at with
        | OnPort(n, In, p) when n <> from ->
            let g = graph m
            (match Graph.node g from, Graph.node g n with
             | Some a, Some b -> if (Wire.fault a port b p).IsNone then Some(n, p) else None
             | _ -> None)
        | _ -> None

    let private press (p: Vec2) (button: int) (m: Model) : Model =
        let w = world m p
        let m = { m with Pointer = p; Sheet = NoSheet }
        if button <> 0 || m.Hand then { m with Panning = Some(p, m.View.Pan) }
        else
            match Geo.probe (graph m) m.View.Zoom w with
            | OnPort(n, Out, port) -> { m with Connect = Some { From = n; Port = port; At = w; Over = None }; Selected = [ n ] }
            | OnPort(n, In, _) | OnNode n ->
                // a press on a step that is selected keeps the selection (it may begin a move of all of it); on another one it selects it, with Shift it adds to what is selected
                let selected = if List.contains n m.Selected && not m.Shift then m.Selected else Selection.click m.Shift (Some n) m.Selected
                let all = Geo.bodies (graph m)
                let moving = all |> List.filter (fun b -> List.contains b.Id selected)
                { m with Selected = selected; Gesture = Gesture.move w moving; Live = Gesture.none; Tab = Settings }
            | OnWire id -> { m with Selected = Selection.click m.Shift (Some id) m.Selected; Tab = Settings }
            | OnNothing -> { m with Selected = (if m.Shift then m.Selected else []); Gesture = Gesture.marquee w m.Shift m.Selected }

    let private drag (p: Vec2) (m: Model) : Model =
        let m = { m with Pointer = p }
        match m.Connect, m.Panning, m.Gesture with
        | Some c, _, _ ->
            let w = world m p
            { m with Connect = Some { c with At = w; Over = landing m c.From c.Port w } }
        | None, Some(origin, pan), _ -> { m with View = { m.View with Pan = Vec2.add pan (Vec2.sub p origin) } }
        | None, None, NoGesture -> m
        | None, None, g ->
            let g', live = Gesture.drag (config m) (mods m) (Geo.bodies (graph m)) (world m p) g
            { m with Gesture = g'; Live = live }

    let private release (p: Vec2) (m: Model) : Model =
        let m = { m with Pointer = p }
        match m.Connect, m.Panning, m.Gesture with
        | Some c, _, _ ->
            let done_ = { m with Connect = None }
            (match landing m c.From c.Port (world m p) with
             | Some(n, port) ->
                (match Doc.connect c.From c.Port n port m.Items with
                 | Ok op -> commit "" (Some op) done_
                 | Error why -> say why done_)
             | None ->
                // dropped on an input that refuses: say why; dropped on nothing: nothing happened
                (match Geo.probe (graph m) m.View.Zoom (world m p) with
                 | OnPort(n, In, port) ->
                    let g = graph m
                    (match Graph.node g c.From, Graph.node g n with
                     | Some a, Some b -> (match Wire.fault a c.Port b port with Some why -> say why done_ | None -> done_)
                     | _ -> done_)
                 | _ -> done_))
        | None, Some _, _ -> { m with Panning = None }
        | None, None, NoGesture -> m
        | None, None, g ->
            let moved = Gesture.moved m.View.Zoom g
            let ended = { m with Gesture = NoGesture; Live = Gesture.none }
            match g with
            | Marquee(_, _, additive, before) when moved ->
                let box = match m.Live.Box with Some b -> b | None -> Rect.create 0.0f 0.0f 0.0f 0.0f
                { ended with Selected = Selection.within additive before box (Geo.bodies (graph m)) }
            | Move _ when moved -> commit "" (Doc.moveAll [ for i in m.Live.Items -> i.Id, i.Bounds.X, i.Bounds.Y ] m.Items) ended
            | _ -> ended

    /// The wheel zooms about the pointer.
    let private wheel (d: Vec2) (m: Model) : Model =
        { m with View = Viewport.zoomAt m.Pointer (Viewport.wheelFactor d.Y) m.View |> fun v -> { v with Zoom = Scalar.clamp Viewport.minZoom Viewport.maxZoom v.Zoom } }

    let private zoom (up: bool) (m: Model) : Model =
        let size = canvasSize m
        let target = Viewport.stepZoom up m.View.Zoom
        { m with View = Viewport.zoomAt (Vec2.scale 0.5f size) (target / m.View.Zoom) m.View }

    // ── text: what is typed goes to the field that has the focus ─────────────────────────────────

    let private paramOf (m: Model) (key: string) : (Node * Param) option =
        match single m with
        | Some n -> Graph.spec n |> Option.bind (fun s -> s.Params |> List.tryFind (fun p -> p.Key = key)) |> Option.map (fun p -> n, p)
        | None -> None

    /// The text field the focus is on: what it holds, and the message that sets it.
    let private fieldOf (m: Model) : (string * (string -> Msg)) option =
        match m.Focus with
        | Some "palette/query" -> Some(m.Query, Query)
        | Some "service/address" -> Some(m.Service, SetService)
        | Some "service/flow" -> Some(m.ServiceFlow, SetServiceFlow)
        | Some "service/cred-name" -> Some(m.CredName, SetCredName)
        | Some "service/cred-origin" -> Some(m.CredOrigin, SetCredOrigin)
        | Some "inspector/title" -> single m |> Option.map (fun n -> n.Title, (fun t -> Rename(n.Id, t)))
        | Some f when f.StartsWith "param/" ->
            let key = f.Substring 6
            paramOf m key |> Option.map (fun (n, p) -> Graph.value n p, (fun v -> SetParam(n.Id, key, v)))
        | _ -> None

    let private nudge (dx: float32) (dy: float32) (m: Model) : Model =
        let g = graph m
        let to_ = m.Selected |> List.choose (fun id -> Graph.node g id |> Option.map (fun n -> id, n.X + dx, n.Y + dy))
        if to_.IsEmpty then { m with View = { m.View with Pan = Vec2.add m.View.Pan (Vec2.create (-dx * m.View.Zoom) (-dy * m.View.Zoom)) } }
        else commit "" (Doc.moveAll to_ m.Items) m

    let private remember (env: Env) (before: Model) (after: Model) : unit =
        if after.Items <> before.Items then env.Remember(Persist.toJson after.Items)

    let rec update (env: Env) (m: Model) (msg: Msg) : Model =
        let after = step env m msg
        remember env m after
        after

    and private step (env: Env) (m: Model) (msg: Msg) : Model =
        match msg with
        | Gui u ->
            (match u with
             | UiMsg.Focus id ->
                // the keyboard focus on a step of the canvas is its selection
                let selected = if id.StartsWith "node-" then [ int (id.Substring 5) ] else m.Selected
                { m with Focus = Some id; Selected = selected }
             | UiMsg.Blur -> { m with Focus = None }
             | UiMsg.Shift v -> { m with Shift = v }
             | _ -> m)
        | Fit win ->
            let m' = { m with Window = win }
            if m.Fitted then m' else openTo { m' with Fitted = true }
        | Down(p, b) -> press p b m
        | Moved p -> drag p m
        | Up(p, _) -> release p m
        | Left -> { m with Connect = None; Panning = None; Gesture = NoGesture; Live = Gesture.none }
        | Wheel d -> wheel d m
        | Typed t when m.Focus = Some "service/cred-value" -> { m with CredValue = TextBuf.typed t m.CredValue }
        | Typed t when m.Focus = Some "service/token" ->
            let buf = TextBuf.typed t m.Token
            env.Token buf.Text
            { m with Token = buf }
        | Typed t ->
            (match fieldOf m with
             | Some(value, set) -> step env m (set (TextEdit.typed t value))
             | None -> m)
        | Key k when m.Focus = Some "service/cred-value" && k <> "Escape" ->
            (match TextBuf.key m.Shift k m.CredValue with
             | Some buf -> { m with CredValue = buf }
             | None -> m)
        | Key k when m.Focus = Some "service/token" && k <> "Escape" ->
            (match TextBuf.key m.Shift k m.Token with
             | Some buf -> env.Token buf.Text; { m with Token = buf }
             | None -> m)
        | Key k ->
            (match fieldOf m, k with
             | Some(value, set), ("Backspace" | "Space") -> step env m (set (TextEdit.apply m.Shift k value))
             | Some _, "Escape" -> { m with Focus = None }
             | Some _, _ -> m
             | None, ("Delete" | "Backspace") -> remove m
             | None, "Undo" -> undo m
             | None, "Redo" -> redo m
             | None, "Escape" -> { m with Selected = []; Connect = None; Gesture = NoGesture; Live = Gesture.none; Sheet = NoSheet }
             | None, "Left" -> nudge (-Geo.grid) 0.0f m
             | None, "Right" -> nudge Geo.grid 0.0f m
             | None, "Up" -> nudge 0.0f (-Geo.grid) m
             | None, "Down" -> nudge 0.0f Geo.grid m
             | None, _ -> m)
        | Add kind -> add kind m
        | Select ids -> { m with Selected = ids; Sheet = (if Layout.isWide m.Window then m.Sheet else InspectorSheet) }
        | Delete -> remove m
        | Undo -> undo m
        | Redo -> redo m
        | SelectAll -> { m with Selected = (graph m).Nodes |> List.map (fun n -> n.Id) }
        | Arrange -> arrange m
        | FitView -> fitTo m
        | Zoom up -> zoom up m
        | ToggleHand -> { m with Hand = not m.Hand }
        | New -> replace [] m |> say "A new flow"
        | Example -> openTo (replace example m) |> say "The example flow"
        | SetParam(id, key, v) -> commit ("param:" + string id + ":" + key) (Doc.setParam id key v m.Items) m
        | Rename(id, t) -> commit ("title:" + string id) (Doc.retitle id t m.Items) m
        | ShowTab t -> { m with Tab = t; InspectorScroll = 0.0f }
        | ShowSheet s -> { m with Sheet = (if m.Sheet = s then NoSheet else s) }
        | Query q -> { m with Query = q; PaletteScroll = 0.0f }
        | PaletteScrolled v -> { m with PaletteScroll = v }
        | InspectorScrolled v -> { m with InspectorScroll = v }
        | Choose s -> { m with Scenario = s; Report = None }
        | StartRun ->
            (match Dry.run m.Scenario m.Items with
             | Ok r -> { m with Report = Some r; Last = Some r; Tab = Run; Sheet = (if Layout.isWide m.Window then m.Sheet else InspectorSheet) }
             | Error why -> { say why m with Tab = Problems; Sheet = (if Layout.isWide m.Window then m.Sheet else InspectorSheet) })
        | TestStep id ->
            (match Dry.test m.Scenario m.Items m.Last id with
             | Ok r -> { m with Report = Some r; Last = Some r; Tab = Run; Sheet = (if Layout.isWide m.Window then m.Sheet else InspectorSheet) }
             | Error why -> { say why m with Tab = Problems; Sheet = (if Layout.isWide m.Window then m.Sheet else InspectorSheet) })
        | ShowRun text ->
            (match Dry.ofRun m.Scenario (Graph.ofItems m.Items) text with
             | Some r -> { m with Report = Some r; Tab = Run; Sheet = (if Layout.isWide m.Window then m.Sheet else InspectorSheet) }
             | None -> say "That is not a run of the server." m)
        | ShowProcess o -> { m with Outline = Some o; Tab = ProcessTab; InspectorScroll = 0.0f; Sheet = (if Layout.isWide m.Window then m.Sheet else InspectorSheet) }
        | SetService a -> { m with Service = a }
        | SetServiceFlow f -> { m with ServiceFlow = f }
        | RevealToken -> { m with TokenShown = not m.TokenShown }
        | LoadRuns ->
            (match Numbers.parseInt (m.ServiceFlow.Trim()) with
             | Some flow when m.Service.Trim() <> "" -> env.Runs (m.Service.Trim()) flow; say "Asking the service for the runs..." m
             | _ -> say "Write the address of the service and the number of the flow." m)
        | RunsLoaded(Ok runs) -> { say (string runs.Length + (if runs.Length = 1 then " run" else " runs") + " from the service") m with RunList = runs }
        | LoadProcesses ->
            (if m.Service.Trim() <> "" then (env.Processes (m.Service.Trim()); say "Asking the service for its processes..." m) else say "Write the address of the service." m)
        | ProcessesLoaded(Ok ps) -> { say (string ps.Length + (if ps.Length = 1 then " process" else " processes") + " from the service") m with ProcessList = ps }
        | ProcessesLoaded(Error why) -> say ("The service did not give its processes: " + why) m
        | SetCredName n -> { m with CredName = n }
        | SetCredOrigin o -> { m with CredOrigin = o }
        | RevealCredValue -> { m with CredShown = not m.CredShown }
        | LoadCredentials ->
            (if m.Service.Trim() <> "" then (env.Credentials (m.Service.Trim()); say "Asking the service for the names of its credentials..." m) else say "Write the address of the service." m)
        | CredentialsLoaded(Ok names) -> { say (string names.Length + (if names.Length = 1 then " credential" else " credentials") + " at the service") m with CredNames = names }
        | CredentialsLoaded(Error why) -> say ("The service did not give the names: " + why) m
        | SaveCredential ->
            (if m.Service.Trim() = "" || m.CredName.Trim() = "" || m.CredOrigin.Trim() = "" || m.CredValue.Text = "" then say "Write the address of the service, the name, the address it is for and the value." m
             else
                env.SaveCredential (m.Service.Trim()) (m.CredName.Trim()) (m.CredOrigin.Trim()) m.CredValue.Text
                // the value is gone from the editor the moment it is handed over
                { say "Saving..." m with CredValue = TextBuf.create "" })
        | RemoveCredential ->
            (if m.Service.Trim() = "" || m.CredName.Trim() = "" then say "Write the address of the service and the name." m
             else (env.RemoveCredential (m.Service.Trim()) (m.CredName.Trim()); say "Removing..." m))
        | CredentialChanged(Ok name) -> (if m.Service.Trim() <> "" then env.Credentials (m.Service.Trim())); say ("Done: " + name) m
        | CredentialChanged(Error why) -> say ("The service refused: " + why) m
        | OpenRun text ->
            (match Json.tryParse text, Numbers.parseInt (m.ServiceFlow.Trim()) with
             | Some j, _ when (Json.field "out" j).IsSome -> update env m (ShowRun text)
             | Some j, Some flow when m.Service.Trim() <> "" && Json.stringOr "epoch" "" j <> "" -> env.Run (m.Service.Trim()) flow (Json.stringOr "epoch" "" j); say "Asking the service for the run..." m
             | _ -> say "That is not a run of the server." m)
        | RunLoaded(Ok text) -> update env m (ShowRun text)
        | RunLoaded(Error why) -> say ("The service did not give the run: " + why) m
        | RunsLoaded(Error why) -> say ("The service did not give the runs: " + why) m
        | StopRun -> { m with Report = None }
        | SaveFile ->
            env.Download "workflow.json" (Persist.toJson m.Items)
            say "Downloaded as workflow.json" m
        | CopyFlow ->
            env.Copy(Persist.toJson m.Items)
            say "The flow was copied as JSON" m
        | OpenFlow text ->
            (match Persist.ofJson text with
             | Some items -> openTo (replace items m) |> say "The flow was opened"
             | None -> say "That is not a flow of this editor" m)
        | ClearToast -> { m with Toast = None }
