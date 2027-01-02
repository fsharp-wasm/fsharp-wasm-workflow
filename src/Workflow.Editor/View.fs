namespace Workflow.Editor

open FSharp.Math
open FSharp.Wasm.Edit
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Graphics.Charts
open FSharp.Graphics.Diagrams
open FSharp.Graphics.Icons
open FSharp.Graphics.Interact
open FSharp.Wasm.Icons
open FSharp.Gui
open FSharp.Wasm.Data
open Workflow

/// What the editor draws: the toolbar, the palette, the canvas with its steps and wires, the inspector and the status bar.  Every size and place comes from `Geo` and `Layout`, which the pointer reads too.
module View =

    let private pad : float32 = 16.0f

    let private drawn (g: Icon) (size: float32) (c: Color) : Scene = IconScene.view size c g

    let private text (ui: Ui<Msg>) (size: float32) (c: Color) (s: string) : Scene = Text(s, Ui.textStyle ui size c)

    /// The text cut to a width, with an ellipsis where it was cut.
    let private fitText (ui: Ui<Msg>) (size: float32) (width: float32) (s: string) : string =
        if Ui.textWidth ui size s <= width then s
        else
            let mutable n = s.Length
            while n > 1 && Ui.textWidth ui size (s.Substring(0, n) + "…") > width do
                n <- n - 1
            s.Substring(0, n) + "…"

    /// The lines of a paragraph at a width: words are kept whole, a word longer than the line is its own.
    let private wrap (ui: Ui<Msg>) (size: float32) (width: float32) (s: string) : string list =
        let words = s.Split(' ') |> Array.filter (fun w -> w <> "") |> List.ofArray
        let rec go (line: string) (rest: string list) (acc: string list) : string list =
            match rest with
            | [] -> List.rev (if line = "" then acc else line :: acc)
            | w :: more ->
                let next = if line = "" then w else line + " " + w
                if line = "" || Ui.textWidth ui size next <= width then go next more acc else go w more (line :: acc)
        go "" words []

    /// A paragraph: its lines one under the other, and the height.
    let private paragraph (ui: Ui<Msg>) (size: float32) (c: Color) (width: float32) (s: string) : Scene * float32 =
        let lh = size * 1.45f
        let lines = wrap ui size width s
        Group(lines |> List.mapi (fun i l -> shift 0.0f (float32 i * lh) (text ui size c l))), float32 lines.Length * lh

    let private stack (gap: float32) (items: (Scene * float32) list) : Scene * float32 =
        let _, placed = items |> List.fold (fun (y, acc) (s, h) -> y + h + gap, shift 0.0f y s :: acc) (0.0f, [])
        Group(List.rev placed), (items |> List.sumBy snd) + gap * float32 (max 0 (items.Length - 1))

    // ── colours ──────────────────────────────────────────────────────────────────────────────────

    /// What kind of step a colour says: decoration only, the name of the kind is always written.
    let private categoryColor (c: Category) : Color =
        match c with
        | Trigger -> hex 0xF59E0B
        | Connector -> hex 0x3B82F6
        | Logic -> hex 0xA78BFA
        | Data -> hex 0x22C55E
        | Media -> hex 0xF472B6
        | Sink -> hex 0x94A3B8

    let private payloadColor (p: Payload) : Color =
        match p with
        | Tensor -> hex 0x38BDF8
        | Frame -> hex 0xF472B6
        | Document -> hex 0xFACC15
        | Signal -> hex 0xA3E635

    let private wireColor (th: Theme) (taken: bool) (route: Routing) : Color =
        if taken then th.Success
        else
            match route with
            | Onward -> Color.withAlpha 0.9f th.TextMuted
            | Failed | Quarantined -> hex 0xF59E0B

    let private statusChip (status: Status) : string * Shell.Tone =
        match status with
        | Succeeded -> "ran", Shell.Good
        | Retried n -> "ran after " + string n + (if n = 1 then " retry" else " retries"), Shell.Warn
        | Held _ -> "kept", Shell.Warn
        | Waiting _ -> "waiting", Shell.Neutral
        | Halted _ -> "stopped", Shell.Alert
        | Replayed -> "done once", Shell.Info
        | Superseded -> "fenced", Shell.Alert

    // ── the flow as it is drawn: the steps where a move in progress puts them ────────────────────

    let private shown (m: Model) : Graph =
        let g = Model.graph m
        if m.Live.Items.IsEmpty then g
        else
            { g with Nodes = g.Nodes |> List.map (fun n -> match m.Live.Items |> List.tryFind (fun i -> i.Id = n.Id) with Some i -> { n with X = i.Bounds.X; Y = i.Bounds.Y } | None -> n) }

    let private nodeName (n: Node) : string =
        let kind = match Graph.spec n with Some s -> s.Title | None -> n.Kind
        if n.Title = "" then kind else n.Title + ", " + kind

    // ── the steps ────────────────────────────────────────────────────────────────────────────────

    let private portDot (ui: Ui<Msg>) (c: Color) (hollow: bool) (glow: bool) (pos: Vec2) : Scene =
        let th = ui.Theme
        Group [ (if glow then circle { bounds (pos.X - 10.0f) (pos.Y - 10.0f) 20.0f 20.0f; fill (Color.withAlpha 0.25f th.Focus) } else Empty)
                circle { bounds (pos.X - 6.0f) (pos.Y - 6.0f) 12.0f 12.0f; fill (if hollow then th.Surface else c); stroke (if hollow then th.Danger else th.Surface) 2.0f } ]

    /// One step: its frame, its title, its ports, what is wrong with it, and what a run did to it.
    let private nodeScene (ui: Ui<Msg>) (m: Model) (g: Graph) (problems: Problem list) (n: Node) : Scene =
        let th = ui.Theme
        let f = Geo.frame n
        let selected = List.contains n.Id m.Selected
        let spec = Graph.spec n
        let accent = match spec with Some s -> categoryColor s.Category | None -> th.Danger
        let status = m.Report |> Option.bind (fun r -> r.Status |> List.tryFind (fun (id, _) -> id = n.Id) |> Option.map snd)
        let mine = Check.ofNodeId problems n.Id
        let worst = if mine |> List.exists (fun p -> p.Severity = Fault) then Some th.Danger elif mine.IsEmpty then None else Some(hex 0xF59E0B)
        let badge =
            match status with
            | Some s ->
                let label, tone = statusChip s
                let bg, fg = Shell.toneColors th tone
                let w = Chip.width ui label
                Some(w, shift (f.X + f.W - w - 8.0f) (f.Y + 6.0f) (Chip.view ui label bg fg))
            | None -> None
        let room = f.W - 22.0f - (match badge with Some(w, _) -> w + 8.0f | None -> 16.0f)
        let connecting = m.Connect
        let ports =
            Geo.portsOf n |> List.map (fun (side, port, at) ->
                let fed = side = Out || g.Edges |> List.exists (fun e -> e.To = n.Id && e.ToPort = port.Name)
                let hollow = side = In && port.Required && not fed
                // while a wire is dragged, the inputs it may land on shine
                let glow =
                    match connecting, side with
                    | Some c, In -> (match Graph.node g c.From with Some a -> n.Id <> c.From && (Wire.fault a c.Port n port.Name).IsNone | None -> false)
                    | _ -> false
                let label = fitText ui 11.0f (f.W / 2.0f - 20.0f) port.Label
                let tx = if side = In then at.X + 12.0f else at.X - 12.0f - Ui.textWidth ui 11.0f label
                Group [ portDot ui (payloadColor port.Type.Payload) hollow glow at
                        shift tx (at.Y - 7.0f) (text ui 11.0f th.TextMuted label) ])
        Group [ rectangle { bounds f; radius 8.0f; fill th.Surface; stroke (if selected then th.Focus else th.Border) (if selected then 2.0f else 1.0f); shadow 0 4 16 (rgba 0 0 0 90) }
                rectangle { bounds f.X (f.Y + 6.0f) 4.0f (Geo.headerHeight - 12.0f); radius 2.0f; fill accent }
                shift (f.X + 14.0f) (f.Y + (Geo.headerHeight - 13.0f * 1.2f) * 0.5f) (text ui 13.0f th.Text (fitText ui 13.0f room (Graph.title n)))
                rectangle { bounds f.X (f.Y + Geo.headerHeight - 1.0f) f.W 1.0f; fill (Color.withAlpha 0.6f th.Border) }
                (match badge, worst with
                 | Some(_, scene), _ -> scene
                 | None, Some c -> circle { bounds (f.X + f.W - 20.0f) (f.Y + 9.0f) 12.0f 12.0f; fill c }
                 | None, None -> Empty)
                Group ports ]

    // ── the wires ────────────────────────────────────────────────────────────────────────────────

    /// A line with an arrow at its end.  The line stops where the head starts.
    let private arrow (c: Color) (width: float32) (pts: Vec2[]) : Scene =
        let n = pts.Length
        if n < 2 then Empty
        else
            let tip, prev = pts.[n - 1], pts.[n - 2]
            let d = Vec2.sub tip prev
            let len = d.Length
            if len < 1.0e-3f then Empty
            else
                let dir = Vec2.create (d.X / len) (d.Y / len)
                let hl = 10.0f
                let stem = Array.append (Array.sub pts 0 (n - 1)) [| Vec2.create (tip.X - dir.X * hl * 0.9f) (tip.Y - dir.Y * hl * 0.9f) |]
                Group [ Parts.polygon (Geometry.ribbon stem width) c; Parts.polygon (Diagram.head tip dir hl) c ]

    let private wiresScene (ui: Ui<Msg>) (m: Model) (g: Graph) (problems: Problem list) : Scene =
        let th = ui.Theme
        Group [ for e in g.Edges do
                    match Geo.wire g e, Graph.node g e.From with
                    | Some pts, Some a ->
                        let selected = List.contains e.Id m.Selected
                        let route = match Graph.outPort a e.FromPort with Some p -> p.Route | None -> Onward
                        let taken = match m.Report with Some r -> List.contains (e.From, e.FromPort) r.Taken | None -> false
                        let bad = Check.ofEdgeId problems e.Id |> List.exists (fun p -> p.Severity = Fault)
                        let c = if bad then th.Danger elif selected then th.Focus else wireColor th taken route
                        yield arrow c (if selected then 3.4f else 2.2f) pts
                    | _ -> () ]

    /// The wire that is being dragged, from its output to the pointer, or to the input it would land on.
    let private connectScene (ui: Ui<Msg>) (g: Graph) (c: Connecting) : Scene =
        match Graph.node g c.From with
        | Some a ->
            match Geo.portAt a Out c.Port with
            | Some start ->
                let target =
                    match c.Over |> Option.bind (fun (n, p) -> Graph.node g n |> Option.bind (fun b -> Geo.portAt b In p)) with
                    | Some p -> p
                    | None -> c.At
                arrow (if c.Over.IsSome then ui.Theme.Focus else Color.withAlpha 0.8f ui.Theme.Focus) 2.6f (Geo.curve start target)
            | None -> Empty
        | None -> Empty

    // ── the canvas ───────────────────────────────────────────────────────────────────────────────

    let private cursor (m: Model) : CursorKind =
        if m.Panning.IsSome then CursorKind.Grabbing
        elif m.Hand then CursorKind.Grab
        elif m.Connect.IsSome then CursorKind.Crosshair
        else
            match m.Gesture with
            | Move _ -> CursorKind.Move
            | Marquee _ -> CursorKind.Crosshair
            | _ ->
                match Geo.probe (Model.graph m) m.View.Zoom (Viewport.toWorld m.View m.Pointer) with
                | OnPort _ -> CursorKind.Crosshair
                | OnNode _ -> CursorKind.Move
                | OnWire _ -> CursorKind.Pointer
                | OnNothing -> CursorKind.Default

    /// The grid under the steps: as fine as the zoom lets it be read, and only what can be seen.
    let private gridScene (th: Theme) (m: Model) (extent: Vec2) : Scene =
        let z = m.View.Zoom
        let step = if z >= 1.0f then Geo.grid elif z >= 0.5f then Geo.grid * 2.0f elif z >= 0.25f then Geo.grid * 4.0f else Geo.grid * 8.0f
        let seen = Viewport.visible extent m.View
        let first (lo: float32) = int (Scalar.floor (lo / step))
        let last (hi: float32) = int (Scalar.floor (hi / step))
        let dot = Color.withAlpha 0.28f th.TextMuted
        let r = 1.0f / z
        Group [ for i in first seen.X .. last (seen.X + seen.W) do
                    for j in first seen.Y .. last (seen.Y + seen.H) ->
                        rectangle { bounds (float32 i * step - r) (float32 j * step - r) (2.0f * r) (2.0f * r); fill dot } ]

    let private handles (ui: Ui<Msg>) (m: Model) (g: Graph) (problems: Problem list) : Scene =
        // each step for the keyboard and for assistive technology: a control that takes the focus, which is its selection
        let nodes =
            g.Nodes |> List.map (fun n ->
                let r = Viewport.rectToScreen m.View (Geo.frame n)
                let id = "node-" + string n.Id
                let mine = Check.ofNodeId problems n.Id
                let note = if mine.IsEmpty then "" else string mine.Length + (if mine.Length = 1 then " problem" else " problems")
                let picture = Scene.inert (Group [ rectangle { bounds r; fill Color.Transparent }; shift r.X r.Y (Ui.focusRing ui id r.W r.H 8.0f) ])
                Ui.semantic ui id Role.Button (nodeName n)
                    (fun s -> { s with Description = "Arrow keys move it, Delete removes it." + (if note = "" then "" else " " + note); Selected = List.contains n.Id m.Selected })
                    (fun a -> match a with SemanticAction.Activate -> ui.Send(Select [ n.Id ]) | _ -> ())
                    picture)
        let wires =
            g.Edges |> List.choose (fun e ->
                match Geo.wire g e, Graph.node g e.From, Graph.node g e.To with
                | Some pts, Some a, Some b ->
                    let mid = pts.[pts.Length / 2]
                    let at = Viewport.toScreen m.View mid
                    let id = "wire-" + string e.Id
                    let picture = Scene.inert (shift (at.X - 9.0f) (at.Y - 9.0f) (Group [ rectangle { bounds 0.0f 0.0f 18.0f 18.0f; fill Color.Transparent }; Ui.focusRing ui id 18.0f 18.0f 9.0f ]))
                    Some(Ui.semantic ui id Role.Button ("Wire from " + Graph.title a + " to " + Graph.title b)
                            (fun s -> { s with Description = "Delete removes it."; Selected = List.contains e.Id m.Selected })
                            (fun act -> match act with SemanticAction.Activate -> ui.Send(Select [ e.Id ]) | _ -> ())
                            picture)
                | _ -> None)
        Group(nodes @ wires)

    let private flowScene (ui: Ui<Msg>) (m: Model) (extent: Vec2) : Scene =
        let th = ui.Theme
        let g = shown m
        let problems = Model.problems m
        let world =
            Group [ gridScene th m extent
                    wiresScene ui m g problems
                    Group(g.Nodes |> List.map (nodeScene ui m g problems))
                    (match m.Connect with Some c -> connectScene ui g c | None -> Empty) ]
        let guideColor = rgba 255 60 140 255
        let guides =
            Group(m.Live.Guides |> List.map (fun gd ->
                let z, pan = m.View.Zoom, m.View.Pan
                if gd.Vertical then rectangle { bounds (gd.At * z + pan.X - 0.5f) (gd.From * z + pan.Y) 1.0f ((gd.To - gd.From) * z); fill guideColor }
                else rectangle { bounds (gd.From * z + pan.X) (gd.At * z + pan.Y - 0.5f) ((gd.To - gd.From) * z) 1.0f; fill guideColor }))
        let marquee =
            match m.Live.Box with
            | Some box when (match m.Gesture with Marquee _ -> true | _ -> false) ->
                let r = Viewport.rectToScreen m.View box
                Group [ rectangle { bounds r; fill (Color.withAlpha 0.12f th.Focus) }; rectangle { bounds r; stroke th.Focus 1.0f } ]
            | _ -> Empty
        let hint =
            if g.Nodes.IsEmpty then
                let l1, l2 = "An empty flow", "Add a step from the list, or open the example"
                Scene.inert (Group [ shift (extent.X * 0.5f - Ui.textWidth ui 18.0f l1 * 0.5f) (extent.Y * 0.5f - 24.0f) (text ui 18.0f th.Text l1)
                                     shift (extent.X * 0.5f - Ui.textWidth ui 13.0f l2 * 0.5f) (extent.Y * 0.5f + 4.0f) (text ui 13.0f th.TextMuted l2) ])
            else Empty
        let send = ui.Send
        let pointer =
            Cursor(cursor m, Reactive(
                (fun e ->
                    match e with
                    | PointerDown(p, b) -> send (Msg.Down(p, b)); true
                    | PointerMove p -> send (Msg.Moved p); true
                    | PointerUp(p, b) -> send (Up(p, b)); true
                    | PointerLeave _ -> send Left; false
                    | Scroll d -> send (Wheel d); true
                    | _ -> false),
                rectangle { bounds 0.0f 0.0f extent.X extent.Y; fill Color.Transparent }))
        Clip(Rect.create 0.0f 0.0f extent.X extent.Y,
             Group [ rectangle { bounds 0.0f 0.0f extent.X extent.Y; fill th.Background }
                     // a shape takes the pointer whatever its fill: the picture of the flow is inert, and the one handler on top is what the pointer reaches
                     Scene.inert (Scene.translate m.View.Pan.X m.View.Pan.Y (Scene.scale m.View.Zoom m.View.Zoom world))
                     Scene.inert guides
                     Scene.inert marquee
                     hint
                     handles ui m g problems
                     pointer ])

    // ── the palette ──────────────────────────────────────────────────────────────────────────────

    /// A process drawn in place of the canvas while its tab is open: the states as boxes in layers (`Diagrams.Layered`), the steps as arrows between them with the event written on them; where it starts is marked by a
    /// heavy frame, where it may end by a double one, and what is frozen is dimmed.
    let private processScene (ui: Ui<Msg>) (o: Workflow.Process.Outline) (size: Vec2) : Scene =
        let th = ui.Theme
        let index = o.States |> List.mapi (fun i (name, _, _, _) -> name, i) |> Map.ofList
        let boxes = o.States |> List.mapi (fun i _ -> ({ Id = i; W = 150.0f; H = 44.0f } : Box)) |> Array.ofList
        let links =
            o.Edges |> List.choose (fun (f, t, _, _, _) ->
                match Map.tryFind f index, Map.tryFind t index with
                | Some a, Some b -> Some({ From = a; To = b } : Link)
                | _ -> None) |> Array.ofList
        if boxes.Length = 0 then Empty
        else
            let layout = Layered.layout (if size.X < size.Y then TopDown else LeftRight) { Spacing.standard with Layer = 96.0f; Box = 30.0f } boxes links
            let all = layout.Boxes |> Array.map (fun b -> b.Rect)
            let left, top = all |> Array.map (fun r -> r.X) |> Array.min, all |> Array.map (fun r -> r.Y) |> Array.min
            let right, bottom = all |> Array.map (fun r -> r.X + r.W) |> Array.max, all |> Array.map (fun r -> r.Y + r.H) |> Array.max
            // fitted into the canvas with a margin, never larger than drawn
            let k = min 1.0f (min ((size.X - 80.0f) / (right - left)) ((size.Y - 80.0f) / (bottom - top)))
            let at (p: Vec2) = Vec2.create ((p.X - left) * k + (size.X - (right - left) * k) * 0.5f) ((p.Y - top) * k + (size.Y - (bottom - top) * k) * 0.5f)
            let named (i: int) = match List.tryItem i o.States with Some s -> s | None -> "", false, false, false
            let states =
                layout.Boxes |> Array.toList |> List.map (fun b ->
                    let name, start, final, frozen = named b.Id
                    let p = at (Vec2.create b.Rect.X b.Rect.Y)
                    let w, h = b.Rect.W * k, b.Rect.H * k
                    let frame = rectangle { bounds p.X p.Y w h; radius 10.0f; fill th.Surface; stroke (if start then th.Focus else th.Border) (if start then 3.0f else 1.0f) }
                    let inner = if final then rectangle { bounds (p.X + 4.0f) (p.Y + 4.0f) (w - 8.0f) (h - 8.0f); radius 7.0f; stroke th.Border 1.0f } else Empty
                    Group [ frame
                            inner
                            shift (p.X + 12.0f) (p.Y + h * 0.5f - 8.0f) (text ui (13.0f * max 0.8f k) (if frozen then th.TextMuted else th.Text) name) ])
            // the events that take a state to another, as one label on the arrow (two links between two boxes are drawn once)
            let label (a: int) (b: int) : string =
                o.Edges |> List.filter (fun (f, t, _, _, _) -> Map.tryFind f index = Some a && Map.tryFind t index = Some b) |> List.map (fun (_, _, ev, _, _) -> ev) |> List.distinct |> String.concat " / "
            let arrows =
                layout.Routes |> Array.toList |> List.map (fun r ->
                    let pts = r.Points |> Array.map at
                    // the middle of the middle segment, whatever the number of points: the end of a two-point line is behind the box
                    let i = (pts.Length - 1) / 2
                    let mid = Vec2.scale 0.5f (Vec2.add pts.[i] pts.[min (i + 1) (pts.Length - 1)])
                    // the event sits on the line, on a patch of the canvas' colour, so that neither the line nor a box runs through it
                    let words = label r.From r.To
                    let w = 6.4f * float32 words.Length + 10.0f
                    Group [ arrow (Color.withAlpha 0.8f th.Focus) 2.0f pts
                            (if words = "" then Empty else rectangle { bounds (mid.X - w * 0.5f) (mid.Y - 9.0f) w 18.0f; radius 4.0f; fill th.Background })
                            shift (mid.X - w * 0.5f + 5.0f) (mid.Y - 7.0f) (text ui 11.0f th.TextMuted words) ])
            Group(arrows @ states)

    let private canvasScene (ui: Ui<Msg>) (m: Model) (extent: Vec2) : Scene =
        match m.Tab, m.Outline with
        | ProcessTab, Some o -> Group [ rectangle { bounds 0.0f 0.0f extent.X extent.Y; fill ui.Theme.Background }; processScene ui o extent ]
        | _ -> flowScene ui m extent

    let private matches (q: string) (s: Spec) : bool =
        let q = q.Trim().ToLowerInvariant()
        q = "" || s.Title.ToLowerInvariant().Contains q || s.Hint.ToLowerInvariant().Contains q || s.Kind.Contains q

    let private paletteEntry (ui: Ui<Msg>) (width: float32) (s: Spec) : Scene =
        let th = ui.Theme
        let id = "add-" + s.Kind
        let h = 52.0f
        let hover = Ui.isHover ui id
        let body =
            Group [ rectangle { bounds 0.0f 0.0f width h; radius 8.0f; fill (if hover then th.SurfaceRaised else th.Surface); stroke th.Border 1.0f }
                    rectangle { bounds 0.0f 8.0f 4.0f (h - 16.0f); radius 2.0f; fill (categoryColor s.Category) }
                    shift 14.0f 8.0f (text ui 13.0f th.Text s.Title)
                    shift 14.0f 28.0f (text ui 11.0f th.TextMuted (fitText ui 11.0f (width - 26.0f) s.Hint))
                    Ui.focusRing ui id width h 8.0f ]
        Ui.semantic ui id Role.Button ("Add " + s.Title) (fun x -> { x with Description = s.Hint }) (fun a -> match a with SemanticAction.Activate -> ui.Send(Add s.Kind) | _ -> ())
            (Ui.interactive ui id (fun () -> ui.Send(Add s.Kind)) (Ui.reach ui width h body))

    let private palette (ui: Ui<Msg>) (m: Model) (r: Rect) : Scene =
        let th = ui.Theme
        let w = r.W - 2.0f * pad
        let search = TextField.viewNamed ui "palette/query" "Search steps" (fun t -> ui.Send(Query t)) { Value = m.Query; Placeholder = "Search steps"; Width = w }
        let top = th.ControlHeight + 2.0f * pad
        let sections =
            Catalogue.categories |> List.choose (fun c ->
                match Catalogue.ofCategory c |> List.filter (matches m.Query) with
                | [] -> None
                | specs ->
                    let entries = specs |> List.map (fun s -> paletteEntry ui w s, 52.0f)
                    let head = Label.view ui Label.Caption (Catalogue.categoryName c), 18.0f
                    Some(stack 6.0f (head :: entries)))
        let list, _ = stack 14.0f (if sections.IsEmpty then [ Label.view ui Label.Muted "No step matches.", 20.0f ] else sections)
        let height = r.H - top
        Group [ rectangle { bounds 0.0f 0.0f r.W r.H; fill th.Surface }
                rectangle { bounds (r.W - 1.0f) 0.0f 1.0f r.H; fill th.Border }
                shift pad pad search
                shift 0.0f top
                    (ScrollView.viewNamed ui "palette/list" "Steps" { Width = r.W; Height = height; Offset = m.PaletteScroll; OnScroll = fun v -> ui.Send(PaletteScrolled v) }
                        (Group [ rectangle { bounds 0.0f 0.0f r.W 1.0f; fill Color.Transparent }; shift pad 0.0f list ])) ]

    // ── the inspector ────────────────────────────────────────────────────────────────────────────

    let private button (ui: Ui<Msg>) (id: string) (label: string) (variant: Button.Variant) (width: float32) (enabled: bool) (msg: Msg) : Scene =
        Button.view ui id { Button.make label (fun () -> ui.Send msg) with Variant = variant; Width = ValueSome width; Disabled = not enabled }

    let private field (ui: Ui<Msg>) (caption: string) (control: Scene) : Scene * float32 =
        Properties.field ui caption "" control, ui.Theme.ControlHeight + 24.0f

    let private paramField (ui: Ui<Msg>) (n: Node) (p: Param) : Scene * float32 =
        let value = Graph.value n p
        match p.Kind with
        | Choice options ->
            let i = options |> List.tryFindIndex (fun o -> o = value) |> Option.defaultValue 0
            Properties.choice ui ("param/" + p.Key) p.Label options i (fun k -> ui.Send(SetParam(n.Id, p.Key, List.item k options))), ui.Theme.ControlHeight + 24.0f
        | _ ->
            field ui p.Label (TextField.viewNamed ui ("param/" + p.Key) p.Label (fun v -> ui.Send(SetParam(n.Id, p.Key, v))) { Value = value; Placeholder = p.Label; Width = Properties.Width })

    let private problemList (ui: Ui<Msg>) (g: Graph) (problems: Problem list) (width: float32) : Scene * float32 =
        let th = ui.Theme
        let name (at: At) : string =
            match at with
            | Whole -> "Flow"
            | AtNode id -> (match Graph.node g id with Some n -> Graph.title n | None -> "Step")
            | AtEdge _ -> "Wire"
        let row (i: int) (p: Problem) : Scene * float32 =
            let para, h = paragraph ui 12.0f th.Text (width - 30.0f) p.Text
            let icon = if p.Severity = Fault then drawn Lucide.circleAlert 16.0f th.Danger else drawn Lucide.triangleAlert 16.0f (hex 0xF59E0B)
            let target = match p.At with AtNode id | AtEdge id -> Some id | Whole -> None
            let id = "problem-" + string i
            let body = Group [ shift 0.0f 1.0f icon; shift 24.0f 0.0f para ]
            let hit = Group [ rectangle { bounds 0.0f -2.0f width (h + 4.0f); fill Color.Transparent }; body; Ui.focusRing ui id width (h + 4.0f) 6.0f ]
            let act = match target with Some t -> (fun () -> ui.Send(Select [ t ])) | None -> ignore
            Ui.semantic ui id Role.Button ((if p.Severity = Fault then "Fault: " else "Caution: ") + name p.At + ". " + p.Text) (fun s -> s)
                (fun a -> match a with SemanticAction.Activate -> act () | _ -> ())
                (Ui.interactive ui id act (Ui.reach ui width (h + 4.0f) hit)), h + 4.0f
        stack 10.0f (problems |> List.mapi row)

    let private settingsTab (ui: Ui<Msg>) (m: Model) (width: float32) : Scene * float32 =
        let th = ui.Theme
        let g = Model.graph m
        let problems = Model.problems m
        match m.Selected |> List.choose (fun id -> Graph.node g id), m.Selected with
        | [ n ], [ _ ] ->
            let spec = Graph.spec n
            let title =
                field ui "Name" (TextField.viewNamed ui "inspector/title" "Name of the step" (fun t -> ui.Send(Rename(n.Id, t))) { Value = n.Title; Placeholder = (match spec with Some s -> s.Title | None -> n.Kind); Width = Properties.Width })
            let kind, kindH =
                match spec with
                | Some s ->
                    let head = Label.view ui Label.Heading s.Title
                    let para, h = paragraph ui 12.0f th.TextMuted width s.Hint
                    Group [ head; shift 0.0f 26.0f para ], 26.0f + h
                | None -> Label.view ui Label.Muted "This kind of step is not in the catalogue.", 20.0f
            let ps = match spec with Some s -> s.Params |> List.map (paramField ui n) | None -> []
            let portsList =
                match spec with
                | Some s ->
                    let line (side: string) (p: Port) = (text ui 11.0f th.TextMuted (side + " " + p.Label + ": " + PortType.describe p.Type)), 16.0f
                    let all = (s.Inputs |> List.map (line "in")) @ (s.Outputs |> List.map (line "out"))
                    if all.IsEmpty then [] else [ stack 4.0f all ]
                | None -> []
            let mine = Check.ofNodeId problems n.Id
            let notes = if mine.IsEmpty then [] else [ problemList ui g mine width ]
            let test = button ui "inspector/test" "Test this step" Button.Secondary 160.0f true (TestStep n.Id), th.ControlHeight
            let remove = button ui "inspector/delete" "Delete step" Button.Danger 120.0f true Delete, th.ControlHeight
            stack 14.0f ([ (kind, kindH); title ] @ ps @ portsList @ notes @ [ test; remove ])
        | _, [ id ] when (g.Edges |> List.exists (fun e -> e.Id = id)) ->
            let e = g.Edges |> List.find (fun e -> e.Id = id)
            let a, b = Graph.node g e.From, Graph.node g e.To
            let label = (match a with Some n -> Graph.title n | None -> "?") + " → " + (match b with Some n -> Graph.title n | None -> "?")
            let para, h = paragraph ui 12.0f th.TextMuted width (e.FromPort + " to " + e.ToPort)
            stack 14.0f [ Label.view ui Label.Heading "Wire", 22.0f
                          Label.view ui Label.Body label, 20.0f
                          para, h
                          button ui "inspector/delete" "Delete wire" Button.Danger 120.0f true Delete, th.ControlHeight ]
        | nodes, _ when nodes.Length > 1 ->
            stack 14.0f [ Label.view ui Label.Heading (string nodes.Length + " steps selected"), 22.0f
                          button ui "inspector/delete" "Delete steps" Button.Danger 120.0f true Delete, th.ControlHeight ]
        | _ ->
            let steps, wires = g.Nodes.Length, g.Edges.Length
            let faults = problems |> List.filter (fun p -> p.Severity = Fault) |> List.length
            let line, h = paragraph ui 12.0f th.TextMuted width "Click a step to set it. Press an output of a step and drag to an input to wire it. Drag a step to move it, drag the empty canvas to select several; the wheel zooms."
            stack 14.0f [ Label.view ui Label.Heading "The flow", 22.0f
                          Label.view ui Label.Body (string steps + (if steps = 1 then " step, " else " steps, ") + string wires + (if wires = 1 then " wire" else " wires")), 20.0f
                          Label.view ui Label.Body (if faults = 0 then "No faults: it can be published" else string faults + (if faults = 1 then " fault" else " faults") + " to fix"), 20.0f
                          line, h ]

    let private problemsTab (ui: Ui<Msg>) (m: Model) (width: float32) : Scene * float32 =
        let th = ui.Theme
        let g = Model.graph m
        match Model.problems m with
        | [] -> Group [ shift 0.0f 1.0f (drawn Lucide.check 16.0f th.Success); shift 24.0f 0.0f (text ui 13.0f th.Text "No problems: the flow can be published.") ], 22.0f
        | ps -> problemList ui g ps width

    let private runTab (ui: Ui<Msg>) (m: Model) (width: float32) : Scene * float32 =
        let th = ui.Theme
        let g = Model.graph m
        let scenario (s: Scenario) =
            Button.view ui ("run/" + Dry.name s) { Button.make (Dry.name s) (fun () -> ui.Send(Choose s)) with Variant = (if m.Scenario = s then Button.Primary else Button.Secondary); Width = ValueSome width }
        let note, noteH = paragraph ui 11.0f th.TextMuted width "A dry run: the steps work on a sample item as they do on a server (fields, formulas, branches), but nothing is connected to anything. What a service answers is what the scenario above says, so this shows the retries, the dead letters and the joins, not a real service."
        let report =
            match m.Report with
            | None -> []
            | Some r ->
                let ran = r.Status |> List.filter (fun (_, s) -> match s with Succeeded | Retried _ | Replayed -> true | _ -> false) |> List.length
                let summary = string ran + " of " + string g.Nodes.Length + " steps ran" + (if r.WaitedMs > 0 then ", " + string r.WaitedMs + " ms spent waiting between tries" else "")
                let sum, sumH = paragraph ui 12.0f th.Text width summary
                let lines = r.Lines |> List.map (fun l -> paragraph ui 11.0f th.TextMuted width l)
                [ Label.view ui Label.Heading "Last run", 22.0f; sum, sumH; stack 6.0f lines ]
        // the runs that a service has kept, asked for by the address and the number of the flow (the token is the page's own: it is not here)
        let runLabel (text: string) : string =
            match Json.tryParse text with
            | Some j -> "Run " + Json.stringOr "epoch" "?" j + ": " + Json.stringOr "outcome" "?" j
            | None -> "A run"
        let service =
            [ Label.view ui Label.Caption "Service", 16.0f
              field ui "Address" (TextField.viewNamed ui "service/address" "Address of the service" (fun t -> ui.Send(SetService t)) { Value = m.Service; Placeholder = "https://"; Width = Properties.Width })
              field ui "Flow number" (TextField.viewNamed ui "service/flow" "Number of the flow at the service" (fun t -> ui.Send(SetServiceFlow t)) { Value = m.ServiceFlow; Placeholder = "1"; Width = Properties.Width })
              field ui "Token" (TextField.viewSecret ui "service/token" "Token of the service" m.TokenShown m.Token.Text m.Token.Caret (m.Focus = Some "service/token") Properties.Width (fun () -> ui.Send(Gui(UiMsg.Focus "service/token"))) (fun () -> ui.Send RevealToken))
              button ui "service/load" "Load runs" Button.Secondary width true LoadRuns, th.ControlHeight ]
            @ (m.RunList |> List.mapi (fun i text -> button ui ("service/run-" + string i) (runLabel text) Button.Secondary width true (OpenRun text), th.ControlHeight))
            @ [ button ui "service/load-processes" "Load processes" Button.Secondary width true LoadProcesses, th.ControlHeight ]
            @ (m.ProcessList |> List.mapi (fun i o -> button ui ("service/process-" + string i) ("Process: " + o.Name) Button.Secondary width true (ShowProcess o), th.ControlHeight))
            @ [ Label.view ui Label.Caption "Credentials (names only)", 16.0f
                paragraph ui 12.0f th.TextMuted width ("At the service: " + (if m.CredNames.IsEmpty then "none yet" else String.concat ", " m.CredNames))
                field ui "Name" (TextField.viewNamed ui "service/cred-name" "Name of the credential" (fun t -> ui.Send(SetCredName t)) { Value = m.CredName; Placeholder = "crm"; Width = Properties.Width })
                field ui "Address it is for" (TextField.viewNamed ui "service/cred-origin" "The address the credential may be sent to" (fun t -> ui.Send(SetCredOrigin t)) { Value = m.CredOrigin; Placeholder = "https://api.example.com"; Width = Properties.Width })
                field ui "Value" (TextField.viewSecret ui "service/cred-value" "Value of the credential" m.CredShown m.CredValue.Text m.CredValue.Caret (m.Focus = Some "service/cred-value") Properties.Width (fun () -> ui.Send(Gui(UiMsg.Focus "service/cred-value"))) (fun () -> ui.Send RevealCredValue))
                button ui "service/cred-save" "Save credential" Button.Secondary width true SaveCredential, th.ControlHeight
                button ui "service/cred-remove" "Remove credential" Button.Secondary width true RemoveCredential, th.ControlHeight
                button ui "service/cred-load" "Load names" Button.Secondary width true LoadCredentials, th.ControlHeight ]
        stack 12.0f ([ Label.view ui Label.Caption "Scenario", 16.0f ]
                     @ (Dry.scenarios |> List.map (fun s -> scenario s, th.ControlHeight))
                     @ [ button ui "run/start" "Dry run" Button.Primary width true StartRun, th.ControlHeight; note, noteH ]
                     @ report
                     @ service)

    /// A process in words: its states (where it starts, where it ends, what is frozen), its steps (who may take them, what the button says) and what is wrong with it.
    let private processTab (ui: Ui<Msg>) (m: Model) (width: float32) : Scene * float32 =
        let th = ui.Theme
        match m.Outline with
        | None ->
            let p, h = paragraph ui 12.0f th.TextMuted width "No process is shown. A host that has one hands it over."
            p, h
        | Some o ->
            let line (color: Color) (t: string) = paragraph ui 12.0f color width t
            let states = o.States |> List.map (fun (name, start, final, frozen) -> line th.Text (name + (if start then "  (start)" else "") + (if final then "  (end)" else "") + (if frozen then "  (frozen)" else "")))
            let steps =
                o.Edges |> List.map (fun (f, t, ev, who, says) ->
                    line th.Text (f + " → " + t + ":  " + ev + (if who = "" then "" else "  (" + who + ")") + (if says = "" then "" else "  [" + says + "]")))
            let problems = if o.Problems.IsEmpty then [ line th.Success "Nothing is wrong with it." ] else o.Problems |> List.map (line th.Danger)
            stack 10.0f ([ Label.view ui Label.Heading o.Name, 22.0f; Label.view ui Label.Caption "States", 16.0f ] @ states
                         @ [ Label.view ui Label.Caption "Steps", 16.0f ] @ steps
                         @ [ Label.view ui Label.Caption "What is wrong", 16.0f ] @ problems)

    let private inspector (ui: Ui<Msg>) (m: Model) (r: Rect) : Scene =
        let th = ui.Theme
        let problems = Model.problems m
        let count = problems |> List.length
        let tabs =
            // with a fourth tab the strip is narrow: the words are shorter while a process is shown
            let short = m.Outline.IsSome
            [ { Id = "settings"; Title = (if short then "Flow" else "Settings"); Closable = false }
              { Id = "problems"; Title = (let word = (if short then "Issues" else "Problems") in if count = 0 then word else word + " " + string count); Closable = false }
              { Id = "run"; Title = "Run"; Closable = false } ]
            @ (if m.Outline.IsSome then [ { Id = "process"; Title = "Process"; Closable = false } ] else []) : Tabs.Tab list
        let selected = match m.Tab with Settings -> "settings" | Problems -> "problems" | Run -> "run" | ProcessTab -> "process"
        let choose (id: string) = ui.Send(ShowTab(match id with "problems" -> Problems | "run" -> Run | "process" -> ProcessTab | _ -> Settings))
        let strip = Tabs.view ui "inspector/tabs" { Tabs.make tabs selected choose with Width = r.W }
        let top = Tabs.height ui + pad
        let width = r.W - 2.0f * pad - 8.0f
        let content, _ = match m.Tab with Settings -> settingsTab ui m width | Problems -> problemsTab ui m width | Run -> runTab ui m width | ProcessTab -> processTab ui m width
        Group [ rectangle { bounds 0.0f 0.0f r.W r.H; fill th.Surface }
                rectangle { bounds 0.0f 0.0f 1.0f r.H; fill th.Border }
                strip
                shift 0.0f top
                    (ScrollView.viewNamed ui "inspector/scroll" "Inspector" { Width = r.W; Height = r.H - top; Offset = m.InspectorScroll; OnScroll = fun v -> ui.Send(InspectorScrolled v) }
                        (Group [ rectangle { bounds 0.0f 0.0f r.W 1.0f; fill Color.Transparent }; shift pad 0.0f content ])) ]

    // ── the toolbar and the status bar ───────────────────────────────────────────────────────────

    let private header (ui: Ui<Msg>) (m: Model) (win: Vec2) : Scene =
        let th = ui.Theme
        let wide = Layout.isWide win
        let tool (id: string) (label: string) (g: Icon) (enabled: bool) (msg: Msg) = Toolbar.item id label (drawn g 18.0f) enabled (fun () -> ui.Send msg)
        let hasSel = not m.Selected.IsEmpty
        let entries =
            (if wide then [] else [ tool "steps" "Steps" Lucide.plus true (ShowSheet PaletteSheet); tool "panel" "Inspector" Lucide.slidersHorizontal true (ShowSheet InspectorSheet); Toolbar.Separator ])
            @ [ tool "undo" "Undo" Lucide.undo2 (History.canUndo m.History) Undo
                tool "redo" "Redo" Lucide.redo2 (History.canRedo m.History) Redo
                tool "delete" "Delete" Lucide.trash2 hasSel Delete ]
            @ (if wide then [ Toolbar.Separator
                              tool "arrange" "Arrange the steps in layers" Lucide.layers (not (Model.graph m).Nodes.IsEmpty) Arrange
                              tool "fit" "Fit the flow to the window" Lucide.maximize true FitView
                              tool "zoom-out" "Zoom out" Lucide.zoomOut true (Zoom false)
                              tool "zoom-in" "Zoom in" Lucide.zoomIn true (Zoom true)
                              tool "hand" (if m.Hand then "Hand tool is on: dragging pans" else "Hand tool: dragging pans") Lucide.hand true ToggleHand
                              Toolbar.Separator
                              tool "new" "New flow" Lucide.filePlus true New
                              tool "save" "Download the flow as a file" Lucide.download true SaveFile
                              tool "copy" "Copy the flow as JSON" Lucide.copy true CopyFlow ]
                else [ tool "fit" "Fit the flow to the window" Lucide.maximize true FitView ])
        let bar = Toolbar.view ui "tools" "Flow" entries
        let runW = if wide then 104.0f else 44.0f
        let run =
            if wide then button ui "run" "Dry run" Button.Primary runW true StartRun
            else Toolbar.view ui "tools-run" "Run" [ tool "run" "Dry run" Lucide.play true StartRun ]
        let titleW = if wide then Ui.textWidth ui 15.0f "Workflow" + 28.0f else 0.0f
        let toolsX = titleW + 8.0f
        Group [ rectangle { bounds 0.0f 0.0f win.X Layout.headerHeight; fill th.Surface }
                rectangle { bounds 0.0f (Layout.headerHeight - 1.0f) win.X 1.0f; fill th.Border }
                (if wide then shift 16.0f ((Layout.headerHeight - 15.0f * 1.2f) * 0.5f) (text ui 15.0f th.Text "Workflow") else Empty)
                shift toolsX ((Layout.headerHeight - Toolbar.toolSize ui) * 0.5f) bar
                shift (win.X - runW - 12.0f) ((Layout.headerHeight - th.ControlHeight) * 0.5f) run ]

    let private status (ui: Ui<Msg>) (m: Model) (win: Vec2) : Scene =
        let th = ui.Theme
        let g = Model.graph m
        let problems = Model.problems m
        let faults = problems |> List.filter (fun p -> p.Severity = Fault) |> List.length
        let y = win.Y - Layout.statusHeight
        let left = string g.Nodes.Length + " steps · " + string g.Edges.Length + " wires · " + (if faults = 0 then "can be published" else string faults + (if faults = 1 then " fault" else " faults"))
        let right = string (int (Scalar.round (m.View.Zoom * 100.0f))) + "%" + (if m.Hand then " · hand" else "")
        let toast = match m.Toast with Some t -> t | None -> ""
        Group [ rectangle { bounds 0.0f y win.X Layout.statusHeight; fill th.Surface }
                rectangle { bounds 0.0f y win.X 1.0f; fill th.Border }
                shift 12.0f (y + 6.0f) (text ui 12.0f (if faults = 0 then th.TextMuted else th.Danger) left)
                (if toast = "" then Empty else shift (win.X * 0.5f - Ui.textWidth ui 12.0f toast * 0.5f) (y + 6.0f) (text ui 12.0f th.Text toast))
                shift (win.X - Ui.textWidth ui 12.0f right - 12.0f) (y + 6.0f) (text ui 12.0f th.TextMuted right)
                // what the application says is read out without moving the focus
                Semantic({ Semantics.create "status/announce" Role.StaticText toast with Live = Live.Polite }, Empty) ]

    // ── the window ───────────────────────────────────────────────────────────────────────────────

    let private onKey (ui: Ui<Msg>) (k: string) : unit = ui.Send(Key k)

    let view (ui: Ui<Msg>) (win: Vec2) (m: Model) : Scene =
        let wide = Layout.isWide win
        let canvasR = Layout.canvas win
        let paletteR, inspectorR = Layout.palette win, Layout.inspector win
        let panels =
            if wide then [ shift paletteR.X paletteR.Y (palette ui m paletteR); shift inspectorR.X inspectorR.Y (inspector ui m inspectorR) ]
            else
                match m.Sheet with
                | PaletteSheet -> [ shift paletteR.X paletteR.Y (palette ui m paletteR) ]
                | InspectorSheet -> [ shift inspectorR.X inspectorR.Y (inspector ui m inspectorR) ]
                | NoSheet -> []
        let page =
            Group([ rectangle { bounds 0.0f 0.0f win.X win.Y; fill ui.Theme.Background }
                    shift canvasR.X canvasR.Y (canvasScene ui m (Vec2.create canvasR.W canvasR.H))
                    header ui m win ]
                  @ panels
                  @ [ status ui m win ])
        Ui.rootText ui (onKey ui) (fun t -> ui.Send(Typed t)) page
