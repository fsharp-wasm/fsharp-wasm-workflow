module Workflow.Tests.EditorTests

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.Interact
open FSharp.Gui
open FSharp.Wasm.Edit
open Wasmecto
open Workflow
open Workflow.Editor

let private wide = Vec2.create 1280.0f 800.0f
let private phone = Vec2.create 390.0f 800.0f
let private clock () : float = 0.0

let private n (id: int) (kind: string) (x: float32) (y: float32) : Item = N { Id = id; Kind = kind; Title = ""; X = x; Y = y; Params = [] }

let private send (env: Env) (msgs: Msg list) (m: Model) : Model = List.fold (Model.update env) m msgs
let private open_ (win: Vec2) (items: Item list) : Model = Model.update Env.none (Model.init items) (Fit win)
let private fitted : Model = open_ wide Model.example

let private node (m: Model) (id: int) : Node = (Model.graph m |> fun g -> Graph.node g id).Value
let private at (m: Model) (world: Vec2) : Vec2 = Viewport.toScreen m.View world
let private centre (m: Model) (id: int) : Vec2 = let f = Geo.frame (node m id) in at m (Vec2.create (f.X + f.W * 0.5f) (f.Y + 6.0f))
let private port (m: Model) (id: int) (side: Side) (name: string) : Vec2 = at m (Geo.portAt (node m id) side name).Value
let private edges (m: Model) : (int * string * int * string) list = (Model.graph m).Edges |> List.map (fun e -> e.From, e.FromPort, e.To, e.ToPort)

/// A press, a drag in steps and a release: what a person's hand does.
let private drag (a: Vec2) (b: Vec2) (m: Model) : Model =
    let step k = Vec2.add a (Vec2.scale k (Vec2.sub b a))
    m |> send Env.none [ Msg.Down(a, 0); Msg.Moved(step 0.25f); Msg.Moved(step 0.5f); Msg.Moved(step 0.75f); Msg.Moved b; Msg.Up(b, 0) ]

let private canUndo (m: Model) : bool = History.canUndo m.History

/// A pair of steps and ports that do not fit, from the catalogue itself: the refusal is the library's, the test asks the editor to show it.
let private refused : (Spec * Port * Spec * Port) option =
    [ for a in Catalogue.all do
        for o in a.Outputs do
          for b in Catalogue.all do
            for i in b.Inputs do
              if a.Kind <> b.Kind && not (PortType.fits o.Type i.Type) then yield a, o, b, i ]
    |> List.tryHead

// ── the program in a host: what the window shows and what the pointer does ──────────────────────

let private host (win: Vec2) (items: Item list) =
    let h = Host(TextEngine.approximate, App.program Env.none, Model.init items, clock)
    h.Build(0.0f, win) |> ignore
    h

let private semantics (h: Host<Model, Msg>) (win: Vec2) : Semantics[] = SemanticTree.walk (h.Build(0.0f, win))

let private boundsOf (h: Host<Model, Msg>) (win: Vec2) (id: string) : Rect =
    (SemanticTree.collect (Resolve.resolve TextEngine.approximate 10000.0f (h.Build(0.0f, win))) |> Array.find (fun s -> s.Info.Id = id)).Bounds

let private clickAt (h: Host<Model, Msg>) (win: Vec2) (p: Vec2) =
    let d = Hit.Dispatcher()
    d.Handle(h.Build(0.0f, win), PointerMove p) |> ignore
    d.Handle(h.Build(0.0f, win), PointerDown(p, 0)) |> ignore
    d.Handle(h.Build(0.0f, win), PointerUp(p, 0)) |> ignore

let private click (h: Host<Model, Msg>) (win: Vec2) (id: string) =
    let r = boundsOf h win id
    clickAt h win (Vec2.create (r.X + r.W * 0.5f) (r.Y + r.H * 0.5f))

let private press (h: Host<Model, Msg>) (win: Vec2) (key: string) =
    Hit.Dispatcher().Handle(h.Build(0.0f, win), KeyDown key) |> ignore

let private word (s: Status) : string =
    match s with
    | Succeeded -> "ran"
    | Retried k -> "retried " + string k
    | Held why -> "held: " + why
    | Waiting why -> "waiting: " + why
    | Halted why -> "halted: " + why
    | Replayed -> "replayed"
    | Superseded -> "superseded"

let private stateOf (r: Report) (id: int) : Status = r.Status |> List.find (fun (i, _) -> i = id) |> snd

/// What a test checks of the report of a run; a flow that was refused fails the test with the reason.
let private withRun (scenario: Scenario) (items: Item list) (check: Report -> unit) : unit =
    match Dry.run scenario items with
    | Ok r -> check r
    | Error why -> Expect.equal why "" "the run was refused"

let model =
    testList "Editor model" [
        testCase "the example flow is a good one: nothing is wrong with it" <| fun () ->
            Expect.equal (Model.problems fitted |> List.map (fun p -> p.Text) |> String.concat " | ") "" "no faults and no cautions"
        testCase "a flow opens fitted: every step is inside the canvas, and the window is known" <| fun () ->
            let size = Model.canvasSize fitted
            Expect.isTrue (fitted.Window = wide) "the window is the one it was told"
            for node in (Model.graph fitted).Nodes do
                let r = Viewport.rectToScreen fitted.View (Geo.frame node)
                Expect.isTrue (r.X >= 0.0f && r.Y >= 0.0f && r.X + r.W <= size.X && r.Y + r.H <= size.Y) ("step " + string node.Id + " is seen")
            Expect.isFalse (canUndo fitted) "opening a flow is not an edit"
        testCase "a press on a step selects it, and a click moves nothing and leaves nothing to undo" <| fun () ->
            let p = centre fitted 3
            let m = fitted |> send Env.none [ Msg.Down(p, 0); Msg.Up(p, 0) ]
            Expect.equal m.Selected [ 3 ] "selected"
            Expect.equal m.Items fitted.Items "nothing moved"
            Expect.isFalse (canUndo m) "no step of undo"
        testCase "a drag moves a step and is one step of undo" <| fun () ->
            let a = centre fitted 3
            let before = node fitted 3
            let m = fitted |> drag a (Vec2.add a (Vec2.create (96.0f * fitted.View.Zoom) 0.0f))
            let after = node m 3
            Expect.isTrue (after.X >= before.X + 80.0f) "moved to the right by about what was dragged"
            Expect.equal after.Y before.Y "and not up or down"
            Expect.equal (m.Items |> List.length) (fitted.Items |> List.length) "no step was added or lost"
            let undone = m |> send Env.none [ Msg.Undo ]
            Expect.equal undone.Items fitted.Items "one undo puts it back"
            Expect.isFalse (canUndo undone) "and that was the only step"
            Expect.equal (send Env.none [ Msg.Redo ] undone).Items m.Items "redo does it again"
        testCase "the step in the middle of a move is drawn where the pointer has it, and the flow is not changed until it lets go" <| fun () ->
            let a = centre fitted 3
            let m = fitted |> send Env.none [ Msg.Down(a, 0); Msg.Moved(Vec2.add a (Vec2.create 80.0f 0.0f)); Msg.Moved(Vec2.add a (Vec2.create 160.0f 0.0f)) ]
            Expect.equal m.Items fitted.Items "the flow itself is as it was"
            Expect.isFalse m.Live.Items.IsEmpty "a preview of the move"
        testCase "a wire dragged from an output to an input that takes it connects the two, in one step of undo" <| fun () ->
            let m0 = open_ wide [ n 1 "schedule" 0.0f 0.0f; n 2 "query" 320.0f 0.0f ]
            let m = m0 |> drag (port m0 1 Out "out") (port m0 2 In "trigger")
            Expect.equal (edges m) [ 1, "out", 2, "trigger" ] "the wire"
            Expect.equal m.Connect None "the wire in the hand is let go"
            Expect.equal (edges (send Env.none [ Msg.Undo ] m)) [] "one undo takes it away"
        testCase "while a wire is dragged the input it would land on is known, and a wire dropped on nothing makes nothing" <| fun () ->
            let m0 = open_ wide [ n 1 "schedule" 0.0f 0.0f; n 2 "query" 320.0f 0.0f ]
            let held = m0 |> send Env.none [ Msg.Down(port m0 1 Out "out", 0); Msg.Moved(port m0 2 In "trigger") ]
            Expect.equal (held.Connect |> Option.bind (fun c -> c.Over)) (Some(2, "trigger")) "it would land here"
            let dropped = held |> send Env.none [ Msg.Moved(Vec2.create 600.0f 500.0f); Msg.Up(Vec2.create 600.0f 500.0f, 0) ]
            Expect.equal (edges dropped) [] "no wire"
            Expect.equal dropped.Toast None "and nothing to say"
        testCase "a wire onto an input that does not take it is not made, and the toast says why" <| fun () ->
            match refused with
            | None -> ()
            | Some(a, o, b, i) ->
                let m0 = open_ wide [ n 1 a.Kind 0.0f 0.0f; n 2 b.Kind 400.0f 0.0f ]
                let held = m0 |> send Env.none [ Msg.Down(port m0 1 Out o.Name, 0); Msg.Moved(port m0 2 In i.Name) ]
                Expect.equal (held.Connect |> Option.bind (fun c -> c.Over)) None "it is not shown as a place the wire may land"
                let m = m0 |> drag (port m0 1 Out o.Name) (port m0 2 In i.Name)
                Expect.equal (edges m) [] "no wire"
                Expect.isTrue (m.Toast |> Option.exists (fun t -> t.Contains "does not fit")) "the reason is the library's own words"
        testCase "a drag over the empty canvas selects what the box touches, and Shift adds to it" <| fun () ->
            let a = at fitted (Vec2.create 0.0f 40.0f)
            let b = at fitted (Vec2.create 520.0f 260.0f)
            let m = fitted |> drag a b
            Expect.equal (List.sort m.Selected) [ 1; 2 ] "the two steps in the box, not the third that starts at 544"
            Expect.isTrue (canUndo m |> not) "selecting is not an edit"
        testCase "the wheel zooms about the pointer: what is under it stays under it" <| fun () ->
            let p = Vec2.create 400.0f 300.0f
            let world = Viewport.toWorld fitted.View p
            let m = fitted |> send Env.none [ Msg.Moved p; Msg.Wheel(Vec2.create 0.0f 2.0f) ]
            Expect.isTrue (m.View.Zoom > fitted.View.Zoom) "zoomed in"
            let back = Viewport.toScreen m.View world
            Expect.isTrue (abs (back.X - p.X) < 0.01f && abs (back.Y - p.Y) < 0.01f) "the point under the pointer is where it was"
        testCase "the hand tool pans instead of selecting" <| fun () ->
            let a = Vec2.create 300.0f 400.0f
            let m = fitted |> send Env.none [ Msg.ToggleHand ] |> drag a (Vec2.add a (Vec2.create 50.0f 20.0f))
            Expect.equal (Vec2.sub m.View.Pan fitted.View.Pan) (Vec2.create 50.0f 20.0f) "panned by the drag"
            Expect.equal m.Selected [] "nothing selected"
            Expect.equal m.Items fitted.Items "nothing moved"
    ]

let editing =
    testList "Editor edits" [
        testCase "a step added with another selected goes to its right, wired to it, and one undo takes both" <| fun () ->
            let m0 = open_ wide [ n 1 "schedule" 0.0f 0.0f ] |> send Env.none [ Msg.Select [ 1 ] ]
            let m = m0 |> send Env.none [ Msg.Add "query" ]
            let g = Model.graph m
            Expect.equal g.Nodes.Length 2 "a step more"
            Expect.equal (edges m) [ 1, "out", 2, "trigger" ] "wired to the one that was selected"
            Expect.equal m.Selected [ 2 ] "the new step is selected"
            Expect.isTrue ((node m 2).X > (node m 1).X) "to its right"
            Expect.equal (send Env.none [ Msg.Undo ] m).Items m0.Items "one undo"
        testCase "a step added with nothing selected lands in the view and not on another step" <| fun () ->
            let m = fitted |> send Env.none [ Msg.Add "notify" ]
            let added = (Model.graph m).Nodes |> List.maxBy (fun x -> x.Id)
            let f = Geo.frame added
            let size = Model.canvasSize m
            let r = Viewport.rectToScreen m.View f
            Expect.isTrue (r.X >= 0.0f && r.Y >= 0.0f && r.X + r.W <= size.X && r.Y + r.H <= size.Y) "inside the canvas"
            let others = (Model.graph m).Nodes |> List.filter (fun x -> x.Id <> added.Id) |> List.map Geo.frame
            Expect.isTrue (others |> List.forall (fun o -> f.X >= o.X + o.W || f.X + f.W <= o.X || f.Y >= o.Y + o.H || f.Y + f.H <= o.Y)) "on no other"
        testCase "delete takes the selected steps with their wires, and undo brings them back" <| fun () ->
            let m = fitted |> send Env.none [ Msg.Select [ 3 ]; Msg.Delete ]
            Expect.isFalse ((Model.graph m).Nodes |> List.exists (fun x -> x.Id = 3)) "gone"
            Expect.isFalse (edges m |> List.exists (fun (a, _, b, _) -> a = 3 || b = 3)) "and its wires"
            Expect.equal m.Selected [] "nothing selected that is not there"
            Expect.equal (send Env.none [ Msg.Undo ] m).Items fitted.Items "back"
        testCase "the keyboard: Delete removes, the arrows nudge on the grid, Undo and Redo walk the history, Escape lets go" <| fun () ->
            let m = fitted |> send Env.none [ Msg.Select [ 2 ]; Msg.Key "Right"; Msg.Key "Down" ]
            Expect.equal ((node m 2).X - (node fitted 2).X) Geo.grid "one grid step right"
            Expect.equal ((node m 2).Y - (node fitted 2).Y) Geo.grid "one grid step down"
            let gone = m |> send Env.none [ Msg.Key "Delete" ]
            Expect.isFalse ((Model.graph gone).Nodes |> List.exists (fun x -> x.Id = 2)) "deleted"
            Expect.equal (gone |> send Env.none [ Msg.Key "Undo"; Msg.Key "Undo"; Msg.Key "Undo" ]).Items fitted.Items "three undos back to the start"
            Expect.equal (m |> send Env.none [ Msg.Key "Escape" ]).Selected [] "Escape"
        testCase "typing a name or a setting is one step of undo, however many letters" <| fun () ->
            let m0 = fitted |> send Env.none [ Msg.Select [ 6 ]; Msg.Gui(UiMsg.Focus "inspector/title") ]
            let m = m0 |> send Env.none [ Msg.Typed "O"; Msg.Typed "p"; Msg.Typed "s" ]
            Expect.equal (node m 6).Title "Ops" "typed"
            Expect.equal (node (send Env.none [ Msg.Undo ] m) 6).Title "" "one undo takes all of it"
            let k = m0 |> send Env.none [ Msg.Gui(UiMsg.Focus "param/to") ] |> send Env.none [ Msg.Key "Backspace"; Msg.Typed "x" ]
            Expect.isTrue ((node k 6).Params |> List.exists (fun (key, v) -> key = "to" && v.EndsWith "x")) "a setting is edited the same way"
        testCase "focusing the control of a step on the keyboard selects it" <| fun () ->
            let m = fitted |> send Env.none [ Msg.Gui(UiMsg.Focus "node-4") ]
            Expect.equal m.Selected [ 4 ] "selected"
        testCase "arrange puts the steps in layers from the left to the right, in one step of undo" <| fun () ->
            let scrambled = Model.example |> List.map (fun i -> match i with N x -> N { x with X = 0.0f; Y = 0.0f } | e -> e)
            let m = open_ wide scrambled |> send Env.none [ Msg.Arrange ]
            let x id = (node m id).X
            Expect.isTrue (x 1 < x 2 && x 2 < x 3 && x 3 < x 4 && x 4 < x 5 && x 4 < x 6) "every wire runs to the right"
            Expect.equal (send Env.none [ Msg.Undo ] m).Items scrambled "undone at once"
        testCase "a flow opens whole where that stays readable, and at the readable zoom from its left end where it does not" <| fun () ->
            let seen (m: Model) (n: Node) = Viewport.toScreen m.View (Vec2.create n.X n.Y)
            let big = open_ wide Model.example
            Expect.isTrue (big.View.Zoom >= 0.5f && big.View.Zoom <= 1.0f) "the whole example is readable in a wide window"
            let last = node big 6
            Expect.isTrue ((seen big last).X + Geo.nodeWidth * big.View.Zoom <= wide.X) "and every step is on show"
            let small = open_ phone Model.example
            Expect.equal small.View.Zoom 0.5f "a phone keeps the text readable"
            Expect.isTrue ((seen small (node small 1)).X >= 0.0f && (seen small (node small 1)).X <= 64.0f) "from the first step"
            Expect.isTrue (Viewport.fit (Vec2.create 390.0f 736.0f) 48.0f (Geo.extent (Graph.ofItems Model.example)) |> fun v -> v.Zoom < 0.5f) "where the whole flow would not be"
            let all = send Env.none [ Msg.FitView ] small
            Expect.isTrue (all.View.Zoom < 0.5f) "and Fit still shows the whole of it, as asked"
        testCase "the flow is kept after an edit and not after a selection, and a new flow starts clean" <| fun () ->
            let kept = ResizeArray<string>()
            let env = { Env.none with Remember = kept.Add }
            let m = Model.update env (Model.init Model.example) (Fit wide)
            let m = send env [ Msg.Select [ 1 ]; Msg.Key "Escape"; Msg.ToggleHand; Msg.ToggleHand ] m
            Expect.equal kept.Count 0 "nothing kept for what is not an edit"
            let m = send env [ Msg.Select [ 1 ]; Msg.Key "Right" ] m
            Expect.equal kept.Count 1 "kept once for the edit"
            Expect.equal (Persist.ofJson kept.[0]) (Some m.Items) "and it reads back as the flow"
            let fresh = send env [ Msg.New ] m
            Expect.equal fresh.Items [] "empty"
            Expect.isFalse (canUndo fresh) "with no history"
        testCase "a session opens the flow the last one kept: an empty flow stays empty, and the example is for a first visit or a file that is not a flow" <| fun () ->
            let with_ (text: string) : Item list = (App.initial { Env.none with Recall = (fun () -> text) }).Items
            Expect.equal (with_ "") Model.example "nothing kept"
            Expect.equal (with_ "not a flow") Model.example "what is kept is not a flow"
            Expect.equal (with_ (Persist.toJson [])) [] "a flow that was cleared"
            Expect.equal (with_ (Persist.toJson [ n 1 "schedule" 0.0f 0.0f ])) [ n 1 "schedule" 0.0f 0.0f ] "a flow that was kept"
        testCase "save and copy give the platform the flow as JSON, and open reads one back" <| fun () ->
            let files = ResizeArray<string * string>()
            let copied = ResizeArray<string>()
            let env = { Env.none with Download = (fun name text -> files.Add((name, text))); Copy = copied.Add }
            let m = send env [ Msg.SaveFile; Msg.CopyFlow ] fitted
            Expect.equal (List.ofSeq files) [ "workflow.json", Persist.toJson fitted.Items ] "the file"
            Expect.equal (List.ofSeq copied) [ Persist.toJson fitted.Items ] "the clipboard"
            Expect.isTrue (m.Toast.IsSome) "and it says so"
            let opened = send env [ Msg.New; Msg.OpenFlow (Persist.toJson fitted.Items) ] fitted
            Expect.equal opened.Items fitted.Items "the same flow"
            let bad = send env [ Msg.OpenFlow "{ not a flow" ] fitted
            Expect.equal bad.Items fitted.Items "a file that is not a flow changes nothing"
            Expect.isTrue (bad.Toast |> Option.exists (fun t -> t.Contains "not a flow")) "and says why"
    ]

let persistence =
    testList "Editor file" [
        testCase "a flow is written and read back as it was" <| fun () ->
            Expect.equal (Persist.ofJson (Persist.toJson Model.example)) (Some Model.example) "round trip"
        testCase "what is not a flow of this editor is refused, and a kind it does not know is dropped with its wires" <| fun () ->
            Expect.equal (Persist.ofJson "") None "empty"
            Expect.equal (Persist.ofJson "[1, 2]") None "not an object"
            Expect.equal (Persist.ofJson "{\"format\":\"other\",\"version\":1,\"steps\":[],\"wires\":[]}") None "another format"
            let text = (Persist.toJson Model.example).Replace("\"notify\"", "\"teleport\"")
            match Persist.ofJson text with
            | Some items ->
                let g = Graph.ofItems items
                Expect.isFalse (g.Nodes |> List.exists (fun x -> x.Kind = "teleport")) "the step is gone"
                Expect.isFalse (g.Edges |> List.exists (fun e -> e.From = 6 || e.To = 6)) "and its wire"
                Expect.equal g.Nodes.Length ((Graph.ofItems Model.example).Nodes.Length - 1) "one step less"
            | None -> failwith "the rest of the flow should have been read"
    ]

let dryRun =
    testList "Editor dry run" [
        testCase "the run view shows what each step put out, under the line that says it ran" <| fun () ->
            withRun Calm Model.example <| fun r ->
                let ranAt = r.Lines |> List.findIndex (fun l -> l.Contains "Query ran")
                Expect.isTrue (r.Lines.[ranAt + 1].StartsWith "→ ") "the data is under the line, with an arrow"
                Expect.isTrue (r.Lines.[ranAt + 1].Contains "\"rows\":[{") "and it is what the step put out: what the made-up database answered"
        testCase "the dry run runs the real steps: a formula works out its field, a branch reads its field, a request echoes" <| fun () ->
            let p (id: int) (kind: string) (ps: (string * string) list) : Item = N { Id = id; Kind = kind; Title = ""; X = 0.0f; Y = 0.0f; Params = ps }
            let w (id: int) (a: int) (ap: string) (b: int) (bp: string) : Item = E { Id = id; From = a; FromPort = ap; To = b; ToPort = bp }
            let flow = [ p 1 "webhook" []; p 2 "expression" []; p 3 "if" [ "field", "total"; "equals", "10" ]; p 4 "http" [ "url", "https://x/y" ]; p 5 "deadletter" []
                         w 10 1 "out" 2 "in"; w 11 2 "out" 3 "in"; w 12 3 "then" 4 "in"; w 13 4 "out" 5 "in"; w 14 4 "dead" 5 "in" ]
            Expect.equal (Check.run (Graph.ofItems flow) |> List.map (fun p -> p.Text) |> String.concat " | ") "" "no problem"
            withRun Calm flow <| fun r ->
                Expect.isTrue (r.Lines |> List.exists (fun l -> l.Contains "\"total\":10")) "price times quantity, worked out by the formula step"
                Expect.isTrue (r.Taken |> List.contains (3, "then")) "the branch read the field it was given and went the way for 10"
                Expect.isTrue (r.Lines |> List.exists (fun l -> l.StartsWith "→ " && l.Contains "\"total\":10") && r.Taken |> List.contains (4, "out")) "and the request went out and came back"
        testCase "a step is tested on what the last run gave it: change a setting, test, and only that step and what follows run again" <| fun () ->
            let p (id: int) (kind: string) (ps: (string * string) list) : Item = N { Id = id; Kind = kind; Title = ""; X = float32 id * 300.0f; Y = 0.0f; Params = ps }
            let w (id: int) (a: int) (ap: string) (b: int) (bp: string) : Item = E { Id = id; From = a; FromPort = ap; To = b; ToPort = bp }
            let flow = [ p 1 "webhook" []; p 2 "expression" []; p 3 "deadletter" []; w 10 1 "out" 2 "in"; w 11 2 "out" 3 "in" ]
            let m0 = open_ wide flow |> send Env.none [ Msg.StartRun ]
            Expect.isTrue (m0.Report.Value.Lines |> List.exists (fun l -> l.Contains "\"total\":10")) "the first run: 2.5 times 4"
            let m1 = m0 |> send Env.none [ Msg.SetParam(2, "formula", "=price+quantity"); Msg.Select [ 2 ] ]
            Expect.equal m1.Report None "an edit ends the report"
            Expect.isTrue m1.Last.IsSome "but the last run is kept"
            let m2 = m1 |> send Env.none [ Msg.TestStep 2 ]
            let lines = m2.Report.Value.Lines
            Expect.isTrue (lines |> List.exists (fun l -> l.Contains "\"total\":6.5")) "the step worked out the new formula"
            Expect.isTrue (lines |> List.exists (fun l -> l.Contains "did not run")) "and what came before it did not run again"
        testCase "a run of the server is shown on the canvas like a dry run: what ran, what waits, what each step put out" <| fun () ->
            let p (id: int) (kind: string) : Item = N { Id = id; Kind = kind; Title = ""; X = float32 id * 300.0f; Y = 0.0f; Params = [] }
            let w (id: int) (a: int) (ap: string) (b: int) (bp: string) : Item = E { Id = id; From = a; FromPort = ap; To = b; ToPort = bp }
            let flow = [ p 1 "webhook"; p 2 "http"; p 3 "deadletter"; w 10 1 "out" 2 "in"; w 11 2 "dead" 3 "in" ]
            let run = "{\"epoch\":\"7\",\"at\":\"1000\",\"trigger\":1,\"outcome\":\"waiting\",\"waitedMs\":200,\"waiting\":[{\"step\":2,\"try\":2}],\"out\":[{\"step\":1,\"port\":\"out\",\"payload\":\"{}\"}]}"
            let m = open_ wide flow |> send Env.none [ Msg.ShowRun run ]
            let r = m.Report.Value
            Expect.equal (word (stateOf r 1)) "ran" "the webhook ran"
            Expect.equal (word (stateOf r 2)) "waiting: waiting for an answer, try 2" "the request waits for its answer"
            Expect.isTrue (r.Lines.Head.Contains "Run 7: waiting") "the run tab names the run"
            Expect.equal (open_ wide flow |> send Env.none [ Msg.ShowRun "not a run" ]).Report None "text that is not a run shows nothing"
        testCase "a process is shown in its own tab, from its outline, and the tab is there only when there is one" <| fun () ->
            let outline : Workflow.Process.Outline =
                { Name = "Budget"; States = [ "Draft", true, false, false; "Approved", false, true, false ]
                  Edges = [ "Draft", "Approved", "approve", "finance", "Approve" ]; Problems = [] }
            let m0 = open_ wide Model.example
            Expect.equal m0.Outline None "none at first"
            let m1 = m0 |> send Env.none [ Msg.ShowProcess outline ]
            Expect.equal m1.Tab ProcessTab "the tab opens"
            Expect.equal m1.Outline (Some outline) "with the outline"
            Expect.equal (m1 |> send Env.none [ Msg.ShowTab Run ]).Tab Run "and the other tabs are still there"
        testCase "the editor asks the service for the runs of a flow and lists what comes, and the token is not the editor's" <| fun () ->
            let asked = ResizeArray<string * int>()
            let env = { Env.none with Runs = fun address flow -> asked.Add((address, flow)) }
            let m0 = open_ wide Model.example
            Expect.equal (m0 |> send env [ Msg.LoadRuns ]).Toast (Some "Write the address of the service and the number of the flow.") "no address: no request, and a word about it"
            Expect.equal asked.Count 0 "nothing was asked"
            let m1 = m0 |> send env [ Msg.SetService "https://flows.example"; Msg.SetServiceFlow "3"; Msg.LoadRuns ]
            Expect.equal (List.ofSeq asked) [ "https://flows.example", 3 ] "the address and the number of the flow, and nothing else: there is no token in the model to pass"
            let run = "{\"epoch\":\"7\",\"outcome\":\"ran\",\"out\":[]}"
            let m2 = m1 |> send env [ Msg.RunsLoaded(Ok [ run ]) ]
            Expect.equal m2.RunList [ run ] "the runs that came"
            Expect.equal m2.Toast (Some "1 run from the service") "and the person is told"
            Expect.isTrue ((m1 |> send env [ Msg.RunsLoaded(Error "401 not signed in") ]).Toast.Value.Contains "401") "a refusal of the service is said in the words it gave"
        testCase "a run of the list is asked for by itself, and what comes is shown; a run that already has its payloads is shown at once" <| fun () ->
            let asked = ResizeArray<string * int * string>()
            let env = { Env.none with Run = fun address flow epoch -> asked.Add((address, flow, epoch)) }
            let m1 = open_ wide Model.example |> send env [ Msg.SetService "https://flows.example"; Msg.SetServiceFlow "3" ]
            let listed = "{\"epoch\":\"7\",\"outcome\":\"ran\",\"waiting\":[]}"
            let m2 = m1 |> send env [ Msg.OpenRun listed ]
            Expect.equal (List.ofSeq asked) [ "https://flows.example", 3, "7" ] "the service is asked for that run"
            Expect.isTrue m2.Report.IsNone "and nothing is shown before it answers"
            let full = "{\"epoch\":\"7\",\"outcome\":\"ran\",\"waiting\":[],\"out\":[{\"step\":1,\"port\":\"out\",\"payload\":\"{}\"}]}"
            Expect.isTrue ((m2 |> send env [ Msg.RunLoaded(Ok full) ]).Report.IsSome) "the run that came is shown"
            Expect.equal asked.Count 1 "without asking again"
            Expect.isTrue ((m1 |> send env [ Msg.OpenRun full ]).Report.IsSome && asked.Count = 1) "a run with its payloads is shown without a request"
            Expect.isTrue ((m2 |> send env [ Msg.RunLoaded(Error "404 not found") ]).Toast.Value.Contains "404") "a refusal is said"
        testCase "the address of the service is typed into its field, and so is the number of the flow" <| fun () ->
            let m = open_ wide Model.example |> send Env.none [ Msg.Gui(UiMsg.Focus "service/address"); Msg.Typed "http://x"; Msg.Gui(UiMsg.Focus "service/flow"); Msg.Key "Backspace"; Msg.Typed "4" ]
            Expect.equal m.Service "http://x" "what was typed is the address"
            Expect.equal m.ServiceFlow "4" "and the number replaced the one that was there"
        testCase "the token is typed into its own field, goes to the host as it is typed, is hidden until it is shown, and is in nothing the editor says" <| fun () ->
            let kept = ResizeArray<string>()
            let env = { Env.none with Token = kept.Add }
            let m = open_ wide Model.example |> send env [ Msg.Gui(UiMsg.Focus "service/token"); Msg.Typed "s3"; Msg.Typed "cr"; Msg.Key "Backspace"; Msg.Typed "et" ]
            Expect.equal (List.ofSeq kept |> List.last) "s3cet" "what the host has is what was typed and edited"
            Expect.equal m.Token.Text "s3cet" "and the field holds it"
            Expect.isFalse m.TokenShown "hidden"
            Expect.isTrue ((m |> send env [ Msg.RevealToken ]).TokenShown) "until it is shown"
            let runs = m |> send { env with Runs = fun address flow -> Expect.isFalse (address.Contains "s3cet") "not in the address" } [ Msg.SetService "https://x"; Msg.LoadRuns ]
            Expect.isFalse ((defaultArg runs.Toast "").Contains "s3cet") "not in what the editor tells the person"
        testCase "the editor asks the service for its processes and lists them, and a process opens its tab" <| fun () ->
            let asked = ResizeArray<string>()
            let env = { Env.none with Processes = asked.Add }
            let budget : Workflow.Process.Outline = { Name = "Budget"; States = [ "Draft", true, false, false ]; Edges = []; Problems = [] }
            let m0 = open_ wide Model.example
            Expect.equal (m0 |> send env [ Msg.LoadProcesses ]).Toast (Some "Write the address of the service.") "no address: no request"
            let m1 = m0 |> send env [ Msg.SetService "https://flows.example"; Msg.LoadProcesses ]
            Expect.equal (List.ofSeq asked) [ "https://flows.example" ] "the address"
            let m2 = m1 |> send env [ Msg.ProcessesLoaded(Ok [ budget ]) ]
            Expect.equal m2.ProcessList [ budget ] "what came"
            Expect.equal (m2 |> send env [ Msg.ShowProcess budget ]).Tab ProcessTab "and a process is shown in its tab"
            Expect.isTrue ((m1 |> send env [ Msg.ProcessesLoaded(Error "403 not allowed") ]).Toast.Value.Contains "403") "a refusal is said"
        testCase "a credential is saved by name and value, the value leaves the editor with the save and is in nothing it says, and only names come back" <| fun () ->
            let saved = ResizeArray<string * string * string * string>()
            let removed = ResizeArray<string * string>()
            let env = { Env.none with SaveCredential = (fun a n o v -> saved.Add((a, n, o, v))); RemoveCredential = (fun a n -> removed.Add((a, n))) }
            let m0 = open_ wide Model.example |> send env [ Msg.SetService "https://flows.example"; Msg.SetCredName "crm"; Msg.SetCredOrigin "https://crm.example"; Msg.Gui(UiMsg.Focus "service/cred-value"); Msg.Typed "V4LUE"; Msg.Typed "-9" ]
            Expect.equal m0.CredValue.Text "V4LUE-9" "typed into the secret field"
            Expect.isFalse m0.CredShown "hidden"
            let m1 = m0 |> send env [ Msg.SaveCredential ]
            Expect.equal (List.ofSeq saved) [ "https://flows.example", "crm", "https://crm.example", "V4LUE-9" ] "the host got address, name, the address it is for and value"
            Expect.equal m1.CredValue.Text "" "and the editor no longer has the value"
            Expect.isFalse ((defaultArg m1.Toast "").Contains "V4LUE") "it is not in what the editor says"
            Expect.equal ((m1 |> send env [ Msg.SaveCredential ]).Toast) (Some "Write the address of the service, the name, the address it is for and the value.") "with no value nothing is sent"
            Expect.equal (List.ofSeq saved |> List.length) 1 "so it was not sent again"
            let m2 = m1 |> send env [ Msg.CredentialsLoaded(Ok [ "crm"; "mail" ]) ]
            Expect.equal m2.CredNames [ "crm"; "mail" ] "the names that came"
            let m3 = m2 |> send env [ Msg.RemoveCredential ]
            Expect.equal (List.ofSeq removed) [ "https://flows.example", "crm" ] "removing needs the address and the name only"
            Expect.isTrue ((m3 |> send env [ Msg.CredentialChanged(Error "403 not allowed") ]).Toast.Value.Contains "403") "a refusal is said"
        testCase "a calm run posts the invoices: nothing is kept and nobody is told" <| fun () ->
            withRun Calm Model.example <| fun r ->
                Expect.isTrue (r.Taken |> List.contains (4, "out")) "the ERP's normal way"
                Expect.isFalse (r.Taken |> List.contains (4, "dead")) "not the dead letter"
                Expect.equal (word (stateOf r 4)) "ran" "the ERP posted"
                Expect.equal (word (stateOf r 5)) "waiting: nothing arrived" "the dead letters were not needed"
                Expect.equal (word (stateOf r 6)) "waiting: nothing arrived" "and finance was not told"
        testCase "when the ERP refuses, the invoice goes the way of what is refused: it is kept, finance is told, and it is not posted" <| fun () ->
            withRun Refusing Model.example <| fun r ->
                Expect.isTrue (r.Taken |> List.contains (4, "dead")) "the way out for what is refused"
                Expect.isFalse (r.Taken |> List.contains (4, "out")) "not posted"
                Expect.equal (word (stateOf r 5)) "ran" "the dead letters have it"
                Expect.equal (word (stateOf r 6)) "ran" "and finance is told"
        testCase "when a connector is flaky the step is tried again, and the time spent waiting is counted" <| fun () ->
            withRun Flaky Model.example <| fun r ->
                Expect.isTrue (r.Status |> List.exists (fun (_, s) -> match s with Retried _ -> true | _ -> false)) "retried"
                Expect.isTrue (r.WaitedMs > 0) "and waited"
        testCase "a flow with a fault does not run, and the editor says where to look" <| fun () ->
            let m = open_ wide [ n 1 "query" 0.0f 0.0f ] |> send Env.none [ Msg.StartRun ]
            Expect.equal m.Report None "no report"
            Expect.equal m.Tab Problems "the Problems tab is shown"
            Expect.isTrue (m.Toast |> Option.exists (fun t -> t.Contains "fault")) "and the toast says why"
        testCase "a run is shown for the flow it ran, and an edit ends it" <| fun () ->
            let m = fitted |> send Env.none [ Msg.StartRun ]
            Expect.isTrue m.Report.IsSome "a report"
            Expect.equal m.Tab Run "on the Run tab"
            Expect.equal (m |> send Env.none [ Msg.Select [ 1 ]; Msg.Key "Right" ]).Report None "an edit ends it"
            Expect.equal (m |> send Env.none [ Msg.Choose Flaky ]).Report None "so does another scenario"
    ]

let screen =
    testList "Editor window" [
        testCase "the window offers a control for every step, named by what it is, and the toolbar and the palette" <| fun () ->
            let h = host wide Model.example
            let nodes = semantics h wide
            for id in 1 .. 6 do
                Expect.isTrue (nodes |> Array.exists (fun s -> s.Id = "node-" + string id && s.Role = Role.Button && s.Name <> "")) ("a control for step " + string id)
            Expect.isTrue (nodes |> Array.exists (fun s -> s.Id = "tools/undo" || s.Name = "Undo")) "undo in the toolbar"
            Expect.isTrue (Catalogue.all |> List.forall (fun s -> nodes |> Array.exists (fun x -> x.Id = "add-" + s.Kind))) "every kind can be added"
        testCase "a click on an entry of the palette adds that step, a click on a step selects it, and Delete removes it" <| fun () ->
            let h = host wide Model.example
            let first = List.head (Catalogue.ofCategory (List.head Catalogue.categories))
            click h wide ("add-" + first.Kind)
            Expect.equal (Model.graph h.Model).Nodes.Length 7 "a step more"
            let sel = (Model.graph h.Model).Nodes |> List.maxBy (fun x -> x.Id)
            Expect.equal h.Model.Selected [ sel.Id ] "the new one is selected"
            press h wide "Delete"
            Expect.equal (Model.graph h.Model).Nodes.Length 6 "removed again"
        testCase "the pointer on the canvas reaches the model: a click on a step selects it" <| fun () ->
            let h = host wide Model.example
            let origin = Layout.canvas wide
            let p = centre h.Model 2
            clickAt h wide (Vec2.create (origin.X + p.X) (origin.Y + p.Y))
            Expect.equal h.Model.Selected [ 2 ] "the second step"
        testCase "what is wrong is shown on the step and listed under Problems, and the count is in the tab" <| fun () ->
            let h = host wide [ n 1 "query" 0.0f 0.0f ]
            Expect.isTrue (semantics h wide |> Array.exists (fun s -> s.Role = Role.Tab && s.Name.StartsWith "Problems " )) "a count in the tab"
            h.Dispatch(ShowTab Problems)
            Expect.isTrue (semantics h wide |> Array.exists (fun s -> s.Id.StartsWith "problem-")) "a line for each"
        testCase "a narrow window shows the canvas alone, the palette comes over it and goes when a step is added" <| fun () ->
            let h = host phone Model.example
            let nodes = semantics h phone
            let first = List.head (Catalogue.ofCategory (List.head Catalogue.categories))
            Expect.isFalse (nodes |> Array.exists (fun s -> s.Id = "add-" + first.Kind)) "no palette"
            click h phone "tools/steps"
            Expect.equal h.Model.Sheet PaletteSheet "the palette sheet"
            Expect.isTrue (semantics h phone |> Array.exists (fun s -> s.Id = "add-" + first.Kind)) "now it is there"
            click h phone ("add-" + first.Kind)
            Expect.equal h.Model.Sheet NoSheet "and it is gone again"
            Expect.equal (Model.graph h.Model).Nodes.Length 7 "with the step"
        testCase "every control is a target of the touch size on a phone" <| fun () ->
            let h = host phone Model.example
            click h phone "tools/steps"
            // the entries of the palette that are cut by the bottom of the list have a smaller box: the first ones are whole
            let whole (id: string) = not (id.StartsWith "add-") || id = "add-" + (List.head (Catalogue.ofCategory (List.head Catalogue.categories))).Kind
            for s in SemanticTree.collect (Resolve.resolve TextEngine.approximate 10000.0f (h.Build(0.0f, phone))) do
                if s.Info.Role = Role.Button && s.Info.Id <> "" && not (s.Info.Id.StartsWith "node-") && not (s.Info.Id.StartsWith "wire-") && s.Visible && whole s.Info.Id then
                    // the height, not "the height or the width": a wide button that is 35 px high is still a small target for a thumb
                    Expect.isTrue (s.Bounds.H >= 44.0f - 0.5f) (s.Info.Id + " is " + string s.Bounds.H + " px high")
    ]

let suites : Test list = [ model; editing; persistence; dryRun; screen ]
