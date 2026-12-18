namespace Workflow.Editor

open FSharp.Math
open Workflow

/// The thing Interact moves, selects and snaps: an id and a frame (the flow's own `Item` is a node or a wire).
type Body = FSharp.Graphics.Interact.Item

type Side =
    | In
    | Out

/// What is at a point of the canvas.
type Target =
    | OnPort of node: int * side: Side * port: string
    | OnNode of int
    | OnWire of int
    | OnNothing

/// Where things are on the canvas, in the space of the flow: the frame of a step, the place of a port, the curve of a wire, and what a point is over.  The drawing and the pointer read the same numbers.
module Geo =

    let nodeWidth : float32 = 196.0f
    let headerHeight : float32 = 30.0f
    let rowHeight : float32 = 24.0f
    let footHeight : float32 = 8.0f

    /// The grid a step is placed on.
    let grid : float32 = 16.0f

    let private rows (n: Node) : int =
        match Graph.spec n with
        | Some s -> max 1 (max s.Inputs.Length s.Outputs.Length)
        | None -> 1

    let frame (n: Node) : Rect = Rect.create n.X n.Y nodeWidth (headerHeight + float32 (rows n) * rowHeight + footHeight)

    let private ports (n: Node) (side: Side) : Port list =
        match Graph.spec n, side with
        | Some s, In -> s.Inputs
        | Some s, Out -> s.Outputs
        | None, _ -> []

    /// The place of the i-th port of a side: on the edge of the frame, in the middle of its row.
    let private portPlace (n: Node) (side: Side) (i: int) : Vec2 =
        Vec2.create (if side = In then n.X else n.X + nodeWidth) (n.Y + headerHeight + (float32 i + 0.5f) * rowHeight)

    let portAt (n: Node) (side: Side) (name: string) : Vec2 option =
        ports n side |> List.tryFindIndex (fun p -> p.Name = name) |> Option.map (portPlace n side)

    /// Every port of a step with its place.
    let portsOf (n: Node) : (Side * Port * Vec2) list =
        [ for side in [ In; Out ] do
            for i, p in List.indexed (ports n side) -> side, p, portPlace n side i ]

    /// A wire from an output to an input: a curve that leaves to the right and arrives from the left, as the points of a line.
    let curve (a: Vec2) (b: Vec2) : Vec2[] =
        let reach = max 48.0f (abs (b.X - a.X) * 0.5f)
        let c1 = Vec2.create (a.X + reach) a.Y
        let c2 = Vec2.create (b.X - reach) b.Y
        let at (t: float32) : Vec2 =
            let u = 1.0f - t
            let w0, w1, w2, w3 = u * u * u, 3.0f * u * u * t, 3.0f * u * t * t, t * t * t
            Vec2.create (w0 * a.X + w1 * c1.X + w2 * c2.X + w3 * b.X) (w0 * a.Y + w1 * c1.Y + w2 * c2.Y + w3 * b.Y)
        Array.init 25 (fun i -> at (float32 i / 24.0f))

    /// The line of a wire of the graph, when both of its ends are there.
    let wire (g: Graph) (e: Edge) : Vec2[] option =
        match Graph.node g e.From, Graph.node g e.To with
        | Some a, Some b ->
            match portAt a Out e.FromPort, portAt b In e.ToPort with
            | Some p, Some q -> Some(curve p q)
            | _ -> None
        | _ -> None

    let private distanceToSegment (p: Vec2) (a: Vec2) (b: Vec2) : float32 =
        let d = Vec2.sub b a
        let len2 = d.X * d.X + d.Y * d.Y
        let t = if len2 < 1.0e-6f then 0.0f else max 0.0f (min 1.0f (((p.X - a.X) * d.X + (p.Y - a.Y) * d.Y) / len2))
        Vec2.distance p (Vec2.create (a.X + t * d.X) (a.Y + t * d.Y))

    let private distanceToLine (p: Vec2) (pts: Vec2[]) : float32 =
        let mutable best = 1.0e9f
        for i in 0 .. pts.Length - 2 do
            best <- min best (distanceToSegment p pts.[i] pts.[i + 1])
        best

    /// How far a port reaches for a pointer: a finger needs more than a mouse, and a zoomed-out canvas more than a zoomed-in one.
    let reach (zoom: float32) : float32 = max 10.0f (min 24.0f (12.0f / zoom))

    /// What the point is over.  The ports first (they sit on the edge of a step, half outside it), then the steps (the last drawn is on top), then the wires.
    let probe (g: Graph) (zoom: float32) (p: Vec2) : Target =
        let r = reach zoom
        let port =
            g.Nodes |> List.rev |> List.tryPick (fun n ->
                portsOf n |> List.tryPick (fun (side, port, at) -> if Vec2.distance p at <= r then Some(OnPort(n.Id, side, port.Name)) else None))
        match port with
        | Some t -> t
        | None ->
            let inside (n: Node) = let f = frame n in p.X >= f.X && p.X <= f.X + f.W && p.Y >= f.Y && p.Y <= f.Y + f.H
            match g.Nodes |> List.rev |> List.tryFind inside with
            | Some n -> OnNode n.Id
            | None ->
                let near = max 5.0f (6.0f / zoom)
                match g.Edges |> List.rev |> List.tryFind (fun e -> match wire g e with Some pts -> distanceToLine p pts <= near | None -> false) with
                | Some e -> OnWire e.Id
                | None -> OnNothing

    /// The steps as the bodies Interact moves.
    let bodies (g: Graph) : Body list = g.Nodes |> List.map (fun n -> { Id = n.Id; Bounds = frame n })

    /// The frame of all steps, for fitting the view; a small one around the origin for an empty flow.
    let extent (g: Graph) : Rect =
        match g.Nodes with
        | [] -> Rect.create 0.0f 0.0f 640.0f 360.0f
        | nodes -> FSharp.Graphics.Interact.Arrange.bounds (nodes |> List.map (fun n -> { Id = n.Id; Bounds = frame n }))
