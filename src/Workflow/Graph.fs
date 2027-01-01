namespace Workflow

/// A step of the flow: a kind from the catalogue, where it is on the canvas, and what its settings say (those that were written; the others are the kind's own default).
type Node =
    { Id: int
      Kind: string
      Title: string
      X: float32
      Y: float32
      Params: (string * string) list }

/// A wire from an output port of one node to an input port of another.
type Edge = { Id: int; From: int; FromPort: string; To: int; ToPort: string }

/// What a document is made of: nodes and wires in one list, with ids that are unique across both, so that a selection is a list of ids.  A flat list is what `FSharp.Wasm.Edit` edits,
/// and with it the editor has undo, redo and the folding of typing into one step.
type Item =
    | N of Node
    | E of Edge

type Graph = { Nodes: Node list; Edges: Edge list }

module Graph =

    let empty : Graph = { Nodes = []; Edges = [] }

    let ofItems (items: Item list) : Graph =
        { Nodes = items |> List.choose (fun i -> match i with N n -> Some n | E _ -> None)
          Edges = items |> List.choose (fun i -> match i with E e -> Some e | N _ -> None) }

    let idOf (i: Item) : int =
        match i with
        | N n -> n.Id
        | E e -> e.Id

    /// An id that no item of the document has.
    let nextId (items: Item list) : int = 1 + (items |> List.fold (fun m i -> max m (idOf i)) 0)

    let node (g: Graph) (id: int) : Node option = g.Nodes |> List.tryFind (fun n -> n.Id = id)
    let spec (n: Node) : Spec option = Catalogue.find n.Kind
    let incoming (g: Graph) (id: int) : Edge list = g.Edges |> List.filter (fun e -> e.To = id)
    let outgoing (g: Graph) (id: int) : Edge list = g.Edges |> List.filter (fun e -> e.From = id)

    /// What a setting of a node is: what was written, or the kind's own default.
    let value (n: Node) (p: Param) : string =
        match n.Params |> List.tryFind (fun (k, _) -> k = p.Key) with
        | Some(_, v) -> v
        | None -> p.Default

    /// A setting by its key (its default when none was written), or "" for a kind that has no such setting.
    let setting (n: Node) (key: string) : string =
        spec n |> Option.bind (fun s -> s.Params |> List.tryFind (fun p -> p.Key = key)) |> Option.map (value n) |> Option.defaultValue ""

    let outPort (n: Node) (name: string) : Port option = spec n |> Option.bind (fun s -> s.Outputs |> List.tryFind (fun p -> p.Name = name))
    let inPort (n: Node) (name: string) : Port option = spec n |> Option.bind (fun s -> s.Inputs |> List.tryFind (fun p -> p.Name = name))

    /// The name a node is shown by.
    let title (n: Node) : string =
        if n.Title <> "" then n.Title
        else match spec n with Some s -> s.Title | None -> n.Kind

/// Which wires are allowed: the rule for one wire, which the editor asks while a wire is dragged and `Check` asks of every wire of a document.  What depends on the other wires (an input that is
/// taken already) is not here.
module Wire =

    /// Why a wire from `fromPort` of `a` to `toPort` of `b` is not allowed, or `None`.
    let fault (a: Node) (fromPort: string) (b: Node) (toPort: string) : string option =
        if a.Id = b.Id then Some "A step cannot feed itself."
        else
            match Graph.outPort a fromPort, Graph.inPort b toPort with
            | None, _ -> Some(Graph.title a + " has no output called " + fromPort + ".")
            | _, None -> Some(Graph.title b + " has no input called " + toPort + ".")
            | Some o, Some i ->
                if PortType.fits o.Type i.Type then None
                else Some(PortType.describe o.Type + " does not fit " + PortType.describe i.Type + ".")
