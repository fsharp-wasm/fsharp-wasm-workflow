namespace Workflow

open FSharp.Wasm.Edit

/// The edits of a flow, as operations of `FSharp.Wasm.Edit` on its items.  Every edit is one operation (or several that are done and undone together), read from the document as it is, so that a view
/// asks "may I?" by asking for the operation, and undo is the inverse of what was done.
module Doc =

    /// A flow is a flat list: no item has children.
    let shape : Shape<Item> = { Kids = (fun _ -> []); WithKids = (fun item _ -> item) }

    let private indexOf (items: Item list) (id: int) : int option = items |> List.tryFindIndex (fun i -> Graph.idOf i = id)

    /// The operations that take the items with these ids out, from the end of the list to its start, so that no path moves under one that is still to come.
    let private takeOut (ids: int list) (items: Item list) : Op<Item> list =
        items |> List.mapi (fun ix i -> ix, i) |> List.filter (fun (_, i) -> List.contains (Graph.idOf i) ids) |> List.rev |> List.map (fun (ix, i) -> Remove([ ix ], i))

    let private one (ops: Op<Item> list) : Op<Item> option =
        match ops with
        | [] -> None
        | [ op ] -> Some op
        | many -> Some(Many many)

    /// A new step of this kind at a place on the canvas, and its id.  `None` for a kind that is not in the catalogue.
    let addNode (kind: string) (x: float32) (y: float32) (items: Item list) : (Op<Item> * int) option =
        match Catalogue.find kind with
        | Some _ ->
            let id = Graph.nextId items
            Some(Insert([ items.Length ], N { Id = id; Kind = kind; Title = ""; X = x; Y = y; Params = [] }), id)
        | None -> None

    /// Takes steps and wires out, and the wires of the steps that go.
    let remove (ids: int list) (items: Item list) : Op<Item> option =
        let doomed =
            items |> List.filter (fun i ->
                match i with
                | N n -> List.contains n.Id ids
                | E e -> List.contains e.Id ids || List.contains e.From ids || List.contains e.To ids)
        one (takeOut (doomed |> List.map Graph.idOf) items)

    /// A wire from an output of one step to an input of another.  An input that takes one wire and has one is given the new one (the old one goes); a wire that would close a loop, or that the
    /// ports do not allow, is refused with the reason.
    let connect (a: int) (fromPort: string) (b: int) (toPort: string) (items: Item list) : Result<Op<Item>, string> =
        let g = Graph.ofItems items
        match Graph.node g a, Graph.node g b with
        | Some na, Some nb ->
            match Wire.fault na fromPort nb toPort with
            | Some why -> Error why
            | None ->
                if g.Edges |> List.exists (fun e -> e.From = a && e.FromPort = fromPort && e.To = b && e.ToPort = toPort) then Error "Those two are connected already."
                else
                    let many = match Graph.inPort nb toPort with Some p -> p.Many | None -> false
                    let taken = if many then [] else g.Edges |> List.filter (fun e -> e.To = b && e.ToPort = toPort)
                    let wire = { Id = Graph.nextId items; From = a; FromPort = fromPort; To = b; ToPort = toPort }
                    let after = { g with Edges = (g.Edges |> List.filter (fun e -> not (taken |> List.exists (fun t -> t.Id = e.Id)))) @ [ wire ] }
                    if (Plan.loops after).Length > (Plan.loops g).Length then Error "That wire would make a loop."
                    else
                        let out = takeOut (taken |> List.map (fun e -> e.Id)) items
                        Ok(Many(out @ [ Insert([ items.Length - out.Length ], E wire) ]))
        | _ -> Error "There is no such step."

    let private changeNode (id: int) (f: Node -> Node) (items: Item list) : Op<Item> option =
        match indexOf items id with
        | Some ix -> Ops.change shape [ ix ] (fun i -> match i with N n -> N(f n) | other -> other) items
        | None -> None

    let move (id: int) (x: float32) (y: float32) (items: Item list) : Op<Item> option = changeNode id (fun n -> { n with X = x; Y = y }) items
    let retitle (id: int) (title: string) (items: Item list) : Op<Item> option = changeNode id (fun n -> { n with Title = title }) items

    let setParam (id: int) (key: string) (value: string) (items: Item list) : Op<Item> option =
        changeNode id (fun n -> { n with Params = (key, value) :: (n.Params |> List.filter (fun (k, _) -> k <> key)) }) items

    /// Where several steps go at once (a selection dragged): one operation, so one step of undo.  Replacements of different items do not move one another's paths, so each is read from the original.
    let moveAll (to_: (int * float32 * float32) list) (items: Item list) : Op<Item> option =
        one (to_ |> List.choose (fun (id, x, y) -> move id x y items))
