namespace Workflow

/// The shape of the flow as a graph: the order the steps run in, the loops, and what a trigger reaches.  Small graphs, so lists: the cost is the number of steps times the number of wires.
module Plan =

    let private ids (g: Graph) : int list = g.Nodes |> List.map (fun n -> n.Id)

    /// The wires that run between steps of `among`.
    let private between (g: Graph) (among: int list) : (int * int) list =
        g.Edges |> List.filter (fun e -> List.contains e.From among && List.contains e.To among) |> List.map (fun e -> e.From, e.To)

    /// The steps in an order where each comes after those that feed it (those that do not wait for each other in the order of the document), or `None` when a loop makes that impossible.
    let order (g: Graph) : int list option =
        let rec go (left: int list) (placed: int list) : int list option =
            if left.IsEmpty then Some(List.rev placed)
            else
                let live = between g left
                let ready = left |> List.filter (fun id -> not (live |> List.exists (fun (_, t) -> t = id)))
                if ready.IsEmpty then None
                else go (left |> List.filter (fun id -> not (List.contains id ready))) (List.rev ready @ placed)
        go (ids g) []

    /// The steps that are on a loop, or between loops: what stays when the steps at the ends of chains are taken away, again and again.
    let loops (g: Graph) : int list =
        let rec go (left: int list) : int list =
            let live = between g left
            let keep = left |> List.filter (fun id -> live |> List.exists (fun (f, _) -> f = id) && live |> List.exists (fun (_, t) -> t = id))
            if keep.Length = left.Length then left else go keep
        go (ids g)

    /// What can be reached from the steps `starts`, themselves included.
    let reachable (g: Graph) (starts: int list) : int list =
        let rec go (seen: int list) (frontier: int list) : int list =
            match frontier with
            | [] -> seen
            | id :: rest ->
                let next = g.Edges |> List.filter (fun e -> e.From = id) |> List.map (fun e -> e.To) |> List.filter (fun t -> not (List.contains t seen))
                let fresh = List.distinct next
                go (seen @ fresh) (rest @ fresh)
        go starts starts
