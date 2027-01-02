namespace Workflow

/// The shape of the flow as a graph: the order the steps run in, the loops, and what a trigger reaches.  Small graphs, so lists: the cost is the number of steps times the number of wires.
module Plan =

    let private ids (g: Graph) : int list = g.Nodes |> List.map (fun n -> n.Id)

    /// The wires that run between steps of `among`.
    let private between (g: Graph) (among: int list) : (int * int) list =
        g.Edges |> List.filter (fun e -> List.contains e.From among && List.contains e.To among) |> List.map (fun e -> e.From, e.To)

    /// The steps in an order where each comes after those that feed it (those that do not wait for each other in the order of the document), or `None` when a loop makes that impossible.  By the count of the
    /// wires that still wait at each step (Kahn): a step is placed when its count is 0 and lowers the count of those it feeds; a round is the steps that became ready together, in the order of the document.  Linear
    /// in steps and wires (up to the sorting of a round): a flow of a thousand steps is planned in milliseconds, where taking the steps apart round by round cost the cube of their number.
    let order (g: Graph) : int list option =
        let all = ids g
        let place = all |> List.mapi (fun i id -> id, i) |> Map.ofList
        let pairs = g.Edges |> List.filter (fun e -> Map.containsKey e.From place && Map.containsKey e.To place) |> List.map (fun e -> e.From, e.To)
        let waiting0 = pairs |> List.fold (fun m (_, t) -> Map.add t (1 + (match Map.tryFind t m with Some k -> k | None -> 0)) m) Map.empty
        let feeds = pairs |> List.fold (fun m (f, t) -> Map.add f (t :: (match Map.tryFind f m with Some ts -> ts | None -> [])) m) Map.empty
        let rec go (round: int list) (waiting: Map<int, int>) (placed: int list) (count: int) : int list option =
            if round.IsEmpty then (if count = all.Length then Some(List.rev placed) else None)
            else
                // placing the round lowers the count of what it feeds; what reaches 0 is the next round
                let after, freed =
                    round |> List.fold (fun (m, freed) id ->
                        (match Map.tryFind id feeds with Some ts -> ts | None -> [])
                        |> List.fold (fun (m2, freed2) t ->
                            let k = Map.find t m2 - 1
                            Map.add t k m2, (if k = 0 then t :: freed2 else freed2)) (m, freed)) (waiting, [])
                let next = freed |> List.distinct |> List.sortBy (fun id -> Map.find id place)
                go next after (List.rev round @ placed) (count + round.Length)
        go (all |> List.filter (fun id -> not (Map.containsKey id waiting0))) waiting0 [] 0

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
