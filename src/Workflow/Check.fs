namespace Workflow

/// A fault stops the flow from being published; a caution is said and does not.
type Severity =
    | Fault
    | Caution

type At =
    | Whole
    | AtNode of int
    | AtEdge of int

type Problem = { At: At; Severity: Severity; Text: string }

/// What is wrong with a flow.  The same rules at every place a flow comes in: drawn in the editor, loaded from a document, about to be published, so that a flow that passes here is one the
/// engine can run.
module Check =

    let private fault (at: At) (text: string) : Problem = { At = at; Severity = Fault; Text = text }
    let private caution (at: At) (text: string) : Problem = { At = at; Severity = Caution; Text = text }

    /// A whole number of up to nine digits (a count, a rate): what a number setting holds.
    let isCount (s: string) : bool =
        let mutable digits = s.Length > 0 && s.Length <= 9
        for c in s do
            if c < '0' || c > '9' then digits <- false
        digits

    /// How many fields a cron line has: runs of characters that are not blanks.
    let private fields (s: string) : int =
        let mutable n = 0
        let mutable inside = false
        for c in s do
            if c = ' ' || c = '\t' then inside <- false
            elif not inside then
                inside <- true
                n <- n + 1
        n

    let private setting (n: Node) (p: Param) : Problem list =
        let v = Graph.value n p
        let name = Graph.title n
        match p.Kind with
        | Plain when p.Required && v.Trim() = "" -> [ fault (AtNode n.Id) (name + ": " + p.Label + " is empty.") ]
        | Number when not (isCount v) -> [ fault (AtNode n.Id) (name + ": " + p.Label + " must be a whole number.") ]
        | Choice options when not (List.contains v options) -> [ fault (AtNode n.Id) (name + ": " + p.Label + " is not one of " + String.concat ", " options + ".") ]
        | Plain when n.Kind = "schedule" && p.Key = "cron" && fields v <> 5 -> [ fault (AtNode n.Id) (name + ": a cron line has five fields (minute, hour, day, month, weekday).") ]
        | Plain when n.Kind = "schedule" && p.Key = "cron" -> (match Cron.parse v with Error why -> [ fault (AtNode n.Id) (name + ": " + why) ] | Ok _ -> [])
        | Plain when n.Kind = "http" && p.Key = "url" && (let after = (let i = v.IndexOf "://" in if i < 0 then "" else v.Substring(i + 3)) in (after.Split('/').[0]).Contains "@" || v.Contains "token=" || v.Contains "key=") ->
            [ fault (AtNode n.Id) (name + ": a password or a key does not belong in the address; save it as a credential and name it in " + "Credential.") ]
        | Plain when n.Kind = "webhook" && p.Key = "path" && not (v.Trim().StartsWith "/") -> [ fault (AtNode n.Id) (name + ": the path starts with a slash, like /hooks/orders.") ]
        | _ -> []

    let private ofNode (g: Graph) (n: Node) : Problem list =
        match Graph.spec n with
        | None -> [ fault (AtNode n.Id) (Graph.title n + ": there is no kind of step called " + n.Kind + ".") ]
        | Some s ->
            let name = Graph.title n
            let incoming = Graph.incoming g n.Id
            let outgoing = Graph.outgoing g n.Id
            let settings = s.Params |> List.collect (setting n)
            let unfed = s.Inputs |> List.filter (fun p -> p.Required && not (incoming |> List.exists (fun e -> e.ToPort = p.Name)))
            let crowded = s.Inputs |> List.filter (fun p -> not p.Many && (incoming |> List.filter (fun e -> e.ToPort = p.Name) |> List.length) > 1)
            let quorum =
                match n.Kind with
                | "join" ->
                    let q = s.Params |> List.tryFind (fun p -> p.Key = "quorum") |> Option.map (Graph.value n)
                    (match q with
                     | Some v when isCount v && (int v < 1 || int v > incoming.Length) && incoming.Length > 0 ->
                         [ caution (AtNode n.Id) (name + ": it waits for " + v + " branches and " + string incoming.Length + " are connected.") ]
                     | _ -> [])
                | _ -> []
            let refused =
                if s.Effect then
                    s.Outputs |> List.filter (fun p -> p.Route = Quarantined && not (outgoing |> List.exists (fun e -> e.FromPort = p.Name)))
                    |> List.map (fun p -> caution (AtNode n.Id) (name + ": what " + p.Label + " is kept nowhere; connect it to Dead letters, or a refusal stops the flow here."))
                else []
            settings
            @ (unfed |> List.map (fun p -> fault (AtNode n.Id) (name + ": " + p.Label + " has nothing connected.")))
            @ (crowded |> List.map (fun p -> fault (AtNode n.Id) (name + ": only one wire can enter " + p.Label + ".")))
            @ quorum
            @ refused

    let private ofEdge (g: Graph) (e: Edge) : Problem list =
        match Graph.node g e.From, Graph.node g e.To with
        | Some a, Some b ->
            let same = g.Edges |> List.filter (fun o -> o.From = e.From && o.FromPort = e.FromPort && o.To = e.To && o.ToPort = e.ToPort)
            // the first of two identical wires is the one that stays
            if same.Length > 1 && (List.head same).Id <> e.Id then [ fault (AtEdge e.Id) "The same wire is there twice." ]
            else
                match Graph.spec a, Graph.spec b with
                | Some _, Some _ -> (match Wire.fault a e.FromPort b e.ToPort with Some why -> [ fault (AtEdge e.Id) why ] | None -> [])
                | _ -> []
        | _ -> [ fault (AtEdge e.Id) "A wire leads to a step that is not there." ]

    let run (g: Graph) : Problem list =
        let triggers = g.Nodes |> List.filter (fun n -> match Graph.spec n with Some s -> Catalogue.isTrigger s | None -> false)
        let whole =
            if g.Nodes.IsEmpty then [ caution Whole "The flow is empty: drag a trigger from the left." ]
            elif triggers.IsEmpty then [ fault Whole "Nothing starts the flow: add a trigger." ]
            else []
        let onLoops = Plan.loops g |> List.map (fun id -> fault (AtNode id) "This step is part of a loop; a flow runs from its start to its end.")
        let reached = Plan.reachable g (triggers |> List.map (fun n -> n.Id))
        let lost =
            if triggers.IsEmpty then []
            else
                g.Nodes |> List.filter (fun n -> not (List.contains n.Id reached) && not (Plan.loops g |> List.contains n.Id))
                |> List.map (fun n -> caution (AtNode n.Id) (Graph.title n + ": no trigger leads here."))
        whole @ (g.Nodes |> List.collect (ofNode g)) @ (g.Edges |> List.collect (ofEdge g)) @ onLoops @ lost

    /// Whether the flow may be published: no fault.
    let publishable (problems: Problem list) : bool = problems |> List.forall (fun p -> p.Severity <> Fault)

    let ofNodeId (problems: Problem list) (id: int) : Problem list = problems |> List.filter (fun p -> p.At = AtNode id)
    let ofEdgeId (problems: Problem list) (id: int) : Problem list = problems |> List.filter (fun p -> p.At = AtEdge id)
