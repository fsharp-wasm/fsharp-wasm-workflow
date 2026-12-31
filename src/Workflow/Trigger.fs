namespace Workflow

open FSharp.Wasm.Persist

/// Something that was recorded in the journal of events: a name (`order.created`) and what it carries.  The process side of the platform raises them; a flow with an *Event* trigger reacts.
type Occurrence = { Name: string; Payload: string }

/// What happened in the world that may start a flow.
type Happening =
    /// a person pressed Run; `start` is what they gave it
    | ByHand of start: string
    /// a minute went by (whole minutes since 1970-01-01 UTC)
    | Tick of minute: int64
    /// a request reached the edge host for this path
    | Request of path: string * body: string
    /// an event of the journal
    | Raised of Occurrence

/// Which triggers of a flow a happening starts, and the runs that follow.  Pure: the host owns the clock, the sockets and the journal, and tells the engine what it saw.
module Trigger =

    let private setting (n: Node) (key: string) : string =
        Graph.spec n |> Option.bind (fun s -> s.Params |> List.tryFind (fun p -> p.Key = key)) |> Option.map (Graph.value n) |> Option.defaultValue ""

    /// `/hooks/orders/` and `/hooks/orders` are one path.
    let private bare (p: string) : string =
        let t = p.Trim()
        if t.Length > 1 && t.EndsWith "/" then t.Substring(0, t.Length - 1) else t

    /// An event name matches itself; `order.*` matches every name that starts with `order.`.
    let private named (pattern: string) (name: string) : bool =
        let p = pattern.Trim()
        if p.EndsWith "*" then name.StartsWith(p.Substring(0, p.Length - 1)) else p = name

    /// What a trigger puts out when this happened, or `None` when it is not the one the happening is for.
    let fires (n: Node) (h: Happening) : string option =
        match n.Kind, h with
        | "manual", ByHand start -> Some start
        | "schedule", Tick minute ->
            match Cron.parse (setting n "cron") with
            | Ok c when Cron.matches c minute -> Some("{\"at\":" + string minute + "}")
            | _ -> None
        | "webhook", Request(path, body) when bare (setting n "path") = bare path -> Some body
        | "event", Raised o when named (setting n "event") o.Name -> Some o.Payload
        | _ -> None

    /// The triggers of the flow that this starts, with what each puts out.
    let startedBy (g: Graph) (h: Happening) : (int * string) list = g.Nodes |> List.choose (fun n -> fires n h |> Option.map (fun s -> n.Id, s))

    /// The schedules that came due between two looks at the clock (`last` excluded, `now` included): for each, the latest minute it was due.  A host that was away for an hour runs a schedule once, not
    /// sixty times; the minute is the run's epoch, so that a tick delivered twice is one run.
    let due (g: Graph) (last: int64) (now: int64) : (int * int64) list =
        g.Nodes |> List.choose (fun n ->
            match n.Kind, Cron.parse (setting n "cron") with
            | "schedule", Ok c ->
                let rec latest (from: int64) (found: int64 option) (guard: int) : int64 option =
                    match Cron.next c from with
                    | Some m when m <= now && guard > 0 -> latest m (Some m) (guard - 1)
                    | _ -> found
                latest last None 2000 |> Option.map (fun m -> n.Id, m)
            | _ -> None)

    /// What the journal holds from `cursor` on, and the cursor to ask from next time: a flow keeps one number, and reads every event once.
    let drain (cursor: int) (j: Journal<Occurrence>) : Occurrence list * int = List.ofArray (Journal.since cursor j), Journal.count j

    /// Runs the flow for every trigger the happening starts, one run each, the sink handed on from run to run.  A tick is its own epoch (the minute); for the others the host gives one (the event's place
    /// in the journal, say), so that the same thing delivered twice does its effects once.
    let react (policy: Retry.Policy) (behave: Engine.Behaviour) (lease: Lease) (flow: int) (epoch: int64) (sink: Sink) (g: Graph) (h: Happening) : Run list * Sink =
        let at = match h with Tick m -> m | _ -> epoch
        startedBy g h
        |> List.fold (fun (runs, s) (id, start) ->
            let r = Engine.executeFrom policy behave lease flow at s g (Some id) start
            runs @ [ r ], r.Sink) ([], sink)
