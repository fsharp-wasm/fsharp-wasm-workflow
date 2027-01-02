namespace Workflow.Server

open Workflow
open Workflow.Connectors

/// A flow that was checked and published: a flow with a fault never gets here.
type Published = { Id: int; Name: string; Graph: Graph }

/// Everything a running service is: its flows, the history of their runs, what their effects have landed (the sink, so an effect is done once per key across requests), the lease of this worker and the
/// minute up to which the clock has been looked at.  A value: the host keeps it where it keeps things (memory, local storage, a durable object) and hands it back.
type State =
    { Flows: Published list
      History: History.Log
      Sink: Sink
      Leases: Leases
      Ticked: int64
      /// How many runs the store holds that this state did not load (a host that keeps only the latest and the waiting ones reads fewer than there are): the number of the next run is Base + the length of the history.
      Base: int }

/// A run that a call started.
type Started = { Flow: int; Trigger: int; Epoch: int64; Run: Run }

module Service =

    let empty (nowMs: int64) : State = { Flows = []; History = History.empty; Sink = Sink.empty; Leases = Lease.none; Ticked = nowMs / 60000L; Base = 0 }

    /// Publishes a flow (or a new version of the flow with this id).  A flow with a fault is refused, with the first fault in words.
    let publish (id: int) (name: string) (g: Graph) (s: State) : Result<State, string> =
        let problems = Check.run g
        if Check.publishable problems then Ok { s with Flows = (s.Flows |> List.filter (fun f -> f.Id <> id)) @ [ { Id = id; Name = name; Graph = g } ] }
        else Error(problems |> List.filter (fun p -> p.Severity = Fault) |> List.map (fun p -> p.Text) |> List.tryHead |> Option.defaultValue "The flow has a fault.")

    let private keepFor (worker: int) (nowMs: int64) (s: State) : Result<Lease * State, string> =
        match Lease.take worker nowMs 60000L s.Leases with
        | Ok(lease, leases) -> Ok(lease, { s with Leases = leases })
        | Error holder -> Error("worker " + string holder + " holds the flows")

    /// The timers that a run has just put down begin now: the calls get the time (the behaviour of a step has no clock).
    let private stamped (nowMs: int64) (r: Run) : Run = { r with Waiting = r.Waiting |> List.map (fun (step, k, call) -> step, k, Connectors.stamp nowMs call) }

    let private runOne (host: Host) (lease: Lease) (nowMs: int64) (epoch: int64) (f: Published) (trigger: int, start: string) (s: State) : State * Started =
        let r = Engine.executeFrom Retry.standard (Connectors.behave host) lease f.Id epoch s.Sink f.Graph (Some trigger) start |> stamped nowMs
        { s with Sink = r.Sink; History = History.add f.Id epoch nowMs trigger start r s.History }, { Flow = f.Id; Trigger = trigger; Epoch = epoch; Run = r }

    /// Something happened (a request came, a person pressed Run, an event was recorded): every published flow whose trigger it is runs.  `epoch` says which thing it is (the fact's key, a request's id), so that
    /// the same thing delivered twice does its effects once.
    let handle (host: Host) (worker: int) (nowMs: int64) (epoch: int64) (h: Happening) (s: State) : Result<State * Started list, string> =
        keepFor worker nowMs s
        |> Result.map (fun (lease, s1) ->
            s1.Flows |> List.fold (fun (st, started) f ->
                Trigger.startedBy f.Graph h |> List.fold (fun (st2, acc) t -> let st3, one = runOne host lease nowMs epoch f t st2 in st3, acc @ [ one ]) (st, started)) (s1, []))

    /// A run that was put down waiting for answers takes them up: `answers` says what came for which steps.  `Error` when nothing waits there any more (an answer delivered twice, a run that was
    /// answered already), which is no fault: nothing is done twice.
    let resume (host: Host) (worker: int) (nowMs: int64) (flow: int) (epoch: int64) (answers: (int * Outcome) list) (s: State) : Result<State * Started, string> =
        match s.Flows |> List.tryFind (fun f -> f.Id = flow), History.find flow epoch s.History with
        | Some f, Some r when r.Waiting |> List.exists (fun (step, _, _) -> answers |> List.exists (fun (a, _) -> a = step)) ->
            keepFor worker nowMs s
            |> Result.map (fun (lease, s1) ->
                let before : Run = { Events = []; Out = r.Out; Sink = s1.Sink; WaitedMs = 0; Waiting = r.Waiting; Over = false }
                let run = Engine.resume Retry.standard (Connectors.behave host) lease flow epoch f.Graph (Some r.Trigger) r.Start before answers |> stamped nowMs
                { s1 with Sink = run.Sink; History = History.add flow epoch nowMs r.Trigger r.Start run s1.History }, { Flow = flow; Trigger = r.Trigger; Epoch = epoch; Run = run })
        | _ -> Error "nothing waits there"

    /// The timers that have run out: (flow, epoch, step, the item that was held).  Only the latest record of a run counts: the earlier ones are what it was before.
    let private timersDue (nowMs: int64) (s: State) : (int * int64 * int * string) list =
        s.Flows |> List.collect (fun f ->
            History.ofFlow f.Id s.History
            |> List.distinctBy (fun r -> r.Epoch)
            |> List.collect (fun r ->
                r.Waiting |> List.choose (fun (step, _, call) ->
                    match Connectors.timerOf call with
                    | Some(due, item) when due <= nowMs -> Some(f.Id, r.Epoch, step, item)
                    | _ -> None)))

    /// The clock moved: every schedule that came due since the last look runs once (as its latest minute, which is the epoch of its effects), and every run that waits on a timer that has run out goes on
    /// with the item it held.
    let tick (host: Host) (worker: int) (nowMs: int64) (s: State) : Result<State * Started list, string> =
        let minute = nowMs / 60000L
        keepFor worker nowMs s
        |> Result.map (fun (lease, s1) ->
            let st, started =
                s1.Flows |> List.fold (fun (st, started) f ->
                    Trigger.due f.Graph s1.Ticked minute
                    |> List.fold (fun (st2, acc) (id, m) -> let st3, one = runOne host lease nowMs m f (id, "{\"at\":" + string m + "}") st2 in st3, acc @ [ one ]) (st, started)) (s1, [])
            let st', resumed =
                timersDue nowMs st |> List.fold (fun (st2, acc) (f, e, step, item) ->
                    match resume host worker nowMs f e [ step, Output item ] st2 with
                    | Ok(st3, one) -> st3, acc @ [ one ]
                    | Error _ -> st2, acc) (st, [])
            { st' with Ticked = max s1.Ticked minute }, started @ resumed)
