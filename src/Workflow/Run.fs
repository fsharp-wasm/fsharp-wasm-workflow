namespace Workflow

/// What a step did, as the host (the connectors, the code of a transform, a person's decision) says it: it produced a payload, it chose a way out, it failed for a reason that may pass, or it refused.
type Outcome =
    | Output of string
    | Route of port: string * payload: string
    | Again of reason: string
    | Refused of reason: string
    /// the step has asked the world for something (a request) and cannot go on until the answer comes: the run is put down here, and `Engine.resume` takes it up with the answer
    | Await of call: string

/// What the engine records of a run, in order.
type Event =
    /// the step did its work, and the payload left it by this port ("" for a step with no output)
    | Ran of step: int * port: string
    /// a try failed for a reason that may pass: the next is after the delay
    | Tried of step: int * attempt: int * delayMs: int * reason: string
    /// the step refused the item, and it went out by the way for what is refused, to be kept
    | Kept of step: int * port: string * reason: string
    /// the step refused the item and has no way for it: the flow stops here
    | Stopped of step: int * reason: string
    /// an effect that had been done under this key: it is not done again, and the first answer goes on
    | Repeated of step: int
    /// the lease of the worker is older than one the sink has seen: it stops and nothing was written
    | Fenced of step: int * highest: int64
    /// the step is waiting for the answer to this request: what it needs is asked from the host, and the run goes on with `Engine.resume`
    | Awaiting of step: int * call: string
    /// the step was not run: its output was pinned (kept from an earlier run, or written by a person to test what comes after it)
    | Pinned of step: int
    /// nothing came to the step: a branch that was not taken, or a join that its branches did not reach
    | Idle of step: int * reason: string

type Run =
    { Events: Event list
      /// what each step put out, by step and port
      Out: (int * string * string) list
      Sink: Sink
      /// the time the waiting between tries added up to, in milliseconds
      WaitedMs: int
      /// the steps that wait for an answer, with the number of the try they are on and what they asked: a run with any is not over, and is not done
      Waiting: (int * int * string) list
      /// the run has ended before its end: a fence, or a refusal with no way out
      Over: bool }

/// The engine of one run of a flow: the steps in the order of the plan, each fed by what arrived at its inputs, with the rules the notes ask of every enterprise flow: a step is tried again a limited
/// number of times; an item that is refused goes to the dead letters rather than being dropped; a step that acts outside does so once per key, and not at all for a worker whose lease was taken over.
/// What the steps do is the host's: `behave` is called with the step, the number of the try and what arrived.  A pure function: the same flow, the same behaviour and the same sink give the same run.
module Engine =

    /// A fingerprint of an item's text (FNV-1a), which is its idempotency key: the same item is the same key in every replay.
    let fingerprint (s: string) : int64 =
        let mutable h = -3750763034362895579L
        for c in s do
            h <- (h ^^^ int64 c) * 1099511628211L
        h

    type Behaviour = Node -> int -> (string * string) list -> Outcome

    let private emit (id: int) (port: string) (payload: string) (run: Run) : Run =
        { run with Events = Ran(id, port) :: run.Events; Out = run.Out @ [ id, port, payload ] }

    let private arrived (g: Graph) (run: Run) (id: int) : (string * string) list =
        Graph.incoming g id
        |> List.choose (fun e -> run.Out |> List.tryFind (fun (a, p, _) -> a = e.From && p = e.FromPort) |> Option.map (fun (_, _, v) -> e.ToPort, v))

    /// Tries a step until it gives an outcome or its tries are used up (which is a refusal).
    let rec private attempt (policy: Retry.Policy) (behave: Behaviour) (answers: (int * int * Outcome) list) (n: Node) (inputs: (string * string) list) (k: int) (run: Run) : Run * Outcome =
        // the answer that came for this step stands for its first try; a try after that asks again
        match (match answers |> List.tryFind (fun (id, k0, _) -> id = n.Id && k0 = k) with Some(_, _, o) -> o | _ -> behave n k inputs) with
        | Again why when k < policy.Attempts ->
            let d = Retry.delay policy k
            attempt policy behave answers n inputs (k + 1) { run with Events = Tried(n.Id, k, d, why) :: run.Events; WaitedMs = run.WaitedMs + d }
        | Again why -> run, Refused(why + " (given up after " + string k + " tries)")
        | Await call as waits -> { run with Events = Awaiting(n.Id, call) :: run.Events; Waiting = run.Waiting @ [ n.Id, k, call ] }, waits
        | other -> run, other

    /// The way out for an item the step refused: the one for what is refused, or else the one for what failed.
    let private way (s: Spec) (routes: Routing list) : Port option = routes |> List.tryPick (fun r -> s.Outputs |> List.tryFind (fun p -> p.Route = r))

    let private step (policy: Retry.Policy) (behave: Behaviour) (lease: Lease) (flow: int) (epoch: int64) (g: Graph) (pins: (int * string * string) list) (answers: (int * int * Outcome) list) (fired: int option) (start: string) (run: Run) (n: Node) : Run =
        match Graph.spec n with
        | None -> { run with Events = Stopped(n.Id, "no such kind of step") :: run.Events; Over = true }
        | Some s ->
            let inputs = arrived g run n.Id
            let trigger = Catalogue.isTrigger s
            let quorum = if n.Kind = "join" then (match s.Params |> List.tryFind (fun p -> p.Key = "quorum") with Some p -> (let v = Graph.value n p in if Check.isCount v then int v else 1) | None -> 1) else 1
            if pins |> List.exists (fun (id, _, _) -> id = n.Id) then
                pins |> List.filter (fun (id, _, _) -> id = n.Id) |> List.fold (fun r (_, port, payload) -> emit n.Id port payload r) { run with Events = Pinned n.Id :: run.Events }
            elif trigger && (match fired with Some id -> id <> n.Id | None -> false) then
                { run with Events = Idle(n.Id, "another trigger started this run") :: run.Events }
            elif not trigger && inputs.Length < quorum then
                { run with Events = Idle(n.Id, (if inputs.IsEmpty then "nothing arrived" else string inputs.Length + " of " + string quorum + " branches arrived")) :: run.Events }
            else
                let onward = way s [ Onward ]
                let finish (port: string) (payload: string) (run: Run) : Run =
                    if not s.Effect then emit n.Id port payload run
                    else
                        let key = { Flow = flow; Step = n.Id; Epoch = epoch; Item = fingerprint (String.concat "|" (inputs |> List.map snd)) }
                        match Sink.write lease key payload run.Sink with
                        | Done, sink -> emit n.Id port payload { run with Sink = sink }
                        | Already first, sink -> emit n.Id port first { run with Sink = sink; Events = Repeated n.Id :: run.Events }
                        | Stale highest, _ -> { run with Events = Fenced(n.Id, highest) :: run.Events; Over = true }
                let after, outcome =
                    if trigger then run, Output start
                    elif n.Kind = "join" then run, Output(String.concat "+" (inputs |> List.map snd))
                    else attempt policy behave answers n inputs (answers |> List.tryPick (fun (id, k0, _) -> if id = n.Id then Some k0 else None) |> Option.defaultValue 1) run
                match outcome with
                | Output v -> finish (match onward with Some p -> p.Name | None -> "") v after
                | Route(port, v) -> finish port v after
                | Await _ -> after
                | Again why -> { after with Events = Stopped(n.Id, why) :: after.Events; Over = true }
                | Refused why ->
                    match way s [ Quarantined; Failed ] with
                    | Some p -> emit n.Id p.Name why { after with Events = Kept(n.Id, p.Name, why) :: after.Events }
                    | None -> { after with Events = Stopped(n.Id, why) :: after.Events; Over = true }

    /// Runs the flow once, with some steps pinned: a step with a pin is not run, what is pinned leaves it as if it had run (`Pinned`), and its effect is not done again.  Started by one trigger (`None`: every trigger puts out `start`, which is how a dry run goes): `start` is what that trigger puts out, and the other triggers stay idle, so a flow
    /// with a schedule and a webhook runs for the one that fired.  A flow with a loop does not run (the check says so before it is published): it is a run that has not begun.
    let executeWith (policy: Retry.Policy) (behave: Behaviour) (lease: Lease) (flow: int) (epoch: int64) (sink: Sink) (g: Graph) (pins: (int * string * string) list) (answers: (int * int * Outcome) list) (fired: int option) (start: string) : Run =
        let first = { Events = []; Out = []; Sink = sink; WaitedMs = 0; Waiting = []; Over = false }
        let order = Plan.order g |> Option.defaultValue []
        let last =
            order |> List.fold (fun run id ->
                if run.Over then run
                else
                    match Graph.node g id with
                    | Some n -> step policy behave lease flow epoch g pins answers fired start run n
                    | None -> run) first
        { last with Events = List.rev last.Events }

    /// Runs the flow once, started by one trigger.
    let executeFrom (policy: Retry.Policy) (behave: Behaviour) (lease: Lease) (flow: int) (epoch: int64) (sink: Sink) (g: Graph) (fired: int option) (start: string) : Run =
        executeWith policy behave lease flow epoch sink g [] [] fired start

    /// Takes up a run that was put down at the steps that wait: what had been done stays as it was (pinned, and nothing done twice), `answers` says what came for the steps that waited, and the run goes on from
    /// there, to the end or to the next wait.  The events are those of this turn; the steps that were done before are `Pinned` in them.
    let resume (policy: Retry.Policy) (behave: Behaviour) (lease: Lease) (flow: int) (epoch: int64) (g: Graph) (fired: int option) (start: string) (before: Run) (answers: (int * Outcome) list) : Run =
        // an answer is for the try its step was on: after a passing fault the next try is the one after; a step that waits still waits, on the same try, and does not ask again
        let tried = before.Waiting |> List.map (fun (id, k, call) -> id, k, (match answers |> List.tryFind (fun (a, _) -> a = id) with Some(_, o) -> o | None -> Await call))
        executeWith policy behave lease flow epoch before.Sink g before.Out tried fired start

    /// Runs the flow once with every trigger putting out `start`.
    let execute (policy: Retry.Policy) (behave: Behaviour) (lease: Lease) (flow: int) (epoch: int64) (sink: Sink) (g: Graph) (start: string) : Run =
        executeFrom policy behave lease flow epoch sink g None start
