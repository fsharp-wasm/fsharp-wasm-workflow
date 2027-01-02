namespace Workflow

open FSharp.Wasm.Persist

/// What one run left behind: which trigger started it and with what, when (the host's clock), what every step put out, what the engine recorded, and how long the tries waited.
type Record =
    { Flow: int
      Epoch: int64
      At: int64
      Trigger: int
      Start: string
      Events: Event list
      Out: (int * string * string) list
      WaitedMs: int
      /// the steps that waited for an answer when the run was put down (none once it is over)
      Waiting: (int * int * string) list
      Over: bool
      /// the number of the run in the store of a service (-1 for a run that is not stored yet): what a host that keeps the payloads apart asks for them by
      Number: int }

/// The history of runs: a journal of `Record`s, on one chain per flow, so that "the runs of this flow" does not scan the runs of the others.  A value: a view that someone holds stays as it was.
module History =

    type Log = Journal<Record>

    let empty : Log = Journal.empty

    let private slot (flow: int) : int = flow &&& 0x3FFFFFFF

    /// Keeps a run.
    let add (flow: int) (epoch: int64) (at: int64) (trigger: int) (start: string) (run: Run) (log: Log) : Log =
        Journal.append [ slot flow ] { Flow = flow; Epoch = epoch; At = at; Trigger = trigger; Start = start; Events = run.Events; Out = run.Out; WaitedMs = run.WaitedMs; Waiting = run.Waiting; Over = run.Over; Number = -1 } log

    /// Keeps a run that was read back as it is (a host that reads the store).
    let addRecord (r: Record) (log: Log) : Log = Journal.append [ slot r.Flow ] r log

    /// The runs of a flow, the latest first.
    let ofFlow (flow: int) (log: Log) : Record list = Journal.chain (slot flow) log

    /// The run of a flow at this epoch (the latest, should a run have been kept twice).
    let find (flow: int) (epoch: int64) (log: Log) : Record option = ofFlow flow log |> List.tryFind (fun r -> r.Epoch = epoch)

    /// How a run went, in one word for a list: it ran, something was kept in the dead letters, or it stopped.
    let outcome (r: Record) : string =
        if r.Over then "stopped"
        elif not r.Waiting.IsEmpty then "waiting"
        elif r.Events |> List.exists (fun e -> match e with Kept _ -> true | _ -> false) then "kept something"
        else "ran"

    /// What a step put out in that run, by port.
    let outputOf (step: int) (r: Record) : (string * string) list = r.Out |> List.filter (fun (id, _, _) -> id = step) |> List.map (fun (_, p, v) -> p, v)

    /// The pins that make a run start again at `step`: what every step that `step` does not reach gave before.  The steps from `step` on run again, on what came to them.
    let pinsBefore (g: Graph) (step: int) (r: Record) : (int * string * string) list =
        let after = Plan.reachable g [ step ]
        r.Out |> List.filter (fun (id, _, _) -> not (List.contains id after))

    /// Runs a kept run again from a step: the same trigger and start, the steps before it pinned.  Effects of the steps after it are done once per key, as in any run: a step that did its effect with
    /// the same item gives the first answer back, and one whose item changed does it.
    let rerunFrom (policy: Retry.Policy) (behave: Engine.Behaviour) (lease: Lease) (epoch: int64) (sink: Sink) (g: Graph) (step: int) (r: Record) : Run =
        Engine.executeWith policy behave lease r.Flow epoch sink g (pinsBefore g step r) [] (Some r.Trigger) r.Start
