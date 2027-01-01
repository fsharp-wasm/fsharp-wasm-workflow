namespace Workflow.Process

open FSharp.Wasm.Persist

/// What a reader of the journal reacts to: facts of a process, of an event, that arrived in a state.  `None` is "any".  A flow that starts when a budget is approved is
/// `{ Process = Some "budget"; Event = Some "approve"; To = None }`; the shape is words only, so a flow of the engine and a process need not know each other's types.
type Trigger = { Process: string option; Event: string option; To: string option }

[<RequireQualifiedAccess>]
module Reaction =

    let private is (want: string option) (got: string) : bool = match want with Some w -> w = got | None -> true

    /// Whether a fact is one the trigger wants.  A fact that was taken back (`Undone`) or only opens a case never fires one: reacting is to what happened and stays.
    let fires (t: Trigger) (f: Fact) : bool = f.Kind = Stepped && is t.Process f.Process && is t.Event f.Event && is t.To f.To

    let matching (t: Trigger) (facts: Fact[]) : Fact[] = facts |> Array.filter (fires t)

    /// What is new for a reader that has seen the first `cursor` slots, and where its cursor is now.  The reader keeps the cursor (and acts once per `Key`, which is what makes a restart safe).
    let poll (t: Trigger) (cursor: int) (j: Journal<Fact>) : Fact[] * int = (matching t (Journal.since cursor j), Journal.count j)

    let private q (s: string) : string = "\"" + s.Replace("\\", "\\\\").Replace("\"", "\\\"") + "\""

    /// A fact as an event of the flow engine's journal (`Workflow.Occurrence`): the name is `process.event` ("budget.approve", so a flow listens to `budget.approve` or `budget.*`),
    /// the payload is a JSON object `{case, from, to, by, at, key, note}`.  Returned as the pair (name, payload) so that this library need not know the engine; the host or the engine's bridge makes the `Occurrence`.
    let occurrence (f: Fact) : string * string =
        (f.Process + "." + f.Event,
         "{\"case\":" + q f.Case + ",\"from\":" + q f.From + ",\"to\":" + q f.To + ",\"by\":" + q f.By + ",\"at\":" + string f.At + ",\"key\":" + q f.Key + ",\"note\":" + q f.Note + "}")
