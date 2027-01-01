# Process: business logic as data

`FSharp.Wasm.Workflow.Process` (`src/Workflow.Process`). Dated 2026-12-31; the numbers below were measured that day (113 of 113 checks, .NET and as WebAssembly GC). Issue: fsharp-wasm-workflow#12.

Three applications wrote a state machine for the same thing (the order status of the shop, the budget cycle of the forecast, the boards of Teach). A process is that, once: **states, events and transitions as data**, so that a
page, the editor and the check read the same value.

## What it is

| | |
| --- | --- |
| `Process<'s,'e,'r,'x>` | `States`, `Events`, `Start`, `Final`, `Frozen` (the host refuses changes of the data there), `Transitions`, `Timers`, `Reasons` (the sentence a refusal says when the process has a better one), `Undo`, and the names (`StateName`, `EventName`, `RoleName`, `EffectName`) that the words and the journal use |
| `Transition` | `From`, `On`, `To`, `Who`, `Effects` (data the host carries out), `Says` (the button) |
| `Who` | `Anyone`, `Roles [..]` (the roles of the application's `FSharp.Wasm.Accounts.Policy`: any `'r`), `Condition(words, actor -> bool)` ("someone other than the author") |
| `Process.step p state event actor` | `Ok (state, effects)` or a `Refusal { Kind; Words }`: `Ended`, `NoWay`, `NotYou`; the words say who may |
| `Process.buttons` / `next` | what a person may do next: every way out with its verdict (a disabled button carries its words) / only those allowed |
| `Audit.outline` (plain values: states with start, final, frozen; edges with who in words; problems in words), `Audit.problems`, `Audit.check`, `Audit.say`, `Audit.edges` | unreachable state, unhandled event, dead end, trap (no final reachable), a final state with a way out, ambiguous transitions, a timer nobody takes; `edges` is what the editor draws |

`step` is pure; the first transition of a state and event that the actor may take wins, so the order of the data is a priority.  The system (`Actor.system`, a timer) passes the role checks.

## The event system: one journal

`Case` runs a process on **one `Persist.Journal<Fact>`** (the same type of journal the workflow sink, the SCADA historian and the shop outbox use; one journal value holds the facts of every process).  A `Fact` is words and numbers only:
`Process, Case, Key, Kind (Opened | Stepped | Undone), Event, From, To, By, At, Note, Effects`.  `At` is given by the caller: the library reads no clock.

- `Case.openCase`, `Case.apply p case key event actor at journal` (`applyWith` adds a note): a refused step appends nothing; **the same `key` twice is one fact** (`Outcome.Repeat`).
- `Case.state` is a **replay** of the facts of the case; `Case.history` is who and when, without what was taken back.
- `Case.undo`: takes back the last step that counts, by its author or by whom `Undo` names.  It is a fact of its own (nothing is deleted); the effects of the step are the host's to compensate.
- `Case.due` / `Case.tick`: a timer (`After` ms in a state) raises its event as the system, once per entry into the state.
- `Reaction.occurrence`: a fact as `(name, payload)` = `("budget.approve", {case, from, to, by, at, key, note})`, the shape of the engine's `Occurrence` (a flow listens to `budget.approve` or `budget.*`).
- `Reaction`: others react to the journal.  `Trigger { Process; Event; To }` (each `None` = any) selects the `Stepped` facts; `poll trigger cursor journal` gives the new ones and the new cursor.  A flow of the engine that starts when a
  budget is approved is a `Trigger`; the shape is words only, so the flow engine and a process need not know each other's types.  The reader acts once per `Key`.

Cases are named by text (an order number); their facts sit under the key `Case.key process case` (FNV-1a), and every read filters on the names, so a collision of two keys does not mix cases.

A process step is recorded as a fact on the journal; a flow's Event trigger sees it as the occurrence ("<process>.<event>", {case, from, to, by, at, key}), and the fact's key is the idempotence key of the run it starts.
(The payload also carries `note`, the free text of the fact.  The host maps `Reaction.occurrence` to the engine's `Occurrence`; `Workflow` does not reference this library.)

## What it is not

No server, no clock, no storage: the host carries out effects, gives the time, and keeps the journal.  Data of a case (an amount, an address) is not in the process: an event is a name, and a condition sees the actor, not the data;
the host refuses on data before it asks the process, or encodes the case of the data as a state.  Effects are not rolled back by `undo`.

## Where a state lives: on a node of the data graph (2027-01-01, for fsharp-wasm#83; read against docs/navigation.md, nothing new built)

**The status of a thing is not stored on its node.  It is the replay of the facts of the case whose name is the node's id.**  There is one graph (the data graph, the ids are the spine); a process adds no second one:

- **The case is the node.**  `Case.apply process "<node id>" …` puts the facts on the one journal under `Case.key`.  The node keeps no `status` field that a step writes: that would be a copy, and a copy goes stale (a step that wrote the field and a journal that disagrees).  What a list or a filter needs ("all orders that are paid") is a **calc over the journal** (`Graph.Engine`, a column of `Live`), derived, never a source.
- **Two histories, two jobs, one id.**  The node's edits (`Graph.Timeline`: who changed which field) and the node's status (`Case.history`: who took which step when, with the words of what they did) are different tapes of the same node; neither holds the other's data.
- **Gap: the key is a hash of text.**  A node id is an `int`, the journal key is FNV of "process/case", and every read filters on the names.  It works, and a collision costs only a longer chain.  Better, and small: `Case.keyOfNode id` using the id itself as the journal key (no hash, and "what happened to this node" follows one chain, as `Persist.Journal` intends).  Not built; an issue when the navigation work wants it.
- **The place selects the case.**  A place is a path of ids (`[ workspace; plan; order ]`); the last id that has a process is the case on screen.  Entering a drawer changes the place, and with it which case the status strip shows; a process never keeps a "current" of its own.

**What a screen shows of a state** is three calls that exist today, and a record the host makes of them (a shared `StatusView` type is not written; it is worth one if two hosts build the same record):

| shows | from | words |
| --- | --- | --- |
| where it is | `Case.state` (by the name `p.StateName`) | "in review" |
| what may be done next | `Process.buttons p state actor`: `Says`, and `Verdict` | "Approve" enabled; "Send back" disabled: "'return' in 'approved' may be done by an approver; ann may not." |
| how it got here | `Case.history`: `By`, `At`, `Event`, `Note` | "bob approved it, 20 Jan" |
| whether it may be changed | `Process.frozen p state` | "locked: return it to draft to change it" |

A disabled button carries its reason, so a person sees what is possible and why the rest is not; an expert gets the same buttons as keys.  What a view must not do: keep its own list of states or its own "allowed" rules.  It asks the process.

## The consumers (2027-01-01)

| consumer | what was found | state |
| --- | --- | --- |
| budget cycle of the forecast (accounting `Cycle.fs`, b4eb339) | draft / in review / approved; `Return` from two stages with different roles; "locked" is not a state but `Stage <> Draft` (`Frozen`); journal entry `{Move; At; Scenario}` (`Note`) | characterised (all 9 stage and move combinations, both ways); the Logistic session migrates |
| order status of the shop (`Commerce.Domain.Orders`) | 6 statuses, 5 commands with data, the stock moves of `Checkout.apply` are the effects; the wording of refusals is tested, hence `Reasons` | characterised against the function as it was (every status and command, same result and same words); the move waits for the package on nuget.org, because the shop pins by `FwVersion` |
| boards of Teach | **not a state machine**: a card moves to any column (`CardMoved` sets the choice field), the only rule is write access to the sheet (`writable`), and the one effect is that an admission moved to "Enrolled" makes a learner and a guardian record | nothing to merge; a process would add rules that are not there.  Decision for the Teach owner: keep the boards as they are, or declare the allowed moves (and who may) as a `Process` per sheet |

A fourth machine found with the stack map (2027-01-01): the ISA-18.2 alarm state machine of `FSharp.Wasm.Telemetry` (fsharp-wasm-scada) is a state machine of the same kind; not inventoried yet (its owner decides whether it moves onto a `Process`).

## State

Done: library, the checks, `build/pack.sh` and `release.yml` (a run without a version is a dry run; the package was packed locally at 0.0.0-dry.1, 2026-12-31, and carries the sources under `fable/`) (`tests/Workflow.Tests/ProcessTests.fs`) under .NET and as WebAssembly GC.  Open: the editor draws and runs a process (`Audit.edges` is the interface; `src/Workflow.Editor` belongs to the flow session),
the consumers: the budget cycle (accounting), `Commerce.Domain.Orders`, the boards of Teach.
