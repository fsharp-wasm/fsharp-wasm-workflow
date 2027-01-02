# Automation: what n8n has that we have not, and what we do better

2026-12-31. Status of fsharp-wasm-workflow against n8n, the reference for "connect services and run flows". Measured by reading both; nothing here is a benchmark.

## What we have (2026-12-31)

A flow engine and its editor: 20 kinds of step in six groups with typed ports; the check (faults and cautions, in words); the plan; undo; layers; a dry run as a simulator; retries with a growing delay,
dead letters, an effect once per key, fenced leases, a run that is a pure function. Triggers that run (slice 1): manual, schedule (cron, in whole minutes since the epoch), webhook (path), and an event of the
journal (`FSharp.Wasm.Persist.Journal`; the process side raises, a flow reacts).

## What n8n has that we have not (yet)

| n8n | here |
|---|---|
| 400+ integrations | `Workflow.Connectors` (2027-01-01): HTTP through a host port, JSON fields, formula step, if. Still to come: switch/loop/wait, error branch, sub-flow, text/date helpers, ports for email, chat, database |
| credentials store | a step names a credential; the host opens it (vault of `FSharp.Wasm.Accounts` in a browser, secrets of the edge on a server) for the one call. The flow file holds the name only; a password in an address is a fault. Not yet: a screen to save credentials |
| execution history, re-run, pinned data | `History` (2027-01-01): a record per run in a journal, one chain per flow; a run started again at a step keeps what came before it (pinned) and does not repeat its effect; a pin stands in for a step. Not yet: a host that stores the journal, the view in the editor |
| a server that runs active flows | `Workflow.Server` (2027-01-01): the service as a value (published flows, history, sink, lease, clock) and three functions, `publish`, `handle` (a request, a hand, an event) and `tick` (the clock); the host brings the socket, the clock and the storage. `Workflow.Server.Host` keeps the state in the host's key-value store as text (`Codec`) and answers `PUT /api/flows/:id`, `GET /api/runs`, `POST /api/tick` and `/hooks/...` (`Api.route`, tested under .NET). `Workflow.Server.Module` is the compiled module for a host of fsharp-wasm-edge (`bash build/server.sh`: exports `handle`, `tick`, `reset`); on Node it passes the host test (2027-01-01). Not yet: a platform cron that calls `tick` (the host has no such call; `POST /api/tick` is the same), and a sealed store for secrets (until core#57 a credential is the key `secret/<name>` of the host's store, sent as a bearer token), and every route but the health check asks for a token of the service's own (`FSharp.Wasm.Auth`, HS256 over the key `secret/jwt-key` of the host's store; roles `flows.read`, `flows.write`, `flows.run`, `hooks.call`, `admin`; a service without a key refuses every guarded route). The deployment gates of #13 stand (nothing is deployed with a real credential before core#57). A step that asks the world waits: the host sends the request (`Host.send`), the run goes on in `resume` with the answer, the webhook is answered when nothing waits any more (Node, 2027-01-01) |
| code node (JS/Python) | none, and by design (below) |
| search palette, per-step settings panel, test a step, execution view | palette by group with a search box, inspector with faults in words (the editor had these); the run view now shows what each step put out (2027-01-01). The dry run now runs the real steps (`Connectors.behave`: fields, formulas, branches, requests on made-up services) on a sample item, so it is a test of a flow and not a picture of one. A step can be tested alone ("Test this step" in the inspector): it runs again on what the last run gave it, with what follows, and what came before is not run again. A run of the server (one run of `GET /api/runs`) can be shown on the canvas like a dry run (`Msg.ShowRun`: what ran, what still waits, what each step put out). The page asks a service for the runs of a flow (Run tab, "Service": the address, the number of the flow, "Load runs", and a button for each run that came): the call is the endpoint of the shared contract (`Contract.runs`, core `FSharp.Wasm.Api`) made with the browser's fetch, and the token is the page's own (local storage key `fsharp-wasm-workflow/token`, put into the header, never in the editor's model). The token is typed into its own field in the same section (`TextField.viewSecret`: dots until Show; the caret and the text are a `TextBuf` of the model, it goes to the page with `Env.Token` as it is typed and is in no message or address of the editor). The page also asks the service for its processes (`Contract.processes`, a list of outlines: names and words, since a process holds functions and has no text form) and a button for each opens its tab. The service holds none of its own: an application that has processes hands their outlines to `Api.routeWith`. Credentials have a screen of their own in the same section (names only: `Contract.credentials` lists names, `saveCredential` takes `{ "value": ... }` once and nothing gives it back, `removeCredential`; the value field is a secret field that is emptied the moment the value is handed over). Since 2027-01-02 the host seals them (core#57): the store holds sealed text only, the service opens one for the single request that uses it, and a host without a key refuses to save. Not yet: an application that has processes |

## What we do better, and why

- **The graph is checked before it runs.** n8n finds a wrong wire, an empty field or a type mismatch when the run fails at three in the morning. Ports are typed, a wire that does not fit is refused while it is
  drawn, a cron line says "minute: 61 is outside 0-59", and a flow with a fault is not published.
- **Failure is part of the model, not a node you remember to add.** Retries with a cap, a dead-letter way out, once-per-key effects and fenced leases are in the engine: a replayed webhook does not post an invoice twice.
  In n8n that is an "Error Trigger" workflow and care.
- **No arbitrary code.** The "code step" is an expression in the language of `FSharp.Wasm.Formula`: it reads its input and writes its output, nothing else, so a flow file cannot read a disk or a secret, and runs the same
  in a browser tab. (n8n runs JS in a sandbox that has had escapes.)
- **One engine everywhere.** The same library runs under .NET and as WebAssembly GC: the editor's dry run, the browser, a server, the edge host. n8n is a Node server; offline in a browser is not a thing there.
- **Time is a value.** The engine never reads a clock: the host says what happened (`Happening`: a minute passed, a request came, an event was recorded), so a schedule is testable to the minute and a tick delivered
  twice is one run (the minute is the epoch of the effect).
- **A person who is no developer can use it** (AGENTS 15): words for faults, a step is a block with a name and one purpose, nothing to install.

The editor has a tab for a process (`Msg.ShowProcess` with the outline of `Audit.outline`, plain values: states with start/end/frozen, steps with who may take them and what the button says, what is wrong in words), and drawn on the canvas in place of the flow while the tab is open: the states as boxes in layers (`Diagrams.Layered`: left to right on a wide window, top down on a phone), the steps as arrows with the event written on them, the start with a heavy frame, the ends with a double one, what is frozen dimmed.

## Where the process side and the flows meet

A process step is recorded as a fact on the journal; a flow's Event trigger sees it as the occurrence ("<process>.<event>", {case, from, to, by, at, key}), and the fact's key is the idempotence key of the run it starts.
(In code: the host maps `Process.Reaction.occurrence` to `Occurrence`, and passes `Fact.Key` as the `epoch` of `Trigger.react`; `Workflow` does not depend on `Workflow.Process`.)
