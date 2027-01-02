# Changelog

All notable changes to this project are documented here.  Cut into a section per version at each release (AGENTS.md section 7).

## [Unreleased]

### Added
- 2027-01-01: n8n-class automation on the flow engine (umbrella: fsharp-wasm-workflow#13; what n8n has that we have not and what we do better: docs/automation.md).
  - Triggers that run: `Cron`, `Trigger.startedBy` / `due` / `drain` / `react`, the kind `event` (the journal), `Engine.executeFrom` (one trigger starts a run).
  - `Workflow.Connectors`: fields (get, set, merge by a path), a formula step on `FSharp.Wasm.Formula` with text and date helpers, `if`, `switch`, `list` (map, filter, count), `wait` (a timer the service keeps; `Service.tick` sends the item on), the ports for a mail, a message and a query (`Host.Call`, services by name), HTTP through `Host`, credentials by name (`Host.Secret`).
  - An error branch: `expression`, `json` and `list` have a way for what failed (`dead`), like the request step.
  - `History` (a run kept in a journal), `Engine.executeWith` (pinned steps), `History.rerunFrom`; a run can wait (`Await`, `Engine.resume`, `HttpAnswer.Pending`).
  - `Workflow.Server` (the service as a value), `Workflow.Server.Host` (its state in the host's key-value store, `Api.route`, `Api.serve`), `Workflow.Server.Module` (`WorkflowServer.wasm` for a host of fsharp-wasm-edge, `bash build/server.sh`).
  - The editor: the run view shows what each step put out, the dry run runs the server's steps on made-up services, "Test this step", a run of the server on the canvas (`Msg.ShowRun`, and the runs of a flow asked of a service in the Run tab through the shared contract `Contract`), a tab for a process (`Msg.ShowProcess`, drawn with `Diagrams.Layered`; the processes a service has are listed by `Contract.processes` and asked for in the Service section; credentials are listed by name, saved and removed there, and a value is never read back); on a phone the controls are drawn 48 px (`Theme.roomy`).
- `FSharp.Wasm.Workflow.Process` (`src/Workflow.Process`, docs/process.md): a process of states, events and transitions as data; `Process.step` with refusals in words; the buttons a person may press next (`buttons`, `next`); `Frozen` states; `Reasons` for refusal texts.
- `Case` on one `Persist.Journal<Fact>`: replay, undo as a fact of its own, who and when, a note, idempotence per key, timers (`due`, `tick`).
- `Reaction` (triggers and polling over the journal; `occurrence` gives a fact as an event name and JSON payload for the flow engine) and `Audit` (unreachable state, unhandled event, dead end, trap, ambiguity, lost timer; `edges`, `problems`, `outline` for the editor).
- `build/pack.sh`, `Directory.Build.props` and `release.yml` (a run without a version is a dry run).
- Characterisation of three state machines: the forecast's budget cycle, the shop's order status, and a finding on the boards of Teach (not a state machine).
- 2027-01-01: the guard of the service (`Guard`, on `FSharp.Wasm.Auth`): every route but `/healthz` needs a token of the service's own with the role of the route (`flows.read`, `flows.write`, `flows.run`, `hooks.call`) or `admin`; 401 for a token that is missing, expired or signed with another key, 403 for a role that does not fit; no key, no service.
- 2027-01-02: docs/flows.md: how to build a flow, with three example flows that the suite runs (order to CRM to mail, a report after a wait, invoices by status with an error branch) and a test that the document shows their files as written.
- 2027-01-02: the Cloudflare tick path is tested on workerd (edge tests/host/workflow-cloudflare.mjs).
- 2027-01-02: `tests/Workflow.Bench` and docs/performance.md: a flow of many steps over many items, measured under .NET and WebAssembly GC.
### Changed
- 2027-01-02: a credential is saved with the address it is for and the HOST sends with it (`Host.sendWith`, `SecretName.forSending`): the module never opens a value, a request to another origin does not leave with it. Needs core, backend and edge develop (release 0.2.13): the pinned CI leg is red until then.
- 2027-01-02: the payloads of a finished run are a key of their own (`out/<n>`), `GET /api/runs` lists runs without them and `GET /api/run?flow=&epoch=` gives one run whole (`Contract.run`); the editor asks for it when a run is opened (`Msg.OpenRun`). 100 steps, 400 requests: 94.5 ms -> 4.9 ms a request.
- 2027-01-02: credentials are sealed by the host (core#57, FSharp.Wasm.Secrets at 0.2.12): `Api.serveSealed` seals on save (503 without a key, never plain), the module's `send` opens a credential for the one request that uses it (`HttpCall.Credential`); the service's own token key is not sealed yet (the gate needs the host's verify).
- 2027-01-02: a request of the service reads the latest 100 runs and the waiting ones, not the whole history (`Codec.keep`, the `open` index, `State.Base`): 1000 requests on a 10-step flow cost 2.7 ms at the end instead of 17.
- 2027-01-02: `Plan.order` is linear in steps and wires (it took the cube of the steps: 100 items x 1000 steps went from 107 s to 1.4 s).
- 2027-01-01: the flow file format moved from the editor to the library (`FlowFile`); `Persist` of the editor is an alias. The step `http` takes an optional `trigger` input.
### Known gaps
- Every route but the health check of the service asks for a token (roles, `Guard`); a credential is the key `secret/<name>` of the host's store until fsharp-wasm-core#57. `loop` over the steps and sub-flows are not built, and no host has adapters for mail, message and query yet.
