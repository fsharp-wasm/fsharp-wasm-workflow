# Changelog

Cut into a section per version at each release (AGENTS.md section 7).

## [Unreleased]

### Added
- `FSharp.Wasm.Workflow.Process` (`src/Workflow.Process`, docs/process.md): a process of states, events and transitions as data; `Process.step` with refusals in words; the buttons a person may press next (`buttons`, `next`); `Frozen` states; `Reasons` for refusal texts.
- `Case` on one `Persist.Journal<Fact>`: replay, undo as a fact of its own, who and when, a note, idempotence per key, timers (`due`, `tick`).
- `Reaction` (triggers and polling over the journal; `occurrence` gives a fact as an event name and JSON payload for the flow engine) and `Audit` (unreachable state, unhandled event, dead end, trap, ambiguity, lost timer; `edges`, `problems`, `outline` for the editor).
- `build/pack.sh`, `Directory.Build.props` and `release.yml` (a run without a version is a dry run).
- Characterisation of three state machines: the forecast's budget cycle, the shop's order status, and a finding on the boards of Teach (not a state machine).
