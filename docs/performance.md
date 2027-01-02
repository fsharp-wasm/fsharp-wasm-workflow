# Performance of the engine

2027-01-02.  What it costs to run a flow, measured, and where the cost is.  The engine is pure (a fold over the steps in the order of the plan), so what is measured is the cost of the fold and of the steps' JSON.

## How to measure

```bash
dotnet run -c Release --project tests/Workflow.Bench -- <items> <steps> [flat]     # .NET
bash build/compile.sh tests/Workflow.Bench.Wasm dist/bench                          # WebAssembly GC
FSHARP_WASM_DIR=<fsharp-wasm> node --expose-gc tests/bench/run.mjs dist/bench/Exports.wasm <items> <steps> [flat]
```

The flow is a chain of `steps` steps that each set a field of the item (`json`, `set`).  *growing*: every step sets a field of its own, so the item has as many fields as steps; *flat*: they set the same field, the item stays
small and what is measured is the engine.  One run per item.  The machine is a cloud container; the numbers are for comparing, not for a promise.

## Numbers (2027-01-02, .NET 10.0.16, Node 22.24, compiler 0.2.10-preview)

After the fix below.  Time for all items; per step in parentheses.

| flow | .NET | WebAssembly GC (Node) |
|---|---|---|
| 1000 items x 100 steps, growing item | 1127 ms (11.3 us), 2.3 GB allocated over the run | 1223 ms (12.2 us), heap +18 MB, rss 86 MB |
| 1000 items x 100 steps, flat item | 477 ms (4.8 us), 570 MB allocated | 316 ms (3.2 us), heap +6 MB, rss 69 MB |
| 100 items x 1000 steps, flat item | 1430 ms (14.3 us) | 1309 ms (13.1 us), heap +9 MB |
| 20 items x 5000 steps, flat item | 7121 ms (71 us) | 8515 ms (85 us) |

Before the fix the same flows cost: 1000 x 100 growing 2292 ms, 1000 x 100 flat 1588 ms (.NET) / 1148 ms (Wasm), **100 x 1000 flat 107 713 ms (1077 us a step)**, Wasm the same: the cost of a step grew with the square of the number of steps.

## Where the cost was

`Plan.order` (the order the steps run in, computed for every run) took the steps apart round by round: for a chain, as many rounds as steps, and every round looked at every wire of what was left: the cube of the steps.  It is now a count of
the wires that still wait at each step (Kahn): linear in steps and wires.  A flow of a thousand steps is planned in a few milliseconds (a test plans a chain of 3000).

## Where the cost is now

- Up to some hundreds of steps, **the JSON of the item**: a step parses the item and writes it (growing item: 2 KB at 100 steps).  The steps are the library's `FSharp.Wasm.Data` JSON.
- Beyond a thousand steps, what is still quadratic in the engine: `Graph.node` and `Graph.incoming` are lists, `Run.Out` is appended to and searched, for each step.  At 5000 steps that is 71-85 us a step; a flow of that size is not a
  flow a person draws.

## The service (Node, the host of fsharp-wasm-edge, `WorkflowServer.wasm`)

Webhook requests against the service one after another, the cost of a request at the start and at the end (ms, average of ten; the store grows with every run):

| | before 2027-01-02 | after |
|---|---|---|
| 10 steps, 1000 requests | 1.7 -> 17.3 | 1.8 -> 4.6 (keep 200) |
| 10 steps, 1500 requests | | 1.8 -> 2.7 (keep 100) |
| 100 steps, 200 requests | 11 -> 147 | 10.9 -> 166 (keep 200: nothing pruned yet) |
| 100 steps, 400 requests | | 11.6 -> 94.7 (keep 100) |

The cost of a request grew with the history: the service read every run from the store at every request.  Two steps (both 2027-01-02):

1. `Codec.load` reads the latest `Codec.keep` (100) runs and the runs that still wait for an answer (an index key `open`, kept at every save, so that a run that waits for a week can still go on); the numbers of runs go on
   (`State.Base`), older runs stay in the store, unread.
2. The payloads of a finished run are a key of their own (`out/<n>`); its record (`run/<n>`) is small.  A run that waits keeps its payloads in its record (a resume needs them).  `GET /api/runs` lists runs without payloads,
   and the new `GET /api/run?flow=&epoch=` gives one run with everything; the editor asks for it when a run is opened (`Msg.OpenRun`).

| 100 steps, 400 requests | last ten requests |
|---|---|
| all runs read (before step 1) | 147 ms at 200 requests |
| latest 100 runs read, payloads in the record | 94.5 ms |
| payloads apart | **4.9 ms** (first ten 6.5 ms: the same) |
| 10 steps, 1500 requests | 0.8 ms (first ten 1.7 ms) |

A request now costs about what the runs it needs cost to start, not what they kept.  What is left: the list of runs of a flow shows the latest hundred and the waiting ones; a store written before this change has no
`open` index, so a run that waits and is older than the latest hundred is not found (no such store exists outside tests), and records with inline payloads are still read as they are; and the sink (effects done, one entry per
effect) is still read and written whole at every request, which only matters with thousands of effects (its fix needs a lookup by key in `Sink`: a core design).  Not done, deliberately: pruning by age (it deletes data: the
maintainer's wish).
