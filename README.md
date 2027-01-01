# fsharp-wasm-workflow

A workflow engine and its editor, in F# compiled to WebAssembly GC by [fsharp-wasm](https://github.com/fsharp-wasm/fsharp-wasm).

A **flow** is a set of steps joined by wires. Every step has typed ports; a wire is only allowed between ports whose payloads fit (a document does not fit a tensor), a flow with a fault is not
published, and what the editor draws is what the library checks.

| | |
|---|---|
| `src/Workflow` | what a flow *is*: the catalogue of steps (20 kinds in six groups) with their ports and settings, the graph, the check (faults and cautions), the plan (the order the steps run in, loops, what a trigger reaches), the edits as operations of `FSharp.Wasm.Edit`, and the engine |
| `src/Workflow.Connectors` | what the steps do: JSON fields (get, set, merge by a path), a formula step on `FSharp.Wasm.Formula`, if, and the HTTP request (success on, a passing fault tried again, a refusal kept); what talks to the world is a port (`Host`) that the browser, the edge host or a test fills |
| `src/Workflow.Editor` | the editor as a pure model (`Msg → Model`), the geometry of the canvas, the scene it draws with `FSharp.Gui` and `FSharp.Graphics`, the file format, and a *dry run* |
| `src/Workflow.Browser` | the editor as a browser module (`WorkflowApp.wasm`): one `<canvas>`, the flow kept in local storage |
| `tests` | the suites (`Wasmecto`: written once, run under .NET and as WebAssembly GC) and the page test in Chromium |

## The engine

What the notes ask of every enterprise flow is in the engine, and tested:

- a step is **tried again a limited number of times**, with a delay that doubles up to a cap;
- an item a step refuses goes to the **dead letters**, it is not dropped;
- a step that acts outside does so **once per key**, and **not at all for a worker whose lease was taken over** (the fence only grows);
- the run is a pure function: the same flow, the same behaviour and the same sink give the same run.

What a step *does* is the host's: the engine calls `behave step attempt inputs`. Nothing in this repository talks to a real service.

## The editor

Select, move (snapping to the other steps and the grid), marquee, pan, zoom about the pointer, wire an output to an input (the inputs that take the wire shine while it is dragged, and one that does not says
why), add a step from the palette (next to the selected one, wired to it), arrange in layers (`Diagrams.Layered`), undo and redo, delete, nudge with the arrows, the Problems tab, a dry run, save as a file,
copy as JSON. On a window under 960 px the palette and the inspector come over the canvas one at a time, and the touch theme is used. Every step is a control with a name for the keyboard and for assistive technology.

It builds on what exists lower down and does not write it again: the viewport, snapping, selection and the move gesture are `FSharp.Graphics.Interact`, the layout is `FSharp.Graphics.Diagrams.Layered`,
the toolbar, tabs, text fields and scroll views are `FSharp.Gui`.

### What it is not (yet)

- **A dry run is a simulator.** The steps are not connected to anything; what a service "answers" is what the scenario (calm, flaky, refusing) says. It shows the retries, the dead letters and the order, not
  what a real ERP would do.
- No server: the flow lives in the browser's local storage, one flow at a time. No sharing, no history of published versions, no several people at once.
- The settings of a step are text, a choice or a number; there is no editor for the program of a *Transform* step, and no sub-flows.
- The wire contract between the planes (`StreamHeader`, `ProvenanceHeader`) belongs to a stream library that does not exist yet.

## Build and test

```bash
bash build/test.sh dotnet        # the suites under .NET (no submodules: the libraries are NuGet packages, one version in Directory.Build.targets)
```

The compiler is the .NET tool of `.config/dotnet-tools.json` (restored by the scripts); `wasm-tools` must be on the PATH, and the runner of the WebAssembly suites is `tests/Wasm/run.mjs` of a checkout of fsharp-wasm (`FSHARP_WASM_DIR`).

```bash
bash build/test.sh wasm          # the same suites compiled to WebAssembly GC, run in Node
bash build/build.sh              # dist/WorkflowApp.wasm
bash build/serve.sh              # http://127.0.0.1:8080/web/
npm install && node tests/e2e/workflow.mjs
```

## What was measured

2026-12-18: 75 checks pass under .NET and, compiled to WebAssembly GC (656 930 bytes), in Node; the page (`dist/WorkflowApp.wasm`, 592 746 bytes) passes 46 checks in Chromium, driven by pointer and key events on the one canvas,
on a wide window and on a phone (390 px). Each family of the editor's checks was shown to fail when the code it guards is broken (moves not committed, the new step not wired, the flow kept on a selection, the wheel
zooming about the wrong point, a wire allowed onto an input that refuses). Not measured: other browsers than Chromium, the speed of a large flow (the update of the example takes under 50 ms), screen readers.

Apache-2.0, see `LICENSE` and `NOTICE`.
