/// The same measure as a module of WebAssembly GC: `bench(items, steps)`, timed by tests/bench/run.mjs.
module Workflow.Bench.Exports

[<CompiledName("bench")>]
let bench (items: int) (steps: int) : int = Workflow.Bench.Bench.run items steps

/// With an item that stays small: what the engine costs.
[<CompiledName("benchFlat")>]
let benchFlat (items: int) (steps: int) : int = Workflow.Bench.Bench.runWith false items steps
