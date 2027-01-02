/// A flow of `steps` steps that each set a field of the item run over `items` items.  With `grow` every step sets a field of its own (the item grows as it goes, so the cost of a step is a parse and a write of a larger and
/// larger JSON); without it they all set the same field (the item stays small, and what is measured is the engine).  One function, measured under .NET
/// (`dotnet run --project tests/Workflow.Bench`) and as WebAssembly GC in Node (`node tests/bench/run.mjs`).
module Workflow.Bench.Bench

open Workflow
open Workflow.Connectors

let private chain (grow: bool) (steps: int) : Graph =
    let nodes =
        { Id = 1; Kind = "manual"; Title = ""; X = 0.0f; Y = 0.0f; Params = [] }
        :: [ for i in 2 .. steps -> { Id = i; Kind = "json"; Title = ""; X = 0.0f; Y = 0.0f; Params = [ "op", "set"; "path", (if grow then "f" + string i else "f"); "value", "1" ] } ]
    let edges = [ for i in 1 .. steps - 1 -> { Id = 1000 + i; From = i; FromPort = "out"; To = i + 1; ToPort = "in" } ]
    { Nodes = nodes; Edges = edges }

/// Runs the flow once for every item; the sum of the lengths of the last step's output (so that nothing is thrown away).
let runWith (grow: bool) (items: int) (steps: int) : int =
    let g = chain grow steps
    let lease : Lease = { Worker = 1; Fence = 1L; Until = 1000L }
    let behave = Connectors.behave Host.none
    let mutable total = 0
    for i in 1 .. items do
        let r = Engine.execute Retry.standard behave lease 1 (int64 i) Sink.empty g ("{\"n\":" + string i + "}")
        total <- total + (match List.tryLast r.Out with Some(_, _, v) -> v.Length | None -> 0)
    total

/// The growing item.
let run (items: int) (steps: int) : int = runWith true items steps
