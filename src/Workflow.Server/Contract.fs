namespace Workflow.Server

open FSharp.Wasm.Api

/// What the service says over HTTP, as values that the server and every client compile (core `FSharp.Wasm.Api`): the editor's page asks for the runs with `Client.call runs`, the server answers the same endpoint with
/// `Api.on runs`.  The bodies are JSON as they are (`Codec.json`): a run is a value that the editor reads by its own names, so a field that is added does not break an older page.  The webhooks (`/hooks/...`) are
/// not here: any path below `/hooks` is one, and a caller of one is a machine that the contract does not describe.
module Contract =

    /// The published flows: `[{ id, name, steps }]`.
    let flows : Endpoint<unit, unit, FSharp.Wasm.Data.Json> = Endpoint.get "listFlows" (Route.at "/api/flows") Codec.json

    /// A flow published, or a new version of it: the flow file is the body, the name is a parameter.  400 with the reason when the flow has a fault.
    let publish : Endpoint<int * string option, FSharp.Wasm.Data.Json, FSharp.Wasm.Data.Json> =
        Endpoint.put "publishFlow" (Route.two "/api/flows/{id}?name={name}" Param.int (Param.optional Param.text)) Codec.json Codec.json

    /// The runs of a flow, the latest first: `[{ epoch, at, trigger, outcome, waitedMs, waiting, out }]`.
    let runs : Endpoint<int, unit, FSharp.Wasm.Data.Json> = Endpoint.get "listRuns" (Route.one "/api/runs?flow={flow}" Param.int) Codec.json

    /// The clock moved by hand: the schedules that came due run, the timers that ran out go on.
    let tick : Endpoint<unit, unit, FSharp.Wasm.Data.Json> = Endpoint.post "tick" (Route.at "/api/tick") Codec.unit Codec.json
