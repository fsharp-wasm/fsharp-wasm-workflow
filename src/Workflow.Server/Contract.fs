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

    /// The runs of a flow, the latest first: `[{ epoch, at, trigger, outcome, waitedMs, waiting }]` (no payloads: `run` has them).
    let runs : Endpoint<int, unit, FSharp.Wasm.Data.Json> = Endpoint.get "listRuns" (Route.one "/api/runs?flow={flow}" Param.int) Codec.json

    /// One run of a flow with everything it kept: `{ epoch, at, trigger, outcome, waitedMs, waiting, out }`; the list has no `out`, so that it stays light however large the payloads are.  404 when there is none.
    let run : Endpoint<int * string, unit, FSharp.Wasm.Data.Json> = Endpoint.get "getRun" (Route.two "/api/run?flow={flow}&epoch={epoch}" Param.int Param.text) Codec.json

    /// The clock moved by hand: the schedules that came due run, the timers that ran out go on.
    let tick : Endpoint<unit, unit, FSharp.Wasm.Data.Json> = Endpoint.post "tick" (Route.at "/api/tick") Codec.unit Codec.json

    /// The processes that the application behind the service has, as outlines (`Audit.outline` of the process library: names and words only, a process holds functions and has no text form): the editor
    /// draws them.  The service itself holds none; an application that has some hands them to `Api.routeWith`.
    let processes : Endpoint<unit, unit, FSharp.Wasm.Data.Json> = Endpoint.get "listProcesses" (Route.at "/api/processes") Codec.json

    /// The NAMES of the credentials that the service has, never their values: `["crm","mail"]`.
    let credentials : Endpoint<unit, unit, FSharp.Wasm.Data.Json> = Endpoint.get "listCredentials" (Route.at "/api/credentials") Codec.json

    /// A credential saved under a name: the body is `{ "value": "...", "origin": "https://api.example.com" }` (the origin the credential may be sent to: the host fills the header for requests to it and to no other) and nothing in any answer of the service gives it back.  Saving under a name that exists replaces it.
    let saveCredential : Endpoint<string, FSharp.Wasm.Data.Json, FSharp.Wasm.Data.Json> = Endpoint.put "saveCredential" (Route.one "/api/credentials/{name}" Param.text) Codec.json Codec.json

    /// A credential removed.
    let removeCredential : Endpoint<string, unit, FSharp.Wasm.Data.Json> = Endpoint.delete "removeCredential" (Route.one "/api/credentials/{name}" Param.text) Codec.json

    /// An outline as JSON and back: what the service writes and the page reads.
    module Outline =
        open FSharp.Wasm.Data

        let toJson (o: Workflow.Process.Outline) : Json =
            JObj [ "name", JStr o.Name
                   "states", JArr(o.States |> List.map (fun (n, start, final, frozen) -> JObj [ "name", JStr n; "start", JBool start; "final", JBool final; "frozen", JBool frozen ]))
                   "edges", JArr(o.Edges |> List.map (fun (f, t, ev, who, says) -> JObj [ "from", JStr f; "to", JStr t; "event", JStr ev; "who", JStr who; "says", JStr says ]))
                   "problems", JArr(o.Problems |> List.map JStr) ]

        let private flag (name: string) (j: Json) : bool = match Json.field name j with Some(JBool b) -> b | _ -> false

        let ofJson (j: Json) : Workflow.Process.Outline option =
            match Json.field "name" j with
            | Some(JStr name) ->
                Some { Name = name
                       States = Json.listOf "states" j |> List.map (fun s -> Json.stringOr "name" "" s, flag "start" s, flag "final" s, flag "frozen" s)
                       Edges = Json.listOf "edges" j |> List.map (fun e -> Json.stringOr "from" "" e, Json.stringOr "to" "" e, Json.stringOr "event" "" e, Json.stringOr "who" "" e, Json.stringOr "says" "" e)
                       Problems = Json.listOf "problems" j |> List.choose (fun p -> match p with JStr t -> Some t | _ -> None) }
            | _ -> None
