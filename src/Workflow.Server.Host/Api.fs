namespace Workflow.Server

open FSharp.Wasm.Data
open FSharp.Wasm.Persist
open FSharp.Wasm.Server
open Workflow
open Workflow.Connectors

/// What the service answers over HTTP, as a pure function of the state, the store and the request (the tests call it without a host; the module of `Workflow.Server.Module` hands it the host's).
///
///   GET  /healthz
///   GET  /api/flows                      the published flows
///   PUT  /api/flows/:id?name=...         publish the flow file in the body (400 with the reason when it has a fault)
///   GET  /api/runs?flow=:id              the runs of a flow, the latest first
///   POST /api/tick                       the clock moved: the schedules that came due run
///   ANY  /hooks/...                      a webhook: every flow with a Webhook trigger for that path runs; the header x-request-id makes a delivery twice one run
module Api =

    let private runJson (r: Record) : Json =
        JObj [ "epoch", JStr(string r.Epoch); "at", JStr(string r.At); "trigger", JNum(float r.Trigger); "outcome", JStr(History.outcome r); "waitedMs", JNum(float r.WaitedMs)
               "out", JArr(r.Out |> List.map (fun (s, p, v) -> JObj [ "step", JNum(float s); "port", JStr p; "payload", JStr v ])) ]

    let private startedJson (x: Started) : Json =
        JObj [ "flow", JNum(float x.Flow); "trigger", JNum(float x.Trigger); "outcome", JStr(History.outcome { Flow = x.Flow; Epoch = 0L; At = 0L; Trigger = x.Trigger; Start = ""; Events = x.Run.Events; Out = x.Run.Out; WaitedMs = x.Run.WaitedMs; Waiting = x.Run.Waiting; Over = x.Run.Over }) ]

    /// The id of a delivery: the header of the caller, or else the next number of the history.
    let private epochOf (req: Request) (s: State) : int64 =
        match Http.header "x-request-id" req |> Option.bind Numbers.parseInt with
        | Some n -> int64 n
        | None -> int64 (Journal.count s.History)

    /// `worker` is this instance of the service (a lease is one worker's right to run the flows for a while); `nowMs` the host's clock.
    let route (host: Host) (worker: int) (nowMs: int64) (store: Store) (req: Request) : Response =
        let s = Codec.load store nowMs
        let ran (result: Result<State * Started list, string>) : Response =
            match result with
            | Ok(after, started) ->
                Codec.save store (Some s) after
                Http.json 200 (JObj [ "runs", JArr(started |> List.map startedJson) ])
            | Error why -> Http.json 503 (JObj [ "error", JStr why ])
        match req.Method, Http.segments req.Path with
        | "GET", [ "healthz" ] -> Http.text 200 "ok"
        | "GET", [ "api"; "flows" ] -> Http.json 200 (JArr(s.Flows |> List.map (fun f -> JObj [ "id", JNum(float f.Id); "name", JStr f.Name; "steps", JNum(float f.Graph.Nodes.Length) ])))
        | "PUT", [ "api"; "flows"; id ] ->
            match Numbers.parseInt id, FlowFile.ofJson req.Body with
            | Some n, Some items ->
                match Service.publish n (Http.query "name" req |> Option.defaultValue ("flow " + id)) (Graph.ofItems items) s with
                | Ok after -> Codec.save store (Some s) after; Http.json 200 (JObj [ "published", JNum(float n) ])
                | Error why -> Http.badRequest why
            | _ -> Http.badRequest "expected a flow id in the path and a flow file in the body"
        | "GET", [ "api"; "runs" ] ->
            match Http.query "flow" req |> Option.bind Numbers.parseInt with
            | Some f -> Http.json 200 (JArr(History.ofFlow f s.History |> List.map runJson))
            | None -> Http.badRequest "expected ?flow=<id>"
        | "POST", [ "api"; "tick" ] -> ran (Service.tick host worker nowMs s)
        | _, "hooks" :: _ -> ran (Service.handle host worker nowMs (epochOf req s) (Request(req.Path, req.Body)) s)
        | _ -> Http.notFound
