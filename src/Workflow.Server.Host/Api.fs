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

    /// A run for a list: how it went, without what every step put out (the payloads are large; `runFull` has them).
    let private runJson (r: Record) : Json =
        JObj [ "epoch", JStr(string r.Epoch); "at", JStr(string r.At); "trigger", JNum(float r.Trigger); "outcome", JStr(History.outcome r); "waitedMs", JNum(float r.WaitedMs)
               "waiting", JArr(r.Waiting |> List.map (fun (step, k, _) -> JObj [ "step", JNum(float step); "try", JNum(float k) ])) ]

    let private runFull (r: Record) : Json =
        match runJson r with
        | JObj fields -> JObj(fields @ [ "out", JArr(r.Out |> List.map (fun (s, p, v) -> JObj [ "step", JNum(float s); "port", JStr p; "payload", JStr v ])) ])
        | j -> j

    let private startedJson (x: Started) : Json =
        JObj [ "flow", JNum(float x.Flow); "trigger", JNum(float x.Trigger); "outcome", JStr(History.outcome { Flow = x.Flow; Epoch = 0L; At = 0L; Trigger = x.Trigger; Start = ""; Events = x.Run.Events; Out = x.Run.Out; WaitedMs = x.Run.WaitedMs; Waiting = x.Run.Waiting; Over = x.Run.Over ; Number = -1 }) ]

    /// The id of a delivery: the header of the caller, or else the next number of the history.
    let private epochOf (req: Request) (s: State) : int64 =
        match Http.header "x-request-id" req |> Option.bind Numbers.parseInt with
        | Some n -> int64 n
        | None -> int64 (s.Base + Journal.count s.History)

    // what a handler of the contract knows beside its parameters: the host's ports, who this instance is, the clock, the store, and the state as it was read for this request
    type private Context = { Host: Host; Worker: int; NowMs: int64; Store: Store; State: State; Processes: Workflow.Process.Outline list }

    // the names of the credentials, kept in one key beside the values (`secret/<name>`, which is what the steps read through `Host.Secret`); a store has no list of its keys
    let private namesKey = "credentials"

    let private namesOf (store: Store) : string list =
        match store.Get namesKey with
        | Some t when t <> "" -> t.Split(',') |> List.ofArray
        | _ -> []

    /// A name that cannot be another key, or a path: letters, digits, - _ . and at most 64 of them.
    let private validName (n: string) : bool = n <> "" && n.Length <= 64 && n |> Seq.forall (fun c -> System.Char.IsLetterOrDigit c || c = '-' || c = '_' || c = '.')

    /// Keeps a credential: what is stored under `secret/<name>` (the value, or its sealed text) and the name in the list.
    let private remember (store: Store) (name: string) (stored: string) : unit =
        store.Put("secret/" + name) stored
        store.Put namesKey (String.concat "," (namesOf store @ [ name ] |> List.distinct |> List.sort))

    /// The name a credential is sealed under: the host binds the sealed text to it, so a value cannot be moved under another credential, nor used for another origin than the one it was saved for
    /// (`SecretName.forSending`: the host fills the header of a request to that origin over https and opens it for nothing else).
    let sealedAs (origin: string) (name: string) : string = FSharp.Wasm.Secrets.SecretName.forSending origin ("credential/" + name)

    /// The origin of a credential, kept beside it (it is not a secret: it is what the sealed name is made of).
    let originKey (name: string) : string = "origin/" + name

    /// "https://host" or "https://host:port": an origin and nothing else (no path, no user, no query), https only.
    let validOrigin (o: string) : bool =
        o.StartsWith "https://" && o.Length > 8 && o.Length <= 200 && o |> Seq.forall (fun c -> System.Char.IsLetterOrDigit c || c = '.' || c = '-' || c = ':' || c = '/') && not (o.Substring(8).Contains "/")

    let private handlers : FSharp.Wasm.Api.Handler<Context> list =
        [ FSharp.Wasm.Api.Api.on Contract.flows (fun c () () ->
            Ok(JArr(c.State.Flows |> List.map (fun f -> JObj [ "id", JNum(float f.Id); "name", JStr f.Name; "steps", JNum(float f.Graph.Nodes.Length) ]))))
          FSharp.Wasm.Api.Api.on Contract.publish (fun c (id, name) file ->
            match FlowFile.ofJson (Json.stringify file) with
            | None -> Error(FSharp.Wasm.Api.Fault.create 400 "the body is not a flow file")
            | Some items ->
                match Service.publish id (name |> Option.defaultValue ("flow " + string id)) (Graph.ofItems items) c.State with
                | Ok after -> Codec.save c.Store (Some c.State) after; Ok(JObj [ "published", JNum(float id) ])
                | Error why -> Error(FSharp.Wasm.Api.Fault.create 400 why))
          FSharp.Wasm.Api.Api.on Contract.processes (fun c () () -> Ok(JArr(c.Processes |> List.map Contract.Outline.toJson)))
          FSharp.Wasm.Api.Api.on Contract.credentials (fun c () () -> Ok(JArr(namesOf c.Store |> List.map JStr)))
          FSharp.Wasm.Api.Api.on Contract.saveCredential (fun c name body ->
            match Json.field "value" body with
            | Some(JStr value) when value <> "" && validName name ->
                remember c.Store name value
                // the answer says the name and nothing of the value
                Ok(JObj [ "saved", JStr name ])
            | _ -> Error(FSharp.Wasm.Api.Fault.create 400 "a name of letters, digits, - _ . and a body { \"value\": \"...\" } that is not empty"))
          FSharp.Wasm.Api.Api.on Contract.removeCredential (fun c name () ->
            if List.contains name (namesOf c.Store) then
                c.Store.Delete("secret/" + name)
                c.Store.Delete(originKey name)
                c.Store.Put namesKey (String.concat "," (namesOf c.Store |> List.filter (fun n -> n <> name)))
                Ok(JObj [ "removed", JStr name ])
            else Error(FSharp.Wasm.Api.Fault.notFound))
          FSharp.Wasm.Api.Api.on Contract.runs (fun c flow () -> Ok(JArr(History.ofFlow flow c.State.History |> List.map runJson)))
          FSharp.Wasm.Api.Api.on Contract.run (fun c (flow, epoch) () ->
            match (match System.Int64.TryParse epoch with | true, e -> Some e | _ -> None) |> Option.bind (fun e -> History.find flow e c.State.History) with
            | Some r ->
                // a finished run's payloads are apart in the store (`Codec.outOf`); one that waits has them with it
                Ok(runFull (if r.Out.IsEmpty && r.Number >= 0 then { r with Out = Codec.outOf c.Store r.Number } else r))
            | None -> Error(FSharp.Wasm.Api.Fault.notFound))
          FSharp.Wasm.Api.Api.on Contract.tick (fun c () () ->
            match Service.tick c.Host c.Worker c.NowMs c.State with
            | Ok(after, started) -> Codec.save c.Store (Some c.State) after; Ok(JObj [ "runs", JArr(started |> List.map startedJson) ])
            | Error why -> Error(FSharp.Wasm.Api.Fault.create 503 why)) ]

    /// `worker` is this instance of the service (a lease is one worker's right to run the flows for a while); `nowMs` the host's clock.
    let routeWith (processes: Workflow.Process.Outline list) (host: Host) (worker: int) (nowMs: int64) (store: Store) (req: Request) : Response =
        let s = Codec.load store nowMs
        match req.Method, Http.segments req.Path with
        | "GET", [ "healthz" ] -> Http.text 200 "ok"
        | _, "hooks" :: _ ->
            match Service.handle host worker nowMs (epochOf req s) (Request(req.Path, req.Body)) s with
            | Ok(after, started) ->
                Codec.save store (Some s) after
                Http.json 200 (JObj [ "runs", JArr(started |> List.map startedJson) ])
            | Error why -> Http.json 503 (JObj [ "error", JStr why ])
        | _ ->
            // the contract's endpoints; the query arrives decoded from the host and the contract reads it percent-encoded
            let incoming : FSharp.Wasm.Api.Incoming =
                { Method = req.Method; Path = req.Path; Query = req.Query |> List.map (fun (k, v) -> FSharp.Wasm.Api.Url.encode k, FSharp.Wasm.Api.Url.encode v); Body = req.Body }
            match FSharp.Wasm.Api.Api.serve handlers { Host = host; Worker = worker; NowMs = nowMs; Store = store; State = s; Processes = processes } incoming with
            | Some reply -> Http.respond reply.Status "application/json; charset=utf-8" (Text reply.Body)
            | None -> Http.notFound

    /// The service without processes of its own.
    let route (host: Host) (worker: int) (nowMs: int64) (store: Store) (req: Request) : Response = routeWith [] host worker nowMs store req

    /// How the host sends a request of the service's own and hands the answer back in a later turn (`Host.send` in a module of the edge; a script in the tests).
    type Outgoing =
        /// a web request, its credential opened
        | Web of HttpCall
        /// a service of the host by its name (`email`, `chat`, `db`) and the request as text
        | Named of service: string * request: string

    type Sender = Outgoing -> (HttpAnswer -> unit) -> unit

    // the steps of the runs of this request that wait, with the run they belong to: (flow, epoch, step, try, what they asked)
    let private waitsOf (keys: (int * int64) list) (s: State) : (int * int64 * int * int * string) list =
        keys |> List.collect (fun (f, e) ->
            match History.find f e s.History with
            | Some r -> r.Waiting |> List.map (fun (step, k, call) -> f, e, step, k, call)
            | None -> [])

    /// After a turn: what waits and was not asked yet is sent, and when nothing waits the request is answered.  An answer takes the run up in a turn of its own, from the state as the store has it then
    /// (other requests ran in between), and comes back here.  What is kept between turns is values, so a turn that runs again (its write lost) does the same.
    let rec private proceed (host: Host) (worker: int) (nowMs: unit -> int64) (store: Store) (send: Sender) (reply: Response -> unit) (keys: (int * int64) list) (asked: (int * int64 * int * int) list) (state: State) : unit =
        // a timer is the service's own to keep (a later tick goes on with it): the request is answered when nothing that the host has to send or wait for is left
        let waiting = waitsOf keys state |> List.filter (fun (_, _, _, _, call) -> Connectors.serviceOf call <> "timer")
        let fresh = waiting |> List.filter (fun (f, e, step, k, _) -> not (List.contains (f, e, step, k) asked))
        let asked' = asked @ (fresh |> List.map (fun (f, e, step, k, _) -> f, e, step, k))
        if waiting.IsEmpty then
            let runs = keys |> List.choose (fun (f, e) -> History.find f e state.History)
            reply (Http.json 200 (JObj [ "runs", JArr(runs |> List.map (fun r -> JObj [ "flow", JNum(float r.Flow); "trigger", JNum(float r.Trigger); "outcome", JStr(History.outcome r) ])) ]))
        else
            for (f, e, step, _, call) in fresh do
                let answered (answer: HttpAnswer) : unit =
                    let before = Codec.load store (nowMs ())
                    match Service.resume host worker (nowMs ()) f e [ step, Connectors.outcomeOf answer ] before with
                    | Ok(after, _) ->
                        Codec.save store (Some before) after
                        proceed host worker nowMs store send reply keys asked' after
                    | Error _ -> ()
                match Connectors.request host call, Connectors.serviceCall call with
                | Some c, _ -> send (Web c) answered
                | None, Some(name, request) -> send (Named(name, request)) answered
                | None, None -> ()

    /// `route` for a host that cannot wait: a webhook or a tick starts the runs, a step that has to ask the world is sent by `send` and the run goes on when the answer comes, and the request is answered when
    /// nothing waits any more.  `host.Http` must answer `Pending`.
    let serveWith (processes: Workflow.Process.Outline list) (host: Host) (worker: int) (nowMs: unit -> int64) (store: Store) (send: Sender) (req: Request) (reply: Response -> unit) : unit =
        let s = Codec.load store (nowMs ())
        let started (result: Result<State * Started list, string>) : unit =
            match result with
            | Ok(after, runs) ->
                Codec.save store (Some s) after
                proceed host worker nowMs store send reply (runs |> List.map (fun x -> x.Flow, x.Epoch)) [] after
            | Error why -> reply (Http.json 503 (JObj [ "error", JStr why ]))
        match req.Method, Http.segments req.Path with
        | "POST", [ "api"; "tick" ] -> started (Service.tick host worker (nowMs ()) s)
        | _, "hooks" :: _ -> started (Service.handle host worker (nowMs ()) (epochOf req s) (Request(req.Path, req.Body)) s)
        | _ -> reply (routeWith processes host worker (nowMs ()) store req)

    /// `serveWith` for a service without processes of its own.
    let serve (host: Host) (worker: int) (nowMs: unit -> int64) (store: Store) (send: Sender) (req: Request) (reply: Response -> unit) : unit = serveWith [] host worker nowMs store send req reply

    /// `serveWith` for a host that seals: a credential is sealed by the host (`cipher.Seal`, answered in a later turn) before it is stored, so the store never holds the value; without a key on the host
    /// it is refused (503), never kept plain.  What opens a credential is the sender of the host (`Secrets.withSecret` just before the request leaves).
    let serveSealed (cipher: FSharp.Wasm.Secrets.Cipher) (processes: Workflow.Process.Outline list) (host: Host) (worker: int) (nowMs: unit -> int64) (store: Store) (send: Sender) (req: Request) (reply: Response -> unit) : unit =
        match req.Method, Http.segments req.Path with
        | "PUT", [ "api"; "credentials"; name ] ->
            let body = Json.tryParse req.Body
            match body |> Option.bind (Json.field "value"), body |> Option.bind (Json.field "origin") with
            | Some(JStr value), Some(JStr origin) when value <> "" && validName name && validOrigin origin ->
                cipher.Seal (sealedAs origin name) value (function
                    | Ok sealedText -> store.Put (originKey name) origin; remember store name sealedText; reply (Http.json 200 (JObj [ "saved", JStr name ]))
                    | Error _ -> reply (Http.json 503 (JObj [ "error", JStr "this host has no key to seal a credential with" ])))
            | _ -> reply (Http.json 400 (JObj [ "error", JStr "a name of letters, digits, - _ . and a body { \"value\": \"...\", \"origin\": \"https://host\" } that is not empty" ]))
        | _ -> serveWith processes host worker nowMs store send req reply
