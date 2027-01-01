namespace Workflow.Server

open FSharp.Wasm.Data
open FSharp.Wasm.Persist
open FSharp.Wasm.Server
open Workflow

/// The state of a service in the host's key-value store, as text: `flows` (the ids), `flow/<id>` (name and the flow file of the library), `meta` (the clock and the lease), `sink` (what the effects have landed) and
/// `runs` with `run/<n>` (the history, one key a run).  What a run kept of its events is not stored: the list of a run says how it went (`outcome`), what every step put out, and how long it waited.
module Codec =

    let private pair (id: int) (name: string) (g: Graph) : Json =
        JObj [ "name", JStr name; "flow", JStr(FlowFile.toJson ((g.Nodes |> List.map N) @ (g.Edges |> List.map E))) ]

    let private appliedJson (a: Applied) : Json =
        JObj [ "flow", JNum(float a.Key.Flow); "step", JNum(float a.Key.Step); "epoch", JStr(string a.Key.Epoch); "item", JStr(string a.Key.Item); "value", JStr a.Value; "fence", JStr(string a.Fence) ]

    let private recordJson (r: Record) : Json =
        JObj [ "flow", JNum(float r.Flow); "epoch", JStr(string r.Epoch); "at", JStr(string r.At); "trigger", JNum(float r.Trigger); "start", JStr r.Start
               "waited", JNum(float r.WaitedMs); "over", JBool r.Over; "outcome", JStr(History.outcome r)
               "out", JArr(r.Out |> List.map (fun (s, p, v) -> JObj [ "step", JNum(float s); "port", JStr p; "payload", JStr v ])) ]

    /// A whole number of up to 19 digits (every int64 as `string` writes it; the arithmetic wraps, so the smallest one comes back as itself) (FSharp.Wasm.Data has parseInt and parseUInt32, no 64-bit one); epochs and fences are written as text, because a JSON number is a double.
    let private parseInt64 (s: string) : int64 option =
        let neg = s.StartsWith "-"
        let digits = if neg then s.Substring 1 else s
        if digits.Length > 0 && digits.Length <= 19 && digits |> Seq.forall (fun c -> c >= '0' && c <= '9') then
            let n = digits |> Seq.fold (fun acc c -> acc * 10L + int64 (int c - int '0')) 0L
            Some(if neg then -n else n)
        else None

    let private int64Or (name: string) (j: Json) : int64 =
        match Json.field name j with
        | Some(JStr s) -> (match parseInt64 s with Some n -> n | None -> 0L)
        | Some(JNum n) -> int64 n
        | _ -> 0L

    let private recordOf (j: Json) : Record =
        { Flow = Json.intOr "flow" 0 j
          Epoch = int64Or "epoch" j
          At = int64Or "at" j
          Trigger = Json.intOr "trigger" 0 j
          Start = Json.stringOr "start" "" j
          Events = []
          Out = Json.listOf "out" j |> List.map (fun o -> Json.intOr "step" 0 o, Json.stringOr "port" "" o, Json.stringOr "payload" "" o)
          WaitedMs = Json.intOr "waited" 0 j
          Over = (match Json.field "over" j with Some(JBool b) -> b | _ -> false) }

    let private appliedOf (j: Json) : Applied =
        { Key = { Flow = Json.intOr "flow" 0 j; Step = Json.intOr "step" 0 j; Epoch = int64Or "epoch" j; Item = int64Or "item" j }; Value = Json.stringOr "value" "" j; Fence = int64Or "fence" j }

    /// Writes the whole state.  A service that writes after every request, for a state as small as a flow's, keeps it simple; what grows (runs, the sink) is one key a run and one key, so that a long history
    /// is not rewritten.
    let save (store: Store) (previous: State option) (s: State) : unit =
        store.Put "flows" (String.concat "," (s.Flows |> List.map (fun f -> string f.Id)))
        for f in s.Flows do
            store.Put ("flow/" + string f.Id) (Json.stringify (pair f.Id f.Name f.Graph))
        store.Put "meta" (Json.stringify (JObj [ "ticked", JStr(string s.Ticked); "last", JStr(string s.Leases.Last)
                                                 "holder", (match s.Leases.Holder with Some(w, u) -> JObj [ "worker", JNum(float w); "until", JStr(string u) ] | None -> JNull) ]))
        store.Put "sink" (Json.stringify (JArr(s.Sink.Applied |> List.map appliedJson)))
        let had = match previous with Some p -> Journal.count p.History | None -> 0
        for n in had .. Journal.count s.History - 1 do
            match Journal.tryGet n s.History with
            | Some r -> store.Put ("run/" + string n) (Json.stringify (recordJson r))
            | None -> ()
        store.Put "runs" (string (Journal.count s.History))

    /// Reads the state back (an empty one, at `nowMs`, when the store holds none).
    let load (store: Store) (nowMs: int64) : State =
        match store.Get "flows", store.Get "meta" |> Option.bind Json.tryParse with
        | Some ids, Some meta ->
            let flows =
                ids.Split(',') |> List.ofArray |> List.choose (fun id ->
                    Numbers.parseInt id |> Option.bind (fun n ->
                        store.Get("flow/" + id) |> Option.bind Json.tryParse |> Option.bind (fun j ->
                            FlowFile.ofJson (Json.stringOr "flow" "" j) |> Option.map (fun items -> { Id = n; Name = Json.stringOr "name" "" j; Graph = Graph.ofItems items }))))
            let sink =
                match store.Get "sink" |> Option.bind Json.tryParse with
                | Some(JArr items) -> items |> List.map appliedOf |> List.fold (fun s a -> snd (Sink.write { Worker = 0; Fence = a.Fence; Until = 0L } a.Key a.Value s)) Sink.empty
                | _ -> Sink.empty
            let count = store.Get "runs" |> Option.bind Numbers.parseInt |> Option.defaultValue 0
            let history =
                [ 0 .. count - 1 ] |> List.fold (fun h n ->
                    match store.Get("run/" + string n) |> Option.bind Json.tryParse with
                    | Some j -> let r = recordOf j in History.add r.Flow r.Epoch r.At r.Trigger r.Start { Events = []; Out = r.Out; Sink = Sink.empty; WaitedMs = r.WaitedMs; Over = r.Over } h
                    | None -> h) History.empty
            let holder = match Json.field "holder" meta with Some(JObj _ as h) -> Some(Json.intOr "worker" 0 h, int64Or "until" h) | _ -> None
            { Flows = flows; History = history; Sink = sink; Leases = { Last = int64Or "last" meta; Holder = holder }; Ticked = int64Or "ticked" meta }
        | _ -> Service.empty nowMs
