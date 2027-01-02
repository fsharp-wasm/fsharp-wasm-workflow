namespace Workflow.Connectors

open FSharp.Wasm.Data
open FSharp.Wasm.Formula
open Workflow

/// A request the host is asked to make.
/// `Secret` is what the credential named in the step is worth, handed to the host for this one call and nowhere else: it is in no payload, no event and no flow file.
type HttpCall = { Method: string; Url: string; Body: string; Secret: string; Credential: string }

/// What came of it: an answer (whatever its status), or no answer at all (the host could not reach the service).
type HttpAnswer =
    | Answered of status: int * body: string
    | Unreachable of reason: string
    /// the host sends the request in a turn of its own and the answer comes later (a host that cannot wait, such as a module of the edge): the step waits, and the run is taken up again with the answer
    | Pending

/// What a flow needs from the world, as ports that the host fills: the browser's fetch, the edge host's adapters, a test's script.  `Other` is for the kinds with no connector here (a query, a mail, the ERP);
/// it answers `None` for a step it does not serve, and the engine then refuses that step with a reason, it never pretends.
type Host =
    { Http: HttpCall -> HttpAnswer
      /// The secret of a credential by its name (the host opens it from its sealed store: the vault of `FSharp.Wasm.Accounts` in a browser, the edge's secrets on a server), or `None` where it is not there.
      Secret: string -> string option
      /// A service of the host that is not a web request: a mail (`email`), a message (`chat`), a query (`db`).  The request is text, like the answer: the host's adapter reads it.  `Pending`: the host does it in a turn of its own.
      Call: string -> string -> HttpAnswer
      Other: Node -> string -> Outcome option }

module Host =
    /// A host that reaches nothing: every request is unreachable, and no other kind is served.  The dry run and the tests start from it.
    let none : Host = { Http = (fun _ -> Unreachable "no network"); Secret = (fun _ -> None); Call = (fun service _ -> Unreachable("no adapter for " + service + " on this host")); Other = (fun _ _ -> None) }

module Connectors =

    let private ofValue (v: Value) : Result<Json, string> =
        match v with
        | Value.Number n -> Ok(JNum n)
        | Value.Text s -> Ok(JStr s)
        | Logical b -> Ok(JBool b)
        | Blank -> Ok JNull
        | Err k -> Error("the formula gave " + Value.errorText k)

    let private toValue (j: Json) : Value option =
        match j with
        | JNum n -> Some(Value.Number n)
        | JStr s -> Some(Value.Text s)
        | JBool b -> Some(Logical b)
        | JNull -> Some Blank
        | _ -> None

    /// The first thing that arrived, as JSON, or why it is not.
    let private item (inputs: (string * string) list) : Result<Json, string> =
        match inputs with
        | (_, v) :: _ -> (match Json.parse v with Ok j -> Ok j | Error why -> Error("the item is not JSON: " + why))
        | [] -> Error "nothing arrived"

    let private refuse (r: Result<Outcome, string>) : Outcome = match r with Ok o -> o | Error why -> Refused why

    /// A formula over the fields of an object: a name in the formula is the field of that name.  A field that is a list or an object is not a value a formula can use (#NAME?).
    let private evaluate (formula: string) (j: Json) : Result<Json, string> =
        match Parser.parse formula with
        | Error e -> Error("the formula is wrong at " + string e.Position + ": " + e.Message)
        | Ok f ->
            let named (_: CellRef) (name: string) : Value option = Fields.get name j |> Option.bind toValue
            ofValue (Eval.eval { Env.empty with Name = named; Custom = Helpers.custom } (CellRef.create 0 0) f)

    let private expression (n: Node) (j: Json) : Result<Outcome, string> =
        evaluate (Graph.setting n "formula") j |> Result.map (fun v -> Output(Json.stringify (Fields.set (Graph.setting n "into") v j)))

    /// A list in the item: each entry gets a field worked out (`map`), is kept when a formula accepts it (`filter`), or is counted.  The formula reads the fields of the entry.
    let private list (n: Node) (j: Json) : Result<Outcome, string> =
        let path = Graph.setting n "path"
        match Fields.get path j with
        | Some(JArr entries) ->
            let formula = Graph.setting n "formula"
            let into = match Graph.setting n "into" with "" -> "result" | f -> f
            let collect (f: Json -> Result<Json, string>) : Result<Json list, string> =
                entries |> List.fold (fun acc e -> match acc, f e with Ok xs, Ok x -> Ok(xs @ [ x ]) | Error w, _ | _, Error w -> Error w) (Ok [])
            let put (xs: Json list) : Outcome = Output(Json.stringify (Fields.set path (JArr xs) j))
            match Graph.setting n "op" with
            | "map" -> collect (fun e -> evaluate formula e |> Result.map (fun v -> Fields.set into v e)) |> Result.map put
            | "filter" ->
                collect (fun e -> evaluate formula e |> Result.map (fun v -> match v with JBool true -> e | JNum x when x <> 0.0 -> e | _ -> JNull))
                |> Result.map (fun xs -> put (xs |> List.filter (fun x -> x <> JNull)))
            | _ -> Ok(Output(Json.stringify (Fields.set (match Graph.setting n "into" with "" -> "count" | f -> f) (JNum(float entries.Length)) j)))
        | _ -> Error("there is no list at " + path)

    /// The way an item goes at a switch: the first case its field equals, or the way for the rest.
    let private switch (n: Node) (j: Json) : Result<Outcome, string> =
        let seen = Fields.get (Graph.setting n "field") j |> Option.map Fields.text |> Option.defaultValue ""
        let port = [ "a"; "b"; "c" ] |> List.tryFind (fun k -> (Graph.setting n k) <> "" && Graph.setting n k = seen) |> Option.defaultValue "other"
        Ok(Route(port, Json.stringify j))

    let private fields (n: Node) (j: Json) : Result<Outcome, string> =
        let path = Graph.setting n "path"
        match Graph.setting n "op" with
        | "get" -> (match Fields.get path j with Some v -> Ok(Output(Json.stringify v)) | None -> Error("there is no field " + path))
        | op ->
            match Json.parse (Graph.setting n "value") with
            | Error why -> Error("the value is not JSON: " + why)
            | Ok v -> Ok(Output(Json.stringify (if op = "set" then Fields.set path v j else Fields.merge v j)))

    let private branch (n: Node) (j: Json) : Result<Outcome, string> =
        let seen = Fields.get (Graph.setting n "field") j |> Option.map Fields.text |> Option.defaultValue ""
        Ok(Route((if seen = Graph.setting n "equals" then "then" else "else"), Json.stringify j))

    /// What an answer means for the step: success goes on, a status that may pass (too many requests, the server's fault) or no answer is tried again, any other refusal is kept.
    let outcomeOf (answer: HttpAnswer) : Outcome =
        match answer with
        | Answered(s, b) when s >= 200 && s < 300 -> Output b
        | Answered(s, _) when s = 429 || s >= 500 -> Again("the service answered " + string s)
        | Answered(s, b) -> Refused("the service answered " + string s + ": " + b)
        | Unreachable why -> Again why
        | Pending -> Again "no answer yet"

    /// What a waiting step asked, as text for the run to keep: the request, and the NAME of its credential, never what it is worth (the host opens it again when it sends).
    let private wanted (n: Node) (body: string) : string =
        Json.stringify (JObj [ "service", JStr "http"; "method", JStr(Graph.setting n "method"); "url", JStr(Graph.setting n "url"); "body", JStr body; "credential", JStr(Graph.setting n "credential") ])

    /// The request that a waiting step asked, with its credential opened by the host, to be sent; `None` for text that is not such a request.
    let request (host: Host) (wanted: string) : HttpCall option =
        Json.tryParse wanted |> Option.filter (fun j -> Json.stringOr "service" "http" j = "http") |> Option.map (fun j ->
            let name = Json.stringOr "credential" "" j
            { Method = Json.stringOr "method" "GET" j; Url = Json.stringOr "url" "" j; Body = Json.stringOr "body" "" j; Secret = (if name = "" then "" else host.Secret name |> Option.defaultValue ""); Credential = name })

    /// Which service a waiting step asked: "http" (a request the host sends), "timer" (a time the service keeps: the host is not asked).
    let serviceOf (call: string) : string = match Json.tryParse call with Some j -> Json.stringOr "service" "http" j | None -> "http"

    let private parseInt64 (s: string) : int64 option = match System.Int64.TryParse s with | true, n -> Some n | _ -> None

    /// A timer that was started at `since`: when it is due (milliseconds) and the item it holds.  `None` for a call that is not a timer or has no start yet.
    let timerOf (call: string) : (int64 * string) option =
        match Json.tryParse call with
        | Some j when Json.stringOr "service" "" j = "timer" ->
            parseInt64 (Json.stringOr "since" "" j) |> Option.map (fun since -> since + int64 (Json.intOr "seconds" 0 j) * 1000L, Json.stringOr "item" "" j)
        | _ -> None

    /// The call of a timer that has just begun gets the time it began: the behaviour has no clock, the service has.
    let stamp (nowMs: int64) (call: string) : string =
        match Json.tryParse call with
        | Some(JObj fields as j) when Json.stringOr "service" "" j = "timer" && (Json.field "since" j).IsNone -> Json.stringify (JObj(fields @ [ "since", JStr(string nowMs) ]))
        | _ -> call

    let private http (host: Host) (n: Node) (body: string) : Outcome =
        let name = Graph.setting n "credential"
        let call (secret: string) : Outcome =
            match host.Http { Method = Graph.setting n "method"; Url = Graph.setting n "url"; Body = body; Secret = secret; Credential = name } with
            | Pending -> Await(wanted n body)
            | answer -> outcomeOf answer
        if name = "" then call ""
        else
            match host.Secret name with
            | Some secret -> call secret
            | None -> Refused("the credential " + name + " is not on this host")

    /// The service and the request of a waiting step that asks one of the host's services (not a web request, not a timer).
    let serviceCall (call: string) : (string * string) option =
        match Json.tryParse call with
        | Some j when (let s = Json.stringOr "service" "http" j in s <> "http" && s <> "timer") -> Some(Json.stringOr "service" "" j, Json.stringOr "request" "" j)
        | _ -> None

    /// A step that asks a service of the host: the answer is what the step puts out, a status that may pass is tried again, a refusal is kept, and when the host answers later the run waits (`Await`).
    let private service (host: Host) (name: string) (request: string) : Outcome =
        match host.Call name request with
        | Pending -> Await(Json.stringify (JObj [ "service", JStr name; "request", JStr request ]))
        | answer -> outcomeOf answer

    /// The behaviour of the steps that this library knows (fields, formula, branch, HTTP), and the host's for the rest.
    let behave (host: Host) : Engine.Behaviour =
        fun n _ inputs ->
            let onItem (f: Node -> Json -> Result<Outcome, string>) : Outcome =
                match item inputs with
                | Ok j -> refuse (f n j)
                | Error why -> Refused why
            match n.Kind with
            | "expression" -> onItem expression
            | "wait" -> Await(Json.stringify (JObj [ "service", JStr "timer"; "seconds", JNum(float (match Numbers.parseInt (Graph.setting n "seconds") with Some k -> k | None -> 0)); "item", JStr(match inputs with (_, v) :: _ -> v | [] -> "") ]))
            // the ports for a mail, a message and a query: the step asks a service by name, the host fills it
            | "notify" ->
                let item = match inputs with (_, v) :: _ -> v | [] -> ""
                service host (Graph.setting n "channel") (Json.stringify (JObj [ "to", JStr(Graph.setting n "to"); "message", JStr item ]))
            | "query" ->
                service host "db" (Json.stringify (JObj [ "sql", JStr(Graph.setting n "sql"); "trigger", JStr(match inputs with (_, v) :: _ -> v | [] -> "") ]))
            | "json" -> onItem fields
            | "list" -> onItem list
            | "switch" -> onItem switch
            | "if" -> onItem branch
            // what is kept is kept by the engine (an effect once per key): the step only hands the item over
            | "deadletter" -> Output(match inputs with (_, v) :: _ -> v | [] -> "")
            | "http" -> http host n (match inputs with (_, v) :: _ -> v | [] -> "")
            | kind ->
                match host.Other n (match inputs with (_, v) :: _ -> v | [] -> "") with
                | Some o -> o
                | None -> Refused("no connector for " + kind + " on this host")
