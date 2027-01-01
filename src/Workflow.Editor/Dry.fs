namespace Workflow.Editor

open FSharp.Wasm.Data
open Workflow
open Workflow.Connectors

/// How the simulated services behave in a dry run.
type Scenario =
    /// every service answers
    | Calm
    /// every connector fails its first try, and answers the second: what the retries are for
    | Flaky
    /// every step that has a way out for what is refused refuses: what the dead letters are for
    | Refusing

/// What happened to a step in a dry run.
type Status =
    | Succeeded
    | Retried of tries: int
    | Held of reason: string
    | Waiting of reason: string
    | Halted of reason: string
    | Replayed
    /// the worker's lease was older than one the sink had seen
    | Superseded

type Report =
    { Scenario: Scenario
      Status: (int * Status) list
      /// the ports that put something out, as (step, port): the wires the run went along
      Taken: (int * string) list
      /// what the run did, in words, in order
      Lines: string list
      /// what every step put out, as (step, port, payload): what a test of one step starts from
      Out: (int * string * string) list
      WaitedMs: int }

/// A dry run of a flow through the engine of this library, with services that are made up: a step is not connected to anything, and what it "answers" is what the scenario says.  It shows what the
/// flow does when a service is slow or refuses (the retries, the dead letters, a join that waits), not what a real service would answer.
module Dry =

    let name (s: Scenario) : string =
        match s with
        | Calm -> "Every service answers"
        | Flaky -> "Connectors fail once"
        | Refusing -> "Services refuse"

    let scenarios : Scenario list = [ Calm; Flaky; Refusing ]

    /// What the trigger puts out: an item like the ones a flow works on, so that fields, formulas and branches have something to read.
    let start : string = "{\"id\":1001,\"status\":\"paid\",\"price\":2.5,\"quantity\":4}"

    /// A step that has no connector here (a query, the ERP, a mail) is made up: the item goes on, with a mark of what it passed, so that the steps after it have their fields.  What a service would answer
    /// is not known here.
    let private simulate (n: Node) (payload: string) : Outcome =
        let item = match Json.tryParse payload with Some(JObj _ as j) -> j | _ -> JObj []
        let out = Json.stringify (Fields.merge (JObj [ n.Kind, JBool true ]) item)
        if n.Kind = "approval" then Route("approved", out) else Output out

    /// The services of a dry run: a request is answered with what it was sent (or `{"ok":true}`), a credential is a placeholder that is sent nowhere, and the rest is made up.
    let private world : Host =
        { Http = (fun c -> Answered(200, (match Json.tryParse c.Body with Some _ -> c.Body | None -> "{\"ok\":true}")))
          Secret = (fun _ -> Some "dry-run")
          // a mail and a message are "sent" to no one; a query answers with one row like the sample item
          Call = (fun service _ -> if service = "db" then Answered(200, "{\"rows\":[{\"id\":1001,\"status\":\"paid\",\"price\":2.5,\"quantity\":4}]}") else Answered(200, "{\"sent\":true}"))
          Other = (fun n payload -> Some(simulate n payload)) }

    /// The steps run as they do on a server (fields, formulas, branches, requests: `Connectors.behave`), on services that the scenario makes calm, flaky or refusing.
    let behave (scenario: Scenario) : Engine.Behaviour =
        let real = Connectors.behave world
        fun n attempt inputs ->
            match scenario, Graph.spec n with
            | Flaky, Some s when s.Category = Connector && attempt = 1 -> Again "no answer in time"
            | Refusing, Some s when s.Outputs |> List.exists (fun p -> p.Route <> Onward) -> Refused "refused (simulated)"
            // a dry run does not wait: the item goes on at once
            | _, Some _ when n.Kind = "wait" -> Output(match inputs with (_, v) :: _ -> v | [] -> "")
            | _ -> real n attempt inputs

    let private statusOf (events: Event list) (id: int) : Status option =
        let mine = events |> List.filter (fun e ->
            match e with
            | Ran(s, _) | Tried(s, _, _, _) | Kept(s, _, _) | Stopped(s, _) | Repeated s | Fenced(s, _) | Idle(s, _) | Pinned s | Awaiting(s, _) -> s = id)
        let reason = mine |> List.tryPick (fun e -> match e with Kept(_, _, why) -> Some(Held why) | Stopped(_, why) -> Some(Halted why) | Fenced _ -> Some Superseded | _ -> None)
        match reason with
        | Some r -> Some r
        | None ->
            let tries = mine |> List.filter (fun e -> match e with Tried _ -> true | _ -> false) |> List.length
            if mine |> List.exists (fun e -> match e with Repeated _ -> true | _ -> false) then Some Replayed
            elif mine |> List.exists (fun e -> match e with Ran _ -> true | _ -> false) then Some(if tries > 0 then Retried tries else Succeeded)
            else mine |> List.tryPick (fun e -> match e with Idle(_, why) -> Some(Waiting why) | Awaiting _ -> Some(Waiting "waiting for an answer") | _ -> None)

    let private describe (g: Graph) (e: Event) : string =
        let who (id: int) = match Graph.node g id with Some n -> Graph.title n | None -> "step " + string id
        match e with
        | Ran(s, port) -> who s + " ran" + (if port = "" then "" else ", out by " + port)
        | Tried(s, k, ms, why) -> who s + ": try " + string k + " failed (" + why + "), again in " + string ms + " ms"
        | Kept(s, port, why) -> who s + " refused the item: " + why + "; kept, out by " + port
        | Stopped(s, why) -> who s + " stopped the flow: " + why
        | Repeated s -> who s + " had done this already: not done again"
        | Fenced(s, _) -> who s + " was fenced: its lease is older than one the sink has seen"
        | Idle(s, why) -> who s + " waited: " + why
        | Pinned s -> who s + " did not run: its kept answer was used"
        | Awaiting(s, _) -> who s + " asked and is waiting for the answer"

    /// A payload as a line of the run view: a space after each comma, so that a long item wraps in the narrow panel (JSON has no spaces to break at), and an arrow, because the view has no indentation.
    let private line (payload: string) : string = "→ " + payload.Replace(",", ", ")

    /// What a step put out, under the line that says it ran: the execution view shows the data, not only that something happened.
    let private shown (r: Run) (e: Event) : string list =
        match e with
        | Ran(step, port) when port <> "" -> r.Out |> List.tryFind (fun (s, p, _) -> s = step && p = port) |> Option.map (fun (_, _, payload) -> line payload) |> Option.toList
        | _ -> []

    let private refusal : string = "Fix the faults in the Problems tab first: a flow with a fault does not run."

    /// One run through the engine, with some steps pinned to what they gave before.
    let private execute (scenario: Scenario) (g: Graph) (pins: (int * string * string) list) : Result<Report, string> =
        match Lease.take 1 0L 60000L Lease.none with
        | Error _ -> Error "No lease could be taken."
        | Ok(lease, _) ->
            let r = Engine.executeWith Retry.standard (behave scenario) lease 1 1L Sink.empty g pins [] None start
            let status = g.Nodes |> List.choose (fun n -> statusOf r.Events n.Id |> Option.map (fun s -> n.Id, s))
            Ok { Scenario = scenario; Status = status; Taken = r.Out |> List.map (fun (a, p, _) -> a, p); Lines = r.Events |> List.collect (fun e -> describe g e :: shown r e); Out = r.Out; WaitedMs = r.WaitedMs }

    /// The run of a flow that can run (no fault in the check), or why not.
    let run (scenario: Scenario) (items: Item list) : Result<Report, string> =
        let g = Graph.ofItems items
        if not (Check.publishable (Check.run g)) then Error refusal else execute scenario g []

    /// A test of one step: what came before it is what the last run gave (a run is made first when there is none), and the step and what follows it run again.  Change a setting, test, read what came out:
    /// no need to run the whole flow to see what one step does.
    let test (scenario: Scenario) (items: Item list) (before: Report option) (step: int) : Result<Report, string> =
        let g = Graph.ofItems items
        if not (Check.publishable (Check.run g)) then Error refusal
        else
            let first = match before with Some r -> Ok r | None -> execute scenario g []
            first |> Result.bind (fun r ->
                let after = Plan.reachable g [ step ]
                execute scenario g (r.Out |> List.filter (fun (id, _, _) -> not (List.contains id after))))

    /// A run of the server as the editor shows it: the text is one run of `GET /api/runs` (its epoch, when it started, how it went, what every step put out, what still waits), and the report is the same
    /// as for a dry run, so that the steps on the canvas carry what they did and the run tab lists it.  `None` for text that is not a run.
    let ofRun (scenario: Scenario) (g: Graph) (text: string) : Report option =
        match Json.tryParse text with
        | Some(JObj _ as j) when (Json.field "out" j).IsSome ->
            let out = Json.listOf "out" j |> List.map (fun o -> Json.intOr "step" 0 o, Json.stringOr "port" "" o, Json.stringOr "payload" "" o)
            let waiting = Json.listOf "waiting" j |> List.map (fun w -> Json.intOr "step" 0 w, Json.intOr "try" 1 w)
            let outcome = Json.stringOr "outcome" "" j
            let name (id: int) = match Graph.node g id with Some n -> Graph.title n | None -> "step " + string id
            let status =
                g.Nodes |> List.choose (fun n ->
                    match waiting |> List.tryFind (fun (id, _) -> id = n.Id) with
                    | Some(_, k) -> Some(n.Id, Waiting("waiting for an answer, try " + string k))
                    | None -> if out |> List.exists (fun (id, _, _) -> id = n.Id) then Some(n.Id, Succeeded) else None)
            let head = "Run " + Json.stringOr "epoch" "" j + ": " + outcome
            let lines = head :: (out |> List.collect (fun (id, port, payload) -> (name id + " put out" + (if port = "" then "" else " by " + port)) :: (if payload = "" then [] else [ line payload ])))
            Some { Scenario = scenario; Status = status; Taken = out |> List.map (fun (a, p, _) -> a, p); Lines = lines; Out = out; WaitedMs = Json.intOr "waitedMs" 0 j }
        | _ -> None
