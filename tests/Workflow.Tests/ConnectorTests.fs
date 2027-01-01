module Workflow.Tests.ConnectorTests

open FSharp.Wasm.Data
open Wasmecto
open Workflow
open Workflow.Connectors
open Workflow.Server

let private n (id: int) (kind: string) (ps: (string * string) list) : Item = N { Id = id; Kind = kind; Title = ""; X = 0.0f; Y = 0.0f; Params = ps }
let private w (id: int) (a: int) (aPort: string) (b: int) (bPort: string) : Item = E { Id = id; From = a; FromPort = aPort; To = b; ToPort = bPort }
let private lease : Lease = { Worker = 1; Fence = 1L; Until = 1000L }
let private run (host: Host) (items: Item list) (start: string) : Run = Engine.execute Retry.standard (Connectors.behave host) lease 1 1L Sink.empty (Graph.ofItems items) start
let private out (id: int) (r: Run) : string option = r.Out |> List.tryPick (fun (i, _, v) -> if i = id then Some v else None)

let connectors =
    testList "Connectors" [
        testCase "a formula reads the fields of the item and writes a field" <| fun () ->
            let flow = [ n 1 "manual" []; n 2 "expression" [ "formula", "=price*quantity"; "into", "total" ]; w 10 1 "out" 2 "in" ]
            let r = run Host.none flow "{\"price\":2.5,\"quantity\":4}"
            Expect.equal (out 2 r) (Some "{\"price\":2.5,\"quantity\":4,\"total\":10}") "total is 10"
            let bad = run Host.none [ n 1 "manual" []; n 2 "expression" [ "formula", "=nope+1" ]; w 10 1 "out" 2 "in" ] "{}"
            Expect.isTrue (bad.Events |> List.exists (fun e -> match e with Kept(2, "dead", why) -> why.Contains "#NAME?" | _ -> false)) "an unknown field is said in words"
        testCase "a formula has text and date helpers, as one language for the sheet and the flow" <| fun () ->
            let formula (f: string) (input: string) : string option =
                out 2 (run Host.none [ n 1 "manual" []; n 2 "expression" [ "formula", f; "into", "r" ]; w 10 1 "out" 2 "in" ] input)
                |> Option.bind Json.tryParse |> Option.bind (Fields.get "r") |> Option.map Fields.text
            Expect.equal (formula "=UPPER(TRIM(name))" "{\"name\":\"  acme \"}") (Some "ACME") "text"
            Expect.equal (formula "=LEFT(code,3)&\"-\"&LEN(code)" "{\"code\":\"abcdef\"}") (Some "abc-6") "pieces of text"
            Expect.equal (formula "=SUBSTITUTE(a,\"-\",\"/\")" "{\"a\":\"1-2-3\"}") (Some "1/2/3") "replace"
            Expect.equal (formula "=DATETEXT(ADDMONTHS(DATEVALUE(due),1))" "{\"due\":\"2027-01-31\"}") (Some "2027-02-28") "a month later ends on the last day that month has"
            Expect.equal (formula "=YEAR(due)*10000+MONTH(due)*100+DAY(due)" "{\"due\":\"2027-03-09\"}") (Some "20270309") "the parts of a date"
            Expect.equal (formula "=WEEKDAY(due)" "{\"due\":\"2027-01-01\"}") (Some "5") "a Friday is 5"
            Expect.equal (formula "=UPPER()" "{}") None "a call with the wrong arguments is a refusal, not a guess"
        testCase "fields are read, set and merged by a path, and the objects on the way are made" <| fun () ->
            let go (ps: (string * string) list) (input: string) = out 2 (run Host.none [ n 1 "manual" []; n 2 "json" ps; w 10 1 "out" 2 "in" ] input)
            Expect.equal (go [ "op", "get"; "path", "a.1" ] "{\"a\":[5,6]}") (Some "6") "get"
            Expect.equal (go [ "op", "set"; "path", "x.y"; "value", "1" ] "{}") (Some "{\"x\":{\"y\":1}}") "set makes the way"
            Expect.equal (go [ "op", "merge"; "value", "{\"b\":2,\"a\":9}" ] "{\"a\":1,\"c\":3}") (Some "{\"a\":9,\"c\":3,\"b\":2}") "merge: theirs win, ours keep their place"
            let missing = run Host.none [ n 1 "manual" []; n 2 "json" [ "op", "get"; "path", "zz" ]; w 10 1 "out" 2 "in" ] "{}"
            Expect.isTrue (missing.Events |> List.exists (fun e -> match e with Kept(2, "dead", why) -> why.Contains "no field zz" | _ -> false)) "a missing field is a refusal that goes the way for what failed, not a guess"
        testCase "a switch sends the item the way its field says, a list works on its entries, and a failure goes its own way" <| fun () ->
            let sw = [ n 1 "manual" []; n 2 "switch" [ "field", "status"; "a", "paid"; "b", "open"; "c", "late" ]; w 10 1 "out" 2 "in" ]
            let way (input: string) = (run Host.none sw input).Out |> List.filter (fun (i, _, _) -> i = 2) |> List.map (fun (_, p, _) -> p)
            Expect.equal (way "{\"status\":\"open\"}") [ "b" ] "case B"
            Expect.equal (way "{\"status\":\"late\"}") [ "c" ] "case C"
            Expect.equal (way "{\"status\":\"x\"}") [ "other" ] "the rest"
            let lists (ps: (string * string) list) = out 2 (run Host.none [ n 1 "manual" []; n 2 "list" ps; w 10 1 "out" 2 "in" ] "{\"lines\":[{\"price\":2,\"quantity\":3},{\"price\":5,\"quantity\":0}]}")
            Expect.equal (lists [ "op", "map" ]) (Some "{\"lines\":[{\"price\":2,\"quantity\":3,\"total\":6},{\"price\":5,\"quantity\":0,\"total\":0}]}") "a field for each entry"
            Expect.equal (lists [ "op", "filter"; "formula", "=quantity" ]) (Some "{\"lines\":[{\"price\":2,\"quantity\":3}]}") "the entries the formula accepts"
            Expect.equal (lists [ "op", "count"; "into", "n" ]) (Some "{\"lines\":[{\"price\":2,\"quantity\":3},{\"price\":5,\"quantity\":0}],\"n\":2}") "how many"
            let none = run Host.none [ n 1 "manual" []; n 2 "list" [ "path", "nothing" ]; n 3 "deadletter" []; w 10 1 "out" 2 "in"; w 11 2 "dead" 3 "in" ] "{}"
            Expect.isTrue (none.Events |> List.exists (fun e -> match e with Kept(2, "dead", why) -> why.Contains "no list at nothing" | _ -> false)) "no list: the item goes the way for what failed, and the flow goes on"
        testCase "if sends the item the way its field says" <| fun () ->
            let flow = [ n 1 "manual" []; n 2 "if" [ "field", "status"; "equals", "paid" ]; w 10 1 "out" 2 "in" ]
            Expect.equal (run Host.none flow "{\"status\":\"paid\"}").Out [ 1, "out", "{\"status\":\"paid\"}"; 2, "then", "{\"status\":\"paid\"}" ] "yes"
            Expect.equal ((run Host.none flow "{\"status\":\"open\"}").Out |> List.map (fun (_, p, _) -> p)) [ "out"; "else" ] "no"
        testCase "an HTTP request goes through the host: success on, a passing fault tried again, a refusal kept" <| fun () ->
            let flow = [ n 1 "manual" []; n 2 "http" [ "url", "https://x/y" ]; n 3 "deadletter" []; w 10 1 "out" 2 "in"; w 11 2 "dead" 3 "in" ]
            let mutable calls = 0
            let flaky = { Host.none with Http = fun _ -> (calls <- calls + 1; if calls < 3 then Answered(503, "") else Answered(200, "{\"ok\":true}")) }
            let r = run flaky flow "{}"
            Expect.equal (out 2 r) (Some "{\"ok\":true}") "the third try"
            Expect.equal r.WaitedMs 600 "200 + 400 ms of waiting"
            let refused = run { Host.none with Http = fun _ -> Answered(404, "gone") } flow "{}"
            Expect.isTrue (out 3 refused).IsSome "the dead letters hold the refusal"
            Expect.isTrue (refused.Events |> List.exists (fun e -> match e with Kept(2, "dead", _) -> true | _ -> false)) "the refusal was kept"
            Expect.isTrue ((run Host.none flow "{}").Events |> List.exists (fun e -> match e with Kept(2, _, why) -> why.Contains "3 tries" | _ -> false)) "no network: tried three times, then kept"
        testCase "a credential is named in the step, opened by the host for the one call, and a secret in the address is a fault" <| fun () ->
            let flow = [ n 1 "manual" []; n 2 "http" [ "url", "https://x/y"; "credential", "crm" ]; w 10 1 "out" 2 "in" ]
            let mutable seen = ""
            let host = { Host.none with Http = (fun c -> seen <- c.Secret; Answered(200, "{}")); Secret = fun name -> if name = "crm" then Some "s3cret" else None }
            let r = run host flow "{}"
            Expect.equal seen "s3cret" "the host got the secret for the call"
            let shown = sprintf "%A %A" r.Events r.Out
            Expect.isFalse (shown.Contains "s3cret") "and it is in no event and no output"
            let missing = run Host.none flow "{}"
            Expect.isTrue (missing.Events |> List.exists (fun e -> match e with Kept(2, _, why) -> why.Contains "credential crm is not on this host" | _ -> false)) "kept with the reason, and not tried again"
            let bad = Check.run (Graph.ofItems [ n 1 "manual" []; n 2 "http" [ "url", "https://me:pw@x/y" ]; w 10 1 "out" 2 "in" ])
            Expect.isTrue (bad |> List.exists (fun p -> p.Text.Contains "does not belong in the address")) "in the address"
        testCase "a step that has to wait puts the run down, and the answer takes it up again where it was" <| fun () ->
            let flow = [ n 1 "manual" []; n 2 "http" [ "url", "https://x/y"; "credential", "crm" ]; n 3 "deadletter" []; n 4 "json" [ "op", "get"; "path", "ok" ]; w 10 1 "out" 2 "in"; w 11 2 "dead" 3 "in"; w 12 2 "out" 4 "in" ]
            let host = { Host.none with Http = (fun _ -> Pending); Secret = fun _ -> Some "s3cret" }
            let g = Graph.ofItems flow
            let first = Engine.execute Retry.standard (Connectors.behave host) lease 1 1L Sink.empty g "{}"
            Expect.equal (first.Waiting |> List.map (fun (s, _, _) -> s)) [ 2 ] "step 2 waits"
            Expect.isFalse ((let (_, _, c) = first.Waiting.Head in c).Contains "s3cret") "what is kept of the request has the name of the credential and not its worth"
            Expect.isTrue ((let (_, _, c) = first.Waiting.Head in c).Contains "https://x/y") "but the address"
            Expect.equal (out 4 first) None "nothing after it ran"
            Expect.equal ((Connectors.request host (let (_, _, c) = first.Waiting.Head in c)).Value.Secret) "s3cret" "the host opens the credential again when it sends"
            let later = Engine.resume Retry.standard (Connectors.behave host) lease 1 1L g None "{}" first [ 2, Connectors.outcomeOf (Answered(200, "{\"ok\":true}")) ]
            Expect.equal later.Waiting [] "nothing waits any more"
            Expect.equal (out 4 later) (Some "true") "the step after it ran on the answer"
            Expect.isTrue (later.Events |> List.contains (Pinned 1)) "and what had been done was not done again"
            let refused = Engine.resume Retry.standard (Connectors.behave host) lease 1 1L g None "{}" first [ 2, Connectors.outcomeOf (Answered(404, "gone")) ]
            Expect.isTrue (refused.Events |> List.exists (fun e -> match e with Kept(2, "dead", _) -> true | _ -> false)) "a refusal that came later is kept like one that came at once"
            let again = Engine.resume Retry.standard (Connectors.behave host) lease 1 1L g None "{}" first [ 2, Connectors.outcomeOf (Answered(503, "")) ]
            Expect.equal (again.Waiting |> List.map (fun (s, k, _) -> s, k)) [ 2, 2 ] "a passing fault asks again, and waits again, on the second try"
            let third = Engine.resume Retry.standard (Connectors.behave host) lease 1 1L g None "{}" again [ 2, Connectors.outcomeOf (Answered(503, "")) ]
            let last = Engine.resume Retry.standard (Connectors.behave host) lease 1 1L g None "{}" third [ 2, Connectors.outcomeOf (Answered(503, "")) ]
            Expect.isTrue (last.Events |> List.exists (fun e -> match e with Kept(2, "dead", why) -> why.Contains "3 tries" | _ -> false)) "and after the third try it is given up, as when nothing waits"
        testCase "a mail, a message and a query are services of the host by name, and what a host answers later makes the run wait" <| fun () ->
            let asked = ResizeArray<string * string>()
            let host = { Host.none with Call = (fun service request -> asked.Add((service, request)); if service = "db" then Answered(200, "{\"rows\":[1]}") else Answered(200, "{\"sent\":true}")) }
            let flow = [ n 1 "manual" []; n 2 "query" [ "sql", "select 1" ]; n 3 "notify" [ "channel", "email"; "to", "ops@example.org" ]; w 10 1 "out" 2 "trigger"; w 11 2 "out" 3 "in" ]
            let r = run host flow "{\"go\":true}"
            Expect.equal (asked |> Seq.map fst |> List.ofSeq) [ "db"; "email" ] "the query asked the database, and the mail was sent"
            Expect.equal (out 2 r) (Some "{\"rows\":[1]}") "the query put out what the database answered"
            Expect.isTrue ((snd asked.[1]).Contains "ops@example.org" && (snd asked.[1]).Contains "rows") "and the mail carries its address and the item"
            let later = run { host with Call = fun _ _ -> Pending } flow "{}"
            Expect.equal (later.Waiting |> List.map (fun (s, _, c) -> s, Connectors.serviceOf c)) [ 2, "db" ] "a host that answers later: the run waits at the query"
            Expect.equal (Connectors.serviceCall (let (_, _, c) = later.Waiting.Head in c)) (Some("db", "{\"sql\":\"select 1\",\"trigger\":\"{}\"}")) "with what the host is to ask"
            let unserved = run Host.none flow "{}"
            Expect.isTrue (unserved.Events |> List.exists (fun e -> match e with Stopped(2, why) -> why.Contains "no adapter for db" && why.Contains "3 tries" | _ -> false)) "a host with no adapter: tried three times, and said so"
        testCase "a kind that the host does not serve is refused with a reason" <| fun () ->
            let r = run Host.none [ n 1 "manual" []; n 2 "erp" []; w 10 1 "out" 2 "in" ] "{}"
            Expect.isTrue (r.Events |> List.exists (fun e -> match e with Kept(2, _, why) -> why.Contains "no connector for erp" | _ -> false)) "said"
    ]

let server =
    // a webhook that calls a service, and a schedule every quarter of an hour that calls it too
    let flow =
        Graph.ofItems [ n 1 "webhook" [ "path", "/hooks/orders" ]; n 2 "http" [ "url", "https://crm/orders" ]; n 3 "deadletter" []; n 4 "schedule" [ "cron", "*/15 * * * *" ]; n 5 "http" [ "url", "https://crm/ticks" ]
                        w 10 1 "out" 2 "in"; w 11 4 "out" 5 "trigger"; w 12 2 "dead" 3 "in"; w 13 5 "dead" 3 "in" ]
    let mutable calls = 0
    let host = { Host.none with Http = fun c -> (calls <- calls + 1; Answered(200, c.Body)) }
    let t0 = 29979360L * 60000L
    let live = Service.empty t0 |> Service.publish 1 "orders" flow |> Result.defaultWith failwith
    testList "Server" [
        testCase "a flow with a fault is not published, and says why" <| fun () ->
            match Service.publish 2 "bad" (Graph.ofItems [ n 1 "schedule" [ "cron", "61 * * * *" ] ]) (Service.empty 0L) with
            | Error why -> Expect.isTrue (why.Contains "outside 0-59") "in words"
            | Ok _ -> failwith "published"
        testCase "a request runs the flow it is for, is kept in the history, and the same request again does its effect once" <| fun () ->
            calls <- 0
            let s1, started = Service.handle host 1 (t0 + 1000L) 7L (Request("/hooks/orders", "{\"id\":1}")) live |> Result.defaultWith failwith
            Expect.equal (started |> List.map (fun x -> x.Flow, x.Trigger)) [ 1, 1 ] "one run, by the webhook"
            Expect.equal (History.ofFlow 1 s1.History |> List.length) 1 "kept"
            let s2, again = Service.handle host 1 (t0 + 2000L) 7L (Request("/hooks/orders", "{\"id\":1}")) s1 |> Result.defaultWith failwith
            Expect.isTrue ((List.head again).Run.Events |> List.contains (Repeated 2)) "delivered twice: the first answer came back"
            Expect.equal s2.Sink.Applied.Length 1 "one write"
            Expect.equal (Service.handle host 1 (t0 + 3000L) 8L (Request("/nothing", "")) s2 |> Result.map (fun (_, r) -> r.Length)) (Ok 0) "a path nobody serves starts nothing"
        testCase "the clock runs the schedules that came due, once, and another worker is refused while the first holds the lease" <| fun () ->
            let s1, started = Service.tick host 1 (t0 + 50L * 60000L) live |> Result.defaultWith failwith
            Expect.equal (started |> List.map (fun x -> x.Trigger)) [ 4 ] "the schedule ran"
            Expect.equal s1.Ticked (t0 / 60000L + 50L) "and the clock is at the minute"
            let s2, none = Service.tick host 1 (t0 + 51L * 60000L) s1 |> Result.defaultWith failwith
            Expect.equal none.Length 0 "nothing new in the next minute"
            Expect.equal (Service.tick host 2 (t0 + 51L * 60000L + 30000L) s2 |> Result.map (fun _ -> ())) (Error "worker 1 holds the flows") "one worker at a time"
    ]

let timers =
    // a webhook, a wait of 90 seconds, then the dead letters
    let flow =
        Graph.ofItems [ n 1 "webhook" [ "path", "/hooks/slow" ]; n 2 "wait" [ "seconds", "90" ]; n 3 "deadletter" []; w 10 1 "out" 2 "in"; w 11 2 "out" 3 "in" ]
    let t0 = 1000000L
    let live = Service.empty t0 |> Service.publish 1 "slow" flow |> Result.defaultWith failwith
    testList "Wait" [
        testCase "a wait holds the item until its time has run out, and a tick then sends it on" <| fun () ->
            let s1, started = Service.handle Host.none 1 t0 5L (Request("/hooks/slow", "{\"id\":1}")) live |> Result.defaultWith failwith
            Expect.equal (List.head started).Run.Waiting.Length 1 "the run waits"
            Expect.equal (History.outcome (History.find 1 5L s1.History).Value) "waiting" "and the history says so"
            let early, none = Service.tick Host.none 1 (t0 + 60000L) s1 |> Result.defaultWith failwith
            Expect.equal none.Length 0 "after 60 seconds nothing has happened"
            let late, went = Service.tick Host.none 1 (t0 + 91000L) early |> Result.defaultWith failwith
            Expect.equal went.Length 1 "after 91 seconds the run goes on"
            Expect.equal (History.outcome (History.find 1 5L late.History).Value) "ran" "to its end"
            Expect.equal late.Sink.Applied.Length 1 "the dead letters got the item, once"
            let again, more = Service.tick Host.none 1 (t0 + 200000L) late |> Result.defaultWith failwith
            Expect.equal more.Length 0 "and a later tick finds nothing to send on"
    ]

let suites : Test list = [ connectors; server; timers ]
