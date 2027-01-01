module Workflow.Tests.ConnectorTests

open Wasmecto
open Workflow
open Workflow.Connectors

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
            Expect.isTrue (bad.Events |> List.exists (fun e -> match e with Stopped(2, why) -> why.Contains "#NAME?" | _ -> false)) "an unknown field is said in words"
        testCase "fields are read, set and merged by a path, and the objects on the way are made" <| fun () ->
            let go (ps: (string * string) list) (input: string) = out 2 (run Host.none [ n 1 "manual" []; n 2 "json" ps; w 10 1 "out" 2 "in" ] input)
            Expect.equal (go [ "op", "get"; "path", "a.1" ] "{\"a\":[5,6]}") (Some "6") "get"
            Expect.equal (go [ "op", "set"; "path", "x.y"; "value", "1" ] "{}") (Some "{\"x\":{\"y\":1}}") "set makes the way"
            Expect.equal (go [ "op", "merge"; "value", "{\"b\":2,\"a\":9}" ] "{\"a\":1,\"c\":3}") (Some "{\"a\":9,\"c\":3,\"b\":2}") "merge: theirs win, ours keep their place"
            Expect.equal (go [ "op", "get"; "path", "zz" ] "{}") None "a missing field is a refusal, not a guess"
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
            Expect.equal (out 3 refused) None "nothing reached the end"
            Expect.isTrue (refused.Events |> List.exists (fun e -> match e with Kept(2, "dead", _) -> true | _ -> false)) "the refusal was kept"
            Expect.isTrue ((run Host.none flow "{}").Events |> List.exists (fun e -> match e with Kept(2, _, why) -> why.Contains "3 tries" | _ -> false)) "no network: tried three times, then kept"
        testCase "a credential is named in the step, opened by the host for the one call, and a secret in the address is a fault" <| fun () ->
            let flow = [ n 1 "manual" []; n 2 "http" [ "url", "https://x/y"; "credential", "crm" ]; w 10 1 "out" 2 "in" ]
            let mutable seen = ""
            let host = { Host.none with Http = (fun c -> seen <- c.Secret; Answered(200, "{}")); Secret = fun name -> if name = "crm" then Some "s3cret" else None }
            let r = run host flow "{}"
            Expect.equal seen "s3cret" "the host got the secret for the call"
            let words (e: Event) = match e with Tried(_, _, _, why) | Kept(_, _, why) | Stopped(_, why) | Idle(_, why) -> why | _ -> ""
            let shown = (r.Events |> List.map words) @ (r.Out |> List.map (fun (_, _, v) -> v))
            Expect.isFalse (shown |> List.exists (fun t -> t.Contains "s3cret")) "and it is in no event and no output"
            let missing = run Host.none flow "{}"
            Expect.isTrue (missing.Events |> List.exists (fun e -> match e with Kept(2, _, why) -> why.Contains "credential crm is not on this host" | _ -> false)) "kept with the reason, and not tried again"
            let bad = Check.run (Graph.ofItems [ n 1 "manual" []; n 2 "http" [ "url", "https://me:pw@x/y" ]; w 10 1 "out" 2 "in" ])
            Expect.isTrue (bad |> List.exists (fun p -> p.Text.Contains "does not belong in the address")) "in the address"
        testCase "a kind that the host does not serve is refused with a reason" <| fun () ->
            let r = run Host.none [ n 1 "manual" []; n 2 "notify" []; w 10 1 "out" 2 "in" ] "{}"
            Expect.isTrue (r.Events |> List.exists (fun e -> match e with Stopped(2, why) -> why.Contains "no connector for notify" | _ -> false)) "said"
    ]

let suites : Test list = [ connectors ]
