module Workflow.Tests.ExampleTests

open FSharp.Wasm.Data
open Wasmecto
open Workflow
open Workflow.Connectors
open Workflow.Server
open Workflow.Tests.Examples

let private lease : Lease = { Worker = 1; Fence = 1L; Until = 1000L }

/// A host whose services are scripted, and what it was asked.
type private Script() =
    member val Web : ResizeArray<HttpCall> = ResizeArray() with get
    member val Said : ResizeArray<string * string> = ResizeArray() with get

let private host (script: Script) (web: int -> HttpAnswer) : Host =
    { Host.none with
        Http = (fun c -> script.Web.Add c; web script.Web.Count)
        Secret = (fun name -> if name = "crm" then Some "s3cret" else None)
        Call = (fun service request -> script.Said.Add((service, request)); Answered(200, "{\"sent\":true}")) }

let private run (h: Host) (flow: Item list) (start: string) : Run = Engine.execute Retry.standard (Connectors.behave h) lease 1 1L Sink.empty (Graph.ofItems flow) start
let private kept (r: Run) : (int * string) list = r.Events |> List.choose (fun e -> match e with Kept(s, _, why) -> Some(s, why) | _ -> None)

let examples =
    testList "The examples of docs/flows.md" [
        testCase "every example passes the check: a flow with a fault is not published" <| fun () ->
            for name, flow in Examples.all do
                Expect.equal (Check.run (Graph.ofItems flow) |> List.filter (fun p -> p.Severity = Fault) |> List.map (fun p -> p.Text)) [] (name + ": no fault")
        testCase "an order goes to the CRM with its credential, the id that comes back is mailed, and what the CRM refuses is kept" <| fun () ->
            let script = Script()
            let r = run (host script (fun _ -> Answered(200, "{\"id\":42}"))) orderToCrm "{\"order\":7,\"total\":30}"
            Expect.equal (script.Web.[0].Url, script.Web.[0].Method) ("https://crm.example/orders", "POST") "the CRM was asked"
            Expect.equal script.Web.[0].Secret "s3cret" "with the credential named crm, opened by the host for the call"
            Expect.equal (script.Said |> Seq.map fst |> List.ofSeq) [ "email" ] "one mail"
            Expect.isTrue ((snd script.Said.[0]).Contains "ops@example.org" && (snd script.Said.[0]).Contains "42") "to the team, with the id"
            Expect.equal (kept r) [] "nothing was kept"
            let refused = Script()
            let r2 = run (host refused (fun _ -> Answered(404, "no such customer"))) orderToCrm "{\"order\":8}"
            Expect.equal refused.Said.Count 0 "a refusal sends no mail"
            Expect.isTrue (kept r2 |> List.exists (fun (s, why) -> s = 2 && why.Contains "404")) "and is kept at the dead letters, with the reason"
            let down = Script()
            let r3 = run (host down (fun _ -> Unreachable "no answer")) orderToCrm "{}"
            Expect.equal down.Web.Count 3 "a service that does not answer is asked three times"
            Expect.isTrue (kept r3 |> List.exists (fun (s, why) -> s = 2 && why.Contains "3 tries")) "then the order is kept, not lost"
        testCase "the morning report is fetched on a weekday at six, held for an hour, and mailed" <| fun () ->
            let script = Script()
            let h = host script (fun _ -> Answered(200, "{\"rows\":3}"))
            // Friday 2027-01-01 is day 20819; Monday the 4th, 06:00 UTC, is minute 29984040
            let monday6 = 29984040L * 60000L
            let live = Service.empty (monday6 - 60000L) |> Service.publish 1 "morning" (Graph.ofItems morningReport) |> Result.defaultWith failwith
            let s1, started = Service.tick h 1 (monday6 + 5000L) live |> Result.defaultWith failwith
            Expect.equal started.Length 1 "the schedule fired at six"
            Expect.equal script.Web.Count 1 "and the report was fetched"
            Expect.equal script.Said.Count 0 "but not mailed yet: the run waits"
            Expect.equal (History.outcome (List.head (History.ofFlow 1 s1.History))) "waiting" "the history says so"
            let s2, early = Service.tick h 1 (monday6 + 30L * 60000L) s1 |> Result.defaultWith failwith
            Expect.equal early.Length 0 "half an hour later nothing has happened"
            let _, late = Service.tick h 1 (monday6 + 61L * 60000L) s2 |> Result.defaultWith failwith
            Expect.equal late.Length 1 "an hour and a minute later the run goes on"
            Expect.equal (script.Said |> Seq.map fst |> List.ofSeq) [ "email" ] "and the mail is sent, once"
            Expect.isTrue ((snd script.Said.[0]).Contains "rows") "with the report"
            // Saturday 2027-01-02 at six: the weekdays only
            let saturday6 = (20820L * 1440L + 360L) * 60000L
            let s3 = Service.empty (saturday6 - 60000L) |> Service.publish 1 "morning" (Graph.ofItems morningReport) |> Result.defaultWith failwith
            Expect.equal (Service.tick h 1 (saturday6 + 5000L) s3 |> Result.map (fun (_, r) -> r.Length)) (Ok 0) "on a Saturday nothing is started"
        testCase "an invoice goes the way its status says, and one that has no price is kept" <| fun () ->
            let said (input: string) =
                let script = Script()
                let r = run (host script (fun _ -> Answered(200, "{}"))) invoiceByStatus input
                script.Said |> Seq.map fst |> List.ofSeq, kept r
            Expect.equal (said "{\"status\":\"paid\",\"price\":2,\"quantity\":5}") ([ "email" ], []) "paid: finance is told by mail"
            Expect.equal (said "{\"status\":\"open\",\"price\":2,\"quantity\":5}") ([ "chat" ], []) "open: sales is told in the chat"
            let other, _ = said "{\"status\":\"void\",\"price\":2,\"quantity\":5}"
            Expect.equal other [] "anything else is told to no one, and the item is in the dead letters"
            let none, why = said "{\"status\":\"paid\",\"quantity\":5}"
            Expect.equal none [] "without a price nobody is told"
            Expect.isTrue (why |> List.exists (fun (s, w) -> s = 2 && w.Contains "#NAME?")) "the formula's refusal is the error branch: kept with its reason, and the flow goes on"
    ]

let suites : Test list = [ examples ]
