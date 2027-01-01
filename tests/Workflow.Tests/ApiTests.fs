module Workflow.Tests.ApiTests

open FSharp.Wasm.Data
open FSharp.Wasm.Server
open Wasmecto
open Workflow
open Workflow.Connectors
open Workflow.Server

let private n (id: int) (kind: string) (ps: (string * string) list) : Item = N { Id = id; Kind = kind; Title = ""; X = 0.0f; Y = 0.0f; Params = ps }
let private w (id: int) (a: int) (aPort: string) (b: int) (bPort: string) : Item = E { Id = id; From = a; FromPort = aPort; To = b; ToPort = bPort }

let api =
    let memory () : Store =
        let kv = ref (Map.empty: Map<string, string>)
        { Get = (fun k -> Map.tryFind k kv.Value)
          Put = (fun k v -> kv.Value <- Map.add k v kv.Value)
          Delete = (fun k -> kv.Value <- Map.remove k kv.Value) }
    let req (m: string) (path: string) (q: (string * string) list) (headers: (string * string) list) (body: string) : Request = { Method = m; Path = path; Query = q; Headers = headers; Body = body }
    let text (r: Response) : string = match r.Body with Text t -> t | Bytes _ -> ""
    let file = FlowFile.toJson [ n 1 "webhook" [ "path", "/hooks/orders" ]; n 2 "expression" [ "formula", "=price*quantity"; "into", "total" ]; n 3 "deadletter" []; w 10 1 "out" 2 "in"; w 11 2 "out" 3 "in" ]
    testList "Service over HTTP" [
        testCase "a flow is published over HTTP, a webhook runs it, and everything is in the store between requests" <| fun () ->
            let store = memory ()
            let call m p q h b = Api.route Host.none 1 1000L store (req m p q h b)
            Expect.equal (call "PUT" "/api/flows/1" [ "name", "orders" ] [] file).Status 200 "published"
            Expect.equal (call "PUT" "/api/flows/2" [] [] (FlowFile.toJson [ n 1 "schedule" [ "cron", "61 * * * *" ] ])).Status 400 "a flow with a fault is refused"
            Expect.isTrue ((text (call "GET" "/api/flows" [] [] "")).Contains "orders") "listed"
            let first = call "POST" "/hooks/orders" [] [ "x-request-id", "7" ] "{\"price\":2.5,\"quantity\":4}"
            Expect.equal first.Status 200 "ran"
            Expect.isTrue ((text first).Contains "\"trigger\":1") "by the webhook"
            let runs = text (call "GET" "/api/runs" [ "flow", "1" ] [] "")
            Expect.isTrue (runs.Contains "total\\\":10") "the result of the formula is in the history"
            Expect.equal (call "POST" "/hooks/nothing" [] [] "{}").Status 200 "a path nobody serves starts nothing, and that is not an error"
            let again = call "POST" "/hooks/orders" [] [ "x-request-id", "7" ] "{\"price\":2.5,\"quantity\":4}"
            Expect.equal again.Status 200 "the same delivery again"
            Expect.equal (store.Get "sink" |> Option.map (fun t -> (Json.parse t |> function Ok(JArr l) -> l.Length | _ -> -1))) (Some 1) "its effect is in the store once"
            Expect.equal (call "GET" "/api/nothing" [] [] "").Status 404 "not found"
    ]

let waiting =
    let memory () : Store =
        let kv = ref (Map.empty: Map<string, string>)
        { Get = (fun k -> Map.tryFind k kv.Value)
          Put = (fun k v -> kv.Value <- Map.add k v kv.Value)
          Delete = (fun k -> kv.Value <- Map.remove k kv.Value) }
    let file = FlowFile.toJson [ n 1 "webhook" [ "path", "/hooks/crm" ]; n 2 "http" [ "url", "https://crm/orders"; "credential", "crm" ]; n 3 "json" [ "op", "get"; "path", "id" ]; n 4 "deadletter" []; w 10 1 "out" 2 "in"; w 11 2 "out" 3 "in"; w 12 2 "dead" 4 "in" ]
    let host = { Host.none with Http = (fun _ -> Pending); Secret = fun _ -> Some "s3cret" }
    let text (r: Response) : string = match r.Body with Text t -> t | Bytes _ -> ""
    testList "A service that waits for answers" [
        testCase "a webhook is answered when the request its flow sent has been answered, and the state is in the store in between" <| fun () ->
            let store = memory ()
            Api.route host 1 1000L store { Method = "PUT"; Path = "/api/flows/1"; Query = []; Headers = []; Body = file } |> ignore
            let sent = ResizeArray<HttpCall * (HttpAnswer -> unit)>()
            let replies = ResizeArray<Response>()
            let send : Api.Sender = fun call k -> sent.Add((call, k))
            Api.serve host 1 (fun () -> 2000L) store send { Method = "POST"; Path = "/hooks/crm"; Query = []; Headers = [ "x-request-id", "3" ]; Body = "{}" } replies.Add
            Expect.equal sent.Count 1 "one request was sent"
            Expect.equal replies.Count 0 "and the webhook is not answered yet"
            Expect.equal (fst sent.[0]).Secret "s3cret" "with its credential opened for the sending"
            Expect.isFalse ((store.Get "run/0").Value.Contains "s3cret") "which is not in the store"
            (snd sent.[0]) (Answered(503, ""))
            Expect.equal sent.Count 2 "a passing fault is asked again"
            Expect.equal replies.Count 0 "and still nobody is answered"
            (snd sent.[1]) (Answered(200, "{\"id\":42}"))
            Expect.equal replies.Count 1 "now it is"
            Expect.isTrue ((text replies.[0]).Contains "\"outcome\":\"ran\"") "the flow ran to its end"
            (snd sent.[1]) (Answered(200, "{\"id\":42}"))
            Expect.equal replies.Count 1 "an answer delivered twice changes nothing"
            Expect.isTrue ((text (Api.route host 1 3000L store { Method = "GET"; Path = "/api/runs"; Query = [ "flow", "1" ]; Headers = []; Body = "" })).Contains "42") "the history holds what came"
    ]

let suites : Test list = [ api; waiting ]
