module Workflow.Tests.ApiTests

open FSharp.Wasm.Data
open FSharp.Wasm.Auth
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
            Expect.isFalse (runs.Contains "total") "the list of runs has no payloads"
            let one = text (call "GET" "/api/run" [ "flow", "1"; "epoch", "7" ] [] "")
            Expect.isTrue (one.Contains "total\\\":10") "the result of the formula is in the run itself"
            Expect.isFalse ((store.Get "run/0" |> Option.get).Contains "total") "the record of a finished run has no payloads"
            Expect.isTrue ((store.Get "out/0" |> Option.get).Contains "total") "they are a key of their own"
            Expect.equal (call "GET" "/api/run" [ "flow", "1"; "epoch", "99" ] [] "").Status 404 "a run that is not there is not found"
            Expect.equal (call "POST" "/hooks/nothing" [] [] "{}").Status 200 "a path nobody serves starts nothing, and that is not an error"
            let again = call "POST" "/hooks/orders" [] [ "x-request-id", "7" ] "{\"price\":2.5,\"quantity\":4}"
            Expect.equal again.Status 200 "the same delivery again"
            Expect.equal (store.Get "sink" |> Option.map (fun t -> (Json.parse t |> function Ok(JArr l) -> l.Length | _ -> -1))) (Some 1) "its effect is in the store once"
            Expect.equal (call "GET" "/api/nothing" [] [] "").Status 404 "not found"
    ]

let processes =
    let memory () : Store =
        let kv = ref (Map.empty: Map<string, string>)
        { Get = (fun k -> Map.tryFind k kv.Value)
          Put = (fun k v -> kv.Value <- Map.add k v kv.Value)
          Delete = (fun k -> kv.Value <- Map.remove k kv.Value) }
    let budget : Workflow.Process.Outline =
        { Name = "Budget"; States = [ "Draft", true, false, false; "Approved", false, true, true ]; Edges = [ "Draft", "Approved", "approve", "finance", "Approve" ]; Problems = [ "nothing leaves Approved" ] }
    testList "Processes over HTTP" [
        testCase "the service lists the outlines it was given, and the page reads them back as they were" <| fun () ->
            let store = memory ()
            let get (ps: Workflow.Process.Outline list) = Api.routeWith ps Host.none 1 1000L store { Method = "GET"; Path = "/api/processes"; Query = []; Headers = []; Body = "" }
            let text (r: Response) = match r.Body with Text t -> t | Bytes _ -> ""
            Expect.equal (text (get [])) "[]" "a service that has none says so"
            let answered = get [ budget ]
            Expect.equal answered.Status 200 "200"
            let back = match Json.parse (text answered) with Ok(JArr [ j ]) -> Contract.Outline.ofJson j | _ -> None
            Expect.equal back (Some budget) "the outline comes back equal: states, steps, what is wrong"
    ]

let credentials =
    testList "Credentials over HTTP" [
        testCase "a host that seals: the store holds the sealed text only, a host without a key refuses, and what was sealed opens under its own name only" <| fun () ->
            let kv = ref (Map.empty: Map<string, string>)
            let store : Store = { Get = (fun k -> Map.tryFind k kv.Value); Put = (fun k v -> kv.Value <- Map.add k v kv.Value); Delete = (fun k -> kv.Value <- Map.remove k kv.Value) }
            let rev (t: string) = System.String(Array.rev (t.ToCharArray()))
            // a stand-in for the host's cipher: bound to the name, not secret
            let cipher : FSharp.Wasm.Secrets.Cipher =
                { Seal = (fun name plain answer -> answer (Ok("s1.k." + name + "." + rev plain)))
                  Open = (fun name sealedText answer -> answer (if sealedText.StartsWith("s1.k." + name + ".") then Ok(rev (sealedText.Substring("s1.k.".Length + name.Length + 1))) else Error "the secret does not open")) }
            let nobody : FSharp.Wasm.Secrets.Cipher = { Seal = (fun _ _ answer -> answer (Error "no key")); Open = (fun _ _ answer -> answer (Error "no key")) }
            let put (c: FSharp.Wasm.Secrets.Cipher) (name: string) : Response =
                let mutable answer = None
                Api.serveSealed c [] Host.none 1 (fun () -> 1000L) store (fun _ _ -> ()) { Method = "PUT"; Path = "/api/credentials/" + name; Query = []; Headers = []; Body = "{\"value\":\"s3cret\",\"origin\":\"https://crm.example\"}" } (fun r -> answer <- Some r)
                answer.Value
            Expect.equal (put nobody "crm").Status 503 "a host without a key refuses"
            Expect.equal (store.Get "secret/crm") None "and keeps nothing"
            let saved = put cipher "crm"
            Expect.equal saved.Status 200 "sealed and saved"
            Expect.isFalse ((match saved.Body with Text t -> t | Bytes _ -> "").Contains "s3cret") "the answer has no value"
            let stored = store.Get "secret/crm" |> Option.get
            Expect.isFalse (stored.Contains "s3cret") "the store has the sealed text"
            let mutable plain = None
            FSharp.Wasm.Secrets.Secrets.withSecret cipher (Api.sealedAs "https://crm.example" "crm") (Some stored) id (fun r -> plain <- Some r)
            Expect.equal plain (Some(Ok "s3cret")) "it opens under its name"
            FSharp.Wasm.Secrets.Secrets.withSecret cipher (Api.sealedAs "https://crm.example" "other") (Some stored) id (fun r -> plain <- Some r)
            Expect.equal plain (Some(Error "the secret does not open")) "and not under another"
            FSharp.Wasm.Secrets.Secrets.withSecret cipher (Api.sealedAs "https://evil.example" "crm") (Some stored) id (fun r -> plain <- Some r)
            Expect.equal plain (Some(Error "the secret does not open")) "and not for another address: the host fills the header for that origin only"
            Expect.equal (store.Get(Api.originKey "crm")) (Some "https://crm.example") "the address it is for is kept beside it"
            let put' (body: string) : Response =
                let mutable answer = None
                Api.serveSealed cipher [] Host.none 1 (fun () -> 1000L) store (fun _ _ -> ()) { Method = "PUT"; Path = "/api/credentials/x"; Query = []; Headers = []; Body = body } (fun r -> answer <- Some r)
                answer.Value
            Expect.equal (put' "{\"value\":\"v\"}").Status 400 "a credential with no address it is for is refused"
            Expect.equal (put' "{\"value\":\"v\",\"origin\":\"http://crm.example\"}").Status 400 "and one for http"
            Expect.equal (put' "{\"value\":\"v\",\"origin\":\"https://crm.example/orders\"}").Status 400 "and one with a path: an origin only"
        testCase "a credential is saved under a name, the names are listed, and the value is in no answer and no key but its own" <| fun () ->
            let kv = ref (Map.empty: Map<string, string>)
            let store : Store = { Get = (fun k -> Map.tryFind k kv.Value); Put = (fun k v -> kv.Value <- Map.add k v kv.Value); Delete = (fun k -> kv.Value <- Map.remove k kv.Value) }
            let call m p body = Api.route Host.none 1 1000L store { Method = m; Path = p; Query = []; Headers = []; Body = body }
            let text (r: Response) = match r.Body with Text t -> t | Bytes _ -> ""
            let value = "V4LUE-9x-never-shown"
            let saved = call "PUT" "/api/credentials/crm" ("{\"value\":\"" + value + "\"}")
            Expect.equal saved.Status 200 "saved"
            Expect.equal (text (call "GET" "/api/credentials" "")) "[\"crm\"]" "the names"
            Expect.equal (kv.Value.TryFind "secret/crm") (Some value) "the step reads it where it always did (Host.Secret in the module)"
            let answers = [ text saved; text (call "GET" "/api/credentials" ""); text (call "GET" "/api/flows" ""); text (call "GET" "/api/runs?flow=1" ""); text (call "GET" "/api/processes" "") ]
            Expect.isFalse (answers |> List.exists (fun a -> a.Contains value)) "no answer of the service has the value"
            Expect.isFalse (kv.Value |> Map.exists (fun k v -> k <> "secret/crm" && (k.Contains value || v.Contains value))) "and no other key of the store"
            Expect.equal (call "PUT" "/api/credentials/a%2Fb" "{\"value\":\"x\"}").Status 400 "a name that could be a path is refused"
            Expect.equal (call "PUT" "/api/credentials/crm" "{\"value\":\"\"}").Status 400 "and an empty value"
            Expect.equal (call "PUT" "/api/credentials/mail" "{\"value\":\"m\"}").Status 200 "a second one"
            Expect.equal (text (call "GET" "/api/credentials" "")) "[\"crm\",\"mail\"]" "in order"
            Expect.equal (call "DELETE" "/api/credentials/crm" "").Status 200 "removed"
            Expect.equal (kv.Value.TryFind "secret/crm") None "its value is gone"
            Expect.equal (text (call "GET" "/api/credentials" "")) "[\"mail\"]" "and its name"
            Expect.equal (call "DELETE" "/api/credentials/crm" "").Status 404 "what is not there is not found"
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
        testCase "a request reads the latest runs and the waiting ones, not the whole history; the numbers go on, and an old waiting run can still go on" <| fun () ->
            let store = memory ()
            let req (m: string) (path: string) (q: (string * string) list) (headers: (string * string) list) (body: string) : Request = { Method = m; Path = path; Query = q; Headers = headers; Body = body }
            let call m p q h b = Api.route Host.none 1 1000L store (req m p q h b)
            // a flow that waits (one hour), so that every run is put down waiting
            let waits = FlowFile.toJson [ n 1 "webhook" [ "path", "/hooks/w" ]; n 2 "wait" [ "seconds", "3600" ]; n 3 "deadletter" []; w 10 1 "out" 2 "in"; w 11 2 "out" 3 "in" ]
            Expect.equal (call "PUT" "/api/flows/1" [ "name", "w" ] [] waits).Status 200 "published"
            let count = Codec.keep + 60
            for i in 1 .. count do call "POST" "/hooks/w" [] [ "x-request-id", string i ] "{}" |> ignore
            let state = Codec.load store 1000L
            Expect.equal (History.ofFlow 1 state.History |> List.length) count "the runs that wait are all read, however old: they are the ones that can go on"
            // finish them all with a tick an hour later: no run waits then, and only the latest are read
            let later = Api.route Host.none 1 (1000L + 3700L * 1000L) store (req "POST" "/api/tick" [] [] "")
            Expect.equal later.Status 200 "the clock went on"
            let after = Codec.load store (1000L + 3700L * 1000L)
            Expect.isTrue (History.ofFlow 1 after.History |> List.length <= Codec.keep) "a request reads at most the latest runs once nothing waits"
            Expect.equal (after.Base + FSharp.Wasm.Persist.Journal.count after.History) (int (store.Get "runs" |> Option.get |> int)) "and the next number is the next number of the store, read or not"
            Expect.isTrue (count + count <= int (store.Get "runs" |> Option.get |> int)) "each run that went on was kept again at its number"
        testCase "a webhook is answered when the request its flow sent has been answered, and the state is in the store in between" <| fun () ->
            let store = memory ()
            Api.route host 1 1000L store { Method = "PUT"; Path = "/api/flows/1"; Query = []; Headers = []; Body = file } |> ignore
            let sent = ResizeArray<Api.Outgoing * (HttpAnswer -> unit)>()
            let replies = ResizeArray<Response>()
            let send : Api.Sender = fun call k -> sent.Add((call, k))
            Api.serve host 1 (fun () -> 2000L) store send { Method = "POST"; Path = "/hooks/crm"; Query = []; Headers = [ "x-request-id", "3" ]; Body = "{}" } replies.Add
            Expect.equal sent.Count 1 "one request was sent"
            Expect.equal replies.Count 0 "and the webhook is not answered yet"
            Expect.equal (match fst sent.[0] with Api.Web c -> c.Secret | Api.Named _ -> "") "s3cret" "with its credential opened for the sending"
            Expect.isFalse ((store.Get "run/0").Value.Contains "s3cret") "which is not in the store"
            (snd sent.[0]) (Answered(503, ""))
            Expect.equal sent.Count 2 "a passing fault is asked again"
            Expect.equal replies.Count 0 "and still nobody is answered"
            (snd sent.[1]) (Answered(200, "{\"id\":42}"))
            Expect.equal replies.Count 1 "now it is"
            Expect.isTrue ((text replies.[0]).Contains "\"outcome\":\"ran\"") "the flow ran to its end"
            (snd sent.[1]) (Answered(200, "{\"id\":42}"))
            Expect.equal replies.Count 1 "an answer delivered twice changes nothing"
            Expect.isTrue ((text (Api.route host 1 3000L store { Method = "GET"; Path = "/api/run"; Query = [ "flow", "1"; "epoch", "3" ]; Headers = []; Body = "" })).Contains "42") "the history holds what came"
    ]

let guard =
    let key = System.Text.Encoding.UTF8.GetBytes "0123456789abcdef0123456789abcdef"
    let now = ref 1000L
    let tokens = JwtTokenProvider(key, Some "workflow", None, (fun () -> now.Value))
    let provider = tokens :> ITokenProvider
    let token (roles: string) (expires: int64) : string =
        provider.Generate(TokenPayload("ana", Map [ "role", roles ], 1000L, expires, Some "workflow", "t1"))
    let req (m: string) (path: string) (headers: (string * string) list) : Request = { Method = m; Path = path; Query = []; Headers = headers; Body = "" }
    let bearer (t: string) = [ "authorization", "Bearer " + t ]
    let answer (provider: ITokenProvider) (r: Request) : int =
        let seen = ResizeArray<int>()
        Guard.guarded provider (fun _ reply -> reply { Status = 200; Headers = []; Body = Text "served" }) r (fun resp -> seen.Add resp.Status)
        seen.[0]
    testList "The guard" [
        testCase "the health check is open, every other route asks for a token, and a token that does not verify is refused" <| fun () ->
            Expect.equal (answer provider (req "GET" "/healthz" [])) 200 "health is open"
            Expect.equal (answer provider (req "GET" "/api/flows" [])) 401 "no token"
            Expect.equal (answer provider (req "POST" "/hooks/orders" [])) 401 "a webhook asks too"
            Expect.equal (answer provider (req "GET" "/api/flows" (bearer "not.a.token"))) 401 "a token that does not verify"
            let forged = JwtTokenProvider(System.Text.Encoding.UTF8.GetBytes "another key another key another!!", Some "workflow", None, (fun () -> now.Value)) :> ITokenProvider
            Expect.equal (answer provider (req "GET" "/api/flows" (bearer (forged.Generate(TokenPayload("ana", Map [ "role", "admin" ], 1000L, 9000L, Some "workflow", "t2")))))) 401 "one that another key signed, whatever it says"
            Expect.equal (answer provider (req "GET" "/api/flows" (bearer (token "admin" 1500L)))) 200 "a good one"
            now.Value <- 2000L
            Expect.equal (answer provider (req "GET" "/api/flows" (bearer (token "admin" 1500L)))) 401 "and the same when it has run out"
            now.Value <- 1000L
        testCase "a role opens its routes and no others; admin opens all" <| fun () ->
            let as_ (roles: string) (m: string) (path: string) = answer provider (req m path (bearer (token roles 9000L)))
            Expect.equal (as_ "flows.read" "GET" "/api/flows") 200 "read may read"
            Expect.equal (as_ "flows.read" "GET" "/api/runs") 200 "and read runs"
            Expect.equal (as_ "flows.read" "GET" "/api/processes") 200 "and the processes"
            Expect.equal (as_ "hooks.call" "GET" "/api/processes") 403 "which the caller of hooks may not"
            Expect.equal (as_ "flows.read" "GET" "/api/credentials") 200 "and the names of the credentials"
            Expect.equal (as_ "flows.write" "PUT" "/api/credentials/x") 403 "who may publish may not save a credential"
            Expect.equal (as_ "credentials.manage" "PUT" "/api/credentials/x") 200 "that is a role of its own"
            Expect.equal (as_ "credentials.manage" "DELETE" "/api/credentials/x") 200 "which removes too"
            Expect.equal (as_ "flows.read" "PUT" "/api/flows/1") 403 "but not publish"
            Expect.equal (as_ "flows.write" "PUT" "/api/flows/1") 200 "write may publish"
            Expect.equal (as_ "flows.write" "POST" "/hooks/x") 403 "but not call a webhook"
            Expect.equal (as_ "hooks.call" "POST" "/hooks/x") 200 "the caller of hooks may"
            Expect.equal (as_ "hooks.call" "POST" "/api/tick") 403 "but not move the clock"
            Expect.equal (as_ "flows.run" "POST" "/api/tick") 200 "run may"
            Expect.equal (as_ "admin" "PUT" "/api/flows/1") 200 "admin may publish"
            Expect.equal (as_ "admin" "POST" "/hooks/x") 200 "and call"
        testCase "a service without a key lets nothing guarded through" <| fun () ->
            Expect.equal (answer Guard.unkeyed (req "GET" "/api/flows" (bearer (token "admin" 9000L)))) 401 "even a token that would have been good"
            Expect.equal (answer Guard.unkeyed (req "GET" "/healthz" [])) 200 "health only"
            Expect.equal (answer Guard.unkeyed (req "GET" "/nothing" [])) 200 "a path the service does not have is the service's 404, not the gate's"
    ]

let suites : Test list = [ api; processes; credentials; waiting; guard ]
