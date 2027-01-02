module Workflow.Tests.Tests

open FSharp.Wasm.Edit
open FSharp.Wasm.Persist
open Wasmecto
open Workflow

let private n (id: int) (kind: string) : Item = N { Id = id; Kind = kind; Title = ""; X = 0.0f; Y = 0.0f; Params = [] }
let private w (id: int) (a: int) (aPort: string) (b: int) (bPort: string) : Item = E { Id = id; From = a; FromPort = aPort; To = b; ToPort = bPort }
let private set (id: int) (key: string) (value: string) (items: Item list) : Item list =
    items |> List.map (fun i -> match i with N x when x.Id = id -> N { x with Params = (key, value) :: x.Params } | other -> other)

/// The nightly invoicing: a schedule starts a query, the rows become invoices, the ERP posts them, and what it refuses is kept.
let private invoicing : Item list =
    [ n 1 "schedule"; n 2 "query"; n 3 "invoice"; n 4 "erp"; n 5 "deadletter"
      w 10 1 "out" 2 "trigger"; w 11 2 "out" 3 "in"; w 12 3 "out" 4 "in"; w 13 4 "dead" 5 "in" ]

let private problems (items: Item list) : Problem list = Check.run (Graph.ofItems items)
let private faults (items: Item list) : string list = problems items |> List.filter (fun p -> p.Severity = Fault) |> List.map (fun p -> p.Text)
let private cautions (items: Item list) : string list = problems items |> List.filter (fun p -> p.Severity = Caution) |> List.map (fun p -> p.Text)
let private has (needle: string) (texts: string list) : bool = texts |> List.exists (fun t -> t.Contains needle)

let catalogue =
    testList "Catalogue" [
        testCase "a kind is in the table once, with a title, and a trigger has no input" <| fun () ->
            let kinds = Catalogue.all |> List.map (fun s -> s.Kind)
            Expect.equal (List.distinct kinds |> List.length) kinds.Length "kinds are unique"
            Expect.isTrue (Catalogue.all |> List.forall (fun s -> s.Title <> "" && s.Hint <> "")) "titles and hints"
            Expect.isTrue (Catalogue.all |> List.forall (fun s -> not (Catalogue.isTrigger s) || s.Inputs.IsEmpty)) "a trigger is where a flow starts"
            Expect.isTrue (Catalogue.categories |> List.forall (fun c -> not (Catalogue.ofCategory c).IsEmpty)) "every group of the palette has a kind"
        testCase "the ports of a kind have their own names, and a step that does something outside has a way for what it refuses" <| fun () ->
            for s in Catalogue.all do
                let names = (s.Inputs @ s.Outputs) |> List.map (fun p -> p.Name)
                Expect.equal (List.distinct names |> List.length) names.Length (s.Kind + ": port names are unique")
                if s.Effect && not s.Outputs.IsEmpty then
                    Expect.isTrue (s.Outputs |> List.exists (fun p -> p.Route = Quarantined)) (s.Kind + ": an effect with an output can keep what it refuses")
        testCase "a new step passes its own check: every default is a value the setting accepts" <| fun () ->
            for s in Catalogue.all do
                let step = N { Id = 1; Kind = s.Kind; Title = ""; X = 0.0f; Y = 0.0f; Params = [] }
                let own = faults [ step ] |> List.filter (fun t -> not (t.Contains "nothing connected") && not (t.Contains "Nothing starts"))
                Expect.equal own [] (s.Kind + ": defaults")
        testCase "what fits what: the same kind, and a schema that is the same or not given" <| fun () ->
            let doc = PortType.any Document
            Expect.isTrue (PortType.fits doc (PortType.schema Document 101)) "untyped into typed"
            Expect.isTrue (PortType.fits (PortType.schema Document 101) doc) "typed into untyped"
            Expect.isTrue (PortType.fits (PortType.schema Document 101) (PortType.schema Document 101)) "the same"
            Expect.isFalse (PortType.fits (PortType.schema Document 101) (PortType.schema Document 102)) "another schema"
            Expect.isFalse (PortType.fits doc (PortType.any Tensor)) "another kind"
            Expect.equal (PortType.describe (PortType.schema Document 101)) "Document (schema 101)" "said"
    ]

let check =
    testList "Check" [
        testCase "the nightly invoicing has nothing wrong with it" <| fun () ->
            Expect.equal (problems invoicing |> List.map (fun p -> p.Text)) [] "no problem"
            Expect.isTrue (Check.publishable (problems invoicing)) "it may be published"
        testCase "an empty flow is a caution, and a flow with nothing to start it is a fault" <| fun () ->
            Expect.equal (cautions []) [ "The flow is empty: drag a trigger from the left." ] "empty"
            Expect.isTrue (Check.publishable (problems []))  "an empty flow is not a fault"
            Expect.isTrue (has "Nothing starts the flow" (faults [ n 1 "transform" ])) "no trigger"
        testCase "a wire of another schema is refused, and says which" <| fun () ->
            let bad = [ n 1 "schedule"; n 2 "query"; n 3 "erp"; w 10 1 "out" 2 "trigger"; w 11 2 "out" 3 "in" ]
            Expect.isTrue (has "Document (schema 101) does not fit Document (schema 102)." (faults bad)) "the schema"
        testCase "a wire of another kind is refused" <| fun () ->
            let bad = [ n 1 "telemetry"; n 2 "transform"; w 10 1 "out" 2 "in" ]
            Expect.isTrue (has "Tensor does not fit Document." (faults bad)) "tensor into document"
        testCase "an input that must be fed and is not says so; an optional one does not" <| fun () ->
            Expect.isTrue (has "Items has nothing connected" (faults [ n 1 "manual"; n 2 "deadletter" ])) "required"
            Expect.equal (faults [ n 1 "schedule"; n 2 "query"; w 10 1 "out" 2 "trigger" ]) [] "the trigger of a query is optional"
            Expect.equal (faults [ n 2 "query"; n 1 "schedule" ]) [] "a query on its own is fine"
        testCase "an input takes one wire, unless it is the input of a join or of the dead letters" <| fun () ->
            let two = [ n 1 "webhook"; n 2 "webhook"; n 3 "transform"; w 10 1 "out" 3 "in"; w 11 2 "out" 3 "in" ]
            Expect.isTrue (has "only one wire can enter" (faults two)) "two into one"
            let joined = [ n 1 "webhook"; n 2 "webhook"; n 3 "join"; w 10 1 "out" 3 "in"; w 11 2 "out" 3 "in" ]
            Expect.equal (faults joined) [] "a join takes several"
        testCase "a loop is a fault on each step of it, and not on the steps before it" <| fun () ->
            let loop = [ n 1 "webhook"; n 2 "transform"; n 3 "transform"; w 10 1 "out" 2 "in"; w 11 2 "out" 3 "in"; w 12 3 "out" 2 "in" ]
            let at = problems loop |> List.filter (fun p -> has "loop" [ p.Text ]) |> List.map (fun p -> p.At)
            Expect.equal at [ AtNode 2; AtNode 3 ] "the two on the loop"
        testCase "a step that no trigger leads to is a caution" <| fun () ->
            let lost = invoicing @ [ n 6 "query" ]
            Expect.isTrue (has "no trigger leads here" (cautions lost)) "lost"
            Expect.isTrue (Check.publishable (problems lost)) "but it may be published"
        testCase "settings: an empty one, a number that is not one, a choice that is not offered, a cron line of four fields" <| fun () ->
            Expect.isTrue (has "URL is empty" (faults ([ n 1 "webhook"; n 2 "http"; w 10 1 "out" 2 "in" ] |> set 2 "url" "  "))) "empty"
            Expect.isTrue (has "Samples per second must be a whole number" (faults ([ n 1 "telemetry" ] |> set 1 "rate" "fast"))) "number"
            Expect.isTrue (has "Method is not one of" (faults ([ n 1 "webhook"; n 2 "http"; w 10 1 "out" 2 "in" ] |> set 2 "method" "FETCH"))) "choice"
            Expect.isTrue (has "five fields" (faults ([ n 1 "schedule" ] |> set 1 "cron" "0 6 * *"))) "cron"
            Expect.equal (faults ([ n 1 "schedule" ] |> set 1 "cron" "  */5   *  * * 1-5 ")) [] "blanks between the fields do not matter"
        testCase "a join that waits for more branches than are connected is a caution" <| fun () ->
            let j = [ n 1 "webhook"; n 2 "join"; w 10 1 "out" 2 "in" ] |> set 2 "quorum" "3"
            Expect.isTrue (has "waits for 3 branches and 1 are connected" (cautions j)) "quorum"
        testCase "a step that does something outside, and has nowhere to keep what it refuses, is a caution" <| fun () ->
            let open_ = [ n 1 "schedule"; n 2 "query"; n 3 "invoice"; n 4 "erp"; w 10 1 "out" 2 "trigger"; w 11 2 "out" 3 "in"; w 12 3 "out" 4 "in" ]
            Expect.isTrue (has "connect it to Dead letters" (cautions open_)) "caution"
            Expect.equal (cautions invoicing) [] "and none when it is kept"
        testCase "the same wire twice, and a wire to a step that is not there" <| fun () ->
            let twice = invoicing @ [ w 14 1 "out" 2 "trigger" ]
            Expect.isTrue (has "twice" (faults twice)) "twice"
            Expect.isTrue (has "not there" (faults (invoicing @ [ w 14 1 "out" 99 "in" ]))) "dangling"
        testCase "a kind that is not in the catalogue" <| fun () ->
            Expect.isTrue (has "no kind of step called teleport" (faults [ n 1 "teleport" ])) "unknown"
    ]

let plan =
    testList "Plan" [
        testCase "a long chain is planned in its order, and a long chain that closes is a loop (the plan is linear in the steps, not their cube)" <| fun () ->
            let count = 3000
            let nodes = [ for i in 1 .. count -> { Id = i; Kind = "transform"; Title = ""; X = 0.0f; Y = 0.0f; Params = [] } ]
            let edges = [ for i in 1 .. count - 1 -> { Id = 10000 + i; From = i; FromPort = "out"; To = i + 1; ToPort = "in" } ]
            Expect.equal (Plan.order { Nodes = nodes; Edges = edges }) (Some [ 1 .. count ]) "the order of the chain"
            let closed = { Nodes = nodes; Edges = edges @ [ { Id = 99999; From = count; FromPort = "out"; To = 1; ToPort = "in" } ] }
            Expect.equal (Plan.order closed) None "a chain that comes back to its start has no order"
            Expect.equal (Plan.order { Nodes = nodes |> List.rev; Edges = edges }) (Some [ 1 .. count ]) "whatever the order of the document: each after what feeds it"
        testCase "a step comes after the steps that feed it" <| fun () ->
            let g = Graph.ofItems invoicing
            Expect.equal (Plan.order g) (Some [ 1; 2; 3; 4; 5 ]) "the chain"
            let diamond = Graph.ofItems [ n 4 "join"; n 3 "transform"; n 2 "transform"; n 1 "webhook"; w 10 1 "out" 2 "in"; w 11 1 "out" 3 "in"; w 12 2 "out" 4 "in"; w 13 3 "out" 4 "in" ]
            let order = Plan.order diamond |> Option.defaultValue []
            Expect.equal (List.head order, List.last order) (1, 4) "the start first, the join last"
            Expect.equal (List.length order) 4 "all of them"
        testCase "a loop has no order, and the loop is what is found" <| fun () ->
            let g = Graph.ofItems [ n 1 "webhook"; n 2 "transform"; n 3 "transform"; n 4 "notify"; w 10 1 "out" 2 "in"; w 11 2 "out" 3 "in"; w 12 3 "out" 2 "in"; w 13 3 "out" 4 "in" ]
            Expect.isNone (Plan.order g) "no order"
            Expect.equal (Plan.loops g) [ 2; 3 ] "the loop"
            Expect.equal (Plan.loops (Graph.ofItems invoicing)) [] "a chain has none"
        testCase "what a trigger reaches" <| fun () ->
            let g = Graph.ofItems (invoicing @ [ n 6 "manual"; n 7 "transform"; w 20 6 "out" 7 "in" ])
            Expect.equal (Plan.reachable g [ 1 ] |> List.sort) [ 1; 2; 3; 4; 5 ] "from the schedule"
            Expect.equal (Plan.reachable g [ 6 ] |> List.sort) [ 6; 7 ] "from the button"
    ]

let private commit (op: Op<Item>) (items: Item list) (h: History<Item>) : Item list * History<Item> =
    match History.commit Doc.shape "" op items h with
    | Ok r -> r
    | Error e -> failwith e

let doc =
    testList "Edits" [
        testCase "a step is added with a fresh id at a place, and the history takes it back" <| fun () ->
            let op, id = Doc.addNode "http" 120.0f 80.0f invoicing |> Option.get
            Expect.equal id 14 "the id after the largest"
            let after, h = commit op invoicing (History.create 50)
            Expect.equal (Graph.ofItems after).Nodes.Length 6 "six steps"
            let undone, _ = History.undo Doc.shape after h |> Option.get
            Expect.equal undone invoicing "undo gives the document back"
            Expect.isNone (Doc.addNode "teleport" 0.0f 0.0f invoicing) "no such kind"
        testCase "taking a step out takes its wires with it, and one undo brings both back" <| fun () ->
            let op = Doc.remove [ 3 ] invoicing |> Option.get
            let after, h = commit op invoicing (History.create 50)
            Expect.equal (after |> List.map Graph.idOf) [ 1; 2; 4; 5; 10; 13 ] "the step and the two wires on it are gone"
            let undone, _ = History.undo Doc.shape after h |> Option.get
            Expect.equal undone invoicing "exactly as it was, in the same order"
        testCase "a wire is made between two ports, and an input that takes one wire is given the new one" <| fun () ->
            let base_ = [ n 1 "webhook"; n 2 "webhook"; n 3 "transform"; w 10 1 "out" 3 "in" ]
            let op = Doc.connect 2 "out" 3 "in" base_ |> Result.defaultWith failwith
            let after, h = commit op base_ (History.create 50)
            let g = Graph.ofItems after
            Expect.equal (g.Edges |> List.map (fun e -> e.From, e.To)) [ 2, 3 ] "the old wire went"
            Expect.equal (faults after) [] "and the flow is still right"
            let undone, _ = History.undo Doc.shape after h |> Option.get
            Expect.equal undone base_ "undone"
        testCase "an input that takes several wires keeps them" <| fun () ->
            let base_ = [ n 1 "webhook"; n 2 "webhook"; n 3 "join"; w 10 1 "out" 3 "in" ]
            let after, _ = commit (Doc.connect 2 "out" 3 "in" base_ |> Result.defaultWith failwith) base_ (History.create 50)
            Expect.equal ((Graph.ofItems after).Edges.Length) 2 "both"
        testCase "a wire that does not fit, that makes a loop, that is there already, or to nowhere is refused with the reason" <| fun () ->
            Expect.equal (Doc.connect 1 "out" 2 "in" [ n 1 "telemetry"; n 2 "transform" ]) (Error "Tensor does not fit Document.") "misfit"
            let chain = [ n 1 "webhook"; n 2 "transform"; n 3 "transform"; w 10 1 "out" 2 "in"; w 11 2 "out" 3 "in" ]
            Expect.equal (Doc.connect 3 "out" 2 "in" chain) (Error "That wire would make a loop.") "loop"
            Expect.equal (Doc.connect 1 "out" 2 "in" chain) (Error "Those two are connected already.") "twice"
            Expect.equal (Doc.connect 2 "out" 2 "in" chain) (Error "A step cannot feed itself.") "itself"
            Expect.equal (Doc.connect 2 "out" 9 "in" chain) (Error "There is no such step.") "nowhere"
            Expect.equal (Doc.connect 1 "nope" 2 "in" chain) (Error "Webhook has no output called nope.") "no such port"
        testCase "a drag is one step of undo: the moves of one gesture fold into the first" <| fun () ->
            let h0 = History.create 50
            let a, h1 = commit (Doc.move 1 10.0f 10.0f invoicing |> Option.get) invoicing h0
            let step (items: Item list) (h: History<Item>) (x: float32) =
                match History.commit Doc.shape "drag/1" (Doc.move 1 x x items |> Option.get) items h with
                | Ok r -> r
                | Error e -> failwith e
            let b, h2 = step a h1 20.0f
            let c, h3 = step b h2 30.0f
            let undone, _ = History.undo Doc.shape c h3 |> Option.get
            Expect.equal (Graph.node (Graph.ofItems c) 1 |> Option.map (fun x -> x.X)) (Some 30.0f) "where it was dropped"
            Expect.equal (Graph.node (Graph.ofItems undone) 1 |> Option.map (fun x -> x.X)) (Some 10.0f) "one undo: back to before the drag"
        testCase "a setting is written, and a title" <| fun () ->
            let op = Doc.setParam 2 "sql" "select 1" invoicing |> Option.get
            let after, _ = commit op invoicing (History.create 50)
            let q = (Graph.node (Graph.ofItems after) 2).Value
            Expect.equal (Graph.value q (Catalogue.find "query").Value.Params.Head) "select 1" "the new text"
            let again = Doc.setParam 2 "sql" "select 2" after |> Option.get |> fun o -> commit o after (History.create 50) |> fst
            Expect.equal ((Graph.node (Graph.ofItems again) 2).Value.Params |> List.length) 1 "a setting is kept once"
            let named = Doc.retitle 2 "Open orders" invoicing |> Option.get |> fun o -> commit o invoicing (History.create 50) |> fst
            Expect.equal (Graph.title (Graph.node (Graph.ofItems named) 2).Value) "Open orders" "the title"
            Expect.equal (Graph.title (Graph.node (Graph.ofItems invoicing) 2).Value) "Query" "and the kind's own when there is none"
        testCase "several steps move as one operation" <| fun () ->
            let op = Doc.moveAll [ 1, 5.0f, 5.0f; 2, 6.0f, 6.0f ] invoicing |> Option.get
            let after, h = commit op invoicing (History.create 50)
            Expect.equal ((Graph.ofItems after).Nodes |> List.take 2 |> List.map (fun x -> x.X)) [ 5.0f; 6.0f ] "both moved"
            let undone, _ = History.undo Doc.shape after h |> Option.get
            Expect.equal undone invoicing "one undo"
    ]

let private got (r: Result<Lease * Leases, int>) : Lease * Leases = match r with Ok x -> x | Error w -> failwith ("held by " + string w)

let ledger =
    testList "Leases and the ledger" [
        testCase "a lease is given to one worker at a time, and the fence grows when it is taken over" <| fun () ->
            let a, l1 = got (Lease.take 1 0L 100L Lease.none)
            Expect.equal (a.Worker, a.Fence, a.Until) (1, 1L, 100L) "the first"
            Expect.equal (Lease.take 2 50L 100L l1 |> Result.isError) true "held until 100"
            Expect.equal (match Lease.take 2 50L 100L l1 with Error w -> w | Ok _ -> -1) 1 "and says by whom"
            let renewed, l2 = got (Lease.take 1 60L 100L l1)
            Expect.equal (renewed.Fence, renewed.Until) (1L, 160L) "the holder renews: the same fence, a later end"
            let b, _ = got (Lease.take 2 160L 100L l2)
            Expect.equal (b.Worker, b.Fence) (2, 2L) "after the end, another gets a larger fence"
            Expect.isTrue (Lease.valid 99L a && not (Lease.valid 100L a)) "valid until its end"
        testCase "the sink applies a key once, gives the first answer back, and refuses a lease older than one it has seen" <| fun () ->
            let key = { Flow = 1; Step = 4; Epoch = 7L; Item = 99L }
            let l1 = { Worker = 1; Fence = 1L; Until = 100L }
            let l2 = { Worker = 2; Fence = 2L; Until = 200L }
            let v1, s1 = Sink.write l1 key "first" Sink.empty
            Expect.equal v1 Done "applied"
            let v2, s2 = Sink.write l1 key "second" s1
            Expect.equal v2 (Already "first") "not twice"
            Expect.equal s2.Applied.Length 1 "one write"
            let v3, s3 = Sink.write l2 { key with Item = 100L } "third" s2
            Expect.equal (v3, s3.Highest) (Done, 2L) "the new lease writes and raises the fence"
            let v4, s4 = Sink.write l1 { key with Item = 101L } "late" s3
            Expect.equal v4 (Stale 2L) "the old lease is refused"
            Expect.equal s4 s3 "and nothing was written"
            let v5, _ = Sink.write l1 key "peek" s3
            Expect.equal v5 (Stale 2L) "a stale worker learns nothing of keys, either"
        testCase "what the sink applied is a journal: a flow has a chain of its own, and a version someone holds stays as it was" <| fun () ->
            let l = { Worker = 1; Fence = 1L; Until = 100L }
            let key flow item = { Flow = flow; Step = 4; Epoch = 7L; Item = item }
            let write (k: Key) (s: Sink) = snd (Sink.write l k (string k.Item) s)
            let s1 = Sink.empty |> write (key 1 10L) |> write (key 2 20L) |> write (key 1 11L)
            Expect.equal (Sink.ofFlow 1 s1 |> List.map (fun a -> a.Key.Item)) [ 10L; 11L ] "flow 1: its two writes, in the order they landed"
            Expect.equal (Sink.ofFlow 2 s1 |> List.map (fun a -> a.Key.Item)) [ 20L ] "flow 2: its one"
            Expect.equal (Sink.ofFlow 3 s1) [] "a flow that wrote nothing has no chain"
            Expect.equal (s1.Applied |> List.map (fun a -> a.Key.Item)) [ 10L; 20L; 11L ] "all of them, in order"
            let s2 = s1 |> write (key 1 12L)
            Expect.equal (s1.Applied.Length, s2.Applied.Length) (3, 4) "the version that was held did not change when the sink went on"
        testCase "a key is found among thousands of writes, and a repeated one is not written again" <| fun () ->
            let l = { Worker = 1; Fence = 1L; Until = 100L }
            let key i = { Flow = i % 7; Step = i % 13; Epoch = 3L; Item = int64 i }
            let mutable s = Sink.empty
            for i in 0 .. 4999 do s <- snd (Sink.write l (key i) ("v" + string i) s)
            Expect.equal s.Applied.Length 5000 "every key once"
            let v, again = Sink.write l (key 2500) "other" s
            Expect.equal v (Already "v2500") "the first answer is given back"
            Expect.equal again.Applied.Length 5000 "and nothing is written"
            Expect.equal (Sink.ofFlow 3 s |> List.length) (([ 0 .. 4999 ] |> List.filter (fun i -> i % 7 = 3)).Length) "the chain of a flow holds exactly its own writes"
        testCase "the wait doubles and stops at the cap" <| fun () ->
            let p = Retry.standard
            Expect.equal ([ 1; 2; 3; 4; 5; 6 ] |> List.map (Retry.delay p)) [ 200; 400; 800; 1600; 3200; 5000 ] "200 ms, doubled, up to 5 s"
            Expect.equal (Retry.delay p 99) 5000 "a large attempt does not overflow"
    ]

let private lease (fence: int64) : Lease = { Worker = 1; Fence = fence; Until = 1000L }
let private ok : Engine.Behaviour = fun n _ inputs -> Output(n.Kind + "(" + (inputs |> List.map snd |> String.concat ",") + ")")
let private runWith (behave: Engine.Behaviour) (sink: Sink) (items: Item list) : Run = Engine.execute Retry.standard behave (lease 1L) 1 1L sink (Graph.ofItems items) "go"
let private ran (r: Run) : (int * string) list = r.Events |> List.choose (fun e -> match e with Ran(s, p) -> Some(s, p) | _ -> None)

let engine =
    testList "The engine" [
        testCase "the steps run in order, each fed by what came to it, and the effect is written once" <| fun () ->
            let r = runWith ok Sink.empty invoicing
            Expect.equal (ran r) [ 1, "out"; 2, "out"; 3, "out"; 4, "out" ] "the chain"
            Expect.equal (r.Out |> List.last) (4, "out", "erp(invoice(query(go)))") "what travelled"
            Expect.equal (r.Events |> List.last) (Idle(5, "nothing arrived")) "nothing was refused, so the dead letters have nothing"
            Expect.equal (r.Sink.Applied |> List.map (fun a -> a.Key.Step)) [ 4 ] "the ERP was written, once"
            Expect.isFalse r.Over "to its end"
        testCase "a step that fails for a reason that may pass is tried again after a doubling wait, and goes on when it works" <| fun () ->
            let flaky : Engine.Behaviour = fun n k i -> if n.Kind = "erp" && k < 3 then Again "timeout" else ok n k i
            let r = runWith flaky Sink.empty invoicing
            Expect.equal (r.Events |> List.choose (fun e -> match e with Tried(s, k, d, _) -> Some(s, k, d) | _ -> None)) [ 4, 1, 200; 4, 2, 400 ] "two tries, 200 and 400 ms"
            Expect.equal r.WaitedMs 600 "waited"
            Expect.equal (ran r |> List.last) (4, "out") "and then it worked"
            Expect.equal r.Sink.Applied.Length 1 "one write, not one per try"
        testCase "a step that does not work in time is refused: the item goes to the dead letters, with the reason" <| fun () ->
            let down : Engine.Behaviour = fun n k i -> if n.Kind = "erp" then Again "timeout" else ok n k i
            let r = runWith down Sink.empty invoicing
            Expect.equal (r.Events |> List.filter (fun e -> match e with Kept _ -> true | _ -> false)) [ Kept(4, "dead", "timeout (given up after 3 tries)") ] "kept"
            Expect.equal (ran r |> List.last) (5, "") "the dead letters ran"
            Expect.equal (r.Sink.Applied |> List.map (fun a -> a.Key.Step, a.Value)) [ 5, "deadletter(timeout (given up after 3 tries))" ] "the dead letters hold the reason, and the ERP was not written"
        testCase "a refusal with nowhere to go stops the flow" <| fun () ->
            let no : Engine.Behaviour = fun n k i -> if n.Kind = "invoice" then Refused "bad row" else ok n k i
            let r = runWith no Sink.empty invoicing
            Expect.equal (r.Events |> List.last) (Stopped(3, "bad row")) "stopped at the step"
            Expect.isTrue r.Over "over"
            Expect.equal r.Sink.Applied [] "nothing written"
        testCase "a step that chooses a way out starts only what is on that way" <| fun () ->
            let g = [ n 1 "webhook"; n 2 "if"; n 3 "transform"; n 4 "notify"; w 10 1 "out" 2 "in"; w 11 2 "then" 3 "in"; w 12 2 "else" 4 "in" ]
            let pick (way: string) : Engine.Behaviour = fun n k i -> if n.Kind = "if" then Route(way, "x") else ok n k i
            Expect.equal (ran (runWith (pick "then") Sink.empty g)) [ 1, "out"; 2, "then"; 3, "out" ] "then: the transform runs, the notice does not"
            let r = runWith (pick "else") Sink.empty g
            Expect.equal (ran r) [ 1, "out"; 2, "else"; 4, "" ] "else: the other way"
            Expect.equal (r.Events |> List.contains (Idle(3, "nothing arrived"))) true "the step on the way not taken is idle"
        testCase "a join goes on when its quorum has come, and not before" <| fun () ->
            let g = [ n 1 "webhook"; n 2 "transform"; n 3 "transform"; n 4 "join"; n 5 "transform"; w 10 1 "out" 2 "in"; w 11 1 "out" 3 "in"; w 12 2 "out" 4 "in"; w 13 3 "out" 4 "in"; w 14 4 "out" 5 "in" ]
            let r = runWith ok Sink.empty g
            Expect.equal (r.Out |> List.filter (fun (s, _, _) -> s = 4)) [ 4, "out", "transform(go)+transform(go)" ] "both branches joined"
            let waiting = runWith ok Sink.empty (g |> set 4 "quorum" "3")
            Expect.equal (waiting.Events |> List.contains (Idle(4, "2 of 3 branches arrived"))) true "short of the quorum"
            Expect.equal (ran waiting |> List.exists (fun (s, _) -> s = 5)) false "so the step after it did not run"
        testCase "a replay of the same item in the same epoch writes nothing twice; another epoch is another effect" <| fun () ->
            let first = runWith ok Sink.empty invoicing
            let again = runWith ok first.Sink invoicing
            Expect.equal again.Sink.Applied.Length 1 "still one"
            Expect.equal (again.Events |> List.contains (Repeated 4)) true "said so"
            Expect.equal (again.Out |> List.last) (first.Out |> List.last) "the first answer went on"
            let next = Engine.execute Retry.standard ok (lease 1L) 1 2L first.Sink (Graph.ofItems invoicing) "go"
            Expect.equal next.Sink.Applied.Length 2 "the next epoch is a new write"
        testCase "a worker whose lease was taken over writes nothing" <| fun () ->
            let newer = Engine.execute Retry.standard ok (lease 2L) 1 1L Sink.empty (Graph.ofItems invoicing) "go"
            let late = Engine.execute Retry.standard ok (lease 1L) 1 1L newer.Sink (Graph.ofItems invoicing) "go"
            Expect.equal (late.Events |> List.last) (Fenced(4, 2L)) "fenced at the effect"
            Expect.isTrue late.Over "it stops"
            Expect.equal late.Sink newer.Sink "the sink is as the newer worker left it"
        testCase "under lease churn an effect is applied once, by the newest lease, however often it is replayed" <| fun () ->
            // workers ask for the lease at random times and replay the run, and slow ones replay it with leases that ran out long ago
            let mutable seed = 12345L
            let next (below: int) : int =
                seed <- (seed * 1103515245L + 12345L) &&& 0x7fffffffL
                int (seed >>> 8) % below
            let mutable leases = Lease.none
            let mutable sink = Sink.empty
            let mutable old : Lease list = []
            let mutable now = 0L
            let mutable fenced = 0
            let mutable repeated = 0
            for _ in 1 .. 300 do
                now <- now + int64 (next 80)
                let worker = 1 + next 3
                let held =
                    match Lease.take worker now 100L leases with
                    | Ok(l, ls) -> leases <- ls; old <- l :: old; Some l
                    | Error _ -> None
                // a slow worker replays with a lease it was given earlier
                let who = if next 4 = 0 && not old.IsEmpty then Some(List.item (next old.Length) old) else held
                match who with
                | Some l ->
                    let r = Engine.execute Retry.standard ok l 1 1L sink (Graph.ofItems invoicing) "go"
                    sink <- r.Sink
                    if r.Events |> List.exists (fun e -> match e with Fenced _ -> true | _ -> false) then fenced <- fenced + 1
                    if r.Events |> List.contains (Repeated 4) then repeated <- repeated + 1
                | None -> ()
            Expect.equal sink.Applied.Length 1 "one write in all"
            Expect.equal ((List.head sink.Applied).Fence) 1L "by the first lease that got there, and no other was let to write after"
            Expect.isTrue (fenced > 0 && repeated > 0) "the run had replays that were fenced and replays that were repeated"
    ]

/// 2027-01-01 00:00 UTC, a Friday, in minutes since the epoch.
let private t0 : int64 = 29979360L

let triggers =
    let g = Graph.ofItems [ n 1 "webhook"; n 2 "event"; n 3 "deadletter"; n 4 "schedule"; w 10 1 "out" 3 "in"; w 11 2 "out" 3 "in" ] |> fun g -> { g with Nodes = g.Nodes |> List.map (fun x -> if x.Id = 2 then { x with Params = [ "event", "order.*" ] } elif x.Id = 4 then { x with Params = [ "cron", "*/15 * * * *" ] } else x) }
    let raised = Raised { Name = "order.created"; Payload = "{\"id\":7}" }
    testList "Triggers" [
        testCase "a cron line says what is wrong in words, and finds the next minute it fires" <| fun () ->
            let msg (l: string) = match Cron.parse l with Error m -> m | Ok _ -> ""
            Expect.equal (msg "61 * * * *") "minute: 61 is outside 0-59." "out of range"
            Expect.equal (msg "* * * 13 *") "month: 13 is outside 1-12." "month"
            Expect.equal (msg "5-1 * * * *") "minute: the range 5-1 runs backwards." "backwards"
            Expect.isTrue ((msg "x * * * *").Contains "is not a number") "not a number"
            let at (l: string) (after: int64) = match Cron.parse l with Ok c -> Cron.next c after | Error m -> failwith m
            Expect.equal (at "*/15 * * * *" t0) (Some(t0 + 15L)) "every quarter hour"
            Expect.equal (at "0 6 * * 1-5" t0) (Some(t0 + 360L)) "Friday six o'clock"
            Expect.equal (at "0 6 * * 1-5" (t0 + 360L)) (Some(t0 + 3L * 1440L + 360L)) "the next after a Friday is the Monday"
            Expect.equal (at "30 8 1 * *" t0) (Some(t0 + 8L * 60L + 30L)) "the first of the month"
            Expect.equal (at "0 0 30 2 *" t0) None "a day that never comes"
            Expect.equal (at "0 0 * * 7" t0) (Some(t0 + 2L * 1440L)) "7 is Sunday too"
        testCase "the check reads the cron line and the path of a hook" <| fun () ->
            Expect.isTrue (has "outside 0-59" (faults ([ n 1 "schedule" ] |> set 1 "cron" "61 * * * *"))) "cron in words"
            Expect.isTrue (has "starts with a slash" (faults ([ n 1 "webhook" ] |> set 1 "path" "hooks"))) "path"
        testCase "a happening starts the triggers it is for, and only those" <| fun () ->
            Expect.equal (Trigger.startedBy g (Request("/hooks/orders/", "{}"))) [ 1, "{}" ] "a webhook, with or without the last slash"
            Expect.equal (Trigger.startedBy g (Request("/other", "{}"))) [] "another path"
            Expect.equal (Trigger.startedBy g raised) [ 2, "{\"id\":7}" ] "an event by its pattern"
            Expect.equal (Trigger.startedBy g (Raised { Name = "invoice.paid"; Payload = "" })) [] "another event"
            Expect.equal (Trigger.startedBy g (Tick(t0 + 30L))) [ 4, "{\"at\":" + string (t0 + 30L) + "}" ] "the schedule"
            Expect.equal (Trigger.startedBy g (Tick(t0 + 31L))) [] "not in this minute"
        testCase "a run is started by one trigger and the others stay idle, and a thing delivered twice does its effect once" <| fun () ->
            let runs, sink = Trigger.react Retry.standard ok (lease 1L) 1 5L Sink.empty g raised
            Expect.equal runs.Length 1 "one run"
            let r = List.head runs
            Expect.equal (ran r) [ 2, "out"; 3, "" ] "the event trigger ran, and then what it feeds"
            Expect.isTrue (r.Events |> List.exists (fun e -> match e with Idle(1, _) -> true | _ -> false)) "the webhook did not"
            let again, sink2 = Trigger.react Retry.standard ok (lease 1L) 1 5L sink g raised
            Expect.isTrue ((List.head again).Events |> List.contains (Repeated 3)) "the same event again: nothing is done twice"
            Expect.equal sink2.Applied.Length 1 "one write"
        testCase "schedules that came due are found once, as the latest minute, and the journal is read from a cursor" <| fun () ->
            Expect.equal (Trigger.due g t0 (t0 + 50L)) [ 4, t0 + 45L ] "three quarters went by: one run, at the latest"
            Expect.equal (Trigger.due g (t0 + 45L) (t0 + 50L)) [] "nothing new"
            let j = Journal.empty |> Journal.append [ 1 ] { Name = "a"; Payload = "1" } |> Journal.append [ 1 ] { Name = "b"; Payload = "2" }
            let first, cursor = Trigger.drain 0 j
            Expect.equal (first |> List.map (fun o -> o.Name)) [ "a"; "b" ] "all of it the first time"
            let j2 = Journal.append [ 1 ] { Name = "c"; Payload = "3" } j
            Expect.equal (Trigger.drain cursor j2 |> fst |> List.map (fun o -> o.Name)) [ "c" ] "then what is new"
    ]

let history =
    let g = Graph.ofItems invoicing
    testList "History" [
        testCase "a run is kept in the journal of its flow, and found by its epoch" <| fun () ->
            let r1 = Engine.execute Retry.standard ok (lease 1L) 1 1L Sink.empty g "a"
            let r2 = Engine.execute Retry.standard ok (lease 1L) 2 1L Sink.empty g "b"
            let log = History.empty |> History.add 1 1L 100L 1 "a" r1 |> History.add 2 1L 101L 1 "b" r2 |> History.add 1 2L 200L 1 "c" r1
            Expect.equal (History.ofFlow 1 log |> List.map (fun r -> r.Epoch)) [ 2L; 1L ] "the runs of flow 1, latest first, without the run of flow 2"
            Expect.equal (History.find 2 1L log |> Option.map (fun r -> r.Start)) (Some "b") "by epoch"
            Expect.equal (History.outcome (History.find 1 1L log).Value) "ran" "how it went"
            Expect.equal (History.outputOf 2 (History.find 1 1L log).Value) [ "out", "query(a)" ] "what a step put out"
        testCase "a run started again at a step keeps what came before it, and its effect is not done twice" <| fun () ->
            let mutable queries = 0
            let counting : Engine.Behaviour = fun n k inputs -> (if n.Kind = "query" then queries <- queries + 1); ok n k inputs
            let first = Engine.execute Retry.standard counting (lease 1L) 1 1L Sink.empty g "go"
            let record = (History.empty |> History.add 1 1L 0L 1 "go" first |> History.find 1 1L).Value
            Expect.equal queries 1 "the first run asked once"
            let again = History.rerunFrom Retry.standard counting (lease 1L) 1L first.Sink g 3 record
            Expect.equal queries 1 "the query was not asked again: it came before the step"
            Expect.equal (again.Events |> List.choose (fun e -> match e with Pinned s -> Some s | _ -> None)) [ 1; 2 ] "steps 1 and 2 were pinned"
            Expect.equal (ran again |> List.map fst) [ 1; 2; 3; 4 ] "and what came from step 3 on ran"
            Expect.isTrue (again.Events |> List.contains (Repeated 4)) "the ERP had the item already: the first answer came back"
            Expect.equal again.Sink.Applied.Length 1 "one write in all"
        testCase "a pin stands in for a step, to test what comes after it" <| fun () ->
            let r = Engine.executeWith Retry.standard ok (lease 1L) 1 1L Sink.empty g [ 2, "out", "[{\"id\":1}]" ] [] None "go"
            Expect.equal (History.outputOf 3 { Flow = 1; Epoch = 1L; At = 0L; Trigger = 1; Start = ""; Events = r.Events; Out = r.Out; WaitedMs = 0; Waiting = []; Over = false; Number = -1 }) [ "out", "invoice([{\"id\":1}])" ] "step 3 was fed the pin"
    ]

let suites : Test list = [ catalogue; check; plan; doc; ledger; engine; triggers; history ]
