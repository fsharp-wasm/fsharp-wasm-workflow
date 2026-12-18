module Workflow.Tests.Tests

open FSharp.Wasm.Edit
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

let suites : Test list = [ catalogue; check; plan; doc ]
