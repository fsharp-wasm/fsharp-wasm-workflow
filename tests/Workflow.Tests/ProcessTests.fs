module Workflow.Tests.ProcessTests

open FSharp.Wasm.Persist
open Wasmecto
open Workflow.Process

// The budget cycle of the accounting forecast, as data: the shape the three consumers share.
type St = Draft | InReview | Approved | Locked | Orphan
type Ev = Submit | Approve | Reject | Lock | Expire | Unused
type Role = Author | Approver | Admin
type Fx = Notify of string | StartFlow of string

let private names = [ Draft, "draft"; InReview, "in review"; Approved, "approved"; Locked, "locked"; Orphan, "orphan" ]
let private events = [ Submit, "submit"; Approve, "approve"; Reject, "reject"; Lock, "lock"; Expire, "expire"; Unused, "unused" ]
let private roleName r = match r with Author -> "the author" | Approver -> "an approver" | Admin -> "an admin"
let private effectName fx = match fx with Notify w -> "notify:" + w | StartFlow f -> "flow:" + f
let private t from on to' who fx says : Transition<St, Ev, Role, Fx> = { From = from; On = on; To = to'; Who = who; Effects = fx; Says = says }

let budget : Process<St, Ev, Role, Fx> =
    { Name = "budget"
      States = [ Draft; InReview; Approved; Locked ]
      Events = [ Submit; Approve; Reject; Lock; Expire ]
      Start = Draft
      Final = [ Locked ]
      Frozen = [ Approved; Locked ]
      Transitions =
        [ t Draft Submit InReview (Roles [ Author; Admin ]) [ Notify "approver" ] "Send for review"
          t InReview Approve Approved (Condition("someone other than the author", fun a -> not (List.contains Author a.Roles) && List.contains Approver a.Roles)) [ StartFlow "publish-budget" ] "Approve"
          t InReview Reject Draft (Roles [ Approver ]) [ Notify "author" ] "Send back"
          t Approved Lock Locked (Roles [ Admin ]) [] "Lock the year"
          t Approved Expire Draft Anyone [] "Reopen" ]
      Timers = [ { In = InReview; After = 7L * 86_400_000L; Raise = Reject } ]
      Undo = Roles [ Admin ]
      StateName = fun s -> names |> List.find (fun (x, _) -> x = s) |> snd
      EventName = fun e -> events |> List.find (fun (x, _) -> x = e) |> snd
      RoleName = roleName
      EffectName = effectName }

let private ann = Actor.person "ann" [ Author ]
let private bob = Actor.person "bob" [ Approver ]
let private root = Actor.person "root" [ Admin ]
let private day = 86_400_000L

let private run (j: Journal<Fact>) (id: string) (e: Ev) (who: Actor<Role>) (at: int64) : Journal<Fact> =
    match Case.apply budget "b1" id e who at j with
    | Ok o -> o.Journal
    | Error r -> failwith r.Words

let private begun = (Case.openCase budget "b1" "open" "ann" 0L Journal.empty).Journal
let private stateOf j = match Case.state budget "b1" j with Some (Ok s) -> s | _ -> failwith "no state"

let step : Test =
    testList "process: step" [
        testCase "an allowed step gives the new state and its effects" <| fun () ->
            Expect.equal (Process.step budget Draft Submit ann) (Ok (InReview, [ Notify "approver" ])) "submit"
        testCase "a refusal says in words who may" <| fun () ->
            match Process.step budget Draft Submit bob with
            | Error r ->
                Expect.equal r.Kind NotYou "kind"
                Expect.equal r.Words "'submit' in 'draft' may be done by the author or an admin; bob may not." "words"
            | Ok _ -> failwith "bob may not submit"
        testCase "an event that no transition takes from this state is refused with the state named" <| fun () ->
            match Process.step budget Draft Approve bob with
            | Error r -> Expect.equal (r.Kind, r.Words) (NoWay, "'approve' is not possible in 'draft'.") "no way"
            | Ok _ -> failwith "refused"
        testCase "a condition is a rule in words: the author cannot approve their own budget" <| fun () ->
            let both = Actor.person "ann" [ Author; Approver ]
            Expect.equal (Result.isError (Process.step budget InReview Approve both)) true "author and approver"
            Expect.equal (Result.isOk (Process.step budget InReview Approve bob)) true "someone else"
            match Process.step budget InReview Approve both with
            | Error r -> Expect.equal r.Words "'approve' in 'in review' may be done by someone other than the author; ann may not." "words"
            | Ok _ -> failwith "refused"
        testCase "nothing leaves a final state" <| fun () ->
            match Process.step budget Locked Lock root with
            | Error r -> Expect.equal r.Kind Ended "ended"
            | Ok _ -> failwith "ended"
        testCase "the system passes the role checks (a timer is no person)" <| fun () ->
            Expect.equal (Result.isOk (Process.step budget InReview Reject Actor.system)) true "system"
        testCase "the buttons of a page are a function of the same data: all ways out with a verdict, and only those allowed" <| fun () ->
            let all = Process.buttons budget InReview ann
            Expect.equal (all |> List.map (fun b -> b.Says)) [ "Approve"; "Send back" ] "ways out"
            Expect.equal (all |> List.map (fun b -> Result.isOk b.Verdict)) [ false; false ] "ann may do neither"
            Expect.equal (Process.next budget InReview bob |> List.map (fun b -> b.Event)) [ Approve; Reject ] "bob may both"
            Expect.equal (Process.next budget Locked root) [] "none when ended"
    ]

let journal : Test =
    testList "process: the journal" [
        testCase "a case is replayed from its facts, with who and when" <| fun () ->
            let j = run (run begun "k1" Submit ann 10L) "k2" Approve bob 20L
            Expect.equal (stateOf j) Approved "state"
            Expect.equal (Case.history budget "b1" j |> List.map (fun f -> (f.Kind, f.Event, f.By, f.At))) [ (Opened, "", "ann", 0L); (Stepped, "submit", "ann", 10L); (Stepped, "approve", "bob", 20L) ] "who and when"
            Expect.equal (Case.facts budget "b1" j |> List.map (fun f -> f.Effects)) [ []; [ "notify:approver" ]; [ "flow:publish-budget" ] ] "effects named"
        testCase "the same key twice is once: nothing is appended and the call says it was a repeat" <| fun () ->
            let j = run begun "k1" Submit ann 10L
            match Case.apply budget "b1" "k1" Submit ann 11L j with
            | Ok o -> Expect.equal (o.Repeat, Journal.count o.Journal, o.Effects) (true, Journal.count j, []) "repeat"
            | Error r -> failwith r.Words
        testCase "a refused step leaves the journal as it was" <| fun () ->
            match Case.apply budget "b1" "k9" Approve bob 5L begun with
            | Error r -> Expect.equal r.Kind NoWay "refused"
            | Ok _ -> failwith "refused"
        testCase "undo takes the last step back, by its author or an admin, and is a fact of its own" <| fun () ->
            let j = run (run begun "k1" Submit ann 10L) "k2" Approve bob 20L
            Expect.equal (Result.isError (Case.undo budget "b1" "u0" ann 30L j)) true "ann did not take the last step"
            match Case.undo budget "b1" "u1" bob 30L j with
            | Ok o ->
                Expect.equal (stateOf o.Journal, Journal.count o.Journal) (InReview, Journal.count j + 1) "state and nothing deleted"
                Expect.equal (Case.history budget "b1" o.Journal |> List.map (fun f -> f.Event)) [ ""; "submit" ] "history without the undone step"
                // the step before can be taken back too, and then there is nothing left to take back
                match Case.undo budget "b1" "u2" root 31L o.Journal with
                | Ok o2 ->
                    Expect.equal (stateOf o2.Journal) Draft "back at the start"
                    Expect.equal (Case.undo budget "b1" "u3" root 32L o2.Journal |> Result.isError) true "nothing to take back"
                | Error r -> failwith r.Words
            | Error r -> failwith r.Words
        testCase "cases of one process and of two processes share one journal without meeting" <| fun () ->
            let j = (Case.openCase budget "b2" "open" "ann" 1L begun).Journal
            Expect.equal (Case.state budget "b2" j |> Option.map Result.isOk) (Some true) "second case"
            Expect.equal (Case.facts budget "b1" j |> List.length) 1 "first case untouched"
            Expect.equal (Case.state budget "nobody" j) None "not begun"
        testCase "a note goes with the fact (the scenario of an approval)" <| fun () ->
            match Case.applyWith budget "b1" "n1" "Base case" Submit ann 1L begun with
            | Ok o -> Expect.equal ((Case.facts budget "b1" o.Journal |> List.last).Note) "Base case" "note"
            | Error r -> failwith r.Words
        testCase "the journal is a value: a snapshot taken before a step does not change" <| fun () ->
            let before = begun
            let _ = run before "k1" Submit ann 10L
            Expect.equal (stateOf before) Draft "frozen"
    ]

let timers : Test =
    testList "process: timers" [
        testCase "a due date raises its event once, as the system" <| fun () ->
            let j = run begun "k1" Submit ann 0L
            Expect.equal (Case.due budget "b1" (6L * day) j) None "not yet"
            Expect.equal (Case.due budget "b1" (7L * day) j) (Some Reject) "due"
            match Case.tick budget "b1" (7L * day) j with
            | Some (Ok o) ->
                Expect.equal (stateOf o.Journal) Draft "sent back"
                Expect.equal ((Case.history budget "b1" o.Journal |> List.last).By) "system" "by the system"
            | _ -> failwith "tick"
        testCase "nothing is due outside the state of the timer" <| fun () ->
            Expect.equal (Case.due budget "b1" (99L * day) begun) None "draft has no timer"
    ]

let reacting : Test =
    testList "process: reacting to the journal" [
        testCase "a reader that has seen the first n facts is given the rest, and filters by what it reacts to" <| fun () ->
            let j = run (run begun "k1" Submit ann 10L) "k2" Approve bob 20L
            let seen = 2
            let fresh = Journal.since seen j
            Expect.equal (fresh |> Array.map (fun f -> f.To)) [| "approved" |] "what is new"
            Expect.equal (Reaction.matching { Process = Some "budget"; Event = Some "approve"; To = None } (Journal.toArray j) |> Array.length) 1 "a trigger"
            Expect.equal (Reaction.occurrence (Journal.toArray j).[2]) ("budget.approve", "{\"case\":\"b1\",\"from\":\"in review\",\"to\":\"approved\",\"by\":\"bob\",\"at\":20,\"key\":\"k2\",\"note\":\"\"}") "as an event of the flow engine"
    ]

let audit : Test =
    testList "process: audit" [
        testCase "the budget cycle is clean" <| fun () ->
            Expect.equal (Audit.check budget) [] "no problems"
        testCase "a state nobody reaches, an event nobody handles, a dead end, a trap and a lost timer are found and said" <| fun () ->
            let bad = { budget with States = Orphan :: budget.States; Events = Unused :: budget.Events }
            let ps = Audit.check bad
            Expect.equal ps [ Unreachable Orphan; Unhandled Unused; DeadEnd Orphan ] "orphan and unused"
            Expect.equal (Audit.say bad (Unreachable Orphan)) "State 'orphan' cannot be reached from the start." "words"
            let trap = { budget with Transitions = budget.Transitions |> List.filter (fun x -> x.On <> Lock); Final = [ Locked ] }
            Expect.equal (Audit.check trap |> List.contains (Trap Approved)) true "approved cannot reach locked any more"
            let lost = { budget with Timers = [ { In = Draft; After = 1L; Raise = Approve } ] }
            Expect.equal (Audit.check lost) [ TimerLost (Draft, Approve) ] "timer"
        testCase "two ways for the same people are ambiguous, for different roles they are not" <| fun () ->
            let dup = { budget with Transitions = t Draft Submit Approved Anyone [] "Skip" :: budget.Transitions }
            Expect.equal (Audit.check dup |> List.contains (Ambiguous (Draft, Submit))) true "ambiguous"
            let split = { budget with Transitions = t Draft Submit Approved (Roles [ Approver ]) [] "Skip" :: budget.Transitions |> List.map (fun x -> if x.From = Draft && x.On = Submit && x.To = InReview then { x with Who = Roles [ Author ] } else x) }
            Expect.equal (Audit.check split |> List.contains (Ambiguous (Draft, Submit))) false "disjoint roles"
        testCase "the editor gets the edges as names" <| fun () ->
            Expect.equal (Audit.edges budget |> List.head) ("draft", "in review", "submit") "first edge"
    ]

// Characterisation of the forecast's budget cycle (fsharp-wasm-accounting src/Forecast/Cycle.fs, develop b4eb339, per its session 2027-01-01): Stage Draft|InReview|Approved, Move Submit|Approve|Return.
// No identities there: "approver" is a switch of the device, so the actor is either a plain user or an approver.  Submit is also refused while the forecast has check problems: that is data,
// so the host refuses it before it asks the process (see docs/process.md, "What it is not").  "Locked" is Stage <> Draft, not a state of its own.
type Stage = SDraft | SReview | SApproved
type Move = MSubmit | MApprove | MReturn
type Rl = User | ApproverRole

let private cycle : Process<Stage, Move, Rl, unit> =
    let tr from on to' who : Transition<Stage, Move, Rl, unit> = { From = from; On = on; To = to'; Who = who; Effects = []; Says = "" }
    { Name = "forecast-budget"
      States = [ SDraft; SReview; SApproved ]
      Events = [ MSubmit; MApprove; MReturn ]
      Start = SDraft
      Final = []
      Frozen = [ SReview; SApproved ]
      Transitions =
        [ tr SDraft MSubmit SReview Anyone
          tr SReview MApprove SApproved (Roles [ ApproverRole ])
          tr SReview MReturn SDraft Anyone
          tr SApproved MReturn SDraft (Roles [ ApproverRole ]) ]
      Timers = []
      Undo = Roles []
      StateName = fun s -> match s with SDraft -> "draft" | SReview -> "in review" | SApproved -> "approved"
      EventName = fun e -> match e with MSubmit -> "submit" | MApprove -> "approve" | MReturn -> "return"
      RoleName = fun r -> match r with User -> "a user" | ApproverRole -> "an approver"
      EffectName = fun () -> "" }

let budgetCycle : Test =
    testList "process: the forecast's budget cycle, characterised" [
        testCase "every stage, move and person gives what Cycle.fs gives, and the audit finds nothing" <| fun () ->
            let who = [ ("user", Actor.person "u" [ User ]); ("approver", Actor.person "a" [ User; ApproverRole ]) ]
            // (stage, move, may a plain user, may an approver) -> the stage after; None = refused
            let table =
                [ (SDraft, MSubmit, Some SReview, Some SReview); (SDraft, MApprove, None, None); (SDraft, MReturn, None, None)
                  (SReview, MSubmit, None, None); (SReview, MApprove, None, Some SApproved); (SReview, MReturn, Some SDraft, Some SDraft)
                  (SApproved, MSubmit, None, None); (SApproved, MApprove, None, None); (SApproved, MReturn, None, Some SDraft) ]
            for (st, mv, asUser, asApprover) in table do
                let got a = Process.step cycle st mv a |> Result.toOption |> Option.map fst
                Expect.equal (got (snd who.[0])) asUser ("user: " + string st + " " + string mv)
                Expect.equal (got (snd who.[1])) asApprover ("approver: " + string st + " " + string mv)
            Expect.equal (Audit.check cycle) [] "clean"
            Expect.equal ([ SDraft; SReview; SApproved ] |> List.map (Process.frozen cycle)) [ false; true; true ] "locked = not draft"
        testCase "an author who is also an approver can approve their own budget, as today (a difference to budget above: a decision for the merge)" <| fun () ->
            Expect.equal (Result.isOk (Process.step cycle SReview MApprove (Actor.person "ann" [ User; ApproverRole ]))) true "as today"
    ]

let suites : Test list = [ step; journal; timers; reacting; audit; budgetCycle ]
