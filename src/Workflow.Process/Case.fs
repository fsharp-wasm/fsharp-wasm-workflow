namespace Workflow.Process

open FSharp.Wasm.Persist

/// What a fact of the journal says happened.
type FactKind =
    /// a case began (in the start state)
    | Opened
    /// an event took a step
    | Stepped
    /// the last step was taken back
    | Undone

/// One line of the one journal, in words and numbers only, so that every process (and whatever reacts to one) shares a single `Journal<Fact>`.
/// `Key` is the idempotence key: the same key twice is the same fact once.  `At` is the time the caller gave (Unix milliseconds); the library never reads a clock.
type Fact =
    { Process: string
      Case: string
      Key: string
      Kind: FactKind
      Event: string
      From: string
      To: string
      By: string
      At: int64
      /// free text that goes with the fact (a comment, the scenario a budget was approved in)
      Note: string
      Effects: string list }

/// What a call changed: the journal, the state the case is in now, the effects to carry out, and whether the call was a repeat of a key already seen (nothing changed then).
type Outcome<'s, 'x> = { Journal: Journal<Fact>; State: 's; Effects: 'x list; Repeat: bool }

/// A case is one run of a process, named by text (an order number, a budget id).  Its facts sit on the shared journal under a key made of the process name and the case.
[<RequireQualifiedAccess>]
module Case =

    /// The journal key of a case: FNV-1a of "process/case".  Two cases may share a key (a hash); the facts carry the names, and every read below filters on them.
    let key (proc: string) (case: string) : int =
        let mutable h = 2166136261u
        for c in proc + "/" + case do
            h <- (h ^^^ uint32 c) * 16777619u
        int h

    let private fact (p: Process<'s, 'e, 'r, 'x>) (case: string) (idem: string) (kind: FactKind) (ev: string) (from: string) (to': string) (by: string) (at: int64) (note: string) (fx: string list) : Fact =
        { Process = p.Name; Case = case; Key = idem; Kind = kind; Event = ev; From = from; To = to'; By = by; At = at; Note = note; Effects = fx }

    /// The facts of a case, oldest first.
    let facts (p: Process<'s, 'e, 'r, 'x>) (case: string) (j: Journal<Fact>) : Fact list =
        Journal.chain (key p.Name case) j
        |> List.filter (fun f -> f.Process = p.Name && f.Case = case)
        |> List.rev

    /// The states the case went through that still count: an `Opened` or a `Stepped` puts one on, an `Undone` takes the last off.  The head is where the case is.
    let private path (fs: Fact list) : string list =
        fs |> List.fold (fun st f -> match f.Kind with Undone -> (match st with _ :: rest -> rest | [] -> []) | _ -> f.To :: st) []

    let private stateOfName (p: Process<'s, 'e, 'r, 'x>) (name: string) : Result<'s, Refusal> =
        match p.States |> List.tryFind (fun s -> p.StateName s = name) with
        | Some s -> Ok s
        | None -> Error (Process.refusalUnknown name)

    /// Replay: the state a case is in, from its facts alone.  A case without facts is not begun: `None`.
    let state (p: Process<'s, 'e, 'r, 'x>) (case: string) (j: Journal<Fact>) : Result<'s, Refusal> option =
        match path (facts p case j) with
        | [] -> None
        | name :: _ -> Some (stateOfName p name)

    /// The facts that still count (what was taken back is left out together with the undo): who did what and when.
    let history (p: Process<'s, 'e, 'r, 'x>) (case: string) (j: Journal<Fact>) : Fact list =
        facts p case j
        |> List.fold (fun st f -> match f.Kind with Undone -> (match st with _ :: rest -> rest | [] -> []) | _ -> f :: st) []
        |> List.rev

    let private seen (p: Process<'s, 'e, 'r, 'x>) (case: string) (idem: string) (j: Journal<Fact>) : bool =
        facts p case j |> List.exists (fun f -> f.Key = idem)

    /// Begin a case in the start state.  Beginning twice with the same key is one case.
    let openCase (p: Process<'s, 'e, 'r, 'x>) (case: string) (idem: string) (by: string) (at: int64) (j: Journal<Fact>) : Outcome<'s, 'x> =
        if seen p case idem j || not (List.isEmpty (facts p case j)) then { Journal = j; State = p.Start; Effects = []; Repeat = true }
        else
            let s = p.StateName p.Start
            { Journal = Journal.append [ key p.Name case ] (fact p case idem Opened "" "" s by at "" []) j; State = p.Start; Effects = []; Repeat = false }

    /// Take an event.  The step is `Process.step`; if it is Ok the fact goes on the journal, with who and when.  The same `idem` again changes nothing and says so (`Repeat`).
    let applyWith (p: Process<'s, 'e, 'r, 'x>) (case: string) (idem: string) (note: string) (event: 'e) (actor: Actor<'r>) (at: int64) (j: Journal<Fact>) : Result<Outcome<'s, 'x>, Refusal> =
        match state p case j with
        | None -> Error (Process.refusalUnknown ("case " + case))
        | Some (Error r) -> Error r
        | Some (Ok now) ->
            if seen p case idem j then Ok { Journal = j; State = now; Effects = []; Repeat = true }
            else
                Process.step p now event actor
                |> Result.map (fun (next, fx) ->
                    let f = fact p case idem Stepped (p.EventName event) (p.StateName now) (p.StateName next) actor.Id at note (List.map p.EffectName fx)
                    { Journal = Journal.append [ key p.Name case ] f j; State = next; Effects = fx; Repeat = false })

    /// `applyWith` without a note.
    let apply (p: Process<'s, 'e, 'r, 'x>) (case: string) (idem: string) (event: 'e) (actor: Actor<'r>) (at: int64) (j: Journal<Fact>) : Result<Outcome<'s, 'x>, Refusal> =
        applyWith p case idem "" event actor at j

    /// Take back the last step that counts: who did it, or whoever `Undo` of the process names.  It is a fact of its own (nothing is deleted); the effects of the step are the host's to compensate.
    let undo (p: Process<'s, 'e, 'r, 'x>) (case: string) (idem: string) (actor: Actor<'r>) (at: int64) (j: Journal<Fact>) : Result<Outcome<'s, 'x>, Refusal> =
        match state p case j, List.rev (history p case j) with
        | None, _ -> Error (Process.refusalUnknown ("case " + case))
        | Some (Error r), _ -> Error r
        | Some (Ok now), last :: _ when last.Kind = Stepped ->
            if seen p case idem j then Ok { Journal = j; State = now; Effects = []; Repeat = true }
            else
                Process.mayUndo p actor last.By
                |> Result.bind (fun () -> stateOfName p last.From)
                |> Result.map (fun before ->
                    let f = fact p case idem Undone last.Event last.To last.From actor.Id at "" []
                    { Journal = Journal.append [ key p.Name case ] f j; State = before; Effects = []; Repeat = false })
        | _ -> Error Process.refusalNothingToUndo

    /// The event a timer has made due: the case has been in its state for the time of a timer of the process.  Nothing when the case is not begun or no timer is due.
    let due (p: Process<'s, 'e, 'r, 'x>) (case: string) (now: int64) (j: Journal<Fact>) : 'e option =
        match state p case j, List.rev (facts p case j) with
        | Some (Ok s), entered :: _ ->
            p.Timers |> List.tryFind (fun t -> t.In = s && now >= entered.At + t.After) |> Option.map (fun t -> t.Raise)
        | _ -> None

    /// Raise what is due, as the system.  The key names the event and the moment the state was entered, so a tick that runs twice (two hosts, a restart) changes nothing the second time.
    let tick (p: Process<'s, 'e, 'r, 'x>) (case: string) (now: int64) (j: Journal<Fact>) : Result<Outcome<'s, 'x>, Refusal> option =
        match due p case now j, List.rev (facts p case j) with
        | Some ev, _ :: _ -> Some (apply p case ("timer:" + p.EventName ev + "@" + string (List.length (facts p case j))) ev Actor.system now j)
        | _ -> None

    /// The buttons of a case: `Process.buttons` for the state it is in (none while it is not begun).
    let buttons (p: Process<'s, 'e, 'r, 'x>) (case: string) (actor: Actor<'r>) (j: Journal<Fact>) : Button<'s, 'e, 'x> list =
        match state p case j with
        | Some (Ok s) -> Process.buttons p s actor
        | _ -> []
