namespace Workflow.Process

/// Who does it: a person (`Id`) with the roles they hold (of the application's `Policy`, FSharp.Wasm.Accounts), or the system itself (a timer), which no role check stops.
type Actor<'r> = { Id: string; Roles: 'r list; System: bool }

module Actor =
    let person (id: string) (roles: 'r list) : Actor<'r> = { Id = id; Roles = roles; System = false }
    let system : Actor<'r> = { Id = "system"; Roles = []; System = true }

/// Who may take a step: anyone, a person with one of the roles, or a person who meets a condition that says itself in words ("not the author").
type Who<'r> =
    | Anyone
    | Roles of 'r list
    | Condition of string * (Actor<'r> -> bool)

/// One way from a state to another: the event that takes it, who may, what it does (the effects, as data the host carries out) and what its button says.
type Transition<'s, 'e, 'r, 'x> = { From: 's; On: 'e; To: 's; Who: Who<'r>; Effects: 'x list; Says: string }

/// A due date: `After` milliseconds in state `In` the system raises `Raise`.
type Timer<'s, 'e> = { In: 's; After: int64; Raise: 'e }

/// A process: the whole of it is data, so that a page, an editor and a check read the same thing.  The names are what the words of a refusal and the journal use.
type Process<'s, 'e, 'r, 'x when 's: equality and 'e: equality and 'r: equality> =
    { Name: string
      States: 's list
      Events: 'e list
      Start: 's
      Final: 's list
      /// states in which the record is frozen: the host refuses every change of the data there (the budget cycle: all but draft)
      Frozen: 's list
      Transitions: Transition<'s, 'e, 'r, 'x> list
      Timers: Timer<'s, 'e> list
      /// what a refusal says when the process has a better sentence than the generic one: (state, Some event) for an event that cannot be done there, (state, None) for a final state
      Reasons: ('s * 'e option * string) list
      /// who may take back the last step (the person who took it always may)
      Undo: Who<'r>
      StateName: 's -> string
      EventName: 'e -> string
      RoleName: 'r -> string
      EffectName: 'x -> string }

type RefusalKind =
    /// the process has ended in a final state
    | Ended
    /// no transition from this state on this event
    | NoWay
    /// there is one, but not for this person
    | NotYou
    /// nothing to take back
    | NothingToUndo
    /// the journal names a state the process does not know
    | Unknown

/// A refusal says what is wrong in words, so that a page shows it as it is.
type Refusal = { Kind: RefusalKind; Words: string }

/// What a button of a page is: the event, where it leads, what it says, and whether this person may press it (or why not).
type Button<'s, 'e, 'x> = { Event: 'e; To: 's; Says: string; Effects: 'x list; Verdict: Result<unit, Refusal> }

[<RequireQualifiedAccess>]
module Process =

    let private refuse (kind: RefusalKind) (words: string) : Refusal = { Kind = kind; Words = words }

    let private joinWords (xs: string list) : string = String.concat " or " xs

    let private meets (actor: Actor<'r>) (who: Who<'r>) : bool =
        actor.System
        || (match who with
            | Anyone -> true
            | Roles rs -> rs |> List.exists (fun r -> List.contains r actor.Roles)
            | Condition(_, ok) -> ok actor)

    /// Who may, in words: "anyone", "the author or an admin", or the words of a condition.
    let said (p: Process<'s, 'e, 'r, 'x>) (who: Who<'r>) : string =
        match who with
        | Anyone -> "anyone"
        | Roles rs -> joinWords (rs |> List.map p.RoleName)
        | Condition(words, _) -> words

    let frozen (p: Process<'s, 'e, 'r, 'x>) (s: 's) : bool = List.contains s p.Frozen

    let private reason (p: Process<'s, 'e, 'r, 'x>) (s: 's) (e: 'e option) (generic: string) : string =
        p.Reasons |> List.tryPick (fun (rs, re, words) -> if rs = s && re = e then Some words else None) |> Option.defaultValue generic

    let isFinal (p: Process<'s, 'e, 'r, 'x>) (s: 's) : bool = List.contains s p.Final

    /// The transitions that leave a state.
    let from (p: Process<'s, 'e, 'r, 'x>) (s: 's) : Transition<'s, 'e, 'r, 'x> list = p.Transitions |> List.filter (fun t -> t.From = s)

    /// Can this person take this transition: Ok, or the refusal that says who may.
    let allowed (p: Process<'s, 'e, 'r, 'x>) (actor: Actor<'r>) (t: Transition<'s, 'e, 'r, 'x>) : Result<unit, Refusal> =
        if meets actor t.Who then Ok ()
        else Error (refuse NotYou ("'" + p.EventName t.On + "' in '" + p.StateName t.From + "' may be done by " + said p t.Who + "; " + actor.Id + " may not."))

    /// One step: the new state and the effects, or the refusal.  Among transitions of one state and event the first the actor may take wins, so an order is a priority.
    let step (p: Process<'s, 'e, 'r, 'x>) (state: 's) (event: 'e) (actor: Actor<'r>) : Result<'s * 'x list, Refusal> =
        if isFinal p state then Error (refuse Ended (reason p state None ("The process '" + p.Name + "' has ended in '" + p.StateName state + "'.")))
        else
            match from p state |> List.filter (fun t -> t.On = event) with
            | [] -> Error (refuse NoWay (reason p state (Some event) ("'" + p.EventName event + "' is not possible in '" + p.StateName state + "'.")))
            | ts ->
                match ts |> List.tryFind (fun t -> Result.isOk (allowed p actor t)) with
                | Some t -> Ok (t.To, t.Effects)
                | None -> allowed p actor (List.head ts) |> Result.map (fun () -> (state, []))

    /// What a person may do next from a state: every way out, with the verdict, in the order of the data.  The buttons of a page are these; a disabled one carries its words.
    let buttons (p: Process<'s, 'e, 'r, 'x>) (state: 's) (actor: Actor<'r>) : Button<'s, 'e, 'x> list =
        if isFinal p state then []
        else
            from p state
            |> List.map (fun t -> { Event = t.On; To = t.To; Says = t.Says; Effects = t.Effects; Verdict = allowed p actor t })

    /// Only the buttons this person may press.
    let next (p: Process<'s, 'e, 'r, 'x>) (state: 's) (actor: Actor<'r>) : Button<'s, 'e, 'x> list =
        buttons p state actor |> List.filter (fun o -> Result.isOk o.Verdict)

    /// Whether a person may take back a step taken by `author`.
    let mayUndo (p: Process<'s, 'e, 'r, 'x>) (actor: Actor<'r>) (author: string) : Result<unit, Refusal> =
        if actor.Id = author || meets actor p.Undo then Ok ()
        else Error (refuse NotYou ("Only " + author + " or " + said p p.Undo + " may take that step back."))

    let refusalNothingToUndo : Refusal = refuse NothingToUndo "There is nothing to take back."
    let refusalUnknown (what: string) : Refusal = refuse Unknown ("The history names '" + what + "', which the process does not know.")
