namespace Workflow.Process

/// What is wrong with a process as drawn.
type Problem<'s, 'e> =
    /// no way leads here from the start
    | Unreachable of 's
    /// declared, but no transition takes it
    | Unhandled of 'e
    /// not final, and nothing leaves it
    | DeadEnd of 's
    /// not final, and no final state can be reached from it
    | Trap of 's
    /// a final state that has a way out
    | Leaks of 's
    /// two ways for one state and event that do not exclude each other by role (the first wins)
    | Ambiguous of 's * 'e
    /// a timer raises an event that no transition of its state takes
    | TimerLost of 's * 'e
    /// a transition or timer names a state or event the process does not declare
    | Undeclared of string

/// A process as plain values, for a reader that holds no reference to the types of the process (the editor draws it): names and words only.
type Outline =
    { Name: string
      /// (name, is the start, is final, is frozen), in the order of the data
      States: (string * bool * bool * bool) list
      /// (from, to, event, who may in words, what the button says)
      Edges: (string * string * string * string * string) list
      Problems: string list }

[<RequireQualifiedAccess>]
module Audit =

    let private reach (step: 's -> 's list) (start: 's list) : 's list =
        let rec go (seen: 's list) (todo: 's list) =
            match todo with
            | [] -> seen
            | s :: rest ->
                if List.contains s seen then go seen rest
                else go (s :: seen) (step s @ rest)
        go [] start

    let private disjoint (a: Who<'r>) (b: Who<'r>) : bool =
        match a, b with
        | Roles xs, Roles ys -> not (xs |> List.exists (fun x -> List.contains x ys))
        | _ -> false

    /// Every problem of a process, in a fixed order (states, then events, then pairs).
    let check (p: Process<'s, 'e, 'r, 'x>) : Problem<'s, 'e> list =
        let out (s: 's) = p.Transitions |> List.filter (fun t -> t.From = s) |> List.map (fun t -> t.To)
        let reached = reach out [ p.Start ]
        let undeclared =
            (p.Transitions |> List.collect (fun t -> [ (t.From, t.On); (t.To, t.On) ]) |> List.filter (fun (s, e) -> not (List.contains s p.States) || not (List.contains e p.Events)))
            |> List.map (fun (s, e) -> Undeclared (p.StateName s + "/" + p.EventName e))
            |> List.distinct
        let live = p.States |> List.filter (fun s -> not (List.contains s p.Final))
        let canFinish s = p.Final.IsEmpty || (reach out [ s ] |> List.exists (fun r -> List.contains r p.Final))
        undeclared
        @ (p.States |> List.filter (fun s -> not (List.contains s reached)) |> List.map Unreachable)
        @ (p.Events |> List.filter (fun e -> not (p.Transitions |> List.exists (fun t -> t.On = e))) |> List.map Unhandled)
        @ (live |> List.filter (fun s -> List.isEmpty (out s)) |> List.map DeadEnd)
        @ (live |> List.filter (fun s -> not (List.isEmpty (out s)) && not (canFinish s)) |> List.map Trap)
        @ (p.Final |> List.filter (fun s -> not (List.isEmpty (out s))) |> List.map Leaks)
        @ (p.Transitions
           |> List.indexed
           |> List.collect (fun (i, a) -> p.Transitions |> List.indexed |> List.filter (fun (k, b) -> i <> k && a.From = b.From && a.On = b.On && not (disjoint a.Who b.Who)) |> List.map (fun _ -> Ambiguous (a.From, a.On)))
           |> List.distinct)
        @ (p.Timers |> List.filter (fun t -> not (p.Transitions |> List.exists (fun x -> x.From = t.In && x.On = t.Raise))) |> List.map (fun t -> TimerLost (t.In, t.Raise)))

    /// A problem in words.
    let say (p: Process<'s, 'e, 'r, 'x>) (problem: Problem<'s, 'e>) : string =
        match problem with
        | Unreachable s -> "State '" + p.StateName s + "' cannot be reached from the start."
        | Unhandled e -> "Event '" + p.EventName e + "' is declared but no transition takes it."
        | DeadEnd s -> "State '" + p.StateName s + "' is not final and nothing leaves it."
        | Trap s -> "From state '" + p.StateName s + "' no final state can be reached."
        | Leaks s -> "Final state '" + p.StateName s + "' has a way out."
        | Ambiguous(s, e) -> "In '" + p.StateName s + "' two transitions take '" + p.EventName e + "' for the same people; the first wins."
        | TimerLost(s, e) -> "A timer in '" + p.StateName s + "' raises '" + p.EventName e + "', which that state does not take."
        | Undeclared what -> "'" + what + "' is not declared in States and Events."

    /// What the editor draws: the edges of the graph of states, as (from, to, label), in the order of the data.
    let edges (p: Process<'s, 'e, 'r, 'x>) : (string * string * string) list =
        p.Transitions |> List.map (fun t -> (p.StateName t.From, p.StateName t.To, p.EventName t.On))

    /// Every problem of a process, in words.
    let problems (p: Process<'s, 'e, 'r, 'x>) : string list = check p |> List.map (say p)

    /// The process as plain values: what the editor draws and what a dry run starts from.  There is no text form of a process: it holds functions (the names, the conditions), so a reader asks for the outline.
    let outline (p: Process<'s, 'e, 'r, 'x>) : Outline =
        { Name = p.Name
          States = p.States |> List.map (fun s -> (p.StateName s, s = p.Start, List.contains s p.Final, Process.frozen p s))
          Edges = p.Transitions |> List.map (fun t -> (p.StateName t.From, p.StateName t.To, p.EventName t.On, Process.said p t.Who, t.Says))
          Problems = problems p }
