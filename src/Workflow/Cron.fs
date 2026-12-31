namespace Workflow

/// A cron line as a value: for each of the five fields the numbers it allows.  Time is whole minutes since 1970-01-01 00:00 UTC, so that a schedule is the same on a server, on the edge and in a
/// browser, whatever the clock's zone is (a flow that must run at six in Berlin says so in its own hours, the host does not guess).
type Cron =
    { Minutes: int list
      Hours: int list
      Days: int list
      Months: int list
      Weekdays: int list
      /// "every day of the month" and "every weekday" were written as `*`: when both are restricted, a day matches if either does (the rule of cron since Vixie)
      AnyDay: bool
      AnyWeekday: bool }

module Cron =

    // (name, lowest, highest) of the fields, in the order they are written
    let private fieldsOf : (string * int * int) list =
        [ "minute", 0, 59; "hour", 0, 23; "day of the month", 1, 31; "month", 1, 12; "weekday", 0, 7 ]

    // A hand scan, not s.Split([| ' '; '\t' |], RemoveEmptyEntries): the compiler does not compile that overload yet (fsharp-wasm#80); the natural form returns when it does.
    let private words (s: string) : string list =
        let flush (word: string) (acc: string list) : string list = if word = "" then acc else word :: acc
        let last, found = s |> Seq.fold (fun (word, acc) c -> if c = ' ' || c = '\t' then "", flush word acc else word + string c, acc) ("", [])
        List.rev (flush last found)

    let private number (s: string) : int option =
        if s.Length > 0 && s.Length <= 4 && s |> Seq.forall (fun c -> c >= '0' && c <= '9') then Some(int s) else None

    /// One part of a list (`*`, `*/5`, `3`, `1-5`, `10-30/5`) as the numbers it stands for, or the reason it does not.
    let private part (name: string) (lo: int) (hi: int) (s: string) : Result<int list, string> =
        let range, step =
            match s.Split('/') with
            | [| r |] -> r, Some 1
            | [| r; k |] -> r, number k
            | _ -> s, None
        let bounds =
            match range.Split('-') with
            | [| "*" |] -> Some(lo, hi)
            | [| a |] -> number a |> Option.map (fun x -> x, (if step = Some 1 && not (s.Contains "/") then x else hi))
            | [| a; b |] -> (match number a, number b with Some x, Some y -> Some(x, y) | _ -> None)
            | _ -> None
        match bounds, step with
        | None, _ -> Error(name + ": \"" + s + "\" is not a number, a range like 1-5, or a step like */5.")
        | _, None | _, Some 0 -> Error(name + ": the step in \"" + s + "\" must be a whole number above zero.")
        | Some(a, b), Some k ->
            if a < lo || a > hi then Error(name + ": " + string a + " is outside " + string lo + "-" + string hi + ".")
            elif b < lo || b > hi then Error(name + ": " + string b + " is outside " + string lo + "-" + string hi + ".")
            elif a > b then Error(name + ": the range " + range + " runs backwards.")
            else Ok [ for x in a .. k .. b -> x ]

    let private field (name: string, lo: int, hi: int) (s: string) : Result<int list, string> =
        s.Split(',')
        |> List.ofArray
        |> List.fold (fun acc p ->
            match acc, part name lo hi p with
            | Ok xs, Ok ys -> Ok(xs @ ys)
            | Error e, _ | _, Error e -> Error e) (Ok [])
        |> Result.map (fun xs -> xs |> List.distinct |> List.sort)

    /// Reads a cron line, or says in words what is wrong with it.
    let parse (line: string) : Result<Cron, string> =
        match words line with
        | [ a; b; c; d; e ] ->
            let read = List.zip fieldsOf [ a; b; c; d; e ] |> List.map (fun (f, s) -> field f s)
            match read |> List.tryPick (fun r -> match r with Error m -> Some m | Ok _ -> None) with
            | Some m -> Error m
            | None ->
                match read |> List.map (fun r -> match r with Ok xs -> xs | Error _ -> []) with
                | [ mi; h; d; mo; wd ] ->
                    Ok { Minutes = mi; Hours = h; Days = d; Months = mo; Weekdays = wd |> List.map (fun x -> x % 7) |> List.distinct |> List.sort; AnyDay = c = "*"; AnyWeekday = e = "*" }
                | _ -> Error "A cron line has five fields (minute, hour, day, month, weekday)."
        | _ -> Error "A cron line has five fields (minute, hour, day, month, weekday)."

    /// The calendar date of a day number (days since 1970-01-01): year, month, day (Hinnant's civil-from-days, whole numbers only).
    let private civil (days: int64) : int * int * int =
        let z = days + 719468L
        let era = (if z >= 0L then z else z - 146096L) / 146097L
        let doe = z - era * 146097L
        let yoe = (doe - doe / 1460L + doe / 36524L - doe / 146096L) / 365L
        let doy = doe - (365L * yoe + yoe / 4L - yoe / 100L)
        let mp = (5L * doy + 2L) / 153L
        let d = doy - (153L * mp + 2L) / 5L + 1L
        let m = if mp < 10L then mp + 3L else mp - 9L
        int (yoe + era * 400L + (if m <= 2L then 1L else 0L)), int m, int d

    /// Sunday is 0, as in cron; 1970-01-01 was a Thursday.
    let private weekday (days: int64) : int = int (((days + 4L) % 7L + 7L) % 7L)

    let private dayMatches (c: Cron) (days: int64) : bool =
        let _, mo, d = civil days
        let byDay = List.contains d c.Days
        let byWeek = List.contains (weekday days) c.Weekdays
        List.contains mo c.Months && (if c.AnyDay || c.AnyWeekday then byDay && byWeek else byDay || byWeek)

    /// Whether the line fires in this minute.
    let matches (c: Cron) (minute: int64) : bool =
        let days = (if minute >= 0L then minute else minute - 1439L) / 1440L
        let inDay = int (minute - days * 1440L)
        List.contains (inDay % 60) c.Minutes && List.contains (inDay / 60) c.Hours && dayMatches c days

    /// The first minute after `after` in which the line fires (within the next eight years: a line like "0 0 30 2 *" never does, and `None` says so).
    let next (c: Cron) (after: int64) : int64 option =
        let start = after + 1L
        let firstDay = (if start >= 0L then start else start - 1439L) / 1440L
        let inFirst = int (start - firstDay * 1440L)
        let rec days (d: int64) : int64 option =
            if d > firstDay + 2922L then None
            elif not (dayMatches c d) then days (d + 1L)
            else
                let from = if d = firstDay then inFirst else 0
                let slots = [ for h in c.Hours do for m in c.Minutes -> h * 60 + m ] |> List.filter (fun t -> t >= from)
                match slots with
                | [] -> days (d + 1L)
                | _ -> Some(d * 1440L + int64 (List.min slots))
        days firstDay
