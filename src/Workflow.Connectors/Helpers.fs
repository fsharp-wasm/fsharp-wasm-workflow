namespace Workflow.Connectors

open FSharp.Wasm.Data
open FSharp.Wasm.Formula

/// The functions that a formula step has besides those of a spreadsheet: text and dates, the things a flow does to a record.  They are `Env.Custom` of the formula language, so that one language serves the
/// sheet and the flow; a candidate for FSharp.Wasm.Formula itself, where a spreadsheet would use them as well.  Whole days are counted from 1970-01-01 as in `FSharp.Wasm.Data.Dates`.
module Helpers =

    let private text (v: Value) : string = Value.toText v

    let private whole (v: Value) : int option =
        match v with
        | Value.Number n when n = float (int n) -> Some(int n)
        | _ -> None

    let private wrong : Value = Err WrongType

    /// `f` on the arguments when there are as many as `n`, else the error of a call with the wrong arguments.
    let private ofArgs (n: int) (f: Value[] -> Value) : (Value[] -> Value) option = Some(fun args -> if args.Length = n then f args else wrong)

    let private day (v: Value) : int option = match v with Value.Text s -> Dates.tryParse s | other -> whole other

    let private ofDay (f: int -> int) (args: Value[]) : Value = match day args.[0] with Some d -> Value.Number(float (f d)) | None -> wrong

    /// The function of this name, or `None` (and the formula says #NAME?).
    let custom (name: string) : (Value[] -> Value) option =
        match name with
        | "UPPER" -> ofArgs 1 (fun a -> Value.Text((text a.[0]).ToUpperInvariant()))
        | "LOWER" -> ofArgs 1 (fun a -> Value.Text((text a.[0]).ToLowerInvariant()))
        | "TRIM" -> ofArgs 1 (fun a -> Value.Text((text a.[0]).Trim()))
        | "LEN" -> ofArgs 1 (fun a -> Value.Number(float (text a.[0]).Length))
        | "LEFT" -> ofArgs 2 (fun a -> match whole a.[1] with Some n when n >= 0 -> (let t = text a.[0] in Value.Text(t.Substring(0, min n t.Length))) | _ -> wrong)
        | "RIGHT" -> ofArgs 2 (fun a -> match whole a.[1] with Some n when n >= 0 -> (let t = text a.[0] in Value.Text(t.Substring(t.Length - min n t.Length))) | _ -> wrong)
        | "SUBSTITUTE" -> ofArgs 3 (fun a -> if (text a.[1]) = "" then a.[0] else Value.Text((text a.[0]).Replace(text a.[1], text a.[2])))
        | "CONTAINS" -> ofArgs 2 (fun a -> Value.Logical((text a.[0]).Contains(text a.[1])))
        // dates: a text like 2027-01-31 or a day number, and the day number or the text that comes out
        | "DATEVALUE" -> ofArgs 1 (fun a -> match Dates.tryParse (text a.[0]) with Some d -> Value.Number(float d) | None -> wrong)
        | "DATETEXT" -> ofArgs 1 (fun a -> match day a.[0] with Some d -> Value.Text(Dates.iso d) | None -> wrong)
        | "ADDMONTHS" -> ofArgs 2 (fun a -> match day a.[0], whole a.[1] with Some d, Some m -> Value.Number(float (Dates.addMonths m d)) | _ -> wrong)
        | "YEAR" -> ofArgs 1 (ofDay (fun d -> let y, _, _ = Dates.civil d in y))
        | "MONTH" -> ofArgs 1 (ofDay (fun d -> let _, m, _ = Dates.civil d in m))
        | "DAY" -> ofArgs 1 (ofDay (fun d -> let _, _, x = Dates.civil d in x))
        // 1 is Monday, 7 is Sunday
        | "WEEKDAY" -> ofArgs 1 (ofDay (fun d -> Dates.weekday d + 1))
        | _ -> None
