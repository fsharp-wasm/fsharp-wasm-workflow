namespace Workflow.Editor

open FSharp.Wasm.Data
open Workflow

/// A flow as text: what the browser keeps between sessions, what is downloaded and what is put on the clipboard.  A document says which kind of step each one is and what was written in its settings; the
/// ports, the defaults and the rules are the catalogue's, so that a document written by an older editor opens in a newer one, and a kind that the catalogue no longer has is left out with the wires that
/// reached it, not guessed.
module Persist =

    let format = "fsharp-wasm-workflow"

    let private nodeToJson (n: Node) : Json =
        JObj [ "id", JNum(float n.Id)
               "kind", JStr n.Kind
               "title", JStr n.Title
               "x", JNum(float n.X)
               "y", JNum(float n.Y)
               "params", JObj(n.Params |> List.map (fun (k, v) -> k, JStr v)) ]

    let private edgeToJson (e: Edge) : Json =
        JObj [ "id", JNum(float e.Id); "from", JNum(float e.From); "out", JStr e.FromPort; "to", JNum(float e.To); "in", JStr e.ToPort ]

    let toJson (items: Item list) : string =
        let g = Graph.ofItems items
        Json.pretty (JObj [ "format", JStr format
                            "version", JNum 1.0
                            "steps", JArr(g.Nodes |> List.map nodeToJson)
                            "wires", JArr(g.Edges |> List.map edgeToJson) ])

    let private nodeOfJson (j: Json) : Node option =
        let kind = Json.stringOr "kind" "" j
        match Catalogue.find kind with
        | None -> None
        | Some _ ->
            let written = match Json.field "params" j with Some(JObj kv) -> kv |> List.choose (fun (k, v) -> match v with JStr s -> Some(k, s) | _ -> None) | _ -> []
            Some { Id = Json.intOr "id" 0 j; Kind = kind; Title = Json.stringOr "title" "" j; X = float32 (Json.numberOr "x" 0.0 j); Y = float32 (Json.numberOr "y" 0.0 j); Params = written }

    let private edgeOfJson (j: Json) : Edge =
        { Id = Json.intOr "id" 0 j; From = Json.intOr "from" 0 j; FromPort = Json.stringOr "out" "" j; To = Json.intOr "to" 0 j; ToPort = Json.stringOr "in" "" j }

    /// The flow of a document, or nothing when the text is not one.  Ids that clash or are missing are given new ones, and a wire keeps its ends.
    let ofJson (text: string) : Item list option =
        match Json.tryParse text with
        | Some j when Json.stringOr "format" "" j = format ->
            let nodes = Json.listOf "steps" j |> List.choose nodeOfJson
            let known = nodes |> List.map (fun n -> n.Id)
            let wires = Json.listOf "wires" j |> List.map edgeOfJson |> List.filter (fun e -> List.contains e.From known && List.contains e.To known)
            let taken = (nodes |> List.map (fun n -> n.Id)) @ (wires |> List.map (fun e -> e.Id))
            // an id that is 0 or used twice (a hand-edited file) is made anew
            let fresh = ref (1 + List.fold max 0 taken)
            let seen = ref ([]: int list)
            let unique (id: int) : int =
                if id > 0 && not (List.contains id seen.Value) then (seen.Value <- id :: seen.Value; id)
                else
                    let n = fresh.Value
                    fresh.Value <- n + 1
                    seen.Value <- n :: seen.Value
                    n
            // the steps keep their ids first, so that the wires that name them still do; a wire is given a free id when its own is used
            let nodes' = nodes |> List.map (fun n -> { n with Id = unique n.Id })
            Some((nodes' |> List.map N) @ (wires |> List.map (fun e -> E { e with Id = unique e.Id })))
        | _ -> None
