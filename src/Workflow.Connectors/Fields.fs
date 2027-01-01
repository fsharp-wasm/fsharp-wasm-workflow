namespace Workflow.Connectors

open FSharp.Wasm.Data

/// Reading and writing into a JSON item by a path of names and positions (`customer.address.city`, `lines.0.sku`).  Pure; an item is `Json` of `FSharp.Wasm.Data`, not a type of its own.
module Fields =

    let private segments (path: string) : string list = path.Split('.') |> List.ofArray |> List.filter (fun s -> s <> "")

    let private index (s: string) : int option =
        if s.Length > 0 && s.Length <= 6 && s |> Seq.forall (fun c -> c >= '0' && c <= '9') then Some(int s) else None

    let rec private getIn (path: string list) (j: Json) : Json option =
        match path, j with
        | [], _ -> Some j
        | k :: rest, JObj fields -> fields |> List.tryFind (fun (n, _) -> n = k) |> Option.bind (fun (_, v) -> getIn rest v)
        | k :: rest, JArr items -> index k |> Option.bind (fun i -> List.tryItem i items) |> Option.bind (getIn rest)
        | _ -> None

    /// The value at the path, or `None` when the item has nothing there.
    let get (path: string) (j: Json) : Json option = getIn (segments path) j

    let rec private setIn (path: string list) (v: Json) (j: Json) : Json =
        match path, j with
        | [], _ -> v
        | k :: rest, JArr items when (index k).IsSome ->
            let i = (index k).Value
            if i < items.Length then JArr(items |> List.mapi (fun n x -> if n = i then setIn rest v x else x)) else JArr(items @ [ setIn rest v JNull ])
        | k :: rest, JObj fields ->
            if fields |> List.exists (fun (n, _) -> n = k) then JObj(fields |> List.map (fun (n, x) -> if n = k then n, setIn rest v x else n, x))
            else JObj(fields @ [ k, setIn rest v JNull ])
        // what is there is not a container (a number, nothing): the path makes it one
        | k :: rest, _ -> JObj [ k, setIn rest v JNull ]

    /// The item with the value written at the path; the objects on the way are made when they are not there.
    let set (path: string) (v: Json) (j: Json) : Json = setIn (segments path) v j

    /// The fields of `other` laid over the fields of `item`, one level deep: what `other` has wins, the order of `item` is kept.  Two things that are not objects: `other`.
    let merge (other: Json) (item: Json) : Json =
        match item, other with
        | JObj a, JObj b ->
            let kept = a |> List.map (fun (k, v) -> match b |> List.tryFind (fun (n, _) -> n = k) with Some(_, w) -> k, w | None -> k, v)
            JObj(kept @ (b |> List.filter (fun (k, _) -> not (a |> List.exists (fun (n, _) -> n = k)))))
        | _ -> other

    /// What a field is as text, for comparing it with what a person typed: a string as it is, a number or a boolean as JSON writes it.
    let text (j: Json) : string =
        match j with
        | JStr s -> s
        | JNull -> ""
        | other -> Json.stringify other
