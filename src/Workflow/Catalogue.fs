namespace Workflow

type ParamKind =
    | Plain
    | Number
    | Choice of string list

type Param =
    { Key: string
      Label: string
      Kind: ParamKind
      Default: string
      Required: bool }

/// The groups of the palette, in the order they are shown.
type Category =
    | Trigger
    | Connector
    | Logic
    | Data
    | Media
    | Sink

/// What a kind of node is: its ports, its settings, and whether running it changes something outside the flow (an effect is what the ledger guards: it happens once, whatever is retried).
type Spec =
    { Kind: string
      Title: string
      Category: Category
      Hint: string
      Inputs: Port list
      Outputs: Port list
      Params: Param list
      Effect: bool }

/// The kinds of node the editor offers.  A table, not code: the palette, the inspector and the check all read it, and a kind is added here and nowhere else.
module Catalogue =

    /// The schemas the catalogue knows by name: what a query returns, what an invoice is, what the KPIs of a stream are.
    module Schema =
        let orders = 101
        let invoice = 102
        let kpi = 103

    let private text (key: string) (label: string) (def: string) : Param = { Key = key; Label = label; Kind = Plain; Default = def; Required = true }
    let private number (key: string) (label: string) (def: string) : Param = { Key = key; Label = label; Kind = Number; Default = def; Required = true }
    let private choice (key: string) (label: string) (options: string list) : Param = { Key = key; Label = label; Kind = Choice options; Default = List.head options; Required = true }

    /// A setting that may stay empty.
    let private optional (key: string) (label: string) : Param = { Key = key; Label = label; Kind = Plain; Default = ""; Required = false }

    let private doc : PortType = PortType.any Document
    let private signal : PortType = PortType.any Signal

    let private make (kind: string) (title: string) (category: Category) (hint: string) (inputs: Port list) (outputs: Port list) (ps: Param list) (effect: bool) : Spec =
        { Kind = kind; Title = title; Category = category; Hint = hint; Inputs = inputs; Outputs = outputs; Params = ps; Effect = effect }

    let all : Spec list =
        [ make "manual" "Run by hand" Trigger "A person starts the flow." [] [ Port.output "out" "Started" signal ] [] false
          make "schedule" "Schedule" Trigger "Starts the flow by the clock." [] [ Port.output "out" "Fired" signal ] [ text "cron" "Cron" "0 6 * * *" ] false
          make "webhook" "Webhook" Trigger "Starts the flow when a request arrives." [] [ Port.output "out" "Request" doc ] [ text "path" "Path" "/hooks/orders" ] false
          make "event" "Event" Trigger "Starts the flow when something is recorded in the journal: an order was placed, a process reached a state." [] [ Port.output "out" "Event" doc ] [ text "event" "Event name" "order.created" ] false
          make "telemetry" "Telemetry" Trigger "A live stream from a machine or a sensor." [] [ Port.output "out" "Samples" (PortType.any Tensor) ] [ text "channel" "Channel" "plc/1"; number "rate" "Samples per second" "10" ] false
          make "query" "Query" Connector "Reads rows from a database." [ Port.input "trigger" "Trigger" signal |> Port.optional ] [ Port.output "out" "Rows" (PortType.schema Document Schema.orders) ] [ text "sql" "SQL" "select * from orders" ] false
          make "http" "HTTP request" Connector "Calls a web service; the address and the method are written out, no program runs." [ Port.input "in" "Body" doc |> Port.optional; Port.input "trigger" "Trigger" signal |> Port.optional ]
               [ Port.output "out" "Answer" doc; Port.output "dead" "Refused" doc |> Port.via Quarantined ] [ choice "method" "Method" [ "POST"; "GET"; "PUT" ]; text "url" "URL" "https://"; optional "credential" "Credential (its name)" ] true
          make "erp" "Post invoices" Connector "Commits invoices to the ERP, once per invoice." [ Port.input "in" "Invoices" (PortType.schema Document Schema.invoice) ]
               [ Port.output "out" "Posted" signal; Port.output "dead" "Rejected" doc |> Port.via Quarantined ] [ text "system" "System" "erp" ] true
          make "notify" "Notify" Sink "Sends a message." [ Port.input "in" "Message" doc ] [] [ choice "channel" "Channel" [ "email"; "chat" ]; text "to" "To" "ops" ] true
          make "if" "If" Logic "Sends each item one way or the other." [ Port.input "in" "Items" doc ] [ Port.output "then" "Yes" doc; Port.output "else" "No" doc ] [ text "field" "Field" "status"; text "equals" "Equals" "paid" ] false
          make "switch" "Switch" Logic "Sends each item the way its field says: up to three cases, and a way for the rest." [ Port.input "in" "Items" doc ]
               [ Port.output "a" "Case A" doc; Port.output "b" "Case B" doc; Port.output "c" "Case C" doc; Port.output "other" "Other" doc ]
               [ text "field" "Field" "status"; text "a" "Case A equals" "paid"; text "b" "Case B equals" "open"; optional "c" "Case C equals" ] false
          make "list" "List" Data "Works on a list in the item: works out a field for each entry, keeps the entries a formula accepts, or counts them." [ Port.input "in" "Item" doc ]
               [ Port.output "out" "Item" doc; Port.output "dead" "Failed" doc |> Port.via Quarantined ]
               [ choice "op" "Do" [ "map"; "filter"; "count" ]; text "path" "List" "lines"; text "formula" "Formula (for each entry)" "=price*quantity"; text "into" "Field" "total" ] false
          make "wait" "Wait" Logic "Holds the item for a while, then sends it on." [ Port.input "in" "Item" doc ] [ Port.output "out" "Item" doc ] [ number "seconds" "Seconds" "60" ] false
          make "join" "Join" Logic "Waits for its branches: it goes on when the quorum has arrived." [ Port.input "in" "Branches" doc |> Port.many ] [ Port.output "out" "Together" doc ] [ number "quorum" "Branches needed" "2" ] false
          make "approval" "Approval" Logic "Holds the flow until a person decides." [ Port.input "in" "To decide" doc ]
               [ Port.output "approved" "Approved" doc; Port.output "rejected" "Rejected" doc |> Port.via Failed ] [ text "approvers" "Approvers" "finance" ] false
          make "transform" "Transform" Data "A short program in a sandbox: it may read its input and write its output, nothing else." [ Port.input "in" "Input" doc ] [ Port.output "out" "Output" doc ] [ text "script" "Script" "return input" ] false
          make "expression" "Formula" Data "Works out a value from the fields of the item with a formula (like a spreadsheet's), and writes it into a field." [ Port.input "in" "Item" doc ] [ Port.output "out" "Item" doc; Port.output "dead" "Failed" doc |> Port.via Quarantined ]
               [ text "formula" "Formula" "=price*quantity"; text "into" "Field" "total" ] false
          make "json" "Fields" Data "Reads a field, sets a field or merges another object into the item." [ Port.input "in" "Item" doc ] [ Port.output "out" "Result" doc; Port.output "dead" "Failed" doc |> Port.via Quarantined ]
               [ choice "op" "Do" [ "get"; "set"; "merge" ]; text "path" "Field" "customer.name"; text "value" "Value (JSON)" "\"\"" ] false
          make "invoice" "Make invoices" Data "Turns order rows into invoices." [ Port.input "in" "Orders" (PortType.schema Document Schema.orders) ] [ Port.output "out" "Invoices" (PortType.schema Document Schema.invoice) ] [] false
          make "kpi" "Key figures" Data "Folds a stream into figures for a window." [ Port.input "in" "Samples" (PortType.any Tensor) ] [ Port.output "out" "Figures" (PortType.schema Document Schema.kpi) ] [ number "window" "Window, seconds" "60" ] false
          make "decode" "Decode" Media "Frames to tensors." [ Port.input "in" "Frames" (PortType.any Frame) ] [ Port.output "out" "Tensors" (PortType.any Tensor) ] [] false
          make "encode" "Encode" Media "Tensors to frames." [ Port.input "in" "Tensors" (PortType.any Tensor) ] [ Port.output "out" "Frames" (PortType.any Frame) ] [ number "quality" "Quality, percent" "80" ] false
          make "store" "Store" Sink "Writes frames to an object store." [ Port.input "in" "Frames" (PortType.any Frame) ] [] [ text "bucket" "Bucket" "archive" ] true
          make "deadletter" "Dead letters" Sink "Keeps what could not go on, to be looked at." [ Port.input "in" "Items" doc |> Port.many ] [] [ text "queue" "Queue" "dead-letters" ] true ]

    let find (kind: string) : Spec option = all |> List.tryFind (fun s -> s.Kind = kind)

    /// The kinds of a category, in the order of the table.
    let ofCategory (c: Category) : Spec list = all |> List.filter (fun s -> s.Category = c)

    let categories : Category list = [ Trigger; Connector; Logic; Data; Media; Sink ]

    let categoryName (c: Category) : string =
        match c with
        | Trigger -> "Triggers"
        | Connector -> "Connectors"
        | Logic -> "Logic"
        | Data -> "Data"
        | Media -> "Media"
        | Sink -> "Sinks"

    let isTrigger (s: Spec) : bool = s.Category = Trigger
