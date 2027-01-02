/// The three flows of docs/flows.md, as values: the document shows their files, and the tests run them (ExampleTests) and check that the document shows what is here (DocsTests).
module Workflow.Tests.Examples

open Workflow

let private step (id: int) (kind: string) (title: string) (x: float32) (y: float32) (ps: (string * string) list) : Item =
    N { Id = id; Kind = kind; Title = title; X = x; Y = y; Params = ps }

let private wire (id: int) (a: int) (aPort: string) (b: int) (bPort: string) : Item = E { Id = id; From = a; FromPort = aPort; To = b; ToPort = bPort }

/// An order arrives by webhook, the CRM is told (its credential is a name), the id it answers is mailed to the team; what the CRM refuses is kept.
let orderToCrm : Item list =
    [ step 1 "webhook" "Order arrives" 0.0f 0.0f [ "path", "/hooks/orders" ]
      step 2 "http" "Tell the CRM" 300.0f 0.0f [ "method", "POST"; "url", "https://crm.example/orders"; "credential", "crm" ]
      step 3 "json" "Take the id" 600.0f 0.0f [ "op", "get"; "path", "id" ]
      step 4 "notify" "Mail the team" 900.0f 0.0f [ "channel", "email"; "to", "ops@example.org" ]
      step 5 "deadletter" "Kept" 300.0f 200.0f []
      wire 10 1 "out" 2 "in"
      wire 11 2 "out" 3 "in"
      wire 12 3 "out" 4 "in"
      wire 13 2 "dead" 5 "in" ]

/// Every weekday at six the report is fetched, held for an hour, and mailed.
let morningReport : Item list =
    [ step 1 "schedule" "Weekdays at six" 0.0f 0.0f [ "cron", "0 6 * * 1-5" ]
      step 2 "http" "Fetch the report" 300.0f 0.0f [ "method", "GET"; "url", "https://reports.example/daily" ]
      step 3 "wait" "Wait an hour" 600.0f 0.0f [ "seconds", "3600" ]
      step 4 "notify" "Mail the report" 900.0f 0.0f [ "channel", "email"; "to", "ops@example.org" ]
      step 5 "deadletter" "Kept" 300.0f 200.0f []
      wire 10 1 "out" 2 "trigger"
      wire 11 2 "out" 3 "in"
      wire 12 3 "out" 4 "in"
      wire 13 2 "dead" 5 "in" ]

/// An invoice arrives, its total is worked out, and it goes the way its status says; an invoice that has no price is not lost: it is kept.
let invoiceByStatus : Item list =
    [ step 1 "webhook" "Invoice arrives" 0.0f 0.0f [ "path", "/hooks/invoices" ]
      step 2 "expression" "Work out the total" 300.0f 0.0f [ "formula", "=price*quantity"; "into", "total" ]
      step 3 "switch" "By status" 600.0f 0.0f [ "field", "status"; "a", "paid"; "b", "open"; "c", "" ]
      step 4 "notify" "Tell finance" 900.0f 0.0f [ "channel", "email"; "to", "finance@example.org" ]
      step 5 "notify" "Tell sales" 900.0f 100.0f [ "channel", "chat"; "to", "sales" ]
      step 6 "deadletter" "Kept" 600.0f 250.0f []
      wire 10 1 "out" 2 "in"
      wire 11 2 "out" 3 "in"
      wire 12 2 "dead" 6 "in"
      wire 13 3 "a" 4 "in"
      wire 14 3 "b" 5 "in"
      wire 15 3 "other" 6 "in" ]

/// The flows by the name the document gives them.
let all : (string * Item list) list = [ "Order to CRM to mail", orderToCrm; "Morning report after a wait", morningReport; "Invoices by status, with an error branch", invoiceByStatus ]
