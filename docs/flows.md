# Flows

2027-01-02.  How to build a flow that works, and three that are run as tests: the flow files below are the ones of `tests/Workflow.Tests/Examples.fs`, the suite runs them against a scripted host, and
`DocsTests` checks that this page shows them as they are written now (regenerate with `dotnet run --project tests/Workflow.Tests -- --examples`).

## What a flow is

A flow is **steps** joined by **wires**.  A step has a kind (the palette lists them: triggers, connectors, logic, data, media, sinks), ports with a type, and a few settings.  A wire goes from an output to an input, and only
between ports whose payloads fit: the editor refuses a wire that does not, and says why.  The check finds what is wrong before the flow runs (an empty setting, a cron line of six fields, a password in an address) and says it in
words; **a flow with a fault is not published**.

What flows through the wires is an item: a piece of JSON.  A step that works on fields (`Fields`, `Formula`, `List`, `If`, `Switch`) reads and writes that JSON; a step that asks the world (`HTTP request`, `Mail or chat`, `Query`) asks
a *service of the host* by name, and the host answers; nothing in a flow file can run code.

## How to build one

1. Start with a **trigger**: *Run by hand*, *Schedule* (a cron line, in UTC), *Webhook* (a path) or *Event* (something recorded in the journal, for example by a process).
2. Add steps from the palette (search by what you want to do) and wire them.  The inspector shows the settings of the step and what is wrong with it.
3. **Every step that can fail has a way for what failed**: the request step (*Refused*) and the field, list and formula steps (*Failed*) have an output for it (the dead-letter way).  Wire it to *Dead letters* or to a step that tells someone, or
   a refusal stops the flow at that step and the check says so.
4. Press **Dry run**: the flow runs on a sample item and on made-up services, in the scenario you choose (every service answers, connectors fail once, services refuse).  The Run tab lists what each step put out.  *Test
   this step* runs one step again on what the last run gave it: change a setting, test, read.
5. **Publish** it to a service (`PUT /api/flows/{id}?name=...` with the flow file as the body, role `flows.write`); the service checks it again and refuses a flow with a fault, with the reason.

## What the steps do that a person should know

- **Formula** works out a field from the others, in the language of a spreadsheet (`=price*quantity`); text helpers (`UPPER`, `TRIM`, `LEFT`, `SUBSTITUTE`, `TEXTJOIN`) and date helpers (`DATEVALUE`, `ADDMONTHS`, `WEEKDAY`) are there.
- **Fields** reads, sets or merges a field by a path (`customer.address.city`, `lines.0.sku`).  **List** works on a list in the item: a field for each entry, the entries a formula accepts, or how many.
- **If** and **Switch** send an item the way one of its fields says.
- **HTTP request** names a *credential* (a name: the value is the host's, never in the flow file).  A status that may pass (429, 5xx) or no answer is tried again, three times, with a growing delay; any other refusal goes the
  way for what failed.  An effect is done **once per item** however often it is tried again: a webhook delivered twice does not mail twice.
- **Wait** holds the item for a number of seconds; the run is put down and a later tick of the clock sends it on.
- **Mail / chat** (`Notify`) and **Query** ask the host's service `email`, `chat` or `db`.  A host that has no adapter says so, and the step is tried and then kept.

## Example 1: Order to CRM to mail

An order arrives by webhook, the CRM is told (its credential is the name `crm`), the id it answers is mailed to the team, and what the CRM refuses is kept at the dead letters with the reason.  What the test checks:
the CRM is asked at `https://crm.example/orders` with the credential opened by the host for that one call; one mail goes to `ops@example.org` with the id; a refusal (404) sends no mail and is kept; a service that does
not answer is asked three times and then kept.

```json
{
  "format": "fsharp-wasm-workflow",
  "version": 1,
  "steps": [
    {
      "id": 1,
      "kind": "webhook",
      "title": "Order arrives",
      "x": 0,
      "y": 0,
      "params": {
        "path": "/hooks/orders"
      }
    },
    {
      "id": 2,
      "kind": "http",
      "title": "Tell the CRM",
      "x": 300,
      "y": 0,
      "params": {
        "method": "POST",
        "url": "https://crm.example/orders",
        "credential": "crm"
      }
    },
    {
      "id": 3,
      "kind": "json",
      "title": "Take the id",
      "x": 600,
      "y": 0,
      "params": {
        "op": "get",
        "path": "id"
      }
    },
    {
      "id": 4,
      "kind": "notify",
      "title": "Mail the team",
      "x": 900,
      "y": 0,
      "params": {
        "channel": "email",
        "to": "ops@example.org"
      }
    },
    {
      "id": 5,
      "kind": "deadletter",
      "title": "Kept",
      "x": 300,
      "y": 200,
      "params": {}
    }
  ],
  "wires": [
    {
      "id": 10,
      "from": 1,
      "out": "out",
      "to": 2,
      "in": "in"
    },
    {
      "id": 11,
      "from": 2,
      "out": "out",
      "to": 3,
      "in": "in"
    },
    {
      "id": 12,
      "from": 3,
      "out": "out",
      "to": 4,
      "in": "in"
    },
    {
      "id": 13,
      "from": 2,
      "out": "dead",
      "to": 5,
      "in": "in"
    }
  ]
}
```

## Example 2: Morning report after a wait

Weekdays at six the report is fetched, held for an hour, and mailed.  The test runs it on a service with a clock: the schedule fires at Monday 06:00, the report is fetched, nothing is mailed half an hour later, the mail goes
out an hour and a minute later, once; on a Saturday nothing starts.

```json
{
  "format": "fsharp-wasm-workflow",
  "version": 1,
  "steps": [
    {
      "id": 1,
      "kind": "schedule",
      "title": "Weekdays at six",
      "x": 0,
      "y": 0,
      "params": {
        "cron": "0 6 * * 1-5"
      }
    },
    {
      "id": 2,
      "kind": "http",
      "title": "Fetch the report",
      "x": 300,
      "y": 0,
      "params": {
        "method": "GET",
        "url": "https://reports.example/daily"
      }
    },
    {
      "id": 3,
      "kind": "wait",
      "title": "Wait an hour",
      "x": 600,
      "y": 0,
      "params": {
        "seconds": "3600"
      }
    },
    {
      "id": 4,
      "kind": "notify",
      "title": "Mail the report",
      "x": 900,
      "y": 0,
      "params": {
        "channel": "email",
        "to": "ops@example.org"
      }
    },
    {
      "id": 5,
      "kind": "deadletter",
      "title": "Kept",
      "x": 300,
      "y": 200,
      "params": {}
    }
  ],
  "wires": [
    {
      "id": 10,
      "from": 1,
      "out": "out",
      "to": 2,
      "in": "trigger"
    },
    {
      "id": 11,
      "from": 2,
      "out": "out",
      "to": 3,
      "in": "in"
    },
    {
      "id": 12,
      "from": 3,
      "out": "out",
      "to": 4,
      "in": "in"
    },
    {
      "id": 13,
      "from": 2,
      "out": "dead",
      "to": 5,
      "in": "in"
    }
  ]
}
```

## Example 3: Invoices by status, with an error branch

An invoice arrives, its total is worked out, and it goes the way its status says: paid to finance by mail, open to sales in the chat, anything else to the dead letters.  An invoice without a price is not lost: the
formula's refusal goes the *Failed* way and is kept with its reason, and the flow goes on.  The test runs the four cases.

```json
{
  "format": "fsharp-wasm-workflow",
  "version": 1,
  "steps": [
    {
      "id": 1,
      "kind": "webhook",
      "title": "Invoice arrives",
      "x": 0,
      "y": 0,
      "params": {
        "path": "/hooks/invoices"
      }
    },
    {
      "id": 2,
      "kind": "expression",
      "title": "Work out the total",
      "x": 300,
      "y": 0,
      "params": {
        "formula": "=price*quantity",
        "into": "total"
      }
    },
    {
      "id": 3,
      "kind": "switch",
      "title": "By status",
      "x": 600,
      "y": 0,
      "params": {
        "field": "status",
        "a": "paid",
        "b": "open",
        "c": ""
      }
    },
    {
      "id": 4,
      "kind": "notify",
      "title": "Tell finance",
      "x": 900,
      "y": 0,
      "params": {
        "channel": "email",
        "to": "finance@example.org"
      }
    },
    {
      "id": 5,
      "kind": "notify",
      "title": "Tell sales",
      "x": 900,
      "y": 100,
      "params": {
        "channel": "chat",
        "to": "sales"
      }
    },
    {
      "id": 6,
      "kind": "deadletter",
      "title": "Kept",
      "x": 600,
      "y": 250,
      "params": {}
    }
  ],
  "wires": [
    {
      "id": 10,
      "from": 1,
      "out": "out",
      "to": 2,
      "in": "in"
    },
    {
      "id": 11,
      "from": 2,
      "out": "out",
      "to": 3,
      "in": "in"
    },
    {
      "id": 12,
      "from": 2,
      "out": "dead",
      "to": 6,
      "in": "in"
    },
    {
      "id": 13,
      "from": 3,
      "out": "a",
      "to": 4,
      "in": "in"
    },
    {
      "id": 14,
      "from": 3,
      "out": "b",
      "to": 5,
      "in": "in"
    },
    {
      "id": 15,
      "from": 3,
      "out": "other",
      "to": 6,
      "in": "in"
    }
  ]
}
```

## Running it on a server

The same flow runs in the browser (the dry run), on Node and on a host of fsharp-wasm-edge (the module `WorkflowServer.wasm`, `bash build/server.sh`).  A request that starts a flow is `POST /hooks/...` (role `hooks.call`,
header `x-request-id` makes a delivery twice one run); every route but `/healthz` asks for a token of the service's own, and a service without a key refuses everything.

## Known limits (2027-01-02)

- No loop over steps (the *List* step covers the common case), no sub-flow yet (it waits for the drawers of the shell: a sub-flow will be a flow by id).
- **Credentials are sealed by the host and used by it** (2027-01-02, fsharp-wasm-core#57): a credential is saved with the ADDRESS it is for (`PUT /api/credentials/{name}` with `{ "value", "origin": "https://host" }`, https and an origin only), sealed with the host's key (`FW_SECRET_KEYS`, a platform secret the module never sees) under a name that carries that origin (`SecretName.forSending`), and only the sealed text is stored. A request with it is sent by `Host.sendWith`: the HOST opens the value and fills the `authorization` header, for a request to that origin over https and to no other; the module never holds the value (measured on the Node host: a flow that sends to another origin does not leave with it). A host without a key refuses to save (503). Credentials saved before this (sealed without an address) have to be saved again. What is not sealed yet: the **service's own token key** (`secret/jwt-key`): the gate's check is synchronous and the host's verification is not; the gate has to take a continuation, on `Token.validate` and `Gate.authorizeThen` that the Auth session is adding to `FSharp.Wasm.Auth` (not on core develop yet at 2027-01-02). So a deployment still keeps that key in its store, and the gate of #13 stands until that is done. Not checked: a deployment with a real `FW_SECRET_KEYS`.
- No adapters for mail, chat and query on the edge host yet: those steps are tried and kept there.  The dry run has made-up ones.
- The Cloudflare clock (`scheduled` calling `tick`) is tested on workerd through Miniflare as far as the call reaching `tick` (2027-01-02; it found a fault that is fixed); that a due flow is started there is tested on Node only.
