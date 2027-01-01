/// The module that becomes WorkflowServer.wasm.  The state is read from the host's store for every request and written back, so that an instance on a platform without memory between requests (Vercel, Netlify) is the same
/// service as one that stays.  A step that has to ask the world is sent by the host (`Host.send`) and the run goes on when the answer comes (`resume`): the webhook is answered when nothing waits any more.
///
/// Until the platform has a sealing API for secrets (fsharp-wasm-core#57) a credential is the value of the key `secret/<name>` of the host's store, put there by whoever runs the host; it is sent as a bearer token.
/// NOTE: no route asks who is calling: put the service behind the host's own access rules.
module WorkflowServer

open FSharp.Wasm.Server
open Workflow.Connectors
open Workflow.Server

let private store : Store = FSharp.Wasm.Server.Host.store

/// What the flows can reach: a request is sent by the host and answered later (`Pending`), a credential is read from the store.
let private world : Workflow.Connectors.Host =
    { Workflow.Connectors.Host.none with
        Http = (fun _ -> Pending)
        Secret = (fun name -> store.Get("secret/" + name)) }

/// One instance of this module is one worker of the lease.
let private worker : int = 1

let private now () : int64 = int64 (HostImports.nowMs ())

/// A request of the service's own: the host sends it once the turn has returned, and `resume` delivers the answer.
let private send : Api.Sender =
    fun call deliver ->
        let headers = if call.Secret = "" then [] else [ "authorization", "Bearer " + call.Secret ]
        FSharp.Wasm.Server.Host.send call.Method call.Url headers call.Body (fun answer ->
            deliver (match answer with Ok(status, body) -> Answered(status, body) | Error why -> Unreachable why))

[<CompiledName("handle")>]
let handle () : unit = FSharp.Wasm.Server.Host.serve (Api.serve world worker now store send)

/// The answer to a request that was sent (what the host calls with its number).
[<CompiledName("resume")>]
let resume (id: int) : unit = FSharp.Wasm.Server.Host.resume id

[<CompiledName("forget")>]
let forget (id: int) : unit = FSharp.Wasm.Server.Host.forget id

/// The schedules that came due run (what a platform's cron calls; `POST /api/tick` is the same through HTTP).  What they have to ask is sent by the host, and the runs go on in `resume`.
[<CompiledName("tick")>]
let tick () : unit =
    Api.serve world worker now store send { Method = "POST"; Path = "/api/tick"; Query = []; Headers = []; Body = "" } FSharp.Wasm.Server.Host.respond

/// Nothing is kept in memory between requests; the host may call this before each request all the same.
[<CompiledName("reset")>]
let reset () : unit = ()
