/// The module that becomes WorkflowServer.wasm.  The state is read from the host's store for every request and written back, so that an instance on a platform without memory between requests (Vercel, Netlify) is the same
/// service as one that stays.  What a step does over the network waits for the resumable engine: until then a request step finds the network unreachable and says so, it does not pretend.
module WorkflowServer

open FSharp.Wasm.Server
open Workflow.Connectors
open Workflow.Server

/// Steps that need the world answer that it is not there (yet): an HTTP step is tried again, and kept in the dead letters when the tries are used up.
let private world : Workflow.Connectors.Host = { Workflow.Connectors.Host.none with Http = fun _ -> Unreachable "this host cannot wait for an answer yet" }

/// One instance of this module is one worker of the lease.
let private worker : int = 1

let private now () : int64 = int64 (HostImports.nowMs ())

[<CompiledName("handle")>]
let handle () : unit = FSharp.Wasm.Server.Host.run (Api.route world worker (now ()) FSharp.Wasm.Server.Host.store)

/// The schedules that came due run (what a platform's cron calls; `POST /api/tick` is the same through HTTP).
[<CompiledName("tick")>]
let tick () : unit =
    let store = FSharp.Wasm.Server.Host.store
    Api.route world worker (now ()) store { Method = "POST"; Path = "/api/tick"; Query = []; Headers = []; Body = "" } |> ignore

/// Nothing is kept in memory between requests; the host may call this before each request all the same.
[<CompiledName("reset")>]
let reset () : unit = ()
