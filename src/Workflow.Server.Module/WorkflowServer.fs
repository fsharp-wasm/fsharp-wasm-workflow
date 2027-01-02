/// The module that becomes WorkflowServer.wasm.  The state is read from the host's store for every request and written back, so that an instance on a platform without memory between requests (Vercel, Netlify) is the same
/// service as one that stays.  A step that has to ask the world is sent by the host (`Host.send`) and the run goes on when the answer comes (`resume`): the webhook is answered when nothing waits any more.
///
/// A credential is kept SEALED under the key `secret/<name>` of the host's store (fsharp-wasm-core#57: the host's cipher, a key in its platform secret); it is opened by `send` for one request and sent as a bearer token.
/// Every route but /healthz asks for a token (`Guard`); `tick` is the host's own call and asks for nothing.
module WorkflowServer

open FSharp.Wasm.Server
open Workflow.Connectors
open Workflow.Server

let private store : Store = FSharp.Wasm.Server.Host.store

/// The host seals and opens: the key is in its platform secret and never in this module.
let private cipher : FSharp.Wasm.Secrets.Cipher = { Seal = FSharp.Wasm.Server.Host.seal; Open = FSharp.Wasm.Server.Host.unseal }

/// What the flows can reach: a request is sent by the host and answered later (`Pending`); a credential is known by its name (it is there or it is not), and its value is opened by `send`, just before the
/// request leaves, and nowhere else.
let private world : Workflow.Connectors.Host =
    { Workflow.Connectors.Host.none with
        Http = (fun _ -> Pending)
        Secret = (fun name -> store.Get("secret/" + name) |> Option.map (fun _ -> "")) }

/// The processes that this service hands to the editor (`GET /api/processes`), as outlines of the process library.  This module has none of its own: an application that has processes builds its module like this one and
/// lists them here (`Audit.outline` of each).
let private processes : Workflow.Process.Outline list = []

/// One instance of this module is one worker of the lease.
let private worker : int = 1

let private now () : int64 = int64 (HostImports.nowMs ())

/// A request of the service's own: the host sends it once the turn has returned, and `resume` delivers the answer.
let private send : Api.Sender =
    fun outgoing deliver ->
        match outgoing with
        | Api.Web call ->
            let leave (headers: (string * string) list) : unit =
                FSharp.Wasm.Server.Host.send call.Method call.Url headers call.Body (fun answer ->
                    deliver (match answer with Ok(status, body) -> Answered(status, body) | Error why -> Unreachable why))
            if call.Credential = "" then leave []
            else
                // opened for this one request; a failure says which credential, never anything of the value
                FSharp.Wasm.Secrets.Secrets.withSecret cipher (Api.sealedAs call.Credential) (store.Get("secret/" + call.Credential)) id (function
                    | Ok plain -> leave [ "authorization", "Bearer " + plain ]
                    | Error _ -> deliver (Unreachable("the credential " + call.Credential + " could not be opened")))
        // the adapters for a mail, a message and a query are the host's: this host has none yet, and says so (the step is tried again and then kept in the dead letters)
        | Api.Named(service, _) -> deliver (Unreachable("no adapter for " + service + " on this host"))

/// The gate of the service: tokens of its own, signed with the key `secret/jwt-key` of the host's store (32 characters or more; like the credentials, in plain text there until there is a sealing API, fsharp-wasm-core#57),
/// issued by "workflow".  Without a key the service lets no guarded route through.
let private provider () : FSharp.Wasm.Auth.ITokenProvider =
    match store.Get "secret/jwt-key" with
    | Some key when key.Length >= 32 -> FSharp.Wasm.Auth.JwtTokenProvider(System.Text.Encoding.UTF8.GetBytes key, Some "workflow", None, (fun () -> now () / 1000L)) :> FSharp.Wasm.Auth.ITokenProvider
    | _ -> Guard.unkeyed

[<CompiledName("handle")>]
let handle () : unit = FSharp.Wasm.Server.Host.serve (Guard.guarded (provider ()) (Api.serveSealed cipher processes world worker now store send))

/// The answer to a request that was sent (what the host calls with its number).
[<CompiledName("resume")>]
let resume (id: int) : unit = FSharp.Wasm.Server.Host.resume id

[<CompiledName("forget")>]
let forget (id: int) : unit = FSharp.Wasm.Server.Host.forget id

/// The schedules that came due run (what a platform's cron calls; `POST /api/tick` is the same through HTTP).  What they have to ask is sent by the host, and the runs go on in `resume`.
[<CompiledName("tick")>]
let tick () : unit =
    Api.serveSealed cipher processes world worker now store send { Method = "POST"; Path = "/api/tick"; Query = []; Headers = []; Body = "" } FSharp.Wasm.Server.Host.respond

/// Nothing is kept in memory between requests; the host may call this before each request all the same.
[<CompiledName("reset")>]
let reset () : unit = ()
