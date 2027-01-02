namespace Workflow.Server

open FSharp.Wasm.Auth
open FSharp.Wasm.Server

/// Who may do what with the service.  Every route but the health check asks for a token of the service's own (`FSharp.Wasm.Auth`: the gate stands before the handlers, on the headers of the request) that has the
/// role the route needs, or the role `admin`.  No key, no service: a service without a key refuses every guarded route, it does not let them through.
module Guard =

    /// The roles of the routes: read the flows and their runs, publish a flow, move the clock by hand, and call a webhook.
    module Role =
        let read = "flows.read"
        let write = "flows.write"
        let run = "flows.run"
        let hook = "hooks.call"
        let credentials = "credentials.manage"
        let admin = "admin"

    /// What a request needs: a role, or nothing (the health check, and paths that the service does not have: those are 404 whoever asks).
    let needs (req: Request) : string option =
        match req.Method, Http.segments req.Path with
        | "GET", [ "api"; "flows" ] | "GET", [ "api"; "runs" ] | "GET", [ "api"; "run" ] | "GET", [ "api"; "processes" ] | "GET", [ "api"; "credentials" ] -> Some Role.read
        | ("PUT" | "DELETE"), [ "api"; "credentials"; _ ] -> Some Role.credentials
        | "PUT", [ "api"; "flows"; _ ] -> Some Role.write
        | "POST", [ "api"; "tick" ] -> Some Role.run
        | _, "hooks" :: _ -> Some Role.hook
        | _ -> None

    /// A provider that trusts no token: what a service without a key has.
    let unkeyed : ITokenProvider =
        { new ITokenProvider with
            member _.Generate(_) = ""
            member _.Validate(_) = Error "this service has no key to check a token with" }

    /// The service behind the gate.  A refusal is the gate's (401 for a token that is missing or does not verify, 403 for a caller that may not), with the headers it asks for.
    let guarded (provider: ITokenProvider) (serve: Request -> (Response -> unit) -> unit) (req: Request) (reply: Response -> unit) : unit =
        match needs req with
        | None -> serve req reply
        | Some role ->
            let gate = Gate.create provider |> Gate.require (Any [ HasRole role; HasRole Role.admin ])
            match Gate.authorize gate req.Headers with
            | Ok _ -> serve req reply
            | Error refusal -> reply { Http.text refusal.Status refusal.Reason with Headers = (Http.text refusal.Status refusal.Reason).Headers @ refusal.Headers }
