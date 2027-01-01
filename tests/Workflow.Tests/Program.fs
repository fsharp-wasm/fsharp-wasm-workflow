/// The .NET run of the suites: TAP on standard output, exit code = number of failures.
module Workflow.Tests.Program

[<EntryPoint>]
let main _ = if Wasmecto.Runner.runAll (fun line -> printfn "%s" line) (Workflow.Tests.Tests.suites @ Workflow.Tests.EditorTests.suites @ Workflow.Tests.ProcessTests.suites @ Workflow.Tests.ConnectorTests.suites @ Workflow.Tests.ApiTests.suites) = 0 then 0 else 1
