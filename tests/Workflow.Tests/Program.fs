/// The .NET run of the suites: TAP on standard output, exit code = number of failures.  With `--examples` it prints the flow files of the examples of docs/flows.md instead (what the document shows: DocsTests
/// checks that it does).
module Workflow.Tests.Program

[<EntryPoint>]
let main argv =
    if Array.contains "--examples" argv then
        for name, flow in Workflow.Tests.Examples.all do
            printfn "### %s\n\n%s\n" name (Workflow.FlowFile.toJson flow)
        0
    elif Wasmecto.Runner.runAll (fun line -> printfn "%s" line) (Workflow.Tests.Tests.suites @ Workflow.Tests.EditorTests.suites @ Workflow.Tests.ProcessTests.suites @ Workflow.Tests.ConnectorTests.suites @ Workflow.Tests.ExampleTests.suites @ Workflow.Tests.ApiTests.suites @ Workflow.Tests.DocsTests.suites) = 0 then 0
    else 1
