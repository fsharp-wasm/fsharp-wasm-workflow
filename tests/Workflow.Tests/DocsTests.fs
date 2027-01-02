/// The document shows what the tests run: each example's flow file is in docs/flows.md exactly as `FlowFile.toJson` writes it.  Under .NET only (the suites compiled to WebAssembly GC have no files).
module Workflow.Tests.DocsTests

open System.IO
open Wasmecto
open Workflow
open Workflow.Tests.Examples

/// docs/flows.md, found from where the tests run, upwards.
let private doc () : string option =
    let rec up (dir: DirectoryInfo) : string option =
        if isNull dir then None
        else
            let candidate = Path.Combine(dir.FullName, "docs", "flows.md")
            if File.Exists candidate then Some(File.ReadAllText candidate) else up dir.Parent
    up (DirectoryInfo System.AppContext.BaseDirectory)

let docs =
    testList "docs/flows.md" [
        testCase "the flow files in the document are the flows that the tests run" <| fun () ->
            match doc () with
            | None -> failwith "docs/flows.md was not found"
            | Some text ->
                for name, flow in Examples.all do
                    Expect.isTrue (text.Contains name) (name + ": the document names it")
                    Expect.isTrue (text.Contains(FlowFile.toJson flow)) (name + ": the document shows its file as it is written now (dotnet run --project tests/Workflow.Tests -- --examples)")
    ]

let suites : Test list = [ docs ]
