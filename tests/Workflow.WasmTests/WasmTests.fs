/// The WasmGC run of the suites.  A compiled module exports the functions of its last file, so this file exports `wasmecto_run`; the module's initialiser has registered the suites by the time the host
/// calls it.
module Workflow.Tests.WasmTestsMain

open Wasmecto.Runner

do register (Workflow.Tests.Tests.suites @ Workflow.Tests.EditorTests.suites @ Workflow.Tests.ProcessTests.suites @ Workflow.Tests.ConnectorTests.suites @ Workflow.Tests.ExampleTests.suites)

let wasmecto_run () : int = runRegistered ()
