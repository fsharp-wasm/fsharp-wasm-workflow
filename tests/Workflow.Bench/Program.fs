module Workflow.Bench.Program

open System
open System.Diagnostics

[<EntryPoint>]
let main argv =
    let items = if argv.Length > 0 then int argv.[0] else 1000
    let steps = if argv.Length > 1 then int argv.[1] else 100
    let grow = not (argv.Length > 2 && argv.[2] = "flat")
    // one run first, so that the time is not the time of the JIT
    Bench.runWith grow 5 steps |> ignore
    GC.Collect()
    let before = GC.GetTotalAllocatedBytes true
    let clock = Stopwatch.StartNew()
    let total = Bench.runWith grow items steps
    clock.Stop()
    let allocated = GC.GetTotalAllocatedBytes true - before
    printfn "dotnet %s (%s item): %d items x %d steps: %d ms (%.3f ms an item, %.1f us a step), %d MB allocated, peak working set %d MB, checksum %d" (Environment.Version.ToString()) (if grow then "growing" else "flat") items steps clock.ElapsedMilliseconds (float clock.ElapsedMilliseconds / float items) (float clock.ElapsedMilliseconds * 1000.0 / float (items * steps)) (allocated / 1048576L) (Process.GetCurrentProcess().PeakWorkingSet64 / 1048576L) total
    0
