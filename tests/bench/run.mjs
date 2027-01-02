// node tests/bench/run.mjs <WorkflowBench.wasm> [items] [steps]   — the flow of tests/Workflow.Bench as WebAssembly GC, timed in Node.  FSHARP_WASM_DIR: a checkout of fsharp-wasm (its host glue).
import fs from "node:fs";
const dir = process.env.FSHARP_WASM_DIR;
if (!dir) { console.error("FSHARP_WASM_DIR: a checkout of fsharp-wasm"); process.exit(2); }
const { hostImports, compileOptions } = await import(`${dir}/tests/HostInterop/host.mjs`);
const [file, items = "1000", steps = "100", kind = "growing"] = process.argv.slice(2);
let instance;
({ instance } = await WebAssembly.instantiate(fs.readFileSync(file), { ...hostImports(() => instance) }, compileOptions));
const mb = (n) => Math.round(n / 1048576);
const fn = kind === "flat" ? instance.exports.benchFlat : instance.exports.bench;
fn(5, Number(steps));                       // once first, as the .NET run does
global.gc?.();
const before = process.memoryUsage();
const t0 = performance.now();
const total = fn(Number(items), Number(steps));
const ms = performance.now() - t0;
const after = process.memoryUsage();
console.log(`node ${process.version} wasm-gc (${kind} item): ${items} items x ${steps} steps: ${Math.round(ms)} ms (${(ms / items).toFixed(3)} ms an item, ${(ms * 1000 / (items * steps)).toFixed(1)} us a step), heap +${mb(after.heapUsed - before.heapUsed)} MB, rss ${mb(after.rss)} MB (was ${mb(before.rss)}), checksum ${total}`);
