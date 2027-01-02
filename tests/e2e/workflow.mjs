// End-to-end: the workflow editor (dist/WorkflowApp.wasm) in a real Chromium.  Everything is drawn on one canvas, so it is driven by pointer and key events at the places the module itself reports
// (`probeX`/`probeY`: the centre of the n-th step, palette entry, tool …; `portX`/`portY`: a port of a step), and what it holds is read from the counts it exports.
//   bash build/build.sh && node tests/e2e/workflow.mjs          (WORKFLOW_SHOTS=<dir> writes a screenshot of each state)
import { fileURLToPath } from 'node:url';
import { serve, launch, checker } from '@fsharp-wasm/runtime/testing';

const { server, base } = await serve(fileURLToPath(new URL('../..', import.meta.url)));
const { check, failures } = checker();
const { browser, page, errors } = await launch();
const logs = [];
page.on('console', (m) => logs.push(m.text()));
const shot = process.env.WORKFLOW_SHOTS ?? '';

// what `probeX`/`probeY` count
const STEP = 0, ENTRY = 1, TOOL = 2, RUN_BUTTON = 3, TAB = 4, RUN_PANEL = 5, DELETE = 6, TEST = 7, ADDRESS = 8, LOAD = 9, FIRST_RUN = 10, TOKEN_FIELD = 11, LOAD_PROCESSES = 12, FIRST_PROCESS = 13, CRED_NAME = 14, CRED_VALUE = 15, CRED_SAVE = 16, CRED_ORIGIN = 17;
// the tools of the toolbar of a wide window, in order
const UNDO = 0, REDO = 1, REMOVE = 2, ARRANGE = 3, FIT = 4, ZOOM_OUT = 5, ZOOM_IN = 6, HAND = 7, NEW = 8, SAVE = 9;
// the buttons of the Run tab: the three scenarios, then the run
const CALM = 0, FLAKY = 1, REFUSING = 2, START = 3;
// the tabs of the inspector
const SETTINGS = 0, PROBLEMS = 1, RUN = 2;
// the palette lists the catalogue in order: the first entry is a trigger (it has no input, so a wire cannot be made to it), the sixth is the first connector (the query, which takes a signal), the seventh the HTTP request (which takes a document, and a trigger)
const TRIGGER = 0, QUERY = 5, HTTP = 6;
// the example flow: schedule 1, query 2, invoice 3, erp 4, dead letters 5, notify 6; five wires.  The controls of the steps are in that order: the ERP is the fourth, and three wires are on it
const ERP = 3;

try {
  await page.setViewportSize({ width: 1400, height: 900 });
  const open = async () => {
    await page.goto(`${base}/web/index.html`);
    await page.waitForFunction(() => window.__module?.exports?.steps, null, { timeout: 60000 });
    await page.waitForTimeout(600);
  };
  await open();
  const ex = (name, ...args) => page.evaluate(([n, a]) => window.__module.exports[n](...a), [name, args]);
  const box = () => page.locator('#gfx').boundingBox();
  const at = async (x, y) => { const b = await box(); return [b.x + x, b.y + y]; };
  const where = async (kind, n) => {
    const x = await ex('probeX', kind, n);
    return x < 0 ? null : at(x, await ex('probeY', kind, n));
  };
  const click = async (kind, n) => {
    const p = await where(kind, n);
    if (!p) throw new Error(`nothing to click: kind ${kind}, n ${n}`);
    await page.mouse.click(p[0], p[1]);
    await page.waitForTimeout(250);
  };
  // the n-th step is the one that was added n-th: the controls are in the order of the flow
  const dragBetween = async ([x0, y0], [x1, y1]) => {
    await page.mouse.move(x0, y0);
    await page.mouse.down();
    for (let k = 1; k <= 8; k++) await page.mouse.move(x0 + ((x1 - x0) * k) / 8, y0 + ((y1 - y0) * k) / 8);
    await page.mouse.up();
    await page.waitForTimeout(250);
  };
  const stepAt = async (id) => at(await ex('stepX', id), await ex('stepY', id)).then(([x, y]) => [x, y]);
  const press = async (key) => { await page.keyboard.press(key); await page.waitForTimeout(150); };
  const look = () => page.evaluate(() => {
    const c = document.getElementById('gfx');
    const d = c.getContext('2d').getImageData(0, 0, c.width, c.height).data;
    const colours = new Set();
    for (let i = 0; i < d.length; i += 4 * 17) colours.add((d[i] << 16) | (d[i + 1] << 8) | d[i + 2]);
    return colours.size;
  });
  const snap = async (name) => { if (shot) await page.screenshot({ path: `${shot}/${name}.png` }); };

  // ── the example opens ─────────────────────────────────────────────────────
  check('the example flow is on show: six steps, five wires, nothing wrong with it', (await ex('steps')) === 6 && (await ex('wires')) === 5 && (await ex('faults')) === 0 && (await ex('cautions')) === 0,
        `${await ex('steps')} steps, ${await ex('wires')} wires, ${await ex('faults')} faults`);
  check('opening is not an edit: nothing to undo, nothing kept', !(await ex('canUndo')) && (await ex('keptLength')) === 0);
  check('the page is painted', (await look()) > 12);
  check('the canvas fills the window under the bar of the site', (await box()).width >= 1399 && (await box()).height > 700, JSON.stringify(await box()));
  check('every step has a control for the keyboard', (await where(STEP, 5)) !== null && (await where(STEP, 6)) === null);
  await snap('example');

  // ── selecting and moving ──────────────────────────────────────────────────
  await click(STEP, 2);
  check('a click selects a step', (await ex('selected')) === 1 && (await ex('firstSelected')) === 3);
  check('and the inspector offers to delete it', (await where(DELETE, 0)) !== null);
  await snap('selected');
  const x0 = await ex('stepX', 3);
  const start = await where(STEP, 2);
  await dragBetween(start, [start[0] + 96, start[1]]);
  check('a drag moves the step', (await ex('stepX', 3)) > x0 + 40, `${x0} -> ${await ex('stepX', 3)}`);
  check('and is one step of undo', await ex('canUndo'));
  await click(TOOL, UNDO);
  check('undo puts it back', (await ex('stepX', 3)) === x0 && !(await ex('canUndo')) && (await ex('canRedo')));
  await click(TOOL, REDO);
  check('redo moves it again', (await ex('stepX', 3)) > x0 + 40);
  await click(TOOL, UNDO);

  // ── the keyboard ──────────────────────────────────────────────────────────
  await click(STEP, ERP);
  await press('Delete');
  check('Delete removes the selected step and its wires', (await ex('steps')) === 5 && (await ex('wires')) === 2, `${await ex('steps')} / ${await ex('wires')}`);
  await press('Control+z');
  check('Ctrl+Z brings them back', (await ex('steps')) === 6 && (await ex('wires')) === 5);
  await press('Control+y');
  check('Ctrl+Y does it again', (await ex('steps')) === 5);
  await press('Control+z');
  await click(STEP, 0);
  const y1 = await ex('stepY', 1);
  await press('ArrowDown');
  check('an arrow moves the selected step one cell of the grid', (await ex('stepY', 1)) === y1 + 16, `${y1} -> ${await ex('stepY', 1)}`);
  await press('Control+z');

  // ── the view ──────────────────────────────────────────────────────────────
  const zoom0 = await ex('zoomPercent');
  const canvas = await box();
  await page.mouse.move(canvas.x + canvas.width / 2, canvas.y + canvas.height / 2);
  await page.mouse.wheel(0, -300);
  await page.waitForTimeout(250);
  check('the wheel zooms in', (await ex('zoomPercent')) > zoom0, `${zoom0}% -> ${await ex('zoomPercent')}%`);
  await click(TOOL, FIT);
  check('fit brings the whole flow back into the window', (await ex('zoomPercent')) === zoom0, `${zoom0}% -> ${await ex('zoomPercent')}%`);
  await click(TOOL, ZOOM_OUT);
  check('zoom out makes it smaller', (await ex('zoomPercent')) < zoom0);
  await click(TOOL, FIT);
  await click(TOOL, HAND);
  check('the hand tool is on', await ex('handOn'));
  await click(TOOL, HAND);
  await snap('view');

  // ── a dry run ─────────────────────────────────────────────────────────────
  await click(RUN_BUTTON, 0);
  check('the Run tab opens with the report: the four steps that ran', (await ex('tabNumber')) === RUN && (await ex('stepsRan')) === 4 && (await ex('tookDeadWay')) === 0, `${await ex('stepsRan')} ran`);
  await snap('run-calm');
  await click(RUN_PANEL, REFUSING);
  check('another scenario ends the report', (await ex('scenarioNumber')) === 2 && (await ex('stepsRan')) === -1);
  await click(RUN_PANEL, START);
  check('when the ERP refuses the invoice goes the way for what is refused, to the dead letters and to finance', (await ex('tookDeadWay')) === 1 && (await ex('stepsRan')) === 5, `${await ex('stepsRan')} ran`);
  await snap('run-refusing');
  await click(RUN_PANEL, FLAKY);
  await click(RUN_PANEL, START);
  check('a flaky connector is tried again, and the wait is counted', (await ex('stepsRan')) === 4 && (await ex('waitedMs')) > 0, `${await ex('stepsRan')} ran, ${await ex('waitedMs')} ms`);
  await click(TAB, SETTINGS);

  // ── a flow of one's own ───────────────────────────────────────────────────
  await click(TOOL, NEW);
  check('a new flow is empty', (await ex('steps')) === 0 && (await ex('wires')) === 0 && !(await ex('canUndo')));
  await snap('empty');
  await click(ENTRY, TRIGGER);
  check('an entry of the palette adds the step and selects it', (await ex('steps')) === 1 && (await ex('selected')) === 1);
  await page.mouse.click(canvas.x + canvas.width - 320, canvas.y + canvas.height - 120);
  await page.waitForTimeout(250);
  check('a click on the empty canvas lets go of it', (await ex('selected')) === 0);
  await click(ENTRY, QUERY);
  check('with nothing selected the new step is not wired', (await ex('steps')) === 2 && (await ex('wires')) === 0);
  const from = [await ex('portX', 1, true, 0), await ex('portY', 1, true, 0)];
  const to = [await ex('portX', 2, false, 0), await ex('portY', 2, false, 0)];
  check('the ports are where the module says', from[0] > 0 && to[0] > 0);
  await dragBetween(await at(...from), await at(...to));
  check('a wire dragged from an output to an input connects them', (await ex('wires')) === 1, `${await ex('wires')} wires`);
  check('the flow has no fault: the query is fed, the schedule feeds it', (await ex('faults')) === 0);
  await snap('own-flow');
  await page.keyboard.press('Control+z');
  await page.waitForTimeout(150);
  check('undo takes the wire away', (await ex('wires')) === 0);
  await click(STEP, 1);
  await click(ENTRY, HTTP);
  check('with a step selected the new one goes to its right, wired to it', (await ex('steps')) === 3 && (await ex('wires')) === 1 && (await ex('stepX', 3)) > (await ex('stepX', 2)));
  await click(TOOL, ARRANGE);
  check('arrange puts the steps in layers, in one step of undo', (await ex('stepX', 1)) < (await ex('stepX', 3)));

  // ── the flow is kept ──────────────────────────────────────────────────────
  check('an edit is kept', (await ex('keptLength')) > 0);
  const stepsBefore = await ex('steps');
  await open();
  check('the next visit opens what was kept', (await ex('steps')) === stepsBefore, `${await ex('steps')} vs ${stepsBefore}`);
  await click(TOOL, NEW);
  await open();
  check('a flow that was cleared stays empty on the next visit', (await ex('steps')) === 0);
  await page.evaluate(() => localStorage.clear());
  await open();
  check('a first visit opens the example', (await ex('steps')) === 6);

  // ── a file ────────────────────────────────────────────────────────────────
  const [download] = await Promise.all([page.waitForEvent('download', { timeout: 5000 }).catch(() => null), click(TOOL, SAVE)]);
  check('save gives the flow as a file named workflow.json', download !== null && download.suggestedFilename() === 'workflow.json', download ? download.suggestedFilename() : 'no download');

  // ── a phone ───────────────────────────────────────────────────────────────
  await page.setViewportSize({ width: 390, height: 800 });
  await open();
  check('a phone shows the canvas alone: no palette', (await where(ENTRY, 0)) === null && (await ex('sheetNumber')) === 0);
  await click(TOOL, 0);
  check('the first tool opens the palette over the canvas', (await ex('sheetNumber')) === 1 && (await where(ENTRY, 0)) !== null);
  await snap('phone-palette');
  await click(ENTRY, TRIGGER);
  check('an entry adds the step and closes the palette', (await ex('steps')) === 7 && (await ex('sheetNumber')) === 0);
  check('a flow opens readable on a phone: from its first step, not shrunk to fit', (await ex('zoomPercent')) === 50 && (await ex('stepX', 1)) >= 0, `${await ex('zoomPercent')} %`);
  await click(STEP, 0);
  check('a tap selects a step and leaves the canvas as it is', (await ex('selected')) === 1 && (await ex('sheetNumber')) === 0);
  await click(TOOL, 1);
  check('the inspector tool opens the inspector over the canvas, with Delete in it', (await ex('sheetNumber')) === 2 && (await where(DELETE, 0)) !== null);
  await snap('phone-inspector');
  // a target for a thumb is 44 px high (AGENTS 15): measured on the page, for the buttons of the inspector and of its tabs, not looked at
  const high = async (kind, n) => ex('probeH', kind, n);
  check('on a phone the buttons of the inspector are drawn 44 px high or more', (await high(DELETE, 0)) >= 43.5 && (await high(TEST, 0)) >= 43.5, `delete ${await high(DELETE, 0)}, test ${await high(TEST, 0)}`);
  check('and so are its tabs', (await high(TAB, 0)) >= 43.5 && (await high(TAB, 2)) >= 43.5, `${await high(TAB, 0)}`);
  await click(TAB, 2);
  check('and the buttons of the Run tab', (await high(RUN_PANEL, 0)) >= 43.5 && (await high(RUN_PANEL, 3)) >= 43.5, `${await high(RUN_PANEL, 0)} ${await high(RUN_PANEL, 3)}`);
  // the Service section is below the scenarios: the inspector scrolls to it
  await page.mouse.move(200, 500);
  await page.mouse.wheel(0, 900);
  await page.waitForTimeout(400);
  await snap('phone-service');
  check('and the Service section: its field is 44 px high or more', (await high(ADDRESS, 0)) >= 43.5, `${await high(ADDRESS, 0)}`);
  await page.mouse.wheel(0, 700);
  await page.waitForTimeout(400);
  await snap('phone-service-more');
  check('and its token field and its buttons', (await high(TOKEN_FIELD, 0)) >= 43.5 && (await high(LOAD, 0)) >= 43.5 && (await high(LOAD_PROCESSES, 0)) >= 43.5, `${await high(TOKEN_FIELD, 0)} ${await high(LOAD, 0)} ${await high(LOAD_PROCESSES, 0)}`);
  await page.mouse.wheel(0, 900);
  await page.waitForTimeout(400);
  await snap('phone-credentials');
  check('and the credentials: the name, the value and the save button', (await high(CRED_NAME, 0)) >= 43.5 && (await high(CRED_ORIGIN, 0)) >= 43.5 && (await high(CRED_VALUE, 0)) >= 43.5 && (await high(CRED_SAVE, 0)) >= 43.5, `${await high(CRED_NAME, 0)} ${await high(CRED_VALUE, 0)} ${await high(CRED_SAVE, 0)}`);

  // ── a process: handed over by a host, drawn in place of the canvas while its tab is open ────────────────────────────────────────────────
  await page.setViewportSize({ width: 1400, height: 900 });
  await open();
  await ex('showProcess');
  await page.waitForTimeout(400);
  check('a process that a host hands over opens its tab', (await ex('processTab')) === 1);
  await snap('process-wide');
  await page.setViewportSize({ width: 390, height: 800 });
  await open();
  await ex('showProcess');
  await page.waitForTimeout(400);
  await snap('process-phone');
  await click(TOOL, 1);
  await page.waitForTimeout(300);
  await snap('process-phone-diagram');
  await page.setViewportSize({ width: 1400, height: 900 });

  // ── the service: the page asks for the runs of a flow with the token that is its own ──────────────────────────────────────────────────────
  await page.setViewportSize({ width: 1400, height: 900 });
  await open();
  const TOKEN = 'S3CRET-TOKEN-1234567890';
  const seen = [];
  await page.route('**/api/runs**', async (route) => {
    seen.push({ url: route.request().url(), authorization: route.request().headers()['authorization'] ?? null });
    await route.fulfill({ status: 200, contentType: 'application/json', body: JSON.stringify([{ epoch: '7', at: '1000', trigger: 1, outcome: 'ran', waitedMs: 0, waiting: [] }]) });
  });
  // the list has no payloads: one run is asked for by itself, with the same token
  const oneRun = [];
  await page.route('**/api/run?**', async (route) => {
    oneRun.push({ url: route.request().url(), authorization: route.request().headers()['authorization'] ?? null });
    await route.fulfill({ status: 200, contentType: 'application/json', body: JSON.stringify({ epoch: '7', at: '1000', trigger: 1, outcome: 'ran', waitedMs: 0, waiting: [], out: [{ step: 1, port: 'out', payload: '{"n":1}' }] }) });
  });
  await click(TAB, RUN);
  await click(ADDRESS, 0);
  await page.waitForTimeout(400);
  await page.keyboard.type(base);
  await page.waitForTimeout(300);
  // the token is typed by the person into its own field: it is kept by the page and drawn as dots
  await click(TOKEN_FIELD, 0);
  await page.waitForTimeout(300);
  await page.keyboard.type(TOKEN);
  await page.waitForTimeout(300);
  check('the token that was typed is kept by the page, under its own key', (await page.evaluate(() => localStorage.getItem('fsharp-wasm-workflow/token'))) === TOKEN);
  await snap('service-typed');
  await click(LOAD, 0);
  await page.waitForTimeout(800);
  await page.mouse.move(1260, 500);
  await page.mouse.wheel(0, 500);
  await page.waitForTimeout(300);
  await snap('service-loaded');
  check('the page asks the service for the runs of the flow by the shared contract, with the token in the header', seen.length === 1 && seen[0].url.includes('/api/runs?flow=1') && seen[0].authorization === `Bearer ${TOKEN}`, JSON.stringify(seen));
  check('the runs that came are listed, one button each', (await where(FIRST_RUN, 0)) !== null);
  await click(FIRST_RUN, 0);
  await page.waitForTimeout(800);
  check('a run that is opened is asked for by itself (flow and epoch), with the token, and drawn', oneRun.length === 1 && oneRun[0].url.includes('/api/run?flow=1&epoch=7') && oneRun[0].authorization === `Bearer ${TOKEN}`, JSON.stringify(oneRun));
  // the processes that the service has, asked by the same contract and the same token
  const asking = [];
  await page.route('**/api/processes**', async (route) => {
    asking.push(route.request().headers()['authorization'] ?? null);
    await route.fulfill({ status: 200, contentType: 'application/json', body: JSON.stringify([{ name: 'Budget', states: [{ name: 'Draft', start: true, final: false, frozen: false }, { name: 'Approved', start: false, final: true, frozen: false }], edges: [{ from: 'Draft', to: 'Approved', event: 'approve', who: 'finance', says: 'Approve' }], problems: [] }]) });
  });
  await click(LOAD_PROCESSES, 0);
  await page.waitForTimeout(800);
  check('the page asks the service for its processes with the same token, and lists them', asking.length === 1 && asking[0] === `Bearer ${TOKEN}` && (await where(FIRST_PROCESS, 0)) !== null, JSON.stringify(asking));
  await click(FIRST_PROCESS, 0);
  await page.waitForTimeout(300);
  check('a process that the service gave opens its tab', (await ex('processTab')) === 1);
  await snap('process-from-service');
  // a credential: the name and the value are typed, the value goes in the body of one request and is in no answer, no log and no screenshot of dots
  const VALUE = 'CRED-VALUE-ABCDEF-123456';
  const puts = [];
  await page.route('**/api/credentials**', async (route) => {
    const req = route.request();
    if (req.method() === 'PUT') { puts.push({ url: req.url(), authorization: req.headers()['authorization'] ?? null, body: req.postData() }); await route.fulfill({ status: 200, contentType: 'application/json', body: JSON.stringify({ saved: 'crm' }) }); }
    else await route.fulfill({ status: 200, contentType: 'application/json', body: JSON.stringify(puts.length ? ['crm'] : []) });
  });
  await click(TAB, RUN);
  await page.mouse.move(1260, 500);
  await page.mouse.wheel(0, 1400);
  await page.waitForTimeout(300);
  await click(CRED_NAME, 0);
  await page.waitForTimeout(300);
  await page.keyboard.type('crm');
  await click(CRED_ORIGIN, 0);
  await page.waitForTimeout(300);
  await page.keyboard.type('https://crm.example');
  await click(CRED_VALUE, 0);
  await page.waitForTimeout(300);
  await page.keyboard.type(VALUE);
  await page.waitForTimeout(300);
  await snap('credential-typed');
  await click(CRED_SAVE, 0);
  await page.waitForTimeout(900);
  check('the credential is saved by its name, with the value in the body of one request and the token in the header', puts.length === 1 && puts[0].url.endsWith('/api/credentials/crm') && puts[0].body === JSON.stringify({ value: VALUE, origin: 'https://crm.example' }) && puts[0].authorization === `Bearer ${TOKEN}`, JSON.stringify(puts));
  await snap('credential-saved');
  check('the value is in no line that the page logged, and in no error', !logs.concat(errors).some((l) => l.includes(VALUE)), 'the value was logged');
  check('the token is in no line that the page logged, and in no error', !logs.concat(errors).some((l) => l.includes(TOKEN)), 'the token was logged');
  check('no error reached the page', errors.length === 0, errors.join(' | '));
  check('an update of the model is quick', (await ex('updateMs')) < 50, String(await ex('updateMs')));
} finally {
  await browser.close();
  server.close();
}
process.exit(failures() ? 1 : 0);
