# What the Service part needs from an area (for gui#20)

2027-01-02.  Written for the session that builds the areas and drawers of the shell (fsharp-wasm-gui#20), so that the Service part of the workflow editor can be the first thing in one.  Not posted there by
this session: that is the coordinator's or the maintainer's to do.

## What the Service part is today

One section of the **Run** tab of the inspector (`View.runTab`, about 15 controls): the address of the service, the flow number, the token (a secret field), *Load runs* and a button per run, *Load processes* and a button per
process, the credentials (a name, a write-only secret value, *Save*, *Remove*, *Load names*).  The tab is long (a screen and a half on a phone) and has no fifth place to go to: the strip of tabs holds Flow, Issues, Run and
Process and is full at 390 px.

## What it must be, and what the area must offer

| need | why | today |
|---|---|---|
| **A place of its own**, reachable from the toolbar, not a tab of the inspector | the service is not a property of the selected step; it is about the whole flow and the server | a section far down the Run tab |
| **A region that scrolls by itself** with a header that stays | the credentials are below three lists; the name of the place and a close control must stay in reach | the inspector scrolls as a whole |
| **Drawer behaviour on a phone, side panel on a wide screen**, the canvas visible beside it when wide | a run that is opened is shown on the canvas (the run view), so the canvas must not be covered | not possible |
| **Forms**: a text field, a *secret* field with Show, buttons at 44 px drawn (`Theme.roomy`), focus that stays put while the region scrolls | the token and a credential's value are typed here; the value is handed over and the field is emptied | built (`TextField.viewSecret`, `TextBuf`), but every field has to be registered by hand in `Model.fieldOf` |
| **Lists with a selectable row**, and a detail that opens elsewhere (master and detail) | a list of runs; a chosen run opens on the canvas; a list of processes; a chosen one opens its diagram | rows are buttons in a column |
| **A place for a message** that is not the status bar | "saved", "no such credential", "the service answered 401" | the status bar of the whole editor |
| **Measured targets**: every control at least 44 px drawn at 390 px, tested by a page test that scrolls to it | the test of the phone section scrolls by the mouse wheel over a guessed point | hand-made |
| **No value in the tree**: a secret field's text is never in the scene's text or the accessibility tree | the value appears nowhere (tested for the model, console, errors and the one request's body) | `viewSecret` shows dots; the tree is not tested |

## What it does not need

Nothing of a server is in the area: the Service part talks to the service through `Env` (ports of the model), which the page fills; the area only has to hold forms, lists and a detail.
