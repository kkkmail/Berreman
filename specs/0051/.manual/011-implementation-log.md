# 011 — `010`'s comments, implemented

2026-11-28. The operator's comments on the pages after plan `007` are `010-comments.txt`; the request was "Address the
comments". This is the log of that work, kept as it was done. Nothing is committed: the operator commits.

## The comments and what answers them

| `010` says | What changed | Held by |
|---|---|---|
| The setups must sit as many to a line as fit, as before; the block opens under the line the chosen setup is on | `EntryFlowPanel` (`OpticalConstructor.Controls/WindowLayout.fs`): its entries flow as a `WrapPanel` lays them, and the one child marked `FlowedDetail` is placed at the panel's full width under the line holding the `ChosenFlowedEntry`. `KitPageFrame.entryFlow` builds it; the Setups page uses it | `EntryFlowTests` (the panel itself; the Setups page with 14 setups); desktop 006-3 |
| The setup's block repeats `Source: Laser, …` in a list: remove it; keep `Selected: TABLE R1 …` | `tableElementList` and its ids deleted; the read-only table is the readout, the canvas and the selection's details. The canvas already selects its elements | `EntryFlowTests` (no list, the readout kept); desktop "a click on the table selects an element", and 038-8 now reads the slots from the setup's line |
| The wheel must not zoom the table; only Ctrl+wheel zooms | `wheelTarget editability mods`: no modifier is the page's; Ctrl zooms the table; in an editable table Shift, Alt and their Ctrl combinations still turn or zoom the selected element (`wheelAction`). The page-scroll probe (`PageScroll`, `PagePixels`, `pageScrollOf`) is deleted | `ScrollExtentTests` (the rule, and a headless wheel: plain notches scroll to the page's end and never zoom, Ctrl zooms and scrolls nothing); desktop 006-3 turns the real wheel |
| In Edit, Save and Cancel are under the table; the line must read `… Detector 1: Phone [Save] [Cancel] [Copy]`, and that's all | `KitPageFrame.draftVerbs`: Save (withheld until a change) and Cancel as verbs for a line. The setup's line shows them in Edit's place, with Copy…; nothing is under the table, and the Edit's instruction line is gone (it is the help's now). The line is a left-aligned `DockPanel`, its verbs docked right: right after the text when both fit, beside its first row when not | `SetupSaveLoadTests`, `EntryFlowTests` (the narrowest page); desktop 006-3 |
| Help on all screens: a `?` right-aligned in the page row, opening the help in a window of its own, as STL VNC does | See "The help" below | `HelpTests`, `AutomationContractTests` (every page's `?` asks for its page's topic), `ScrollExtentTests` (every help window); desktop 006-1, 006-7/8 |
| Experiments as many to a line as with setups | The Experiments page uses `entryFlow` too | `EntryFlowTests`; desktop 006-4 |
| Main / Inverse first in the row | The page row: the switch, then `stepsOf`'s pages, then `?` docked right | `EntryFlowTests`; desktop 006-1 |
| Data — good, no comments | Unchanged | — |
| Unknowns: Save and Cancel at the bottom; they must take Edit's place at the top | The chosen study's block opens with Save and Cancel in Edit's place | `StudyViewTests`; desktop 006-6 |

## The help

STL VNC's help (`Vnc/Viewer/VncHelpWindow.fs`, `Vnc/ViewerCore/VncHelpText.fs`) is no package Berreman can reference, so its
design is rebuilt here, not its code linked:

- **One Markdown file per topic**, `OpticalConstructor.Controls/help/<topic>.md`, copied beside the app; `HelpTopic` is the
  closed set (the nine kit pages and Options), `ConstructorFlowStep.helpTopic` names a page's.
- **Read once through a proxy**, `HelpProxy.create ()` (the app's folder, never the current directory); a missing file is
  drawn as the path looked for (`HelpError`), never an empty window.
- **Drawn as Markdown**: Markdig parses (as in VNC) into `HelpBlock`s — headings, paragraphs, bullets, numbered items —
  and `HelpRun`s — plain, strong, emphasis, code — each block a `SelectableTextBlock` whose UIA name is its text.
- **A window of its own per topic** (`HelpWindows`): asked again, the open window comes forward, restored from minimised;
  closed, it opens afresh. Esc and F1 close it; F1 on the kit window opens the shown page's help (`attachKey`).
- `PageHelpTexts.fs`, `PageHelp`, `PageControls.pageHelpView` and `pageHelpPanel` are deleted; their texts moved into the
  files, brought up to `010` (the flow, the wheel, Save and Cancel in Edit's place).
- Markdig enters at STL's pin, 1.4.0, in the root `Directory.Build.targets`.

## Decisions where the comments left a choice

- **The same rule on the other pages.** Save and Cancel also take Edit's place on Items (above the label) and Experiments
  (heading the block), and on the Kit page's naming template (on the field's line). Create and Cancel head every
  creation form: New setup's and Copy…'s on the name line, New item's, New experiment's and New study's on the heading.
  The Data page keeps its own, as `010` calls it good.
- **Copy… while a setup is edited** is shown, as `010`'s line has it, but withheld until the edit ends, as Rename is
  (one state at a time, `007` 1.2).
- **The help window is owned by the window that asked for it**, so it stays above the page it explains while the page is
  used; VNC's is unowned.
- **Topics**: the kit pages and Options, the only screens that had help; the Launcher, Library and Materials windows had
  none to move.

## Found on the way, and fixed

- **The Plan page's bottom was out of reach at 1000 × 540.** With the help panel gone its content was just taller than its
  view, and its `Auto` vertical bar came and went with the width it took: viewport 1000 × 468, extent 1000 × 479, no bar.
  The bar is `Visible` now. `ScrollExtentTests`' failure message names each enclosing scroller's viewport, extent and
  offset.
- **On the desktop, the setup's long line pushed Cancel under it in Edit** (optics-mueller's line in an 820 px window):
  the line's `DockPanel` above.
- **The driver**: the help window is found as an owned window and closed by Esc; `clickScrolledIntoView` wheels the page
  until a table element's disc is in view and clicks its centre (AGENTS.md's third way, now that no list selects);
  `wheelOver` turns the wheel with or without Ctrl; `launch` parks the pointer at the screen's corner, since a pointer
  left over the next fact's chart raised its hover and failed the Polar fact's pixel comparison.
- **The ELEV gate's first run** found three findings in the new code, all fixed at their source: `runOf` took a `string`
  beside our types (ELEV010P, now a `ControlCaption`), and `EntryFlowPanel.create` was a second public `create`
  (ELEV015, now the panel's static `createView`).

- **Two desktop facts read the old layout**: 006-4 expected the next experiment under the chosen one's details, which
  now sit beside it on its line, and 038-8 read the slots from the element list; both now read the flow and the setup's
  line, an empty slot's `—` included.

## Results

Of the tree the operator committed as `b2b30d24`, after every fix above:

- `dotnet build Berreman.slnx -c Release`: 0 errors; beside the exempt NuGet advisories only the vendored MathNet's two
  `SYSLIB0051`, left as ruled.
- ELEV gate (`-ExcludeRules ELEV004`): OK, 0 findings in 13 projects, on the final product code.
- `OpticalConstructor.Tests`: 1911 of 1911.
- `OpticalConstructor.Ui.Tests`, whole: 1043 of 1044, 1 skipped (AT-2's `Explicit` ensemble); 15 facts more than before.
- `OpticalConstructor.Desktop.Tests`, real desktop: 28 of 29, 1 skipped (Show in Explorer, for the account reason in
  `005`). The first run failed four facts, all fixed as above.
- Every changed file is LF.
