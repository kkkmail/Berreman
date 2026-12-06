# 012 — the operator's comments after `011`, and their fixes

2026-11-28. The operator's comments came in the session, while `011`'s last runs went on; they are kept here verbatim,
then the log of the work they asked for. Nothing is committed: the operator commits.

## The comments

> Here are the comments. Setups => select one setup => edit => change something => cancel => discard changes appears at
> the top but it must appear under the row with cancel. You MUST check and fix pages and all edit => cancel buttons so
> that it is all standardized this way. Look at `CPL-(QZ#0)-CPL` chart. The orange line does not extend till 360. So,
> there seems to be a bug in how the points are normalized and drawn on XY 0 to 360 chart. Fix the issues.

## "Discard your changes?" under the row with Cancel

The question was the page header's, at the top of every page. It is now under the row that holds the draft's Cancel,
on every page, whatever asked it: Cancel, a page of the row, the other constructor, or Close kit.

- **One place**: `KitPageFrame.withDiscardQuestion row` is `row` and, while a leave waits, the question under it;
  `pageHeader` no longer carries it. A question opened by the page row or Close kit, whose Cancel may be scrolled away,
  brings itself into view.
- **Every page's Cancel row passes through it**:
  - Items: an item's Edit and New item…;
  - Setups: a setup's line in Edit, New setup's and Copy…'s name line;
  - Experiments: an experiment's Edit and New experiment's heading;
  - Data: the edit's Save and Cancel, and a split's Apply split and Cancel when a leave asks with the split open;
  - Unknowns: a study's Edit and New study's heading;
  - Fit: New fit run…'s run row;
  - Kit: the naming template's line.
- **The other windows that ask**: Options now asks under its Save and Cancel (it asked above them). The Material, Sample
  and Light-source editors kept their question but dropped Save and Cancel while it showed; the row now stays, the
  question under it. The Category, import and Library windows close without asking, so there is no question to place.

Held by `UiDriver.assertQuestionUnderCancel`: the question lies once, directly under the row holding Cancel. Its facts
cover every state above, each asked by Cancel and by a leave from the page row:

- `EntryFlowTests`: Setups, Experiments and Kit;
- `ItemsPanelTests`, `StudyViewTests` (Unknowns and Fit) and `DataStepTests`;
- `OptionsAndGuideTests`, `MaterialEditorWindowTests`, `SampleEditorWindowTests` and `LightSourceEditorTests`.

On the real desktop, 006-3 drives the comment's own path: Setups, a setup chosen, Edit, an element added from the Add
tab, Cancel. The question lies under the setup's line, which holds Cancel; No keeps the edit, Yes drops it, and the kit is
unchanged. 006-1/006-2 checks the Items edit the same way.

## The CPL-(QZ#0)-CPL chart: the measured line now reaches 360°

The run turns the dial once: `cpl_cpl_day1_main.csv` reads CPL-(QZ#0)-CPL at 100, 80 … 20, 0, then 340, 320 … 120, 100,
19 captures over 360°. The XY view (`ChartSeries.inOneTurn`, `004`'s standing ruling 3) moves each reading into one turn
and sorts by angle, and kept a reading at 0° at 0° only. The measured line therefore ran 0–340° beside the model's 0–360°.
`004`'s ruling 1 had already asked for the other end: "a run read at 0, 20 … 340, 0 ends at 360, not back at 0".

0° and 360° are one angle, so a reading there is now drawn at the end its neighbouring captures lie towards. Beside a
capture under 180° it is drawn at 0°, beside one over 180° at 360°, and at both when it has one of each. CPL-(QZ#0)-CPL's
0° reading, between its captures at 20° and 340°, now opens the line at 0° and closes it at 360°. No point is
interpolated, and the polar view still draws the run as read.

Held by `ChartStyleTests` and `ExperimentControlsTests`:
- the lab run's fact, with its 0° reading now at both ends, and the View chart's drawn XY line, which now ends at 360°;
- the out-of-turn fact, a 720° reading reached from 340° now drawn at 360°;
- a new fact over the committed optics-mueller kit, opened read-only: CPL-(QZ#0)-CPL's chart is a rotation chart, every
  series of its XY view spans 0–360°, and the measured line opens and closes on the 0° reading.

## Decisions

- **The Fit form keeps its order.** I first moved its run row to head the form, as Create heads every other form. The
  form's own approved facts put the mode and calibration choices above the runs (`007` 8.4), so that move was undone,
  and only the question was placed under the row.
- **The Data split's Cancel** still closes the split at once, as `010` called the Data page good. Only the question a
  leave asks with a split open is placed, under the split's row.

## Results

Of the tree the operator committed as `0e3898ba`, with `ExperimentControlsTests`' one updated expectation:

- `dotnet build Berreman.slnx -c Release`: 0 errors; beside the exempt NuGet advisories only the vendored MathNet's two
  `SYSLIB0051`, left as ruled.
- ELEV gate (`-ExcludeRules ELEV004`): OK, 0 findings in 13 projects.
- `OpticalConstructor.Tests`: 1911 of 1911.
- `OpticalConstructor.Ui.Tests`, whole: 1049 of 1051 passed, 1 skipped (AT-2's `Explicit` ensemble), 1 failed: the View
  chart's XY fact in `ExperimentControlsTests` still expected the line to stop short of 360°, as this fix means it no
  longer does. Its expectation is updated; that class and `ChartStyleTests` then passed, 87 of 87.
- `OpticalConstructor.Desktop.Tests`, real desktop:
  - After the changes, the facts they touch passed, 3 of 3: 006-3 (the comment's Setups path), 006-1/006-2 (Items), and
    the View chart's Polar fact.
  - The whole suite run after them failed 26 of 29 at the same step: the kit window never opened after the driver
    typed the `.optics-kit` path into the file dialog. The console session was in use at that moment (`quser`: active,
    idle none), so the typing did not reach the dialog. The run was stopped there; it needs the desktop free. The last
    whole run before these changes (`011`) passed 28 of 29.
- Every changed file is LF.
