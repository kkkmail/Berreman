namespace OpticalConstructor.Ui.Tests

open Avalonia
open Avalonia.Automation
open Avalonia.Controls
open Avalonia.Threading
open Xunit
open OpticalConstructor.Controls
open OpticalConstructor.Domain
open OpticalConstructor.Domain.Kit
open OpticalConstructor.Tests
open OpticalConstructor.Ui
open OpticalConstructor.Ui.TableAndElementRotationView

/// Spec 0051 `.manual/010`: setups and experiments sit as many to a line as fit, the chosen one's block under the line it
/// is on; Save and Cancel take Edit's place, and Create and Cancel head what is created; the page row leads with the
/// constructor switch and ends with `?` at its right.
module EntryFlowTests =

    /// A fixed-size child of the panel in `role`.
    let private sized (width : float) (height : float) (role : EntryFlowRole) : Border =
        let child = Border(Width = width, Height = height)
        child.SetValue(EntryFlowPanel.RoleProperty, role) |> ignore
        child

    let private laidOut (panel : EntryFlowPanel) (width : float) : unit =
        panel.Measure(Size(width, infinity))
        panel.Arrange(Rect(0.0, 0.0, width, panel.DesiredSize.Height))

    let private corner (child : Control) : float * float = child.Bounds.X, child.Bounds.Y

    [<Fact>]
    let ``the panel lays its entries out as many to a line as fit, and the detail under the chosen entry's line`` () : unit =
        HeadlessSession.run (fun () ->
            let entries = [ for _ in 1 .. 5 -> sized 100.0 20.0 FlowedEntry ]
            // A detail stretches to the width it is given, as a page's block does.
            let detail = Border(Height = 50.0)
            detail.SetValue(EntryFlowPanel.RoleProperty, FlowedDetail) |> ignore
            let panel = EntryFlowPanel()
            for child in entries @ [ detail ] do
                panel.Children.Add child
            // No chosen entry: the detail goes after the last line.
            laidOut panel 300.0
            Assert.Equal<(float * float) list>([ 0.0, 0.0; 100.0, 0.0; 200.0, 0.0; 0.0, 20.0; 100.0, 20.0 ], entries |> List.map corner)
            Assert.Equal(Rect(0.0, 40.0, 300.0, 50.0), detail.Bounds)
            Assert.Equal(90.0, panel.DesiredSize.Height)
            // The second entry chosen: the detail at the panel's width under the first line, the second line pushed down.
            entries[1].SetValue(EntryFlowPanel.RoleProperty, ChosenFlowedEntry) |> ignore
            Assert.False(panel.IsMeasureValid, "a role's change lays the panel out again")
            laidOut panel 300.0
            Assert.Equal(Rect(0.0, 20.0, 300.0, 50.0), detail.Bounds)
            Assert.Equal<(float * float) list>([ 0.0, 0.0; 100.0, 0.0; 200.0, 0.0; 0.0, 70.0; 100.0, 70.0 ], entries |> List.map corner)
            // Narrower, two to a line: the chosen second entry's line is still the first.
            laidOut panel 250.0
            Assert.Equal<(float * float) list>([ 0.0, 0.0; 100.0, 0.0; 0.0, 70.0; 100.0, 70.0; 0.0, 90.0 ], entries |> List.map corner)
            Assert.Equal(Rect(0.0, 20.0, 250.0, 50.0), detail.Bounds)
            // The last entry chosen: the detail after the last line.
            entries[1].SetValue(EntryFlowPanel.RoleProperty, FlowedEntry) |> ignore
            entries[4].SetValue(EntryFlowPanel.RoleProperty, ChosenFlowedEntry) |> ignore
            laidOut panel 300.0
            Assert.Equal(Rect(0.0, 40.0, 300.0, 50.0), detail.Bounds)
            // Without the detail, nothing opens.
            panel.Children.Remove detail |> ignore
            laidOut panel 300.0
            Assert.Equal(40.0, panel.DesiredSize.Height))

    /// `control`'s bounds in `window`'s coordinates.
    let private boundsIn (window : Window) (control : Control) : Rect =
        match control.TranslatePoint(Point(0.0, 0.0), window) |> Option.ofNullable with
        | Some corner -> Rect(corner, control.Bounds.Size)
        | None -> failwith $"{AutomationProperties.GetAutomationId control} is not in the window"

    /// The kit window over `model`, shown at `width` × `height`; `check` reads it, then it closes.
    let private withShown (model : TableAndElementRotationModel) (width : float) (height : float) (check : Window -> unit) : unit =
        HeadlessSession.run (fun () ->
            let window = ScrollExtentTests.constructorWindow model
            window.Width <- width
            window.Height <- height
            window.Show()
            Dispatcher.UIThread.RunJobs()
            try check window
            finally window.Close())

    /// The entries' lines: their tops, in order, each with the ids on it.
    let private linesOf (window : Window) (ids : ConstructorUiId list) : (float * ConstructorUiId list) list =
        ids
        |> List.map (fun id -> (boundsIn window (UiDriver.ById.findControl window id)).Top, id)
        |> List.groupBy (fun (top, _) -> round top)
        |> List.map (fun (top, onLine) -> top, onLine |> List.map snd)
        |> List.sortBy fst

    /// The entries after the chosen one's line lie under its block, which lies under that line; the lines before it lie
    /// above it (spec 0051 `.manual/010`).
    let private assertBlockUnderChosenLine (window : Window) (ids : ConstructorUiId list) (chosen : ConstructorUiId) (blockTop : float) (blockBottom : float) : unit =
        let lines = linesOf window ids
        Assert.True(lines |> List.exists (fun (_, onLine) -> onLine.Length >= 2), $"the entries must share lines: {lines}")
        let chosenTop = (boundsIn window (UiDriver.ById.findControl window chosen)).Top
        let chosenBottom = (boundsIn window (UiDriver.ById.findControl window chosen)).Bottom
        Assert.True(blockTop >= chosenBottom - 0.5, "the block opens under the chosen entry's line")
        for top, onLine in lines do
            for id in onLine do
                let entry = boundsIn window (UiDriver.ById.findControl window id)
                if round top > round chosenTop then Assert.True(entry.Top >= blockBottom - 0.5, $"{id.value} lies on a later line, under the block")
                else Assert.True(entry.Bottom <= blockTop + 0.5, $"{id.value} lies on the chosen line or above it, over the block")
        Assert.True(lines |> List.exists (fun (top, _) -> round top > round chosenTop), "a line follows the chosen one")

    [<Fact>]
    [<Trait("Category", "ui-smoke")>]
    let ``the Setups page lays the setups out as many to a line as fit, the chosen one's line and table under its line`` () : unit =
        let filled = ScrollExtentTests.filledExperiments ()
        let bench = List.head filled.kitSetups
        let setups = [ for k in 1 .. 14 -> { bench with name = SetupName $"Setup {k:D2}" } ]
        let chosen = List.item 4 setups
        let model = { filled with kitSetups = setups; activeSetupOpt = Some chosen } |> updateTableAndElementRotation (ShowFlowStep SetupsFlowStep)
        withShown model 1000.0 1400.0 (fun window ->
            let ids = setups |> List.map (fun setup -> ConstructorUiId.savedSetup setup.name)
            let line = boundsIn window (UiDriver.ById.findControl window ConstructorUiId.setupLineText)
            let table = boundsIn window (UiDriver.ById.findControl window ConstructorUiId.tableElementCanvas)
            assertBlockUnderChosenLine window ids (ConstructorUiId.savedSetup chosen.name) line.Top table.Bottom
            Assert.Equal("Saved setups", AutomationProperties.GetName (UiDriver.ById.findControl window ConstructorUiId.savedSetups))
            // The element list is gone: the table itself selects its elements, and the readout stays.
            UiDriver.assertAbsent window "TableElementList"
            Assert.StartsWith("Selected:", UiDriver.ById.textOf window ConstructorUiId.teReadout))

    [<Fact>]
    [<Trait("Category", "ui-smoke")>]
    let ``the Experiments page lays the experiments out as many to a line as fit, the chosen one's details under its line`` () : unit =
        let filled = ScrollExtentTests.filledExperiments ()
        let first = List.head filled.experimentCollection.experiments
        let experiments =
            [ for k in 1 .. 14 -> { first with id = Experiments.ExperimentId k; name = Experiments.ExperimentName $"E{k:D2}" } ]
        let chosen = List.item 4 experiments
        let model =
            { filled with experimentCollection = Experiments.ExperimentCollection.ofLoaded experiments }
            |> updateTableAndElementRotation (ShowFlowStep ExperimentsFlowStep)
            |> updateTableAndElementRotation (ChooseExperiment chosen.id)
        withShown model 1000.0 1400.0 (fun window ->
            let ids = experiments |> List.map (fun experiment -> ConstructorUiId.experimentEditButton experiment.id.uiKey)
            let details = boundsIn window (UiDriver.ById.findControl window ConstructorUiId.experimentDetailsText)
            let verbs = boundsIn window (UiDriver.ById.findControl window ConstructorUiId.pageEditButton)
            assertBlockUnderChosenLine window ids (ConstructorUiId.experimentEditButton chosen.id.uiKey) verbs.Top details.Bottom)

    [<Fact>]
    [<Trait("Category", "ui-smoke")>]
    let ``an experiment's Edit gives way to Save and Cancel at the top of its block, and New experiment heads its form with Create and Cancel`` () : unit =
        let editing = ScrollExtentTests.filledExperiments () |> updateTableAndElementRotation BeginPageEdit
        Assert.Equal(EditingPageEntry, editing.pageMode)
        withShown editing 1000.0 1400.0 (fun window ->
            UiDriver.ById.assertAbsent window ConstructorUiId.pageEditButton
            let save = boundsIn window (UiDriver.ById.findControl window ConstructorUiId.pageSaveButton)
            let cancel = boundsIn window (UiDriver.ById.findControl window ConstructorUiId.pageCancelButton)
            let details = boundsIn window (UiDriver.ById.findControl window ConstructorUiId.experimentDetailsText)
            Assert.True(abs (save.Center.Y - cancel.Center.Y) < 1.0, "Save and Cancel share a line")
            Assert.True(save.Bottom <= details.Top + 0.5, "Save and Cancel head the block, over its setup line"))
        withShown (ScrollExtentTests.creatingExperiment ()) 1000.0 1400.0 (fun window ->
            let create = boundsIn window (UiDriver.ById.findControl window ConstructorUiId.pageSaveButton)
            let note = boundsIn window (UiDriver.ById.findControl window ConstructorUiId.recordNoteField)
            Assert.True(create.Bottom <= note.Top, "Create heads the form, over everything it creates"))

    /// `changed`, its draft changed, asked to Cancel and to leave by the page row: each time "Discard your changes?" lies
    /// directly under the row with Cancel (spec 0051 `.manual/012`).
    let internal assertAsksUnderCancel (name : string) (changed : TableAndElementRotationModel) (withWindow : TableAndElementRotationModel -> (Window -> unit) -> unit) : unit =
        Assert.True((changed.pageDraftState = DraftChanged), $"{name}: the draft must have changed")
        let away = if changed.flowStep = ItemsFlowStep then SetupsFlowStep else ItemsFlowStep
        for leave in [ CancelPageDraft; ShowFlowStep away ] do
            let asked = changed |> updateTableAndElementRotation leave
            Assert.True(Option.isSome asked.leaveQuestionOpt, $"{name}: {leave} must ask first")
            withWindow asked (fun window -> UiDriver.ById.assertQuestionUnderCancel window ConstructorUiId.pageCancelButton ConstructorUiId.pageLeaveQuestionText)

    /// Spec 0051 `.manual/012`: "discard changes appears at the top but it must appear under the row with cancel" — on the
    /// Setups, Experiments and Kit pages, in every Edit and Create.
    [<Fact>]
    [<Trait("Category", "ui-smoke")>]
    let ``a changed draft asks "Discard your changes?" under the row with Cancel on Setups, Experiments and Kit`` () : unit =
        let filled = ScrollExtentTests.filledExperiments ()
        let onSetups = filled |> updateTableAndElementRotation (ShowFlowStep SetupsFlowStep)
        let shownAt (model : TableAndElementRotationModel) (check : Window -> unit) : unit = withShown model 1000.0 1400.0 check
        for name, changed in
            [
                "a setup's Edit", ScrollExtentTests.editingSetup () |> updateTableAndElementRotation (AddElement Placement.LinearPolarizer)
                "New setup", onSetups |> updateTableAndElementRotation BeginPageCreate |> updateTableAndElementRotation (SetSetupName (ControlCaption "Bench two"))
                "a setup's Copy…", onSetups |> updateTableAndElementRotation BeginSetupCopy
                "an experiment's Edit", filled |> updateTableAndElementRotation BeginPageEdit |> updateTableAndElementRotation (SetExperimentDraftNotes (ControlCaption "changed"))
                "New experiment", ScrollExtentTests.creatingExperiment ()
                "the naming template's Edit",
                filled
                |> updateTableAndElementRotation (ShowFlowStep KitFlowStep)
                |> updateTableAndElementRotation BeginPageEdit
                |> updateTableAndElementRotation (SetNamingTemplateText (ControlCaption "{source} changed"))
            ] do
            assertAsksUnderCancel name changed shownAt

    [<Fact>]
    [<Trait("Category", "ui-smoke")>]
    let ``the page row leads with the constructor switch, then the pages, and ends with ? at its right`` () : unit =
        let materials, samples, categories, library = ScrollExtentTests.stores ()
        let inverse = SceneTestFixture.inverseScene library (Experiments.createInMemoryExperiments ()) materials samples categories
        for model, switch in [ SceneTestFixture.mainScene (), "Inverse"; inverse, "Main" ] do
            withShown model 1200.0 700.0 (fun window ->
                let row = UiDriver.ById.findControl window ConstructorUiId.pageRow :?> WrapPanel
                let named = row.Children |> Seq.map (fun child -> AutomationProperties.GetAutomationId child) |> List.ofSeq
                let expected =
                    ConstructorUiId.kitSwitchModeButton.value
                    :: (ConstructorFlowStep.stepsOf model.constructorMode |> List.map (fun step -> step.flowUiId.value))
                Assert.Equal<string list>(expected, named)
                Assert.Equal(switch, UiDriver.ById.captionOf window ConstructorUiId.kitSwitchModeButton)
                let help = boundsIn window (UiDriver.ById.findControl window ConstructorUiId.helpButton)
                let last = boundsIn window (UiDriver.ById.findControl window KitFlowStep.flowUiId)
                Assert.Equal("?", UiDriver.ById.captionOf window ConstructorUiId.helpButton)
                Assert.True(help.Left > last.Right, "? sits right of the row's last page")
                Assert.True(help.Right >= window.ClientSize.Width - 12.0, "? is right-aligned")
                Assert.True(abs (help.Top - (boundsIn window row).Top) < 4.0, "? is on the row's first line"))

    /// Spec 0051 `.manual/010`: "[Save] [Cancel] [Copy] and that's all" on the setup's line, however narrow the page: the
    /// line's text wraps beside them rather than push them under it.
    [<Fact>]
    [<Trait("Category", "ui-smoke")>]
    let ``in a setup's Edit, Save, Cancel and Copy… stay on its line's first row at the narrowest page`` () : unit =
        withShown (ScrollExtentTests.editingSetup ()) 560.0 900.0 (fun window ->
            let line = boundsIn window (UiDriver.ById.findControl window ConstructorUiId.setupLineText)
            let verbs =
                [ ConstructorUiId.pageSaveButton; ConstructorUiId.pageCancelButton; ConstructorUiId.copySetupButton ]
                |> List.map (fun id -> id, boundsIn window (UiDriver.ById.findControl window id))
            for id, verb in verbs do
                Assert.True(abs (verb.Center.Y - (snd verbs.Head).Center.Y) < 6.0, $"{id.value} shares the verbs' row: %A{verbs}")
                Assert.True(verb.Top < line.Top + 20.0 && verb.Left >= line.Right - 1.0, $"{id.value} sits right of the line's first row")
            let canvas = boundsIn window (UiDriver.ById.findControl window ConstructorUiId.tableElementCanvas)
            Assert.True(canvas.Top >= line.Bottom, "the table lies under the line"))
