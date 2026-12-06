namespace OpticalConstructor.Ui.Tests

open System
open System.IO
open System.Text
open Avalonia
open Avalonia.Automation
open Avalonia.Controls
open Avalonia.FuncUI.Types
open Avalonia.Headless
open Avalonia.Input
open Avalonia.Media
open Avalonia.Threading
open Avalonia.VisualTree
open Xunit
open Softellect.Sys.Primitives
open OpticalConstructor.Controls
open OpticalConstructor.Domain
open OpticalConstructor.Domain.Library
open OpticalConstructor.Domain.ItemModels
open OpticalConstructor.Domain.Kit
open OpticalConstructor.Storage
open OpticalConstructor.Storage.KitContentFiles
open OpticalConstructor.Tests
open OpticalConstructor.Ui
open OpticalConstructor.Ui.TableAndElementRotationView
open OpticalConstructor.Ui.ItemsPanelView
open Avalonia.FuncUI.Hosts
open Avalonia.FuncUI.Elmish
open global.Elmish
open OpticalConstructor.Ui.Tests.UiDriver.ById

/// The Items panel's view over the constructor window's model, driven by its messages (spec 0050 S7.2).
module ItemsPanelTests =

    let private cpl1Id : ItemId = ItemId (Guid.Parse "24100000-0000-4000-8000-000000000001")

    let private lp1Id : ItemId = ItemId (Guid.Parse "24100000-0000-4000-8000-000000000002")

    let private circularModel : ItemModelVersion = BuiltinCatalogue.itemModel ItemModelIds.circularPolarizerModelId

    let private circularChoice : ItemModelChoice = LibraryModelChoice circularModel

    let private circularCaption : string = "Circular polarizer (linear polarizer and retarder) v1"

    let private retardance : ParameterName = ParameterName "c2.retardance"

    let private fastAxisOffset : ParameterName = ParameterName "c2.fastAxisOffset"

    let private cpl1Draft : ItemDraft =
        {
            id = cpl1Id
            label = ItemLabel "CPL1"
            model = circularChoice
            dial = DialMounted DialPositive
        }

    let private lp1Draft : ItemDraft =
        {
            id = lp1Id
            label = ItemLabel "LP1"
            model = LibraryModelChoice (BuiltinCatalogue.itemModel ItemModelIds.realLinearPolarizerModelId)
            dial = FixedMounting
        }

    let private update (msg : TableAndElementRotationMsg) (model : TableAndElementRotationModel) : TableAndElementRotationModel =
        updateTableAndElementRotation msg model

    let private itemValue (result : Result<Item, ItemError>) : Item =
        result |> Result.defaultWith (fun error -> failwith error.describe)

    /// Runs over a fresh Main scene in its scratch kit, minting CPL1's id for the add form; the kit is closed at the end.
    let private withScene (run : TableAndElementRotationModel -> unit) : unit =
        let scene = initMain () |> SceneTestFixture.kitSuccess
        try run { scene with itemIds = { mintItemId = fun () -> cpl1Id } }
        finally scene.kit.close () |> SceneTestFixture.kitSuccess

    /// Shows `itemsPanelView` over `model` headless at 1000 × 700, as `ScrollExtentTests.constructorWindow` mounts a
    /// view, runs `check` over the window, then closes it.
    /// `model` with the item `id` chosen: a press on it, unless it already is (a second press would close it, spec 0051
    /// `.manual/007` 1.2).
    let private chosenItem (id : ItemId) (model : TableAndElementRotationModel) : TableAndElementRotationModel =
        match model.selectedItemOpt with
        | Some chosen when chosen = id -> model
        | Some _
        | None -> updateTableAndElementRotation (SelectKitItem id) model

    /// `model` on the Items page with the item `id` chosen and in Edit (spec 0051 `.manual/007` 4.2).
    let private inItemEdit (id : ItemId) (model : TableAndElementRotationModel) : TableAndElementRotationModel =
        let editing = model |> updateTableAndElementRotation (ShowFlowStep ItemsFlowStep) |> chosenItem id |> updateTableAndElementRotation BeginPageEdit
        Assert.Equal<PageMode>(EditingPageEntry, editing.pageMode)
        editing

    let private withItemsPanel (model : TableAndElementRotationModel) (check : Window -> unit) : unit =
        let window = HostWindow()
        Program.mkSimple (fun () -> model) updateTableAndElementRotation itemsPanelView |> Program.withHost window |> Program.run
        window.Width <- 1000.0
        window.Height <- 700.0
        try
            window.Show()
            Dispatcher.UIThread.RunJobs()
            check window
        finally
            window.Close()
            Dispatcher.UIThread.RunJobs()

    /// Every control under `root` carrying `id` as its AutomationId.
    let private controlsUnder (root : Visual) (id : ConstructorUiId) : Control list =
        root.GetVisualDescendants()
        |> Seq.choose (function :? Control as control -> Some control | _ -> None)
        |> Seq.filter (fun control -> AutomationProperties.GetAutomationId control = id.value)
        |> List.ofSeq

    /// The AutomationId a list child carries, or the one of the box it holds at its caption's width.
    let private listIdOf (child : Control) : string option =
        let carried (control : Control) : string option =
            match AutomationProperties.GetAutomationId control with
            | null | "" -> None
            | id -> Some id
        match carried child, child with
        | Some id, _ -> Some id
        | None, (:? Border as holder) ->
            match holder.Child with
            | null -> None
            | box -> carried box
        | None, _ -> None

    /// The ids of `panel`'s children that carry one, in order.
    let private childIds (panel : Panel) : string list =
        panel.Children |> Seq.choose listIdOf |> List.ofSeq

    /// The window position of the control's top-left corner.
    let private topLeftOf (window : Window) (control : Control) : Point =
        match control.TranslatePoint(Point(0.0, 0.0), window) |> Option.ofNullable with
        | Some point -> point
        | None -> failwith $"{AutomationProperties.GetAutomationId control} has no position in its window"

    /// The two boxes share a row, `right` beyond `left`'s right edge.
    let private assertOneRowRightOf (window : Window) (left : ConstructorUiId) (right : ConstructorUiId) : unit =
        let leftBox = findControl window left
        let rightBox = findControl window right
        let leftAt = topLeftOf window leftBox
        let rightAt = topLeftOf window rightBox
        Assert.Equal(leftAt.Y, rightAt.Y, 6)
        Assert.True(rightAt.X > leftAt.X + leftBox.Bounds.Width, $"{right.value} must sit right of {left.value}, past a gap")

    /// The texts of the grid cells right of the parameter's name box, in column order.
    let private gridCellsOf (window : Window) (name : ParameterName) : string list =
        let grid = UiDriver.gridIn (findControl window ConstructorUiId.itemParameterGrid)
        let row =
            grid.Children
            |> Seq.filter (fun cell -> Grid.GetRow cell > 0 && Grid.GetColumn cell = 0 && UiDriver.cellTextOf cell = name.value)
            |> Seq.map Grid.GetRow
            |> Seq.tryHead
            |> Option.defaultWith (fun () -> failwith $"{name.value} must have a row in the parameter grid")
        grid.Children
        |> Seq.filter (fun cell -> Grid.GetRow cell = row && Grid.GetColumn cell > 0)
        |> Seq.sortBy Grid.GetColumn
        |> Seq.map UiDriver.cellTextOf
        |> List.ofSeq

    /// Writes `CPL1.jpg` into a new folder under the test run's output, outside every kit, and deletes it at the end.
    let private withPhotoFile (run : FileName -> unit) : unit =
        let folder = Path.Combine(System.AppContext.BaseDirectory, "ItemsPanelTests", Guid.NewGuid().ToString())
        Directory.CreateDirectory folder |> ignore
        let photo = FileName (Path.Combine(folder, "CPL1.jpg"))
        File.WriteAllBytes(photo.value, Encoding.UTF8.GetBytes "CPL1 on its mount")
        try run photo
        finally Directory.Delete(folder, true)

    [<Fact>]
    let ``the Items panel UiIds are the stable intent-named ids`` () : unit =
        let fixedIds : (ConstructorUiId * string) list =
            [
                ConstructorUiId.itemsPanel, "ItemsPanel"
                ConstructorUiId.kitItemList, "KitItemList"
                ConstructorUiId.newItemButton, "NewItemButton"
                ConstructorUiId.addItemOfferList, "AddItemOfferList"
                ConstructorUiId.addItemChosenText, "AddItemChosenText"
                ConstructorUiId.addItemChooseModelButton, "AddItemChooseModelButton"
                ConstructorUiId.newItemLabelField, "NewItemLabelField"
                ConstructorUiId.itemLabelField, "ItemLabelField"
                ConstructorUiId.itemModelText, "ItemModelText"
                ConstructorUiId.itemDialText, "ItemDialText"
                ConstructorUiId.itemNotesField, "ItemNotesField"
                ConstructorUiId.itemPhotoText, "ItemPhotoText"
                ConstructorUiId.itemChoosePhotoButton, "ItemChoosePhotoButton"
                ConstructorUiId.itemRemovePhotoButton, "ItemRemovePhotoButton"
                ConstructorUiId.itemParameterGrid, "ItemParameterGrid"
                ConstructorUiId.parameterEditPanel, "ParameterEditPanel"
                ConstructorUiId.parameterEditKnownChoice, "ParameterEditKnownChoice"
                ConstructorUiId.parameterEditUnknownChoice, "ParameterEditUnknownChoice"
                ConstructorUiId.parameterEditValueField, "ParameterEditValueField"
                ConstructorUiId.parameterEditLowerField, "ParameterEditLowerField"
                ConstructorUiId.parameterEditUpperField, "ParameterEditUpperField"
                ConstructorUiId.parameterEditPriorSigmaField, "ParameterEditPriorSigmaField"
                ConstructorUiId.parameterEditSetButton, "ParameterEditSetButton"
                ConstructorUiId.parameterEditCancelButton, "ParameterEditCancelButton"
                ConstructorUiId.itemRevisionList, "ItemRevisionList"
            ]
        for id, text in fixedIds do
            Assert.Equal(text, id.value)
        Assert.Equal(fixedIds.Length, fixedIds |> List.distinctBy (fun (id, _) -> id) |> List.length)

        let testItem = ItemId (Guid.Parse "24100000-0000-4000-8000-0000000000aa")
        Assert.Equal("KitItemRow_24100000-0000-4000-8000-0000000000aa", (ConstructorUiId.kitItemRow testItem).value)
        Assert.Equal("AddItemOffer_33486eec-836a-4cbf-ac79-e3f14439ad4b_v1", (ConstructorUiId.addItemOffer circularChoice).value)
        Assert.Equal("NewItemDial_Negative", (ConstructorUiId.newItemDialChoice (DialMounted DialNegative)).value)
        Assert.Equal("NewItemDial_Positive", (ConstructorUiId.newItemDialChoice (DialMounted DialPositive)).value)
        Assert.Equal("NewItemDial_Fixed", (ConstructorUiId.newItemDialChoice FixedMounting).value)
        Assert.Equal("ItemParameterRow_c2.retardance", (ConstructorUiId.itemParameterRow retardance).value)
        Assert.Equal("ItemRevisionRow_1", (ConstructorUiId.itemRevisionRow ItemRevision.first).value)

        // An offer's id and caption carry its model's GUID and version, and a bound one its binding, so two presets
        // or samples under one model stay distinct. The binding models are step 210's shipped entries.
        let sourceModel = BuiltinCatalogue.itemModel ItemModelIds.sourcePresetItemModelId
        let polarizerModel = BuiltinCatalogue.itemModel ItemModelIds.idealPolarizerItemModelId
        let sampleModel = BuiltinCatalogue.itemModel ItemModelIds.stackSampleItemModelId
        let polarizers =
            BuiltinCatalogue.presets ()
            |> List.choose (fun entry ->
                match entry with
                | PolarizerItem polarizer -> Some polarizer
                | SampleItem _ | SourceItem _ | DetectorItem _ -> None)
        let sourceOffers = BuiltinCatalogue.sources () |> List.truncate 2 |> List.map (fun source -> SourcePresetChoice (sourceModel, source))
        let polarizerOffers = polarizers |> List.truncate 2 |> List.map (fun polarizer -> PolarizerPresetChoice (polarizerModel, polarizer))
        let sampleOffers =
            BuiltinCatalogue.samples ()
            |> List.truncate 2
            |> List.map (fun sample -> StackSampleChoice (sampleModel, SampleVersionId.firstOf sample.id, sample))
        for offers in [ sourceOffers; polarizerOffers; sampleOffers ] do
            Assert.Equal(2, offers.Length)
            Assert.NotEqual<ConstructorUiId>(ConstructorUiId.addItemOffer offers.[0], ConstructorUiId.addItemOffer offers.[1])
            Assert.NotEqual<ControlCaption>(offers.[0].caption, offers.[1].caption)
        match sourceOffers.[0] with
        | SourcePresetChoice (_, source) ->
            Assert.Equal($"AddItemOffer_239b0cfb-9938-5f3b-a767-c4252ea671b6_v1_{source.id.value}", (ConstructorUiId.addItemOffer sourceOffers.[0]).value)
            Assert.Equal(
                $"{source.name.value} ({source.id.value}) — Light source (preset binding) v1 (239b0cfb-9938-5f3b-a767-c4252ea671b6)",
                sourceOffers.[0].caption.value)
        | other -> Assert.Fail $"The first source offer must bind a source preset, not {(ConstructorUiId.addItemOffer other).value}."
        match polarizerOffers.[0] with
        | PolarizerPresetChoice (_, polarizer) ->
            Assert.Equal($"AddItemOffer_d47e5ce3-3e74-5058-848e-3aa54930e377_v1_{polarizer.id.value}", (ConstructorUiId.addItemOffer polarizerOffers.[0]).value)
            Assert.EndsWith("v1 (d47e5ce3-3e74-5058-848e-3aa54930e377)", polarizerOffers.[0].caption.value)
            Assert.StartsWith($"{polarizer.name.value} ({polarizer.id.value}) — ", polarizerOffers.[0].caption.value)
        | other -> Assert.Fail $"The first polarizer offer must bind a polarizer preset, not {(ConstructorUiId.addItemOffer other).value}."
        match sampleOffers.[0] with
        | StackSampleChoice (_, version, sample) ->
            Assert.Equal(
                $"AddItemOffer_4d13ecb1-2006-576f-99e7-e8bc266e8624_v1_{sample.id.value}_v1",
                (ConstructorUiId.addItemOffer sampleOffers.[0]).value)
            Assert.Equal(
                $"{sample.name.value} v1 ({version.sampleId.value}) — Sample by stack v1 (4d13ecb1-2006-576f-99e7-e8bc266e8624)",
                sampleOffers.[0].caption.value)
        | other -> Assert.Fail $"The first sample offer must bind a sample, not {(ConstructorUiId.addItemOffer other).value}."
        Assert.Equal($"{circularCaption} (33486eec-836a-4cbf-ac79-e3f14439ad4b)", circularChoice.caption.value)

    /// Spec 0051 `.manual/003` 5.5: the photo itself shows as a thumbnail; a missing photo file shows its name alone.
    /// Headless drawing stubs every bitmap, so decoding itself is the real desktop's to show.
    [<Fact>]
    let ``the Items panel shows the selected item's photo as a thumbnail`` () : unit =
        HeadlessSession.run (fun () ->
            withScene (fun scene ->
                let folder = Path.Combine(AppContext.BaseDirectory, "ItemsPanelTests", Guid.NewGuid().ToString "N")
                Directory.CreateDirectory(Path.Combine(folder, "data")) |> ignore
                // A 1 × 1 PNG.
                let png = Convert.FromBase64String "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg=="
                File.WriteAllBytes(Path.Combine(folder, "data", "CPL1.png"), png)
                let added = scene |> update (AddItem cpl1Draft)
                let photographed (path : string) : TableAndElementRotationModel =
                    {
                        added with
                            kitFolderOpt = Some (KitFolder (FolderName folder))
                            kitItems =
                                added.kitItems
                                |> List.map (fun item -> if item.id = cpl1Id then item.withPhoto (Some (KitRelativePath path)) else item)
                    }
                    |> chosenItem cpl1Id
                withItemsPanel (photographed "data/CPL1.png") (fun window ->
                    let image = Assert.IsType<Image>(findControl window ConstructorUiId.itemPhotoImage)
                    Assert.NotNull(image.Source)
                    Assert.Equal("Photo: data/CPL1.png", textOf window ConstructorUiId.itemPhotoText))
                withItemsPanel (photographed "data/missing.png") (fun window ->
                    assertAbsent window ConstructorUiId.itemPhotoImage
                    Assert.Equal("Photo: data/missing.png", textOf window ConstructorUiId.itemPhotoText))))

    [<Fact>]
    let ``the Items panel lists the kit's items and shows the selected item's model, dial, notes, photo, parameters and revisions`` () : unit =
        HeadlessSession.run (fun () ->
            withScene (fun scene ->
                let added = scene |> update (AddItem cpl1Draft) |> update (AddItem lp1Draft)
                Assert.Equal<ControlCaption option>(None, added.kitRefusalOpt)
                let calibration : Parameter =
                    {
                        name = fastAxisOffset
                        state =
                            CalibratedParameter
                                {
                                    value = ParameterValue 0.01
                                    sigma = ParameterSigma 0.002
                                    fitRun = FitRunName "QZ-LR@20261101T120000Z"
                                }
                    }
                let published =
                    let cpl1 = added.kitItems |> List.find (fun item -> item.id = cpl1Id)
                    let revised = cpl1.publishRevision [ calibration ] |> itemValue
                    (revised.withNotes (ItemNotes "On the analyzer dial")).withPhoto (Some (KitRelativePath "data/CPL1.jpg"))
                let model =
                    {
                        added with kitItems = added.kitItems |> List.map (fun item -> if item.id = cpl1Id then published else item)
                    }
                    |> chosenItem cpl1Id
                withItemsPanel model (fun window ->
                    let list = Assert.IsType<StackPanel>(findControl window ConstructorUiId.kitItemList)
                    Assert.Equal<string list>(
                        [ (ConstructorUiId.kitItemRow cpl1Id).value; (ConstructorUiId.kitItemRow lp1Id).value ],
                        childIds list)
                    Assert.Equal($"CPL1 — {circularCaption} — revision 2", captionOf window (ConstructorUiId.kitItemRow cpl1Id))
                    Assert.Equal("LP1 — Real linear polarizer v1 — revision 1", captionOf window (ConstructorUiId.kitItemRow lp1Id))
                    // The selected row is filled; the other is a verb.
                    let fillOf (id : ConstructorUiId) : Color =
                        UiDriver.fillOfControl (findControl window id)
                    Assert.Equal(PositiveCommand.fill, fillOf (ConstructorUiId.kitItemRow cpl1Id))
                    Assert.NotEqual(PositiveCommand.fill, fillOf (ConstructorUiId.kitItemRow lp1Id))

                    // Spec 0051 `.manual/007` 4.2: the details are read-only under the chosen item, with its Edit.
                    Assert.Equal("Edit", captionOf window ConstructorUiId.pageEditButton)
                    Assert.Equal($"Model: {circularCaption}", textOf window ConstructorUiId.itemModelText)
                    Assert.Equal("Dial: On a dial, sign +1", textOf window ConstructorUiId.itemDialText)
                    Assert.Equal("Notes: On the analyzer dial", textOf window ConstructorUiId.itemNotesText)
                    Assert.Equal("Photo: data/CPL1.jpg", textOf window ConstructorUiId.itemPhotoText)
                    for absent in [ ConstructorUiId.itemLabelField; ConstructorUiId.itemNotesField; ConstructorUiId.itemChoosePhotoButton; ConstructorUiId.pageSaveButton ] do
                        assertAbsent window absent

                    let grid = UiDriver.gridIn (findControl window ConstructorUiId.itemParameterGrid)
                    let parameterRows =
                        published.parameters |> List.map (fun parameter -> ConstructorUiId.itemParameterRow parameter.name)
                    Assert.Equal(5, parameterRows.Length)
                    // Browsing shows the names as text; Edit makes each a button that opens its editor (spec 0051 `.manual/007` 4.2).
                    for id in parameterRows do
                        Assert.Empty(controlsUnder grid id)
                    let firstColumn =
                        grid.Children
                        |> Seq.filter (fun cell -> Grid.GetRow cell > 0 && Grid.GetColumn cell = 0)
                        |> Seq.sortBy Grid.GetRow
                        |> Seq.map UiDriver.cellTextOf
                        |> List.ofSeq
                    Assert.Equal<string list>([ "c1.extinctionRatio"; "c1.axisOffset"; "c2.retardance"; "c2.fastAxisOffset"; "dialZero" ], firstColumn)
                    Assert.Equal<string list>([ "Calibrated"; "0.01"; "—"; "0.002"; "Fit run QZ-LR@20261101T120000Z" ], gridCellsOf window fastAxisOffset)
                    Assert.Equal<string list>([ "Known"; "1.5708"; "—"; "—"; "Given" ], gridCellsOf window retardance)
                    let headers =
                        grid.Children
                        |> Seq.filter (fun cell -> Grid.GetRow cell = 0)
                        |> Seq.sortBy Grid.GetColumn
                        |> Seq.map UiDriver.cellTextOf
                        |> List.ofSeq
                    Assert.Equal<string list>([ "Parameter"; "State"; "Value"; "Bounds"; "σ"; "Provenance" ], headers)

                    let revisions = Assert.IsType<StackPanel>(findControl window ConstructorUiId.itemRevisionList)
                    Assert.Equal<string list>(
                        [ (ConstructorUiId.itemRevisionRow (ItemRevision 2)).value; (ConstructorUiId.itemRevisionRow ItemRevision.first).value ],
                        childIds revisions)
                    Assert.Equal("Revision 2 (current)", textOf window (ConstructorUiId.itemRevisionRow (ItemRevision 2)))
                    Assert.Equal(
                        "Revision 1: c1.extinctionRatio 0, c1.axisOffset 0, c2.retardance 1.5708, c2.fastAxisOffset 0, dialZero 0",
                        textOf window (ConstructorUiId.itemRevisionRow ItemRevision.first)))

                // Edit opens the label, the notes and the photo in place, and Save waits for a change.
                withItemsPanel (model |> inItemEdit cpl1Id) (fun window ->
                    let label = Assert.IsType<TextBox>(findControl window ConstructorUiId.itemLabelField)
                    Assert.Equal("CPL1", label.Text)
                    let notes = Assert.IsType<TextBox>(findControl window ConstructorUiId.itemNotesField)
                    Assert.Equal("On the analyzer dial", notes.Text)
                    Assert.True(notes.AcceptsReturn, "the notes take returns")
                    Assert.Equal("Choose photo…", captionOf window ConstructorUiId.itemChoosePhotoButton)
                    Assert.Equal("Remove photo", captionOf window ConstructorUiId.itemRemovePhotoButton)
                    Assert.False((findControl window ConstructorUiId.pageSaveButton).IsEnabled, "Save waits for a change"))

                // A bound item names its preset or sample beside its stored model, and a model the store does not
                // hold is the missing-model condition, never the preset's name alone.
                let source = List.head (BuiltinCatalogue.sources ())
                let sample = List.head (BuiltinCatalogue.samples ())
                let sourceItemId = ItemId (Guid.Parse "24100000-0000-4000-8000-000000000003")
                let sampleItemId = ItemId (Guid.Parse "24100000-0000-4000-8000-000000000004")
                let sourceDraft : ItemDraft =
                    {
                        id = sourceItemId
                        label = ItemLabel "SRC1"
                        model = SourcePresetChoice (BuiltinCatalogue.itemModel ItemModelIds.sourcePresetItemModelId, source)
                        dial = FixedMounting
                    }
                let sampleDraft : ItemDraft =
                    {
                        id = sampleItemId
                        label = ItemLabel "S1"
                        model = StackSampleChoice (BuiltinCatalogue.itemModel ItemModelIds.stackSampleItemModelId, SampleVersionId.firstOf sample.id, sample)
                        dial = FixedMounting
                    }
                let bound = model |> update (AddItem sourceDraft) |> update (AddItem sampleDraft) |> chosenItem sourceItemId
                Assert.Equal<ControlCaption option>(None, bound.kitRefusalOpt)
                withItemsPanel bound (fun window ->
                    Assert.Equal(
                        $"SRC1 — {source.name.value} (Light source (preset binding) v1) — revision 1",
                        captionOf window (ConstructorUiId.kitItemRow sourceItemId))
                    Assert.Equal($"S1 — {sample.name.value} v1 (Sample by stack v1) — revision 1", captionOf window (ConstructorUiId.kitItemRow sampleItemId))
                    Assert.Equal($"Model: {source.name.value} (Light source (preset binding) v1)", textOf window ConstructorUiId.itemModelText)
                    Assert.Equal("Dial: Fixed mounting", textOf window ConstructorUiId.itemDialText))
                // The revisions list the current one, then the earlier ones newest first.
                let twicePublished =
                    let sourceItem = bound.kitItems |> List.find (fun item -> item.id = sourceItemId)
                    sourceItem.publishRevision [] |> Result.bind (fun revised -> revised.publishRevision []) |> itemValue
                let republished =
                    {
                        bound with kitItems = bound.kitItems |> List.map (fun item -> if item.id = sourceItemId then twicePublished else item)
                    }
                withItemsPanel republished (fun window ->
                    let revisions = Assert.IsType<StackPanel>(findControl window ConstructorUiId.itemRevisionList)
                    Assert.Equal<string list>(
                        [ 3; 2; 1 ] |> List.map (fun revision -> (ConstructorUiId.itemRevisionRow (ItemRevision revision)).value),
                        childIds revisions)
                    Assert.Equal("Revision 3 (current)", textOf window (ConstructorUiId.itemRevisionRow (ItemRevision 3)))
                    Assert.StartsWith("Revision 2: azimuth 0, ", textOf window (ConstructorUiId.itemRevisionRow (ItemRevision 2))))
                let unheld = { bound with itemModels = ItemModelProxy.createInMemory () }
                withItemsPanel unheld (fun window ->
                    Assert.Equal("CPL1 — (model not in the library) — revision 2", captionOf window (ConstructorUiId.kitItemRow cpl1Id))
                    for id, label in [ lp1Id, "LP1"; sourceItemId, "SRC1"; sampleItemId, "S1" ] do
                        Assert.Equal($"{label} — (model not in the library) — revision 1", captionOf window (ConstructorUiId.kitItemRow id))
                    Assert.Equal("Model: (model not in the library)", textOf window ConstructorUiId.itemModelText))

                // With no item, the list says so and no item is shown.
                withItemsPanel scene (fun window ->
                    // Spec 0051 `.manual/007` 4.1: with no item, the page says where one comes from, and holds no list.
                    Assert.Contains(
                        "This kit holds no item yet: New item… adds one from the library.",
                        window.GetVisualDescendants() |> Seq.choose (function :? TextBlock as text -> Option.ofObj text.Text | _ -> None))
                    Assert.Equal("New item…", captionOf window ConstructorUiId.newItemButton)
                    for absent in [ ConstructorUiId.kitItemList; ConstructorUiId.itemLabelField; ConstructorUiId.itemParameterGrid; ConstructorUiId.itemRevisionList; ConstructorUiId.addItemOfferList ] do
                        assertAbsent window absent)))

    [<Fact>]
    let ``the model chooser lists the library models by kind, narrows by the filter and withholds Choose until one is chosen`` () : unit =
        // Spec 0051 `.manual/007` 4.3: New item… opens the chooser in a window of its own over the add form's offers.
        HeadlessSession.run (fun () ->
            withScene (fun scene ->
                let opened = scene |> update OpenAddItemForm
                let form = opened.addItemFormOpt |> Option.defaultWith (fun () -> failwith "The add form must be open.")
                let chooser = ItemModelChooserView.ItemModelChooserModel.ofRequest { offers = form.offers; chosenOpt = None; onChosen = ignore }
                let confirmed = ResizeArray<ItemModelChoice>()
                let withChooser (model : ItemModelChooserView.ItemModelChooserModel) (check : Window -> unit) : unit =
                    let window = Window(Width = 1000.0, Height = 700.0)
                    window.Content <- Avalonia.FuncUI.Component(fun _ -> ItemModelChooserView.itemModelChooserView model ignore confirmed.Add ignore)
                    try
                        window.Show()
                        Dispatcher.UIThread.RunJobs()
                        check window
                    finally
                        window.Close()
                withChooser chooser (fun window ->
                    let offerList = Assert.IsType<ScrollViewer>(findControl window ConstructorUiId.addItemOfferList)
                    Assert.Single(controlsUnder offerList (ConstructorUiId.addItemOffer circularChoice)) |> ignore
                    let offers = Assert.IsType<StackPanel>(offerList.Content)
                    let headings =
                        offers.Children
                        |> Seq.choose (function :? TextBlock as heading -> Some heading.Text | _ -> None)
                        |> List.ofSeq
                    Assert.Equal<string list>([ "Item models"; "Light sources"; "Polarizers"; "Samples" ], headings)
                    let offerIds = form.offers |> List.map (fun offer -> (ConstructorUiId.addItemOffer offer).value)
                    Assert.Equal<string list>(offerIds, childIds offers)
                    Assert.False((findControl window ConstructorUiId.itemModelChooserChooseButton).IsEnabled, "Choose waits for a choice")
                    assertOneRowRightOf window ConstructorUiId.itemModelChooserChooseButton ConstructorUiId.itemModelChooserCancelButton)
                // The filter keeps the offers holding every typed word; a press chooses one, and Choose hands it over.
                let narrowed = chooser |> ItemModelChooserView.updateItemModelChooser (ItemModelChooserView.SetChooserFilter (ControlCaption "circular"))
                Assert.Contains(circularChoice, narrowed.shown)
                Assert.True(narrowed.shown.Length < form.offers.Length, "the filter narrows the offers")
                let picked = narrowed |> ItemModelChooserView.updateItemModelChooser (ItemModelChooserView.ChooseChooserOffer circularChoice)
                Assert.Equal(Some circularChoice, picked.chosenOpt)
                withChooser picked (fun window ->
                    Assert.True((findControl window ConstructorUiId.itemModelChooserChooseButton).IsEnabled, "Choose is offered once one is chosen")
                    clickOn window ConstructorUiId.itemModelChooserChooseButton
                    Assert.Equal<ItemModelChoice list>([ circularChoice ], List.ofSeq confirmed))))

    [<Fact>]
    let ``the creation form shows the chosen model, Choose another model…, the label and the mounting, Create and Cancel on one row`` () : unit =
        HeadlessSession.run (fun () ->
            withScene (fun scene ->
                let creating = scene |> update (ShowFlowStep ItemsFlowStep) |> update BeginPageCreate
                Assert.Equal<PageMode>(CreatingPageEntry, creating.pageMode)
                withItemsPanel creating (fun window ->
                    Assert.Equal("Model: none chosen yet — choose one in the library.", textOf window ConstructorUiId.addItemChosenText)
                    Assert.Equal("Choose a model from the library…", captionOf window ConstructorUiId.addItemChooseModelButton)
                    assertAbsent window ConstructorUiId.newItemButton
                    Assert.Equal("Fixed mounting", captionOf window (ConstructorUiId.newItemDialChoice FixedMounting))
                    Assert.Equal("On a dial, sign −1", captionOf window (ConstructorUiId.newItemDialChoice (DialMounted DialNegative))))
                let filled =
                    creating
                    |> update (ChooseNewItemModel circularChoice)
                    |> update (SetNewItemLabel (ControlCaption "CPL1"))
                withItemsPanel filled (fun window ->
                    Assert.Equal($"Model: {circularChoice.caption.value}", textOf window ConstructorUiId.addItemChosenText)
                    Assert.Equal("Choose another model…", captionOf window ConstructorUiId.addItemChooseModelButton)
                    Assert.Equal("CPL1", Assert.IsType<TextBox>(findControl window ConstructorUiId.newItemLabelField).Text)
                    Assert.Equal("Create", captionOf window ConstructorUiId.pageSaveButton)
                    Assert.True((findControl window ConstructorUiId.pageSaveButton).IsEnabled, "Create is offered for a chosen model")
                    assertOneRowRightOf window ConstructorUiId.pageSaveButton ConstructorUiId.pageCancelButton)))

    /// Spec 0051 `.manual/010`: Save and Cancel take Edit's place at the top of the item's block, and Create and Cancel
    /// head the creation form.
    [<Fact>]
    let ``an item's Edit gives way to Save and Cancel at the top of its block, and Create and Cancel head the creation form`` () : unit =
        HeadlessSession.run (fun () ->
            withScene (fun scene ->
                let top (window : Window) (id : ConstructorUiId) : float =
                    match (findControl window id).TranslatePoint(Point(0.0, 0.0), window) |> Option.ofNullable with
                    | Some corner -> corner.Y
                    | None -> nan
                let editing = scene |> update (AddItem cpl1Draft) |> inItemEdit cpl1Id
                withItemsPanel editing (fun window ->
                    assertAbsent window ConstructorUiId.pageEditButton
                    assertOneRowRightOf window ConstructorUiId.pageSaveButton ConstructorUiId.pageCancelButton
                    Assert.True(top window ConstructorUiId.pageSaveButton < top window ConstructorUiId.itemLabelField, "Save and Cancel head the item's edit"))
                let creating = scene |> update (ShowFlowStep ItemsFlowStep) |> update BeginPageCreate
                withItemsPanel creating (fun window ->
                    assertOneRowRightOf window ConstructorUiId.pageSaveButton ConstructorUiId.pageCancelButton
                    Assert.True(top window ConstructorUiId.pageSaveButton < top window ConstructorUiId.addItemChosenText, "Create and Cancel head the creation form"))))

    /// Spec 0051 `.manual/012`: an item's changed Edit and New item… ask under the row with Cancel.
    [<Fact>]
    let ``a changed item draft asks "Discard your changes?" under the row with Cancel`` () : unit =
        HeadlessSession.run (fun () ->
            withScene (fun scene ->
                let editing = scene |> update (AddItem cpl1Draft) |> inItemEdit cpl1Id |> update (SetItemDraftLabel (ControlCaption "CPL9"))
                let creating = scene |> update (ShowFlowStep ItemsFlowStep) |> update BeginPageCreate |> update (SetNewItemLabel (ControlCaption "X1"))
                for name, changed in [ "an item's Edit", editing; "New item…", creating ] do
                    EntryFlowTests.assertAsksUnderCancel name changed withItemsPanel))

    [<Fact>]
    let ``the parameter editor offers Known and Unknown, and Set and Cancel on one row`` () : unit =
        HeadlessSession.run (fun () ->
            withScene (fun scene ->
                // Spec 0051 `.manual/007` 4.2: a parameter's editor opens under its row in the item's Edit.
                let known = scene |> update (AddItem cpl1Draft) |> inItemEdit cpl1Id |> update (EditItemParameter retardance)
                withItemsPanel known (fun window ->
                    Assert.Single(controlsUnder window ConstructorUiId.parameterEditPanel) |> ignore
                    Assert.Equal("Known", captionOf window ConstructorUiId.parameterEditKnownChoice)
                    Assert.Equal("Unknown", captionOf window ConstructorUiId.parameterEditUnknownChoice)
                    Assert.Single(controlsUnder window ConstructorUiId.parameterEditValueField) |> ignore
                    for absent in [ ConstructorUiId.parameterEditLowerField; ConstructorUiId.parameterEditUpperField; ConstructorUiId.parameterEditPriorSigmaField ] do
                        assertAbsent window absent
                    assertOneRowRightOf window ConstructorUiId.parameterEditSetButton ConstructorUiId.parameterEditCancelButton)

                let unknown = known |> update (SetParameterEditChoice UnknownStateChoice)
                let typed =
                    unknown
                    |> update (SetParameterEditText (LowerEditField, ControlCaption "abc"))
                    |> update (SetParameterEditText (UpperEditField, ControlCaption "2.4"))
                withItemsPanel typed (fun window ->
                    for present in [ ConstructorUiId.parameterEditLowerField; ConstructorUiId.parameterEditUpperField; ConstructorUiId.parameterEditPriorSigmaField ] do
                        Assert.Single(controlsUnder window present) |> ignore
                    Assert.Equal("abc", Assert.IsType<TextBox>(findControl window ConstructorUiId.parameterEditLowerField).Text)
                    assertAbsent window ConstructorUiId.parameterEditSetButton
                    let panel = findControl window ConstructorUiId.parameterEditPanel
                    let told =
                        panel.GetVisualDescendants()
                        |> Seq.choose (function :? TextBlock as line -> Option.ofObj line.Text | _ -> None)
                        |> Seq.filter (fun text -> text.Contains "abc" && text.Contains "lower")
                        |> List.ofSeq
                    Assert.Single(told) |> ignore
                    Assert.Equal("Cancel", captionOf window ConstructorUiId.parameterEditCancelButton))

                let valid = typed |> update (SetParameterEditText (LowerEditField, ControlCaption "0.7"))
                withItemsPanel valid (fun window ->
                    Assert.Equal("Set", captionOf window ConstructorUiId.parameterEditSetButton)
                    assertOneRowRightOf window ConstructorUiId.parameterEditSetButton ConstructorUiId.parameterEditCancelButton)))

    [<Fact>]
    let ``a kit opened read-only offers no item write in the Items panel`` () : unit =
        HeadlessSession.run (fun () ->
            withScene (fun scene ->
                withPhotoFile (fun photo ->
                    let photographed = scene |> update (AddItem cpl1Draft) |> update (SetKitItemPhoto (cpl1Id, photo))
                    Assert.Equal<ControlCaption option>(None, photographed.kitRefusalOpt)
                    let readOnlyProxy = scene.kit.proxy.readOnlyView
                    let readOnly =
                        {
                            scene with
                                kit =
                                    {
                                        scene.kit with
                                            proxy = readOnlyProxy
                                            access = ReadOnlyKitAccess
                                    }
                                experimentData = ExperimentDataStore.createFileBacked readOnlyProxy
                                kitItems = readOnlyProxy.readItems () |> SceneTestFixture.kitSuccess
                                selectedItemOpt = Some cpl1Id
                        }
                    let held : Item = Assert.Single(readOnly.kitItems)
                    Assert.Equal<KitRelativePath option>(Some (KitRelativePath "data/CPL1.jpg"), held.photoOpt)
                    withItemsPanel readOnly (fun window ->
                        Assert.Single(controlsUnder window (ConstructorUiId.kitItemRow cpl1Id)) |> ignore
                        Assert.Equal("Photo: data/CPL1.jpg", textOf window ConstructorUiId.itemPhotoText)
                        // A read-only kit offers neither New item… nor Edit, so no field of the item can be typed into.
                        for absent in
                            [ ConstructorUiId.newItemButton; ConstructorUiId.pageEditButton; ConstructorUiId.itemChoosePhotoButton
                              ConstructorUiId.itemRemovePhotoButton; ConstructorUiId.itemLabelField; ConstructorUiId.itemNotesField ] do
                            assertAbsent window absent)

                    // A creation form or an editor opened by its message still offers no Create or Set.
                    let creating =
                        { readOnly with flowStep = ItemsFlowStep }
                        |> update BeginPageCreate
                        |> update (ChooseNewItemModel circularChoice)
                        |> update (SetNewItemLabel (ControlCaption "CPL2"))
                    withItemsPanel creating (fun window ->
                        Assert.Single(controlsUnder window ConstructorUiId.pageCancelButton) |> ignore
                        Assert.False((findControl window ConstructorUiId.pageSaveButton).IsEnabled, "a read-only kit withholds Create"))
                    let editing = readOnly |> update (EditItemParameter retardance)
                    withItemsPanel editing (fun window ->
                        assertAbsent window ConstructorUiId.parameterEditSetButton))))

    [<Fact>]
    [<Trait("Category", "ui-smoke")>]
    let ``pressing New item…, a model, a label and Create records the item in the kit`` () : unit =
        HeadlessSession.run (fun () ->
            withScene (fun scene ->
                // The chooser's window answers through the shell; here it picks the circular polarizer at once.
                let shell = { scene.kitShell with chooseItemModel = fun request -> request.onChosen circularChoice }
                withItemsPanel { scene with flowStep = ItemsFlowStep; kitShell = shell } (fun window ->
                    clickOn window ConstructorUiId.newItemButton
                    Assert.Equal($"Model: {circularChoice.caption.value}", textOf window ConstructorUiId.addItemChosenText)
                    // Typed in two steps: Create, shown at the first, must send the label as it reads at the press.
                    let field = Assert.IsType<TextBox>(findControl window ConstructorUiId.newItemLabelField)
                    field.Text <- "CP"
                    Dispatcher.UIThread.RunJobs()
                    Assert.Equal("Create", captionOf window ConstructorUiId.pageSaveButton)
                    field.Text <- "CPL1"
                    Dispatcher.UIThread.RunJobs()
                    clickOn window ConstructorUiId.pageSaveButton
                    Assert.Equal($"CPL1 — {circularCaption} — revision 1", captionOf window (ConstructorUiId.kitItemRow cpl1Id))
                    assertAbsent window ConstructorUiId.addItemChosenText
                    let recorded : Item = Assert.Single(scene.kit.proxy.readItems () |> SceneTestFixture.kitSuccess)
                    Assert.Equal<ItemId>(cpl1Id, recorded.id)
                    Assert.Equal<ItemLabel>(ItemLabel "CPL1", recorded.label)
                    Assert.Equal<ItemModelInstance>(circularChoice.instance, recorded.model)
                    Assert.Equal<ItemDial>(FixedMounting, recorded.dial))))
