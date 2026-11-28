/// The Setups page: the kit's setups as dynamic buttons, as many to a line as fit; the chosen one's slot line with Edit and
/// Copy…, and its table, under the line it is on, read-only until Edit; New setup and Copy… create (spec 0050 S8.2; 0051
/// `.manual/007` Phase 5, `.manual/010`).
module OpticalConstructor.Ui.SetupsPageView

open Avalonia
open Avalonia.Automation
open Avalonia.Controls
open Avalonia.Controls.Primitives
open Avalonia.Layout
open Avalonia.Media
open Avalonia.FuncUI.Builder
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open OpticalConstructor.Controls
open OpticalConstructor.Domain
open OpticalConstructor.Domain.Kit
open OpticalConstructor.Ui.TableAndElementRotationView
open OpticalConstructor.Ui.KitPageFrame

/// The new setup's or the copy's name, as typed, with Create and Cancel on its line, the discard question under it (spec
/// 0050 S8.2; 0051 `.manual/007` 5.4, 5.6, `.manual/010`, `.manual/012`).
let private setupNameField (model : TableAndElementRotationModel) (dispatch : TableAndElementRotationMsg -> unit) : IView list =
    model.withDiscardQuestion
        (WrapPanel.create [
        WrapPanel.orientation Orientation.Horizontal
        WrapPanel.margin (Thickness(0.0, 2.0, 0.0, 4.0))
        WrapPanel.children (
            [
                TextBlock.create [
                    TextBlock.verticalAlignment VerticalAlignment.Center
                    TextBlock.margin (Thickness(0.0, 0.0, 6.0, 4.0))
                    TextBlock.text "Name:"
                ]
                :> IView
                TextBox.create [
                    yield! ConstructorUiId.setupNameField.inputAttributes<TextBox> ()
                    TextBox.width 320.0
                    TextBox.margin (Thickness(0.0, 0.0, 12.0, 4.0))
                    TextBox.text model.setupName.value
                    TextBox.onTextChanged (Option.ofObj >> Option.map ControlCaption >> Option.iter (SetSetupName >> dispatch))
                ]
                :> IView
            ]
            @ model.draftVerbs (ControlCaption "Create") dispatch)
         ]
         :> IView)
        dispatch

/// The chosen setup's line: its slots in light order, then Edit and Copy… while the kit takes writes; in Editing, Save and
/// Cancel in Edit's place and Copy… withheld, one state at a time (spec 0051 `.manual/007` 1.2, 5.1, `.manual/010`).
let private setupLineRows (model : TableAndElementRotationModel) (setup : Setups.Setup) (dispatch : TableAndElementRotationMsg -> unit) : IView list =
    let copy (availability : ControlAvailability) : IView =
        CommandControls.commandButton ConstructorUiId.copySetupButton (ControlCaption "Copy…") NeutralCommand availability (fun () -> dispatch BeginSetupCopy)
            [ Button.margin (Thickness(0.0, 0.0, 8.0, 4.0)) ]
    let verbs : IView list =
        match model.kitWrites, model.pageMode with
        | ControlOffered, BrowsingPage ->
            [ CommandControls.verbCommand ConstructorUiId.pageEditButton (ControlCaption "Edit") (fun () -> dispatch BeginPageEdit); copy ControlOffered ]
        | ControlOffered, EditingPageEntry -> model.draftVerbs (ControlCaption "Save") dispatch @ [ copy ControlWithheld ]
        | ControlOffered, CreatingPageEntry
        | ControlWithheld, _ -> []
    // The verbs sit on the line itself (`006-3`, `010`): right after its text when both fit, else beside its first row, the
    // text wrapping in the width they leave; left-aligned, the panel is only as wide as both.
    let line =
        PageControls.copyableText
            ConstructorUiId.setupLineText
            (setup.slotLine model.kitItems)
            [ SelectableTextBlock.margin (Thickness(0.0, 0.0, 12.0, 4.0)); SelectableTextBlock.verticalAlignment VerticalAlignment.Center ]
    model.withDiscardQuestion
        (DockPanel.create [
            DockPanel.horizontalAlignment HorizontalAlignment.Left
            DockPanel.children [
                StackPanel.create [
                    StackPanel.dock Dock.Right
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.verticalAlignment VerticalAlignment.Top
                    StackPanel.children verbs
                ]
                line
            ]
         ]
         :> IView)
        dispatch
    @ [
        PageControls.copyableLine (ControlCaption $"Revision {setup.revision.value}") [ SelectableTextBlock.foreground (SolidColorBrush(Color.FromRgb(90uy, 90uy, 90uy))) ]
    ]

/// What the page shows under the chosen setup: its line and its read-only table, or, in Editing, its table with the
/// ribbon and the chips (spec 0051 `.manual/007` 5.1, 5.3, `.manual/010`).
let private chosenSetupRows (model : TableAndElementRotationModel) (setup : Setups.Setup) (dispatch : TableAndElementRotationMsg -> unit) : IView list =
    match model.pageMode with
    | EditingPageEntry -> setupLineRows model setup dispatch @ [ setupTableView model dispatch EditableTable ]
    | BrowsingPage
    | CreatingPageEntry -> setupLineRows model setup dispatch @ [ setupTableView model dispatch ReadOnlyTable ]

/// The Setups page: New setup while the kit takes writes, then the setups, the chosen one open under its line; in
/// Creating, the new setup's name with Create and Cancel, then its table, or the copy's (spec 0051 `.manual/007` 5.1–5.6,
/// `.manual/010`).
let setupsPageView (model : TableAndElementRotationModel) (dispatch : TableAndElementRotationMsg -> unit) : IView =
    let body : IView list =
        match model.pageMode, model.setupCreationOpt with
        | CreatingPageEntry, Some NewSetupCreation ->
            [
                (ControlCaption "New setup").pageHeading
            ]
            @ setupNameField model dispatch
            @ [
                (ControlCaption "It starts from a light source and a detector. Add elements with the Add tab, and put the kit's items in the slots with the chips.").pageLine
                setupTableView model dispatch EditableTable
            ]
        | CreatingPageEntry, Some (CopySetupCreation source) ->
            let line =
                match model.kitSetups |> List.tryFind (fun setup -> setup.name = source) with
                | Some setup -> [ PageControls.copyableText ConstructorUiId.setupLineText (setup.slotLine model.kitItems) [] ]
                | None -> []
            [ (ControlCaption $"Copy of {source.value}").pageHeading ]
            @ line
            @ setupNameField model dispatch
        | _ ->
            let newVerb : IView list =
                match model.kitWrites, model.pageMode with
                | ControlOffered, BrowsingPage ->
                    [
                        Border.create [
                            Border.horizontalAlignment HorizontalAlignment.Left
                            Border.child (CommandControls.verbCommand ConstructorUiId.newSetupButton (ControlCaption "New setup") (fun () -> dispatch BeginPageCreate))
                        ]
                        :> IView
                    ]
                | ControlOffered, (EditingPageEntry | CreatingPageEntry)
                | ControlWithheld, _ -> []
            let chosenName = model.activeSetupOpt |> Option.map (fun setup -> setup.name)
            let row (setup : Setups.Setup) : IView =
                match model.renameRowsOf (RenameSetupTarget setup.name) dispatch with
                | Some rows -> StackPanel.create [ StackPanel.children rows ] :> IView
                | None ->
                    let chosen = chosenName = Some setup.name
                    let availability =
                        match model.pageMode with
                        | BrowsingPage -> ControlOffered
                        | EditingPageEntry
                        | CreatingPageEntry -> ControlWithheld
                    let menu = model.entryMenuOf setup.name.caption (Some (RenameSetupTarget setup.name)) RenameAvailable dispatch
                    let choose () = dispatch (if chosen then DeselectSetup else ActivateSetup setup.name)
                    PageControls.entryToggle
                        (ConstructorUiId.savedSetup setup.name)
                        setup.name.caption
                        (if chosen then ChosenChoice else UnchosenChoice)
                        NeutralCommand
                        availability
                        menu
                        choose
                        []
            let under : IView list =
                match model.activeSetupOpt with
                | Some active when model.kitSetups |> List.exists (fun setup -> setup.name = active.name) ->
                    underEntry (ConstructorUiKey $"ChosenSetup_{active.name.value}_{model.pageMode.uiKey.value}") (chosenSetupRows model active dispatch)
                | Some _
                | None -> []
            let markOf (setup : Setups.Setup) : ChoiceMark = if chosenName = Some setup.name then ChosenChoice else UnchosenChoice
            let setups : IView list =
                match model.kitSetups with
                | [] -> [ (ControlCaption "This kit has no setup yet: New setup makes one from a light source and a detector.").pageLine ]
                | held -> [ entryFlow ConstructorUiId.savedSetups (ControlCaption "Saved setups") held row markOf under ]
            newVerb @ setups
    ScrollViewer.create [
        ConstructorUiId.tableElementScrollViewer.automationAttribute<ScrollViewer> ()
        AttrBuilder<ScrollViewer>.CreateProperty<bool>(ScrollViewer.AllowAutoHideProperty, false, ValueNone)
        ScrollViewer.horizontalScrollBarVisibility ScrollBarVisibility.Auto
        ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
        ScrollViewer.content (
            MinWidthPanel.create [
                (PanelMinWidth 520.0).minWidthPanelAttribute ()
                MinWidthPanel.child (
                    StackPanel.create [
                        yield! ConstructorUiId.setupsPagePanel.groupAttributes<StackPanel> ()
                        StackPanel.orientation Orientation.Vertical
                        StackPanel.margin (Thickness 8.0)
                        StackPanel.children (model.pageHeader dispatch @ body)
                    ])
            ])
    ]
    :> IView
