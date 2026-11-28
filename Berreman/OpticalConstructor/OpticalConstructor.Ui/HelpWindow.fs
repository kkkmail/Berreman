namespace OpticalConstructor.Ui

open System.Collections.Generic
open Avalonia.Automation
open Avalonia.Controls
open Avalonia.Input
open Avalonia.Interactivity
open Avalonia.FuncUI.Elmish
open Avalonia.FuncUI.Hosts
open Elmish
open OpticalConstructor.Controls

/// One topic's help, read once, in a window of its own beside the page it explains, so it can be read and followed at
/// once; Esc and F1 close it (spec 0051 `.manual/010`; STL VNC's `VncHelpWindow`).
type HelpWindow(document : HelpDocument) as this =
    inherit HostWindow()

    do
        this.Title <- document.topic.caption.value
        this.Name <- ConstructorUiId.helpWindow.value
        AutomationProperties.SetAutomationId(this, ConstructorUiId.helpWindow.value)
        AutomationProperties.SetName(this, this.Title)
        this.Width <- 760.0
        this.Height <- 620.0
        WindowFit.keepOnScreen this
        this.AddHandler(
            InputElement.KeyDownEvent,
            (fun _ (e : KeyEventArgs) ->
                match e.Key with
                | Key.Escape
                | Key.F1 ->
                    e.Handled <- true
                    this.Close()
                | _ -> ()),
            RoutingStrategies.Tunnel)
        // Help takes no messages: nothing on it is pressed. Elmish needs an update all the same.
        Program.mkSimple (fun () -> document) (fun (_ : unit) (shown : HelpDocument) -> shown) (fun shown _ -> shown.helpDocumentView)
        |> Program.withHost this
        |> Program.run

/// The open help windows, one per topic, each owned by the window it was asked from, so it stays above the page it
/// explains: a topic asked again brings its window forward, restored first, as a minimised window merely activated stays
/// minimised (spec 0051 `.manual/010`; STL VNC's `VncHelpWindow.showHelp`).
type HelpWindows(proxy : HelpProxy) =
    let openWindows = Dictionary<HelpTopic, HelpWindow>()

    /// Shows `topic`'s help over `owner`: its open window, brought forward, or a new one.
    member this.show (owner : Window) (topic : HelpTopic) : unit =
        match openWindows.TryGetValue topic with
        | true, shown ->
            if shown.WindowState = WindowState.Minimized then shown.WindowState <- WindowState.Normal
            shown.Activate()
        | false, _ ->
            let window = new HelpWindow(proxy.documentOf topic)
            window.Closed.Add(fun _ -> openWindows.Remove topic |> ignore)
            openWindows[topic] <- window
            window.Show owner

    /// `topic`'s window while it is open.
    member this.tryWindowOf (topic : HelpTopic) : HelpWindow option =
        match openWindows.TryGetValue topic with
        | true, shown -> Some shown
        | false, _ -> None

    /// F1 on `window` shows the help `topicOf` names at that moment, before any control inside takes the key (STL VNC's
    /// `attachHelpKey`).
    member this.attachKey (window : Window) (topicOf : unit -> HelpTopic) : unit =
        window.AddHandler(
            InputElement.KeyDownEvent,
            (fun _ (e : KeyEventArgs) ->
                match e.Key, e.KeyModifiers with
                | Key.F1, KeyModifiers.None ->
                    e.Handled <- true
                    this.show window (topicOf ())
                | _ -> ()),
            RoutingStrategies.Tunnel)
