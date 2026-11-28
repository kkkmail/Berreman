namespace OpticalConstructor.Controls

open System
open Avalonia
open Avalonia.Controls
open Avalonia.FuncUI.Builder
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types

/// Spec 0046: lays its one child out at the width it is ARRANGED to — so wrapping content wraps at the
/// window's own width — but never narrower than `MinContentWidth`. Inside a horizontally scrolling
/// `ScrollViewer` (which measures its content at an unbounded width) it reports exactly that minimum as its
/// desired width, so the viewer arranges it at the viewport's width, and scrolls horizontally only when the
/// window is narrower than the minimum. Its desired height is its child's height AT the arranged width (an
/// arrange at a new width re-measures the child and, when that height changed, measures again), so a
/// vertically scrolling viewer's extent always holds all of the content — nothing is ever unreachable.
type MinWidthPanel() =
    inherit Decorator()

    static let minContentWidthProperty : StyledProperty<float> =
        AvaloniaProperty.Register<MinWidthPanel, float>("MinContentWidth", 0.0)

    /// The width the child was last laid out at (0 before the first arrange).
    let mutable layoutWidth : float = 0.0
    /// The height constraint of the last measure pass, reused when an arrange re-measures the child.
    let mutable heightConstraint : float = Double.PositiveInfinity

    static member MinContentWidthProperty : StyledProperty<float> = minContentWidthProperty

    member this.MinContentWidth
        with get () : float = this.GetValue minContentWidthProperty
        and set (value : float) = this.SetValue(minContentWidthProperty, value) |> ignore

    override this.MeasureOverride(available : Size) : Size =
        let minimum = this.MinContentWidth
        let unbounded = Double.IsInfinity available.Width
        let width = if unbounded then max minimum layoutWidth else max minimum available.Width
        heightConstraint <- available.Height
        match this.Child with
        | null -> Size(minimum, 0.0)
        | child ->
            child.Measure(Size(width, available.Height))
            Size((if unbounded then minimum else width), child.DesiredSize.Height)

    override this.ArrangeOverride(final : Size) : Size =
        match this.Child with
        | null -> final
        | child ->
            if abs (final.Width - layoutWidth) > 0.5 then
                layoutWidth <- final.Width
                let before = child.DesiredSize.Height
                child.Measure(Size(final.Width, heightConstraint))
                if abs (child.DesiredSize.Height - before) > 0.5 then this.InvalidateMeasure()
            child.Arrange(Rect final)
            final

/// The narrowest width, in device-independent pixels, a `MinWidthPanel` lays its child out at.
type PanelMinWidth =
    | PanelMinWidth of float

    member this.value = let (PanelMinWidth w) = this in w

    /// The width as the panel's `MinContentWidth` attribute.
    member this.minWidthPanelAttribute<'t when 't :> MinWidthPanel> () : IAttr<'t> =
        AttrBuilder<'t>.CreateProperty<float>(MinWidthPanel.MinContentWidthProperty, this.value, ValueNone)

/// The FuncUI DSL for `MinWidthPanel`.
[<RequireQualifiedAccess>]
module MinWidthPanel =
    let create (attrs : IAttr<MinWidthPanel> list) : IView<MinWidthPanel> = ViewBuilder.Create<MinWidthPanel> attrs

    let child<'t when 't :> MinWidthPanel> (content : IView) : IAttr<'t> =
        AttrBuilder<'t>.CreateContentSingle(Decorator.ChildProperty, Some content)

/// What an `EntryFlowPanel` child is: an entry, the chosen entry, or the chosen entry's detail (spec 0051 `.manual/010`).
type EntryFlowRole =
    | FlowedEntry
    | ChosenFlowedEntry
    | FlowedDetail

/// Spec 0051 `.manual/010`: a page's entries as many to a line as fit, as a `WrapPanel` lays them; the chosen entry's
/// detail opens at the panel's full width under the line that holds the chosen entry, pushing the lines after it down.
/// A detail with no chosen entry goes after the last line.
type EntryFlowPanel() =
    inherit Panel()

    static let roleProperty : AttachedProperty<EntryFlowRole> =
        AvaloniaProperty.RegisterAttached<EntryFlowPanel, Control, EntryFlowRole>("Role", FlowedEntry)

    // A chosen entry's change moves the detail, so a role's change lays the panel out again.
    static do
        roleProperty.Changed
        |> Observable.subscribe (fun (change : AvaloniaPropertyChangedEventArgs<EntryFlowRole>) ->
            match change.Sender with
            | :? Control as child ->
                match child.Parent with
                | :? EntryFlowPanel as panel -> panel.InvalidateMeasure()
                | _ -> ()
            | _ -> ())
        |> ignore

    static member RoleProperty : AttachedProperty<EntryFlowRole> = roleProperty

    /// The FuncUI view of the panel over `attrs`.
    static member createView (attrs : IAttr<EntryFlowPanel> list) : IView<EntryFlowPanel> = ViewBuilder.Create<EntryFlowPanel> attrs

    /// Each child's place at `width`, and the size they take together, from the children's desired sizes.
    member private this.placements (width : float) : (Control * Rect) list * Size =
        let roleOf (child : Control) : EntryFlowRole = child.GetValue roleProperty
        let children = this.Children |> Seq.filter (fun child -> child.IsVisible) |> List.ofSeq
        let placed = ResizeArray<Control * Rect>()
        let line = ResizeArray<Control>()
        let top = ref 0.0
        let widest = ref 0.0
        let detailLeft = ref (children |> List.tryFind (fun child -> roleOf child = FlowedDetail))
        let placeDetail () : unit =
            match detailLeft.Value with
            | Some detail ->
                let across = if Double.IsInfinity width then max widest.Value detail.DesiredSize.Width else width
                placed.Add((detail, Rect(0.0, top.Value, across, detail.DesiredSize.Height)))
                widest.Value <- max widest.Value detail.DesiredSize.Width
                top.Value <- top.Value + detail.DesiredSize.Height
                detailLeft.Value <- None
            | None -> ()
        let closeLine () : unit =
            if line.Count > 0 then
                let height = line |> Seq.map (fun entry -> entry.DesiredSize.Height) |> Seq.max
                let right =
                    line
                    |> Seq.fold
                        (fun (x : float) (entry : Control) ->
                            placed.Add((entry, Rect(x, top.Value, entry.DesiredSize.Width, height)))
                            x + entry.DesiredSize.Width)
                        0.0
                widest.Value <- max widest.Value right
                top.Value <- top.Value + height
                let holdsChosen = line |> Seq.exists (fun entry -> roleOf entry = ChosenFlowedEntry)
                line.Clear()
                if holdsChosen then placeDetail ()
        let lineWidth = ref 0.0
        for entry in children |> List.filter (fun child -> roleOf child <> FlowedDetail) do
            if line.Count > 0 && lineWidth.Value + entry.DesiredSize.Width > width then
                closeLine ()
                lineWidth.Value <- 0.0
            line.Add entry
            lineWidth.Value <- lineWidth.Value + entry.DesiredSize.Width
        closeLine ()
        placeDetail ()
        List.ofSeq placed, Size(widest.Value, top.Value)

    override this.MeasureOverride(available : Size) : Size =
        for child in this.Children do
            child.Measure(Size(available.Width, Double.PositiveInfinity))
        let _, size = this.placements available.Width
        Size((if Double.IsInfinity available.Width then size.Width else min size.Width available.Width), size.Height)

    override this.ArrangeOverride(final : Size) : Size =
        let placed, _ = this.placements final.Width
        for child, place in placed do
            child.Arrange place
        final

/// A child's role in its `EntryFlowPanel`, as the FuncUI attribute that sets it.
type EntryFlowRole with

    member this.entryFlowAttribute<'t when 't :> Control> () : IAttr<'t> =
        AttrBuilder<'t>.CreateProperty<EntryFlowRole>(EntryFlowPanel.RoleProperty, this, ValueNone)

/// Spec 0046: every window fits the screen it opens on. A window asks for a size (its design size); when
/// that is larger than the screen's working area (a laptop at 125–175 % scaling has as little as ~600 px of
/// height) it is shrunk to fit and moved inside the area, so no part of it — the bottom of its scrolling
/// content included — is ever off-screen. Its content then scrolls (`MinWidthPanel`, `ScrollViewer`).
module WindowFit =

    /// A screen's device pixels per device-independent pixel (Avalonia's `Screen.Scaling`).
    type ScreenScaling =
        | ScreenScaling of float

        member this.value = let (ScreenScaling s) = this in s

        /// A length in device pixels, in device-independent pixels.
        member this.dipsOf (pixels : int) : float = float pixels / this.value

        /// A length in device-independent pixels, in whole device pixels (rounded up).
        member this.pixelsOf (dips : float) : int = int (ceil (dips * this.value))

    /// PURE: the client size and frame position that keep a window inside a screen's working area.
    /// `workArea` and `position` are device pixels; `client` and `decoration` (the frame around the client
    /// area: title bar, borders) are device-independent pixels.
    let fitWithin (workArea : PixelRect) (scaling : ScreenScaling) (decoration : Size) (position : PixelPoint) (client : Size) : Size * PixelPoint =
        let available = Size(scaling.dipsOf workArea.Width - decoration.Width, scaling.dipsOf workArea.Height - decoration.Height)
        let fitted = Size(max 1.0 (min client.Width available.Width), max 1.0 (min client.Height available.Height))
        let frameOf (length : float) (frame : float) : int = scaling.pixelsOf (length + frame)
        let clampAxis (at : int) (start : int) (length : int) (frame : int) : int = max start (min at (start + length - frame))
        let x = clampAxis position.X workArea.X workArea.Width (frameOf fitted.Width decoration.Width)
        let y = clampAxis position.Y workArea.Y workArea.Height (frameOf fitted.Height decoration.Height)
        fitted, PixelPoint(x, y)

    /// Fit `window` to its screen's working area each time it opens (IO edge: the platform's screen and
    /// frame queries; an unavailable screen — a headless host without one — leaves the window as it is).
    let keepOnScreen (window : Window) : unit =
        window.Opened.Add(fun _ ->
            try
                match Option.ofObj window.Screens with
                | None -> ()
                | Some screens ->
                    match Option.ofObj (screens.ScreenFromWindow window) |> Option.orElse (Option.ofObj screens.Primary) with
                    | None -> ()
                    | Some screen ->
                        let client = window.ClientSize
                        let frame = window.FrameSize |> Option.ofNullable |> Option.defaultValue client
                        let decoration = Size(max 0.0 (frame.Width - client.Width), max 0.0 (frame.Height - client.Height))
                        let scaling = ScreenScaling screen.Scaling
                        let fitted, position = fitWithin screen.WorkingArea scaling decoration window.Position client
                        if fitted <> client then
                            window.Width <- fitted.Width
                            window.Height <- fitted.Height
                        if position <> window.Position then window.Position <- position
            with _ -> ())
