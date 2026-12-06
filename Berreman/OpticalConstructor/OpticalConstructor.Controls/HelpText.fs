namespace OpticalConstructor.Controls

open System
open System.IO
open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Documents
open Avalonia.Controls.Primitives
open Avalonia.Layout
open Avalonia.Media
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types

/// Which page's or window's help a help window shows, each one Markdown file under `help/` beside the executable, so the
/// help is read as written and drawn as Markdown (spec 0051 `.manual/010`; STL VNC's `VncHelpTopic`).
type HelpTopic =
    | ItemsHelpTopic
    | SetupsHelpTopic
    | ExperimentsHelpTopic
    | DataHelpTopic
    | UnknownsHelpTopic
    | PlanHelpTopic
    | FitHelpTopic
    | ResultsHelpTopic
    | KitHelpTopic
    | OptionsHelpTopic

    static member all : HelpTopic list =
        [
            ItemsHelpTopic
            SetupsHelpTopic
            ExperimentsHelpTopic
            DataHelpTopic
            UnknownsHelpTopic
            PlanHelpTopic
            FitHelpTopic
            ResultsHelpTopic
            KitHelpTopic
            OptionsHelpTopic
        ]

    /// The file that holds it, under `help/`.
    member this.fileName : string =
        match this with
        | ItemsHelpTopic -> "items.md"
        | SetupsHelpTopic -> "setups.md"
        | ExperimentsHelpTopic -> "experiments.md"
        | DataHelpTopic -> "data.md"
        | UnknownsHelpTopic -> "unknowns.md"
        | PlanHelpTopic -> "plan.md"
        | FitHelpTopic -> "fit.md"
        | ResultsHelpTopic -> "results.md"
        | KitHelpTopic -> "kit.md"
        | OptionsHelpTopic -> "options.md"

    /// Its window's title, so several open at once can be told apart.
    member this.caption : ControlCaption =
        let page =
            match this with
            | ItemsHelpTopic -> "Items"
            | SetupsHelpTopic -> "Setups"
            | ExperimentsHelpTopic -> "Experiments"
            | DataHelpTopic -> "Data"
            | UnknownsHelpTopic -> "Unknowns"
            | PlanHelpTopic -> "Plan"
            | FitHelpTopic -> "Fit"
            | ResultsHelpTopic -> "Results"
            | KitHelpTopic -> "Kit"
            | OptionsHelpTopic -> "Options"
        ControlCaption $"Help — {page}"

/// A run of a help line, as Markdown marks it.
type HelpRun =
    | HelpPlainRun of ControlCaption
    | HelpStrongRun of ControlCaption
    | HelpEmphasisRun of ControlCaption
    | HelpCodeRun of ControlCaption

    /// The run's characters.
    member this.caption : ControlCaption =
        match this with
        | HelpPlainRun text
        | HelpStrongRun text
        | HelpEmphasisRun text
        | HelpCodeRun text -> text

    /// The run as a text block's inline, looking the way Markdown says it does.
    member this.helpInline : Inline =
        match this with
        | HelpPlainRun text -> Run(text.value) :> Inline
        | HelpStrongRun text -> Run(text.value, FontWeight = FontWeight.SemiBold) :> Inline
        | HelpEmphasisRun text -> Run(text.value, FontStyle = FontStyle.Italic) :> Inline
        | HelpCodeRun text ->
            Run(text.value, FontFamily = FontFamily "Consolas, Menlo, monospace", Background = SolidColorBrush(Color.FromRgb(236uy, 236uy, 236uy)))
            :> Inline

/// A heading's level: `#` is 1.
type HelpHeadingLevel =
    | HelpHeadingLevel of int

    member this.value = let (HelpHeadingLevel level) = this in level

/// A numbered item's number, as written.
type HelpItemNumber =
    | HelpItemNumber of int

    member this.value = let (HelpItemNumber number) = this in number

/// One block of a help document.
type HelpBlock =
    | HelpHeadingBlock of HelpHeadingLevel * HelpRun list
    | HelpParagraphBlock of HelpRun list
    | HelpBulletBlock of HelpRun list
    | HelpNumberedBlock of HelpItemNumber * HelpRun list

/// How the emphasis around a run marks it.
type private HelpRunMark =
    | UnmarkedHelpRun
    | StrongHelpRun
    | EmphasisHelpRun

    member this.runOf (text : ControlCaption) : HelpRun =
        match this with
        | UnmarkedHelpRun -> HelpPlainRun text
        | StrongHelpRun -> HelpStrongRun text
        | EmphasisHelpRun -> HelpEmphasisRun text

/// Markdig's syntax tree as help blocks (spec 0051 `.manual/010`; STL VNC's `VncMarkdownText.sourceBlocks`, Markdig's
/// CommonMark read the same way).
module private HelpMarkdownReading =

    /// The runs of an inline tree: a link is its text, a soft line break a space, a hard one a new line.
    let rec runsOf (mark : HelpRunMark) (container : Markdig.Syntax.Inlines.ContainerInline) : HelpRun list =
        [
            for item in container do
                match item with
                | :? Markdig.Syntax.Inlines.LiteralInline as literal -> yield mark.runOf (ControlCaption (literal.Content.ToString()))
                | :? Markdig.Syntax.Inlines.CodeInline as code -> yield HelpCodeRun (ControlCaption code.Content)
                | :? Markdig.Syntax.Inlines.EmphasisInline as emphasis ->
                    let inner =
                        match emphasis.DelimiterCount, mark with
                        | count, _ when count >= 2 -> StrongHelpRun
                        | _, StrongHelpRun -> StrongHelpRun
                        | _, (UnmarkedHelpRun | EmphasisHelpRun) -> EmphasisHelpRun
                    yield! runsOf inner emphasis
                | :? Markdig.Syntax.Inlines.LineBreakInline as lineBreak -> yield mark.runOf (ControlCaption (if lineBreak.IsHard then "\n" else " "))
                | :? Markdig.Syntax.Inlines.ContainerInline as inner -> yield! runsOf mark inner
                | other -> yield mark.runOf (ControlCaption (other.ToString()))
        ]

    /// A leaf's runs; a leaf without inlines (a code block) is its lines, as code.
    let leafRuns (leaf : Markdig.Syntax.LeafBlock) : HelpRun list =
        match leaf.Inline with
        | null -> [ HelpCodeRun (ControlCaption (leaf.Lines.ToString())) ]
        | inlines -> runsOf UnmarkedHelpRun inlines

    /// A block and what it holds as help blocks: an item is its first paragraph, and what follows in it a block of its own.
    let rec blocksOf (block : Markdig.Syntax.Block) : HelpBlock list =
        match block with
        | :? Markdig.Syntax.HeadingBlock as heading -> [ HelpHeadingBlock (HelpHeadingLevel heading.Level, leafRuns heading) ]
        | :? Markdig.Syntax.ParagraphBlock as paragraph -> [ HelpParagraphBlock (leafRuns paragraph) ]
        | :? Markdig.Syntax.ThematicBreakBlock
        | :? Markdig.Syntax.LinkReferenceDefinitionGroup -> []
        | :? Markdig.Syntax.ListBlock as list ->
            [
                for inner in list do
                    match inner with
                    | :? Markdig.Syntax.ListItemBlock as item ->
                        match List.ofSeq item with
                        | (:? Markdig.Syntax.ParagraphBlock as first) :: rest ->
                            match list.IsOrdered with
                            | true -> yield HelpNumberedBlock (HelpItemNumber item.Order, leafRuns first)
                            | false -> yield HelpBulletBlock (leafRuns first)
                            for part in rest do
                                yield! blocksOf part
                        | parts ->
                            for part in parts do
                                yield! blocksOf part
                    | other -> yield! blocksOf other
            ]
        | :? Markdig.Syntax.LeafBlock as leaf -> [ HelpParagraphBlock (leafRuns leaf) ]
        | :? Markdig.Syntax.ContainerBlock as container -> [ for inner in container do yield! blocksOf inner ]
        | _ -> []

/// A help file's Markdown, as read.
type HelpMarkdown =
    | HelpMarkdown of string

    member this.value = let (HelpMarkdown text) = this in text

    /// The Markdown as blocks: headings, paragraphs, bullets and numbered items. A parse that throws (nesting past
    /// Markdig's limit) reads each line as a paragraph of its own, never an error.
    member this.blocks : HelpBlock list =
        try
            Markdig.Markdown.Parse(this.value.Replace("\r\n", "\n")) |> Seq.collect HelpMarkdownReading.blocksOf |> List.ofSeq
        with _ ->
            this.value.Replace("\r\n", "\n").Split('\n')
            |> Array.filter (fun line -> line.Trim() <> "")
            |> Array.map (fun line -> HelpParagraphBlock [ HelpPlainRun (ControlCaption line) ])
            |> List.ofArray

/// Why a topic's help cannot be shown. Every way it fails is a deployment mistake, so the reason names the path looked for.
type HelpError =
    | HelpFileMissingErr of reason : string
    | HelpFileUnreadableErr of reason : string

    member this.caption : ControlCaption =
        match this with
        | HelpFileMissingErr reason -> ControlCaption $"Help is not installed: {reason}"
        | HelpFileUnreadableErr reason -> ControlCaption $"Help could not be read: {reason}"

/// A topic's help, read once, as the window draws it.
type HelpDocument =
    {
        topic : HelpTopic
        blocks : HelpBlock list
    }

/// Reading a help file is IO, so it is a proxy: a fact draws a help window with no folder on disk (STL VNC's
/// `VncHelpProxy`).
type HelpProxy =
    {
        readHelp : HelpTopic -> Result<HelpMarkdown, HelpError>
    }

    /// The help files under `help/` beside the executable: the app's own folder, never the current directory, which says
    /// nothing about where the app was installed.
    static member create () : HelpProxy =
        {
            readHelp =
                fun topic ->
                    let path = Path.Combine(AppContext.BaseDirectory, "help", topic.fileName)
                    try
                        if File.Exists path then Ok (HelpMarkdown (File.ReadAllText path))
                        else Error (HelpFileMissingErr $"'{path}' is not there.")
                    with error -> Error (HelpFileUnreadableErr $"'{path}': {error.Message}")
        }

    /// The topic's help, or why it cannot be shown: either way, something for the window to draw.
    member this.documentOf (topic : HelpTopic) : HelpDocument =
        let blocks =
            match this.readHelp topic with
            | Ok markdown -> markdown.blocks
            | Error error -> [ HelpParagraphBlock [ HelpPlainRun error.caption ] ]
        { topic = topic; blocks = blocks }

type HelpBlock with

    /// The block drawn as Markdown, its text selectable and copyable (spec 0051 `.manual/007` 1.4).
    member this.helpBlockView : IView =
        let text (runs : HelpRun list) (extras : IAttr<SelectableTextBlock> list) : IView =
            let inlines = InlineCollection()
            for run in runs do
                inlines.Add run.helpInline
            // Drawn as runs, the text is no text block's `Text`, so UI Automation reads it as the block's name.
            let plain = runs |> List.map (fun run -> run.caption.value) |> String.concat ""
            SelectableTextBlock.create (
                [
                    TextBlock.inlines inlines
                    SelectableTextBlock.textWrapping TextWrapping.Wrap
                    Avalonia.FuncUI.Builder.AttrBuilder<SelectableTextBlock>.CreateProperty<string>(Avalonia.Automation.AutomationProperties.NameProperty, plain, ValueNone)
                ]
                @ extras)
            :> IView
        let marked (mark : ControlCaption) (runs : HelpRun list) : IView =
            DockPanel.create [
                DockPanel.margin (Thickness(12.0, 2.0, 0.0, 2.0))
                DockPanel.children [
                    TextBlock.create [
                        DockPanel.dock Dock.Left
                        TextBlock.margin (Thickness(0.0, 0.0, 8.0, 0.0))
                        TextBlock.text mark.value
                    ]
                    text runs []
                ]
            ]
            :> IView
        match this with
        | HelpHeadingBlock (level, runs) ->
            let size =
                match level.value with
                | 1 -> 20.0
                | 2 -> 16.0
                | _ -> 14.0
            text runs [
                SelectableTextBlock.fontSize size
                SelectableTextBlock.fontWeight FontWeight.SemiBold
                SelectableTextBlock.margin (Thickness(0.0, (if level.value <= 2 then 12.0 else 8.0), 0.0, 4.0))
            ]
        | HelpParagraphBlock runs -> text runs [ SelectableTextBlock.margin (Thickness(0.0, 4.0, 0.0, 4.0)) ]
        | HelpBulletBlock runs -> marked (ControlCaption "•") runs
        | HelpNumberedBlock (number, runs) -> marked (ControlCaption $"{number.value}.") runs

type HelpDocument with

    /// The document drawn block by block, in a scroller that never scrolls sideways.
    member this.helpDocumentView : IView =
        ScrollViewer.create [
            ScrollViewer.horizontalScrollBarVisibility ScrollBarVisibility.Disabled
            ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
            ScrollViewer.content (
                StackPanel.create [
                    yield! ConstructorUiId.helpDocument.groupAttributes<StackPanel> ()
                    StackPanel.orientation Orientation.Vertical
                    StackPanel.margin (Thickness(16.0, 8.0, 16.0, 16.0))
                    StackPanel.children (this.blocks |> List.map (fun block -> block.helpBlockView))
                ])
        ]
        :> IView
