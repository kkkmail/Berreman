namespace OpticalConstructor.Ui.Tests

open System
open System.IO
open Avalonia.Controls
open Avalonia.Headless
open Avalonia.Input
open Avalonia.Threading
open Avalonia.VisualTree
open Xunit
open OpticalConstructor.Controls
open OpticalConstructor.Ui
open OpticalConstructor.Ui.OptionsView
open OpticalConstructor.Ui.TableAndElementRotationView

/// The help: one Markdown file per page and window, read through `HelpProxy`, drawn in a window of its own that the
/// `?` and F1 open, one per topic, brought forward when asked again (spec 0051 `.manual/010`; STL VNC's help).
module HelpTests =

    /// A proxy answering every topic with `markdown`, counting the reads.
    let private proxyOf (markdown : string) : HelpProxy * int ref =
        let reads = ref 0
        let proxy : HelpProxy =
            {
                readHelp =
                    fun _ ->
                        reads.Value <- reads.Value + 1
                        Ok (HelpMarkdown markdown)
            }
        proxy, reads

    let private textOf (runs : HelpRun list) : string = runs |> List.map (fun run -> run.caption.value) |> String.concat ""

    /// The texts a help window draws, block by block, from their runs.
    let private drawnTexts (window : Window) : string list =
        (UiDriver.ById.findControl window ConstructorUiId.helpDocument :?> StackPanel).GetVisualDescendants()
        |> Seq.choose (function
            | :? SelectableTextBlock as text ->
                match text.Inlines with
                | null -> Option.ofObj text.Text
                | inlines -> Some (inlines |> Seq.choose (function :? Avalonia.Controls.Documents.Run as run -> Some run.Text | _ -> None) |> String.concat "")
            | _ -> None)
        |> List.ofSeq

    /// `topic`'s open window; failing the fact when it is not open.
    let private openWindowOf (help : HelpWindows) (topic : HelpTopic) : HelpWindow =
        match help.tryWindowOf topic with
        | Some window -> window
        | None -> failwith $"{topic.fileName}'s help window must be open"

    [<Fact>]
    let ``every page and window has its help file beside the app, headed by its own name`` () : unit =
        let pages = ConstructorFlowStep.all |> List.map (fun step -> step.helpTopic)
        Assert.Equal<HelpTopic list>(HelpTopic.all |> List.filter (fun topic -> topic <> OptionsHelpTopic), pages)
        for topic in HelpTopic.all do
            Assert.True(File.Exists(Path.Combine(AppContext.BaseDirectory, "help", topic.fileName)), $"{topic.fileName} must be copied beside the app")
            match (HelpProxy.create ()).readHelp topic with
            | Ok markdown ->
                match markdown.blocks with
                | HelpHeadingBlock (level, runs) :: rest ->
                    Assert.Equal(1, level.value)
                    Assert.EndsWith(textOf runs, topic.caption.value)
                    Assert.NotEmpty(rest)
                | other -> Assert.Fail $"{topic.fileName} must open with its page's heading, not {other}"
            | Error error -> Assert.Fail $"{topic.fileName}: {error.caption.value}"

    [<Fact>]
    let ``Markdown reads as headings, paragraphs, bullets and numbered items with their marks`` () : unit =
        let markdown =
            HelpMarkdown "# Setups\n\nPress **Edit**, then *Save* or `Cancel`.\nA second line.\n\n## Next\n\n- one\n- two **bold**\n\n1. first\n2. second\n"
        let blocks = markdown.blocks
        Assert.Equal(7, blocks.Length)
        match blocks with
        | [ HelpHeadingBlock (h1, title)
            HelpParagraphBlock paragraph
            HelpHeadingBlock (h2, next)
            HelpBulletBlock one
            HelpBulletBlock two
            HelpNumberedBlock (n1, first)
            HelpNumberedBlock (n2, second) ] ->
            Assert.Equal((1, "Setups"), (h1.value, textOf title))
            Assert.Equal((2, "Next"), (h2.value, textOf next))
            Assert.Equal("Press Edit, then Save or Cancel. A second line.", textOf paragraph)
            Assert.Contains(HelpStrongRun (ControlCaption "Edit"), paragraph)
            Assert.Contains(HelpEmphasisRun (ControlCaption "Save"), paragraph)
            Assert.Contains(HelpCodeRun (ControlCaption "Cancel"), paragraph)
            Assert.Equal("one", textOf one)
            Assert.Contains(HelpStrongRun (ControlCaption "bold"), two)
            Assert.Equal((1, "first"), (n1.value, textOf first))
            Assert.Equal((2, "second"), (n2.value, textOf second))
        | other -> Assert.Fail $"unexpected blocks: {other}"

    [<Fact>]
    let ``a help file that is not there is shown as the path looked for, never an empty window`` () : unit =
        let proxy : HelpProxy =
            {
                readHelp = fun topic -> Error (HelpFileMissingErr $"'C:/app/help/{topic.fileName}' is not there.")
            }
        match (proxy.documentOf SetupsHelpTopic).blocks with
        | [ HelpParagraphBlock runs ] -> Assert.Contains("help/setups.md", textOf runs)
        | other -> Assert.Fail $"unexpected blocks: {other}"

    /// A shown window to own the help windows.
    let private ownerWindow () : Window =
        let owner = Window(Width = 400.0, Height = 300.0)
        owner.Show()
        Dispatcher.UIThread.RunJobs()
        owner

    [<Fact>]
    let ``a topic's help opens once in a window of its own over its owner, is brought forward when asked again, and Esc or F1 closes it`` () : unit =
        HeadlessSession.run (fun () ->
            let proxy, reads = proxyOf "# Setups\n\nHow to use the page."
            let help = HelpWindows proxy
            let owner = ownerWindow ()
            try
                help.show owner SetupsHelpTopic
                Dispatcher.UIThread.RunJobs()
                let shown = openWindowOf help SetupsHelpTopic
                Assert.Equal(SetupsHelpTopic.caption.value, shown.Title)
                Assert.Same(owner, shown.Owner)
                Assert.True(shown.IsVisible)
                Assert.Equal<string list>([ "Setups"; "How to use the page." ], drawnTexts shown)
                // Asked again, the same window comes forward, restored from minimised, and the file is not read again.
                shown.WindowState <- WindowState.Minimized
                help.show owner SetupsHelpTopic
                Dispatcher.UIThread.RunJobs()
                Assert.Same(shown, openWindowOf help SetupsHelpTopic)
                Assert.Equal(WindowState.Normal, shown.WindowState)
                Assert.Equal(1, reads.Value)
                // Another topic is a window of its own.
                help.show owner ItemsHelpTopic
                Dispatcher.UIThread.RunJobs()
                Assert.NotSame(shown, openWindowOf help ItemsHelpTopic)
                // Esc closes one and F1 the other; a closed topic opens afresh.
                shown.KeyPressQwerty(PhysicalKey.Escape, RawInputModifiers.None)
                Dispatcher.UIThread.RunJobs()
                Assert.Equal(None, help.tryWindowOf SetupsHelpTopic |> Option.map (fun window -> window.Title))
                (openWindowOf help ItemsHelpTopic).KeyPressQwerty(PhysicalKey.F1, RawInputModifiers.None)
                Dispatcher.UIThread.RunJobs()
                Assert.Equal(None, help.tryWindowOf ItemsHelpTopic |> Option.map (fun window -> window.Title))
                help.show owner SetupsHelpTopic
                Dispatcher.UIThread.RunJobs()
                Assert.Equal(3, reads.Value)
            finally
                owner.Close()
                Dispatcher.UIThread.RunJobs())

    [<Fact>]
    let ``F1 on a window opens the help its topic names at that moment; F1 with a modifier does not`` () : unit =
        HeadlessSession.run (fun () ->
            let proxy, _ = proxyOf "# Help\n\nText."
            let help = HelpWindows proxy
            let owner = ownerWindow ()
            let current = ref ItemsHelpTopic
            help.attachKey owner (fun () -> current.Value)
            try
                owner.KeyPressQwerty(PhysicalKey.F1, RawInputModifiers.Control)
                Dispatcher.UIThread.RunJobs()
                Assert.Equal(None, help.tryWindowOf ItemsHelpTopic |> Option.map (fun window -> window.Title))
                current.Value <- DataHelpTopic
                owner.KeyPressQwerty(PhysicalKey.F1, RawInputModifiers.None)
                Dispatcher.UIThread.RunJobs()
                Assert.Equal(Some DataHelpTopic.caption.value, help.tryWindowOf DataHelpTopic |> Option.map (fun window -> window.Title))
                Assert.Equal(None, help.tryWindowOf ItemsHelpTopic |> Option.map (fun window -> window.Title))
            finally
                owner.Close()
                Dispatcher.UIThread.RunJobs())

    [<Fact>]
    let ``the Options window's ? opens the Options help over it`` () : unit =
        HeadlessSession.run (fun () ->
            let options : OptionsProxy =
                {
                    loadDelay = fun () -> UserEnvironment.ToolTipDelay 1000
                    saveDelay = fun _ -> Ok ()
                    applyDelay = ignore
                }
            let proxy, _ = proxyOf "# Options\n\nThe app's options."
            let help = HelpWindows proxy
            let window = OptionsWindow(options, help)
            window.Show()
            Dispatcher.UIThread.RunJobs()
            try
                Assert.Equal("?", UiDriver.ById.captionOf window ConstructorUiId.helpButton)
                UiDriver.ById.invoke window ConstructorUiId.helpButton
                match help.tryWindowOf OptionsHelpTopic with
                | Some shown -> Assert.Same(window, shown.Owner)
                | None -> Assert.Fail "the Options help must open"
            finally
                window.Close()
                Dispatcher.UIThread.RunJobs())
