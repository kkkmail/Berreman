namespace OpticalConstructor.Ui.Tests

open System.IO
open System.Collections.Generic
open System.Threading.Tasks
open Microsoft.Data.Sqlite
open Softellect.Sys.Primitives
open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Platform
open Avalonia.Headless
open Avalonia.Platform.Storage
open Avalonia.Threading
open Avalonia.VisualTree
open Xunit
open OpticalConstructor.Domain.CatalogueFiles
open OpticalConstructor.Domain.CatalogueImport
open OpticalConstructor.Domain.ExperimentExport
open OpticalConstructor.Domain.ItemModels
open OpticalConstructor.Domain.LibraryEntryFiles
open OpticalConstructor.Domain.MaterialLibrary
open OpticalConstructor.Domain.MaterialSources
open OpticalConstructor.Domain.Library
open OpticalConstructor.Domain.Kit
open OpticalConstructor.Domain.KitFolders
open OpticalConstructor.Domain.KitHistory
open OpticalConstructor.Domain.WorkbenchSettings
open OpticalConstructor.Controls
open OpticalConstructor.Storage.Errors
open OpticalConstructor.Storage.CatalogueFolderStore
open OpticalConstructor.Storage.CatalogueImportStore
open OpticalConstructor.Storage.EntryFileJson
open OpticalConstructor.Storage.KitHistoryStore
open OpticalConstructor.Storage.LibraryDatabaseStore
open OpticalConstructor.Tests
open OpticalConstructor.Ui
open OpticalConstructor.Ui.KitOpening
open OpticalConstructor.Ui.TableAndElementRotationView
open OpticalConstructor.Ui.Tests.UiDriver

// Spec 0050 S3.3: isolated picker sessions must not race the assembly's Avalonia session.
[<CollectionDefinition("Library picker isolation", DisableParallelization = true)>]
type LibraryPickerTestCollection() = class end

/// The storage items a picker test hands the app; they refuse every operation no picker needs (spec 0050 S3.3).
module PickerTestStorage =

    let refuse (operation : string) : 'Answer =
        invalidOp $"The picker test does not expect the storage operation {operation}."

    let folder (location : System.Uri) : IStorageFolder =
        {
            new IStorageFolder with
                member this.GetItemsAsync () = refuse (nameof this.GetItemsAsync)
                member this.GetFolderAsync _ = refuse (nameof this.GetFolderAsync)
                member this.GetFileAsync _ = refuse (nameof this.GetFileAsync)
                member this.CreateFileAsync _ = refuse (nameof this.CreateFileAsync)
                member this.CreateFolderAsync _ = refuse (nameof this.CreateFolderAsync)
            interface IStorageItem with
                member _.Name = Path.GetFileName location.LocalPath
                member _.Path = location
                member this.CanBookmark = refuse (nameof this.CanBookmark)
                member this.GetBasicPropertiesAsync () = refuse (nameof this.GetBasicPropertiesAsync)
                member this.SaveBookmarkAsync () = refuse (nameof this.SaveBookmarkAsync)
                member this.GetParentAsync () = refuse (nameof this.GetParentAsync)
                member this.DeleteAsync () = refuse (nameof this.DeleteAsync)
                member this.MoveAsync _ = refuse (nameof this.MoveAsync)
            interface System.IDisposable with
                member _.Dispose () = ()
        }

    let file (location : System.Uri) : IStorageFile =
        {
            new IStorageFile with
                member this.OpenReadAsync () = refuse (nameof this.OpenReadAsync)
                member this.OpenWriteAsync () = refuse (nameof this.OpenWriteAsync)
            interface IStorageItem with
                member this.Name = refuse (nameof this.Name)
                member _.Path = location
                member this.CanBookmark = refuse (nameof this.CanBookmark)
                member this.GetBasicPropertiesAsync () = refuse (nameof this.GetBasicPropertiesAsync)
                member this.SaveBookmarkAsync () = refuse (nameof this.SaveBookmarkAsync)
                member this.GetParentAsync () = refuse (nameof this.GetParentAsync)
                member this.DeleteAsync () = refuse (nameof this.DeleteAsync)
                member this.MoveAsync _ = refuse (nameof this.MoveAsync)
            interface System.IDisposable with
                member _.Dispose () = ()
        }

/// A storage provider that answers only the operations its test gives it, refuses any other, and records every call in
/// order (spec 0050 S3.3).
type PickerTestStorageProvider
    (?canOpen : bool,
     ?canSave : bool,
     ?canPickFolder : bool,
     ?resolveFolder : System.Uri -> Task<IStorageFolder>,
     ?openFiles : FilePickerOpenOptions -> Task<IReadOnlyList<IStorageFile>>,
     ?saveFile : FilePickerSaveOptions -> Task<IStorageFile>,
     ?openFolders : FolderPickerOpenOptions -> Task<IReadOnlyList<IStorageFolder>>) =
    let requestedCalls = ResizeArray<string>()

    let answerOf (operation : string) (answerOpt : 'Answer option) : 'Answer =
        requestedCalls.Add operation
        answerOpt |> Option.defaultWith (fun () -> PickerTestStorage.refuse operation)

    let providerInstance =
        {
            new IStorageProvider with
                member this.CanOpen = answerOf (nameof this.CanOpen) canOpen
                member this.CanSave = answerOf (nameof this.CanSave) canSave
                member this.CanPickFolder = answerOf (nameof this.CanPickFolder) canPickFolder
                member this.TryGetFolderFromPathAsync path = answerOf (nameof this.TryGetFolderFromPathAsync) resolveFolder path
                member this.OpenFilePickerAsync options = answerOf (nameof this.OpenFilePickerAsync) openFiles options
                member this.SaveFilePickerAsync options = answerOf (nameof this.SaveFilePickerAsync) saveFile options
                member this.OpenFolderPickerAsync options = answerOf (nameof this.OpenFolderPickerAsync) openFolders options
                member this.OpenFilePickerWithResultAsync _ = answerOf (nameof this.OpenFilePickerWithResultAsync) None
                member this.SaveFilePickerWithResultAsync _ = answerOf (nameof this.SaveFilePickerWithResultAsync) None
                member this.OpenFileBookmarkAsync _ = answerOf (nameof this.OpenFileBookmarkAsync) None
                member this.OpenFolderBookmarkAsync _ = answerOf (nameof this.OpenFolderBookmarkAsync) None
                member this.TryGetFileFromPathAsync _ = answerOf (nameof this.TryGetFileFromPathAsync) None
                member this.TryGetWellKnownFolderAsync _ = answerOf (nameof this.TryGetWellKnownFolderAsync) None
        }

    member _.storageProvider : IStorageProvider = providerInstance
    member _.calls : string list = List.ofSeq requestedCalls

/// Pins shared database stores, startup errors and catalogue import across app scopes
/// and real windows (spec 0038 Part C; spec 0050 S2.4).
[<Collection("Library picker isolation")>]
module AppContextTests =

    let private owner = FolderName "AppContextTests"

    type private LibraryPickerTestFolder =
        static member ofUri (location : System.Uri) : IStorageFolder = PickerTestStorage.folder location

        static member create (folder : FolderName) : IStorageFolder =
            LibraryPickerTestFolder.ofUri (System.Uri(folder.value))

    type private LibraryPickerTestProvider
        (suggested : IStorageFolder,
         selected : IStorageFolder list,
         ?resolveFolder : unit -> Task<IStorageFolder>,
         ?openPicker : unit -> Task<IReadOnlyList<IStorageFolder>>) =
        let resolvedPaths = ResizeArray<System.Uri>()
        let pickerOptions = ResizeArray<FolderPickerOpenOptions>()
        let provider =
            PickerTestStorageProvider(
                canOpen = false,
                canSave = false,
                canPickFolder = true,
                resolveFolder = (fun path ->
                    resolvedPaths.Add path
                    match resolveFolder with
                    | Some resolve -> resolve ()
                    | None -> Task.FromResult<IStorageFolder> suggested),
                openFolders = (fun options ->
                    pickerOptions.Add options
                    match openPicker with
                    | Some pick -> pick ()
                    | None -> Task.FromResult<IReadOnlyList<IStorageFolder>>(List.toArray selected)))

        member _.storageProvider : IStorageProvider = provider.storageProvider
        member _.paths : System.Uri list = List.ofSeq resolvedPaths
        member _.options : FolderPickerOpenOptions list = List.ofSeq pickerOptions
        member _.calls : string list = provider.calls

    type private LibraryPickerTestWindow(createProvider : TopLevel -> IStorageProvider) =
        inherit Window()

        member this.createStorageProvider () : IStorageProvider = createProvider this

    type private LibraryPickerTestAppBuilder() =
        static member BuildAvaloniaApp () : AppBuilder =
            let factory =
                {
                    new IStorageProviderFactory with
                        member _.CreateProvider topLevel =
                            match topLevel with
                            | :? LibraryPickerTestWindow as window -> window.createStorageProvider ()
                            | _ -> null
                }
            TestAppBuilder.BuildAvaloniaApp().With<IStorageProviderFactory>(factory)

    let private runLibraryPickerTest (action : unit -> unit) : unit =
        use session = HeadlessUnitTestSession.StartNew(typeof<LibraryPickerTestAppBuilder>)
        session.Dispatch(System.Action(action), System.Threading.CancellationToken.None).GetAwaiter().GetResult()

    // Manual 011: completed storage tasks keep the adapter on this isolated UI thread.
    let private pickKitFolderForTest (window : TopLevel) (suggested : FolderName) : KitFolder option =
        let picker = KitFolderPicker.ofWindow window (KitFolderMemory.fixedAt suggested)
        let task = picker.pickKitFolder ChooseKitFolder |> Async.StartImmediateAsTask
        task.GetAwaiter().GetResult()

    /// Set the text of the TextBox carrying `id` (fires the property-change subscription the
    /// control's `onTextChanged` binds).
    let private setText (window : Window) (id : string) (text : string) : unit =
        match tryFindControl window id with
        | Some (:? TextBox as tb) ->
            tb.Text <- text
            Dispatcher.UIThread.RunJobs()
        | Some c -> Assert.Fail($"%s{id} is a %s{c.GetType().Name}, not a TextBox")
        | None -> Assert.Fail($"%s{id} was not found")

    /// Population fixtures explicitly confirm startup choices before opening their surfaces (spec 0050 S3.1).
    let private freshContext () : AppContext = TestAppScope.freshAppContext owner

    let private isolatedShippedLocations () : DataLocations =
        let locations = TestAppScope.fileLocations owner
        let shipped = FolderName (Path.Combine(Path.GetDirectoryName locations.backupsFolder.value, "ShippedCatalogue"))
        {
            locations with
                shippedCatalogueFolder = shipped
        }

    let private writeShippedCatalogue (locations : DataLocations) (catalogue : CatalogueData) : unit =
        let folder = CatalogueProxy.builtInFolderUnder locations.shippedCatalogueFolder
        (CatalogueProxy.create folder).writeCatalogue catalogue
        |> Result.defaultWith (fun error -> failwith error.describe)

    /// Spec 0051 `.manual/003` 5.3 (D6): a new library takes the shipped catalogue on its first start, asking nothing, and
    /// logs that one import.
    let private assertShippedFirstStart (context : AppContext) (catalogue : CatalogueData) : unit =
        Assert.Empty context.pendingImports
        let settled = Assert.Single context.settledImports
        Assert.Equal(catalogue.manifest.id, settled.entry.catalogueId)
        Assert.Equal<LibraryEntryId list>(
            catalogue.envelopes |> List.map (fun envelope -> envelope.content.id) |> List.sort,
            settled.decisions |> List.map _.entryId |> List.sort)
        let held =
            context.catalogueImports.proxy.heldEntriesOf CatalogueIds.builtInCatalogue
            |> Result.defaultWith (fun error -> failwith error.describe)
        Assert.Equal(catalogue.envelopes.Length, held.Length)
        let logged =
            context.catalogueImports.proxy.loggedImports ()
            |> Result.defaultWith (fun error -> failwith error.describe)
        Assert.Equal(settled.entry.manifestHash, (Assert.Single logged).manifestHash)

    let private assertPendingCatalogue (context : AppContext) (catalogue : CatalogueData) : PendingCatalogueImport =
        let pending = Assert.Single context.pendingImports
        Assert.Equal(catalogue.manifest.id, pending.entry.catalogueId)
        Assert.Equal(catalogue.envelopes.Length, pending.decisions.Length)
        Assert.Equal<LibraryEntryId list>(
            catalogue.envelopes |> List.map (fun envelope -> envelope.content.id) |> List.sort,
            pending.decisions |> List.map _.entryId |> List.sort)
        pending

    /// A workbench surface shares the app library and works in its own kit (spec 0050 S4.3).
    let private surfaceOf (context : AppContext) : TableAndElementRotationModel =
        SceneTestFixture.mainSceneWith context.library context.experiments context.materials context.samples context.categories

    // ============================ pure contract (gate `ui-tests`) ============================

    [<Fact>]
    let ``create carries the settings record it was given, verbatim`` () =
        let context =
            AppContext.create (TestAppScope.testLocations owner) WorkbenchSettings.defaults
            |> Result.defaultWith (fun error -> failwith error.describe)
        Assert.Equal(WorkbenchSettings.defaults, context.settings)

    [<Fact>]
    let ``the app scope carries the locations it was composed over`` () : unit =
        let context = TestAppScope.freshAppContext owner
        Assert.Equal(TestAppScope.testLocations owner, context.locations)

    [<Fact>]
    let ``the app's import context suggests the configured catalogues folder for exports`` () : unit =
        let locations = TestAppScope.testLocations owner
        let context = TestAppScope.freshAppContext owner
        let standalone = CatalogueImportContext.create (CatalogueImportProxy.createInMemory ()).proxy
        Assert.Equal<FolderName option>(Some locations.cataloguesFolder, context.catalogueImports.exportFolderOpt)
        Assert.Equal<FolderName option>(None, standalone.exportFolderOpt)

    // Spec 0050 S13.1, S13.2: composing the sources touches nothing; no fact runs an update, so none reaches the network.
    [<Fact>]
    let ``the app scope offers refractiveindex.info over its configured sources folder, holding no snapshot`` () : unit =
        let sources = (TestAppScope.testLocations owner).materialSourcesFolder
        let context = TestAppScope.freshAppContext owner
        let offered = context.catalogueImports.materialSources
        let expectedNames = [ MaterialSourceName "refractiveindex.info"; MaterialSourceName "PTB OCDB"; MaterialSourceName "CXRO Henke" ]
        Assert.Equal<MaterialSourceName list>(expectedNames, offered |> List.map (fun source -> source.sourceName))
        for source in offered do
            Assert.Equal<Result<MaterialSourceVersion option, MaterialSourceError>>(Ok None, source.snapshotVersion ())
        Assert.False(Directory.Exists sources.value, $"composing the app scope must create nothing under '{sources.value}'")

    [<Fact>]
    let ``the library folder picker resolves its start folder and delivers only the first selected folder on the UI thread`` () : unit =
        runLibraryPickerTest (fun () ->
            let start = FolderName (Path.Combine(System.AppContext.BaseDirectory, "Picker suggestions"))
            let chosen = FolderName (Path.Combine(System.AppContext.BaseDirectory, "Chosen catalogue #1"))
            let ignored = FolderName (Path.Combine(System.AppContext.BaseDirectory, "Ignored catalogue"))
            let suggested = LibraryPickerTestFolder.create start
            let first = LibraryPickerTestFolder.create chosen
            let second = LibraryPickerTestFolder.create ignored
            let provider = LibraryPickerTestProvider(suggested, [ first; second ])
            let window = LibraryPickerTestWindow(fun _ -> provider.storageProvider)
            try
                Assert.Same(provider.storageProvider, window.StorageProvider)
                let title = ControlCaption "Export test catalogue"
                let picked = ResizeArray<FolderName>()
                let callbackThreads = ResizeArray<System.Threading.Thread>()
                let uiThread = System.Threading.Thread.CurrentThread
                MaterialsWindowView.pickLibraryFolder window title (Some start) (fun folder ->
                    picked.Add folder
                    callbackThreads.Add System.Threading.Thread.CurrentThread)
                Assert.Empty picked
                Dispatcher.UIThread.RunJobs()
                Assert.Equal(start.value, Path.TrimEndingDirectorySeparator((Assert.Single provider.paths).LocalPath))
                let options = Assert.Single provider.options
                Assert.Equal(title.value, options.Title)
                Assert.False options.AllowMultiple
                Assert.Same(suggested, options.SuggestedStartLocation)
                Assert.Equal(chosen, Assert.Single picked)
                Assert.Same(uiThread, Assert.Single callbackThreads)
            finally
                window.Close()

            let root = FolderName (Path.Combine(System.AppContext.BaseDirectory, "KitPicker", System.Guid.NewGuid().ToString("N")))
            let kitStart = FolderName (Path.Combine(root.value, "Suggested kit"))
            let kitChosen = FolderName (Path.Combine(root.value, "Chosen kit #1"))
            let kitIgnored = FolderName (Path.Combine(root.value, "Ignored kit"))
            let expected = KitFolder kitChosen
            let suggestedKit = LibraryPickerTestFolder.create kitStart
            for resolved in [ suggestedKit; null ] do
                let kitProvider =
                    LibraryPickerTestProvider(resolved,
                        [ LibraryPickerTestFolder.create kitChosen; LibraryPickerTestFolder.create kitIgnored ])
                let kitWindow = LibraryPickerTestWindow(fun _ -> kitProvider.storageProvider)
                try
                    Assert.False(Directory.Exists root.value)
                    let result = pickKitFolderForTest kitWindow kitStart
                    Assert.Equal<KitFolder option>(Some expected, result)
                    Assert.Equal(kitStart.value, Path.TrimEndingDirectorySeparator((Assert.Single kitProvider.paths).LocalPath))
                    let options = Assert.Single kitProvider.options
                    Assert.Equal("Choose a kit folder", options.Title)
                    Assert.False options.AllowMultiple
                    Assert.Same(resolved, options.SuggestedStartLocation)
                    Assert.Equal<string list>([ "TryGetFolderFromPathAsync"; "OpenFolderPickerAsync" ], kitProvider.calls)
                    Assert.False(Directory.Exists root.value)
                finally
                    kitWindow.Close())

    [<Fact>]
    let ``cancelling the library folder picker leaves the selection unchanged`` () : unit =
        runLibraryPickerTest (fun () ->
            let previous = FolderName (Path.Combine(System.AppContext.BaseDirectory, "Previous catalogue"))
            let provider = LibraryPickerTestProvider(null, [])
            let window = LibraryPickerTestWindow(fun _ -> provider.storageProvider)
            try
                Assert.Same(provider.storageProvider, window.StorageProvider)
                let title = ControlCaption "Register catalogue folder"
                let picked = ResizeArray<FolderName>()
                let mutable selection = Some previous
                MaterialsWindowView.pickLibraryFolder window title None (fun folder ->
                    picked.Add folder
                    selection <- Some folder)
                Dispatcher.UIThread.RunJobs()
                Assert.Empty provider.paths
                let options = Assert.Single provider.options
                Assert.Equal(title.value, options.Title)
                Assert.False options.AllowMultiple
                Assert.Null options.SuggestedStartLocation
                Assert.Empty picked
                Assert.Equal<FolderName option>(Some previous, selection)
            finally
                window.Close()

            let root = FolderName (Path.Combine(System.AppContext.BaseDirectory, "KitPicker", System.Guid.NewGuid().ToString("N")))
            let local = LibraryPickerTestFolder.create root
            let remote = LibraryPickerTestFolder.ofUri (System.Uri("https://example.invalid/kit"))
            for selected in [ []; [ remote ]; [ remote; local ] ] do
                let kitProvider = LibraryPickerTestProvider(null, selected)
                let kitWindow = LibraryPickerTestWindow(fun _ -> kitProvider.storageProvider)
                try
                    Assert.False(Directory.Exists root.value)
                    let result = pickKitFolderForTest kitWindow root
                    Assert.Equal<KitFolder option>(None, result)
                    Assert.Equal(root.value, Path.TrimEndingDirectorySeparator((Assert.Single kitProvider.paths).LocalPath))
                    let options = Assert.Single kitProvider.options
                    Assert.Equal("Choose a kit folder", options.Title)
                    Assert.False options.AllowMultiple
                    Assert.Null options.SuggestedStartLocation
                    Assert.Equal<string list>([ "TryGetFolderFromPathAsync"; "OpenFolderPickerAsync" ], kitProvider.calls)
                    Assert.False(Directory.Exists root.value)
                finally
                    kitWindow.Close())

    [<Fact>]
    let ``an unavailable storage provider leaves the library folder selection unchanged`` () : unit =
        runLibraryPickerTest (fun () ->
            let requestedOwners = ResizeArray<TopLevel>()
            let window =
                LibraryPickerTestWindow(fun topLevel ->
                    requestedOwners.Add topLevel
                    raise (System.PlatformNotSupportedException("No storage provider is available in this test host.")))
            try
                let previous = FolderName (Path.Combine(System.AppContext.BaseDirectory, "Unavailable catalogue"))
                let title = ControlCaption "Export unavailable catalogue"
                let picked = ResizeArray<FolderName>()
                let mutable selection = Some previous
                MaterialsWindowView.pickLibraryFolder window title (Some previous) (fun folder ->
                    picked.Add folder
                    selection <- Some folder)
                Dispatcher.UIThread.RunJobs()
                Assert.Same(window, Assert.Single requestedOwners)
                Assert.Empty picked
                Assert.Equal<FolderName option>(Some previous, selection)
            finally
                window.Close()

            let root = FolderName (Path.Combine(System.AppContext.BaseDirectory, "KitPicker", System.Guid.NewGuid().ToString("N")))
            let kitOwners = ResizeArray<TopLevel>()
            let unavailableWindow =
                LibraryPickerTestWindow(fun topLevel ->
                    kitOwners.Add topLevel
                    raise (System.PlatformNotSupportedException("No kit storage provider is available.")))
            try
                Assert.False(Directory.Exists root.value)
                let result = pickKitFolderForTest unavailableWindow root
                Assert.Equal<KitFolder option>(None, result)
                Assert.Same(unavailableWindow, Assert.Single kitOwners)
                Assert.False(Directory.Exists root.value)
            finally
                unavailableWindow.Close()

            let resolved = LibraryPickerTestFolder.create root
            let resolutionFailure =
                LibraryPickerTestProvider(resolved, [], resolveFolder = (fun () ->
                    Task.FromException<IStorageFolder>(IOException("The suggested folder could not be resolved."))))
            let dialogFailure =
                LibraryPickerTestProvider(resolved, [], openPicker = (fun () ->
                    Task.FromException<IReadOnlyList<IStorageFolder>>(IOException("The folder dialog failed."))))
            for provider in [ resolutionFailure; dialogFailure ] do
                let kitWindow = LibraryPickerTestWindow(fun _ -> provider.storageProvider)
                try
                    Assert.False(Directory.Exists root.value)
                    let result = pickKitFolderForTest kitWindow root
                    Assert.Equal<KitFolder option>(None, result)
                    Assert.Equal(root.value, Path.TrimEndingDirectorySeparator((Assert.Single provider.paths).LocalPath))
                    Assert.False(Directory.Exists root.value)
                finally
                    kitWindow.Close()
            Assert.Empty resolutionFailure.options
            Assert.Equal<string list>([ "TryGetFolderFromPathAsync" ], resolutionFailure.calls)
            let options = Assert.Single dialogFailure.options
            Assert.Equal("Choose a kit folder", options.Title)
            Assert.False options.AllowMultiple
            Assert.Same(resolved, options.SuggestedStartLocation)
            Assert.Equal<string list>([ "TryGetFolderFromPathAsync"; "OpenFolderPickerAsync" ], dialogFailure.calls))

    [<Fact>]
    let ``create imports the Built-in catalogue into a new library database file and a reopen does not import again`` () : unit =
        let locations = TestAppScope.fileLocations owner
        let first =
            AppContext.create locations WorkbenchSettings.defaults
            |> Result.defaultWith (fun error -> failwith error.describe)
        let expected = BuiltinCatalogue.samples () |> List.sortBy _.id
        assertShippedFirstStart first (BuiltinCatalogue.catalogueData ())
        Assert.Equal<Result<Sample list, SampleError>>(
            Ok expected,
            first.samples.listSamples IncludeInactive |> Result.map (List.sortBy _.id))
        Assert.Equal<Result<unit, SampleError>>(Ok (), first.samples.removeSample SampleIds.glassFilm600Id)
        let imports = first.catalogueImports.proxy.loggedImports () |> Result.defaultWith (fun error -> failwith error.describe)
        Assert.Single imports |> ignore
        let held = first.catalogueImports.proxy.heldEntriesOf CatalogueIds.builtInCatalogue

        let reopened =
            AppContext.create locations WorkbenchSettings.defaults
            |> Result.defaultWith (fun error -> failwith error.describe)
        Assert.Empty reopened.pendingImports
        Assert.Equal<Result<CatalogueImportLogEntry list, CatalogueImportError>>(Ok imports, reopened.catalogueImports.proxy.loggedImports ())
        Assert.Equal<Result<HeldEntry list, CatalogueImportError>>(held, reopened.catalogueImports.proxy.heldEntriesOf CatalogueIds.builtInCatalogue)
        TestAppScope.settlePendingImports reopened
        Assert.Equal<Result<Sample list, SampleError>>(
            Ok (expected |> List.filter (fun sample -> sample.id <> SampleIds.glassFilm600Id)),
            reopened.samples.listSamples IncludeInactive |> Result.map (List.sortBy _.id))

    [<Fact>]
    let ``create imports a changed shipped catalogue on the next start and skips an unchanged one`` () : unit =
        let locations = isolatedShippedLocations ()
        let catalogue = BuiltinCatalogue.catalogueData ()
        writeShippedCatalogue locations catalogue
        let first =
            AppContext.create locations WorkbenchSettings.defaults
            |> Result.defaultWith (fun error -> failwith error.describe)
        assertShippedFirstStart first catalogue
        let silicon = BuiltinCatalogue.material MaterialIds.silicon
        Assert.Equal<Result<MaterialEntry option, MaterialError>>(Ok (Some silicon), first.materials.tryGetMaterial silicon.id)
        let importsBefore = first.catalogueImports.proxy.loggedImports () |> Result.defaultWith (fun error -> failwith error.describe)
        let heldBefore = first.catalogueImports.proxy.heldEntriesOf CatalogueIds.builtInCatalogue
        let original = catalogue.envelopes |> List.find (fun envelope -> envelope.content.id = silicon.id.toLibraryEntryId)
        let description = EntryDescription "Silicon description from the next shipped catalogue"
        let content =
            {
                original.content with
                    version = VersionNumber.first.next
                    descriptionOpt = Some description
            }
        let updated = content.``sealed`` |> Result.defaultWith (fun error -> failwith error.describe)
        Assert.Equal(original.content.name, updated.content.name)
        Assert.Equal(original.content.fileName, updated.content.fileName)
        let changed =
            catalogue.envelopes
            |> List.map (fun envelope -> if envelope.content.id = updated.content.id then updated else envelope)
            |> CatalogueData.tryCreate catalogue.manifest.id catalogue.manifest.name catalogue.manifest.version.next
            |> Result.defaultWith (fun error -> failwith error.describe)
        writeShippedCatalogue locations changed

        let second =
            AppContext.create locations WorkbenchSettings.defaults
            |> Result.defaultWith (fun error -> failwith error.describe)
        let pending = assertPendingCatalogue second changed
        Assert.Equal(CatalogueProxy.builtInFolderUnder locations.shippedCatalogueFolder, pending.entry.folder)
        Assert.Equal<Result<HeldEntry list, CatalogueImportError>>(heldBefore, second.catalogueImports.proxy.heldEntriesOf CatalogueIds.builtInCatalogue)
        Assert.Equal<Result<CatalogueImportLogEntry list, CatalogueImportError>>(Ok importsBefore, second.catalogueImports.proxy.loggedImports ())
        Assert.Equal<Result<MaterialEntry option, MaterialError>>(Ok (Some silicon), second.materials.tryGetMaterial silicon.id)
        let nextVersion =
            {
                materialId = silicon.id
                version = content.version
            }
        Assert.Equal<Result<MaterialEntry option, MaterialError>>(Ok None, second.materials.resolveVersion nextVersion)
        TestAppScope.settlePendingImports second
        let expected =
            {
                silicon with
                    description = Some description
            }
        Assert.Equal<Result<MaterialEntry option, MaterialError>>(Ok (Some expected), second.materials.tryGetMaterial silicon.id)
        let firstVersion = MaterialVersionId.firstOf silicon.id
        Assert.Equal<Result<MaterialEntry option, MaterialError>>(Ok (Some silicon), second.materials.resolveVersion firstVersion)
        Assert.Equal<Result<MaterialEntry option, MaterialError>>(Ok (Some expected), second.materials.resolveVersion nextVersion)
        let importsAfter = second.catalogueImports.proxy.loggedImports () |> Result.defaultWith (fun error -> failwith error.describe)
        let logged = Assert.Single importsAfter
        Assert.Equal(CatalogueIds.builtInCatalogue, logged.catalogueId)
        Assert.Equal(pending.entry.manifestHash, logged.manifestHash)
        Assert.NotEqual((Assert.Single importsBefore).manifestHash, logged.manifestHash)
        Assert.Equal(pending.entry.entryCount, logged.entryCount)
        let heldAfter = second.catalogueImports.proxy.heldEntriesOf CatalogueIds.builtInCatalogue

        let third =
            AppContext.create locations WorkbenchSettings.defaults
            |> Result.defaultWith (fun error -> failwith error.describe)
        Assert.Empty third.pendingImports
        Assert.Equal<Result<CatalogueImportLogEntry list, CatalogueImportError>>(Ok importsAfter, third.catalogueImports.proxy.loggedImports ())
        Assert.Equal<Result<HeldEntry list, CatalogueImportError>>(heldAfter, third.catalogueImports.proxy.heldEntriesOf CatalogueIds.builtInCatalogue)
        TestAppScope.settlePendingImports third
        Assert.Equal<Result<MaterialEntry option, MaterialError>>(Ok (Some expected), third.materials.tryGetMaterial silicon.id)
        Assert.Equal<Result<MaterialEntry option, MaterialError>>(Ok (Some silicon), third.materials.resolveVersion firstVersion)

    [<Fact>]
    let ``create holds every changed-catalogue row pending and writes nothing before confirmation`` () : unit =
        let locations = isolatedShippedLocations ()
        let catalogue = BuiltinCatalogue.catalogueData ()
        writeShippedCatalogue locations catalogue
        let first =
            AppContext.create locations WorkbenchSettings.defaults
            |> Result.defaultWith (fun error -> failwith error.describe)
        assertShippedFirstStart first catalogue
        let userMaterial =
            {
                BuiltinCatalogue.material MaterialIds.glass152 with
                    id = newMaterialId ()
                    name = EntryName "Lab glass"
            }
        Assert.Equal<Result<unit, MaterialError>>(Ok (), first.materials.saveMaterial userMaterial)
        let incomingMaterialId = newMaterialId ()
        let glass = catalogue.envelopes |> List.find (fun envelope -> envelope.content.id = MaterialIds.glass152.toLibraryEntryId)
        let incomingContent =
            {
                glass.content with
                    id = incomingMaterialId.toLibraryEntryId
                    name = userMaterial.name
                    provenance = BuiltInProvenance CatalogueIds.builtInCatalogue
            }
        let incomingMaterial = incomingContent.``sealed`` |> Result.defaultWith (fun error -> failwith error.describe)
        let source = catalogue.envelopes |> List.find (fun envelope -> envelope.content.schema.kind = SourceEntryKind)
        let sourceContent =
            {
                source.content with
                    id = LibraryEntryId (System.Guid.NewGuid())
                    name = EntryName "New shipped catalogue source"
                    provenance = BuiltInProvenance CatalogueIds.builtInCatalogue
            }
        let incomingSource = sourceContent.``sealed`` |> Result.defaultWith (fun error -> failwith error.describe)
        let sourcePreset = sourceContent.toSourcePreset |> Result.defaultWith (fun error -> failwith error.describe)
        let changed =
            CatalogueData.tryCreate catalogue.manifest.id catalogue.manifest.name catalogue.manifest.version.next
                (catalogue.envelopes @ [ incomingMaterial; incomingSource ])
            |> Result.defaultWith (fun error -> failwith error.describe)
        writeShippedCatalogue locations changed
        let importsBefore = first.catalogueImports.proxy.loggedImports () |> Result.defaultWith (fun error -> failwith error.describe)
        let heldBefore = first.catalogueImports.proxy.heldEntriesOf CatalogueIds.builtInCatalogue
        let userBefore = first.catalogueImports.proxy.tryHeldEntry userMaterial.id.toLibraryEntryId

        let second =
            AppContext.create locations WorkbenchSettings.defaults
            |> Result.defaultWith (fun error -> failwith error.describe)
        let pending = assertPendingCatalogue second changed
        let collision = pending.decisions |> List.find (fun decision -> decision.entryId = incomingMaterial.content.id)
        match collision.status with
        | NameCollision (incoming, sameName) ->
            Assert.Equal(incomingMaterial, incoming)
            Assert.Equal<LibraryEntryId list>([ userMaterial.id.toLibraryEntryId ], sameName |> List.map _.id)
        | _ -> Assert.Fail("Lab glass must be presented as a same-name material collision")
        Assert.Equal(catalogue.envelopes.Length, pending.decisions |> List.filter (fun decision -> decision.defaultAction = ReuseHeldEntry) |> List.length)
        let newSource = pending.decisions |> List.find (fun decision -> decision.entryId = incomingSource.content.id)
        match newSource.status with
        | EntryIdNotHeld incoming -> Assert.Equal(incomingSource, incoming)
        | _ -> Assert.Fail("the new source must be presented as an unheld entry")
        Assert.Equal(AddIncomingEntry, newSource.defaultAction)
        Assert.Equal<Result<MaterialEntry option, MaterialError>>(Ok None, second.materials.tryGetMaterial incomingMaterialId)
        Assert.Equal<Result<LibraryEntry option, LibraryError>>(Ok None, second.library.tryGetEntry sourcePreset.id)
        Assert.Equal<Result<HeldEntry option, CatalogueImportError>>(Ok None, second.catalogueImports.proxy.tryHeldEntry incomingMaterial.content.id)
        Assert.Equal<Result<HeldEntry option, CatalogueImportError>>(Ok None, second.catalogueImports.proxy.tryHeldEntry incomingSource.content.id)
        Assert.Equal<Result<HeldEntry list, CatalogueImportError>>(heldBefore, second.catalogueImports.proxy.heldEntriesOf CatalogueIds.builtInCatalogue)
        Assert.Equal<Result<HeldEntry option, CatalogueImportError>>(userBefore, second.catalogueImports.proxy.tryHeldEntry userMaterial.id.toLibraryEntryId)
        Assert.Equal<Result<MaterialEntry option, MaterialError>>(Ok (Some userMaterial), second.materials.tryGetMaterial userMaterial.id)
        Assert.Equal<Result<CatalogueImportLogEntry list, CatalogueImportError>>(Ok importsBefore, second.catalogueImports.proxy.loggedImports ())

    [<Fact>]
    let ``create answers LibrarySchemaMismatchErr for a library of another schema and leaves the file as it was`` () : unit =
        let locations = TestAppScope.fileLocations owner
        do
            use database =
                LibraryDatabase.openOrCreate locations.libraryConnection
                |> Result.defaultWith (fun error -> failwith error.describe)
            Assert.Equal(CreatedLibraryDatabase, database.origin)

        let incompatible = LibrarySchemaVersion 2
        let builder = SqliteConnectionStringBuilder(locations.libraryConnection.value)
        builder.Pooling <- false
        do
            use connection = new SqliteConnection(builder.ConnectionString)
            connection.Open()
            use command = connection.CreateCommand()
            command.CommandText <- "UPDATE SchemaStamp SET SchemaVersion = $version WHERE Id = 1;"
            command.Parameters.AddWithValue("$version", incompatible.value) |> ignore
            Assert.Equal(1, command.ExecuteNonQuery())

        let before = File.ReadAllBytes builder.DataSource
        match AppContext.create locations WorkbenchSettings.defaults with
        | Error (LibrarySchemaMismatchErr mismatch) ->
            Assert.Equal(Some incompatible, mismatch.foundOpt)
            Assert.Equal(LibrarySchemaVersion.current, mismatch.expected)
        | Error error -> Assert.Fail(error.describe)
        | Ok _ -> Assert.Fail("an incompatible library must not open")
        Assert.Equal<byte>(before, File.ReadAllBytes builder.DataSource)

        use inspected = new SqliteConnection(builder.ConnectionString)
        inspected.Open()
        use stamp = inspected.CreateCommand()
        stamp.CommandText <- "SELECT SchemaVersion FROM SchemaStamp WHERE Id = 1;"
        Assert.Equal(int64 incompatible.value, unbox<int64> (stamp.ExecuteScalar()))

    [<Fact>]
    let ``create writes experiment exports into the configured exports folder`` () : unit =
        let locations = TestAppScope.testLocations owner
        Directory.CreateDirectory locations.exportsFolder.value |> ignore
        Directory.GetFiles locations.exportsFolder.value |> Array.iter File.Delete
        let run : ExportedRun =
            {
                title = ExportText "Configured export"
                xLabel = ExportText "Wavelength"
                yLabel = ExportText "Intensity"
                description = ExportText "App-scope export destination"
                series =
                    [
                        {
                            name = ExportText "Transmission"
                            points =
                                [
                                    {
                                        x = 500.0
                                        y = 0.5
                                    }
                                    {
                                        x = 600.0
                                        y = 0.75
                                    }
                                ]
                        }
                    ]
            }
        let context = freshContext ()
        Assert.Equal<Result<unit, ExportError>>(Ok (), context.experimentExport.exportRun run)
        Assert.Single(Directory.GetFiles(locations.exportsFolder.value, "experiment-*.csv")) |> ignore

    [<Fact>]
    let ``create composes the kit history over the configured preferences folder`` () : unit =
        let locations = TestAppScope.fileLocations owner
        let context =
            AppContext.create locations WorkbenchSettings.defaults
            |> Result.defaultWith (fun error -> failwith error.describe)
        Assert.Equal<KitHistory>(KitHistory.empty, context.kitHistory.readHistory ())
        Assert.False(Directory.Exists locations.preferencesFolder.value, "composing and reading the kit history must create nothing")

        let opened : KitHistoryEntry =
            {
                folder = TestAppScope.freshKitFolder owner
                kitId = KitId (System.Guid.Parse "6e1f4b92-3a7c-4d58-b0e9-c25d8a17f463")
                name = KitName "App scope kit"
                lastOpened = ClockTime (System.DateTime(2026, 11, 8, 12, 0, 0, System.DateTimeKind.Utc))
                star = StarredKit
                lastSetupOpt = None
            }
        let history : KitHistory = { KitHistory.empty with entries = [ opened ] }
        Assert.Equal<Result<unit, KitHistoryError>>(Ok (), context.kitHistory.writeHistory history)
        Assert.Equal<string list>(
            [ "kit-history.json" ],
            Directory.GetFileSystemEntries locations.preferencesFolder.value
            |> Array.map (fun (path : string) -> Path.GetFileName path)
            |> Array.toList)
        Assert.Equal<KitHistory>(history, (KitHistoryProxy.create locations.preferencesFolder).readHistory ())

    [<Fact>]
    let ``create imports the Built-in catalogue into empty stores`` () : unit =
        let context =
            AppContext.create (TestAppScope.testLocations owner) WorkbenchSettings.defaults
            |> Result.defaultWith (fun error -> failwith error.describe)
        assertShippedFirstStart context (BuiltinCatalogue.catalogueData ())
        Assert.Equal<Result<Sample list, SampleError>>(
            Ok (BuiltinCatalogue.samples () |> List.sortBy _.id),
            context.samples.listSamples IncludeInactive |> Result.map (List.sortBy _.id))
        Assert.Equal<Result<MaterialEntry list, MaterialError>>(
            Ok (BuiltinCatalogue.materials () |> List.sortBy _.id),
            context.materials.listMaterials IncludeInactive |> Result.map (List.sortBy _.id))
        Assert.Equal<Result<MaterialCategory list, CategoryError>>(
            Ok (BuiltinCatalogue.categories () |> List.sortBy _.id),
            context.categories.listCategories () |> Result.map (List.sortBy _.id))
        for preset in BuiltinCatalogue.presets () do
            Assert.Equal<Result<LibraryEntry option, LibraryError>>(
                Ok (Some preset), context.library.tryGetEntry preset.entryId)

    [<Fact>]
    let ``the app scope serves the Built-in item models from its library database`` () : unit =
        let context = TestAppScope.freshAppContext owner
        let builtIns = BuiltinCatalogue.itemModels () |> List.sortBy (fun (held : ItemModelVersion) -> held.entry.name)
        Assert.Contains(BuiltinCatalogue.itemModel ItemModelIds.emptySlotModelId, builtIns)
        Assert.Equal<Result<ItemModelVersion list, ItemModelError>>(Ok builtIns, context.itemModels.listItemModels ())
        for itemModel in builtIns do
            Assert.Equal<Result<ItemModelVersion option, ItemModelError>>(
                Ok (Some itemModel), context.itemModels.resolveItemModelVersion itemModel.versionId)

    [<Fact>]
    let ``create couples the materials store to the LIVE samples store: a referenced material is not removable`` () =
        let context = freshContext ()
        // BuiltinCatalogue.samples () reference glass152; removal must consult the SAME
        // samples store `create` built (the composition order matters).
        match context.materials.removeMaterial MaterialIds.glass152 with
        | Error (MaterialStillReferencedErr reason) -> Assert.Contains("is still referenced by", reason)
        | other -> Assert.Fail($"expected MaterialStillReferencedErr from the coupled store, got %A{other}")

    [<Fact>]
    let ``two workbench surfaces composed from ONE app scope observe the same store`` () =
        let context = freshContext ()
        let first = surfaceOf context
        let second = surfaceOf context
        // Mutate through the FIRST surface's injected seam…
        match first.samples.removeSample SampleIds.glassFilm600Id with
        | Ok () -> ()
        | Error e -> Assert.Fail($"removing the seeded sample must succeed, got %A{e}")
        // …and the SECOND surface no longer lists it — one store, not a copy per window.
        match second.samples.listSamples ActiveOnly with
        | Ok all -> Assert.DoesNotContain(SampleIds.glassFilm600Id, all |> List.map (fun s -> s.id))
        | Error e -> Assert.Fail($"listSamples failed: %A{e}")

    [<Fact>]
    let ``two separate app scopes do NOT share stores — each create imports its own`` () =
        let scopeA = freshContext ()
        let scopeB = freshContext ()
        match scopeA.samples.removeSample SampleIds.glassFilm600Id with
        | Ok () -> ()
        | Error e -> Assert.Fail($"removing the seeded sample must succeed, got %A{e}")
        match scopeB.samples.listSamples ActiveOnly with
        | Ok all -> Assert.Contains(SampleIds.glassFilm600Id, all |> List.map (fun s -> s.id))
        | Error e -> Assert.Fail($"listSamples failed: %A{e}")

    // ======================== headless acceptance (gate `ui-smoke`) ========================

    [<Fact>]
    [<Trait("Category", "ui-smoke")>]
    let ``acceptance: two Library windows over ONE app scope share the stores — a sample added through one is listed by the other`` () =
        HeadlessSession.run (fun () ->
            let context = freshContext ()
            // The Launcher's Library button's seam, pressed twice over the SAME injected scope (spec 0038 step 006:
            // launcher-opened windows share the stores; spec 0051 `.manual/007` 2.3: the Launcher alone opens it).
            let openLibrary () : unit =
                OpticalConstructor.Ui.TableAndElementRotationView.EditorLaunchers.defaults.openLibraryWindow
                    context.library context.samples context.sources context.materials context.categories context.libraryBackups context.catalogueImports
            // Observe the windows the REAL launcher seam opens (the WireUiCompositionTests seam).
            let opened = ResizeArray<Window>()
            use _sub =
                Window.WindowOpenedEvent.Raised
                |> Observable.subscribe (fun (struct (sender, _args)) ->
                    match sender with
                    | :? Window as w -> opened.Add w
                    | _ -> ())
            // Surface 1: the REAL Library window → Make-multilayer → the REAL Sample editor over the SHARED store
            // (the seeded-period creation path, so a plain name + Save persists).
            openLibrary ()
            Dispatcher.UIThread.RunJobs()
            Assert.Equal(1, opened.Count)
            let libraryOfFirst = opened.[0]
            Assert.True(UiDriver.hasId ConstructorUiId.libraryWindow.value libraryOfFirst, "the seam must open the Library window")
            clickOn libraryOfFirst ConstructorUiId.libraryMakeMultilayerButton.value
            Dispatcher.UIThread.RunJobs()
            Assert.Equal(2, opened.Count)
            let editor = opened.[1]
            Assert.True(UiDriver.hasId ConstructorUiId.sampleEditorWindow.value editor, "the opened window must be the Sample editor")
            setText editor ConstructorUiId.sampleNameBox.value "Shared-scope sample"
            clickOn editor ConstructorUiId.sampleEditorSaveButton.value
            Assert.False(editor.IsVisible, "Save must persist the entry and close the editor")
            // The id was minted at the verb dispatch — recover it through the SHARED app-scope store.
            let savedId =
                match context.samples.listSamples ActiveOnly with
                | Ok all ->
                    match all |> List.tryFind (fun s -> s.name.value = "Shared-scope sample") with
                    | Some sample -> sample.id
                    | None -> failwith "the saved sample must be in the app-scope store"
                | Error e -> failwith $"listSamples failed: %A{e}"
            // Close the first Library window — the registry is app-global, so the second open must CREATE afresh over
            // the same scope, not activate a stale window.
            libraryOfFirst.Close()
            Dispatcher.UIThread.RunJobs()
            // Surface 2: a fresh Library window re-queries the SAME store — the added sample is listed by it.
            openLibrary ()
            Dispatcher.UIThread.RunJobs()
            Assert.Equal(3, opened.Count)
            let libraryOfSecond = opened.[2]
            Assert.True(UiDriver.hasId ConstructorUiId.libraryWindow.value libraryOfSecond, "the seam must open the Library window")
            // The tree opens collapsed (spec 0040 step 002) — expand entries to reach the leaf.
            clickOn libraryOfSecond (ConstructorUiId.facetTreeChevron (ConstructorUiKey "entries")).value
            Assert.True(isPresent libraryOfSecond ((ConstructorUiId.libraryEntryNode savedId.toElementValueId).value),
                        "the second Library window must list the sample added through the first")
            libraryOfSecond.Close()
            Dispatcher.UIThread.RunJobs())
