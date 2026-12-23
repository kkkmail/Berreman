namespace OpticalConstructor.Tests

open Xunit
open Softellect.Sys.Primitives
open OpticalConstructor.Domain.WorkbenchSettings

/// Spec 0038 Part C (step 005) — the pure `WorkbenchSettings` Domain record. The
/// tests construct the settings record and its elevated field types DIRECTLY —
/// defaults and `tryCreate` rejection — with no file IO anywhere: the
/// `AppSettingsProvider` read seam lives only in the App composition root, and the
/// defaults path is proven here purely by construction.
module WorkbenchSettingsTests =

    [<Fact>]
    let ``DataLocations.defaultsUnder holds the 001 §G locations as configured text`` () : unit =
        let documents = FolderName "D:/Docs"
        let libraryConnection = ConnectionString "Data Source=%LOCALAPPDATA%/Softellect/Berreman/OpticalConstructor/library.db"
        let backupsFolder = FolderName "%LOCALAPPDATA%/Softellect/Berreman/OpticalConstructor/Backups"
        let preferencesFolder = FolderName "%APPDATA%/Softellect/Berreman/OpticalConstructor"
        let kitsFolder = FolderName "Optical Constructor/Kits"
        let exportsFolder = FolderName "Optical Constructor/Exports"
        let cataloguesFolder = FolderName "Optical Constructor/Catalogues"
        let shippedCatalogueFolder = FolderName "Catalogue"
        let materialSourcesFolder = FolderName "%LOCALAPPDATA%/Softellect/Berreman/OpticalConstructor/Sources"
        let locations = DataLocations.defaultsUnder documents

        Assert.Equal<ConnectionString>(libraryConnection, locations.libraryConnection)
        Assert.Equal<FolderName>(backupsFolder, locations.backupsFolder)
        Assert.Equal<FolderName>(preferencesFolder, locations.preferencesFolder)
        Assert.Equal<FolderName>(documents.combine kitsFolder, locations.kitsFolder)
        Assert.Equal<FolderName>(documents.combine exportsFolder, locations.exportsFolder)
        Assert.Equal<FolderName>(documents.combine cataloguesFolder, locations.cataloguesFolder)
        Assert.Equal<FolderName>(shippedCatalogueFolder, DataLocations.shippedCatalogueDefault)
        Assert.Equal<FolderName>(DataLocations.shippedCatalogueDefault, locations.shippedCatalogueFolder)
        Assert.Equal<FolderName>(materialSourcesFolder, locations.materialSourcesFolder)

    /// Every location at `text`. The expression names every field, so a field added later fails the build here.
    let private everyLocationAt (text : string) : DataLocations =
        {
            libraryConnection = ConnectionString text
            backupsFolder = FolderName text
            preferencesFolder = FolderName text
            kitsFolder = FolderName text
            exportsFolder = FolderName text
            cataloguesFolder = FolderName text
            shippedCatalogueFolder = FolderName text
            materialSourcesFolder = FolderName text
        }

    /// `locations` with the one location of `kind` at `text`. No wildcard: FS0025 is an error here, so a kind added later
    /// fails the build until it names its field.
    let private withLocationAt (text : string) (kind : DataLocationKind) (locations : DataLocations) : DataLocations =
        match kind with
        | LibraryDatabaseLocation -> { locations with libraryConnection = ConnectionString text }
        | LibraryBackupsLocation -> { locations with backupsFolder = FolderName text }
        | PreferencesLocation -> { locations with preferencesFolder = FolderName text }
        | KitsLocation -> { locations with kitsFolder = FolderName text }
        | ExportsLocation -> { locations with exportsFolder = FolderName text }
        | CataloguesLocation -> { locations with cataloguesFolder = FolderName text }
        | ShippedCatalogueLocation -> { locations with shippedCatalogueFolder = FolderName text }
        | MaterialSourcesLocation -> { locations with materialSourcesFolder = FolderName text }

    [<Fact>]
    let ``every location is a data location kind, in the order of its field`` () : unit =
        let kinds =
            [
                LibraryDatabaseLocation
                LibraryBackupsLocation
                PreferencesLocation
                KitsLocation
                ExportsLocation
                CataloguesLocation
                ShippedCatalogueLocation
                MaterialSourcesLocation
            ]
        let before = everyLocationAt "a"

        Assert.Equal<DataLocationKind list>(kinds, DataLocationKind.all)
        Assert.Equal<DataLocations>(everyLocationAt "b", (before, kinds) ||> List.fold (fun locations kind -> withLocationAt "b" kind locations))

        // F# compares records field by field in declaration order, so raising an earlier field gives the greater record.
        let raised = kinds |> List.map (fun kind -> withLocationAt "b" kind before)
        Assert.Equal<DataLocations list>(List.sortDescending raised, raised)
        Assert.Equal(8, DataLocationKind.all |> List.distinct |> List.length)
        Assert.Equal(MaterialSourcesLocation, List.last DataLocationKind.all)

    [<Fact>]
    let ``defaults carry modeless select windows and the 100 / 8 thresholds`` () =
        let s = WorkbenchSettings.defaults
        Assert.Equal(ModelessSelectWindows, s.selectWindowModality)
        Assert.Equal(100, s.treeAutoBuildThreshold.value)
        Assert.Equal(8, s.thicknessBucketCap.value)

    [<Fact>]
    let ``defaults equals the record constructed directly from the per-type defaults`` () =
        let constructed =
            {
                selectWindowModality = SelectWindowModality.defaultValue
                treeAutoBuildThreshold = TreeAutoBuildThreshold.defaultValue
                thicknessBucketCap = ThicknessBucketCap.defaultValue
                kitHistoryLimit = KitHistoryLimit.defaultValue
            }
        Assert.Equal(constructed, WorkbenchSettings.defaults)

    [<Fact>]
    let ``the default settings carry a kit history limit of 100`` () : unit =
        Assert.Equal(KitHistoryLimit.defaultValue, WorkbenchSettings.defaults.kitHistoryLimit)
        Assert.Equal(100, WorkbenchSettings.defaults.kitHistoryLimit.value)

    [<Fact>]
    let ``select-window modality round-trips its wire form: false is modeless, true is modal`` () =
        Assert.Equal(ModelessSelectWindows, SelectWindowModality.create false)
        Assert.Equal(ModalSelectWindows, SelectWindowModality.create true)
        Assert.False(ModelessSelectWindows.value)
        Assert.True(ModalSelectWindows.value)

    [<Theory>]
    [<InlineData(1)>]
    [<InlineData(100)>]
    [<InlineData(5000)>]
    let ``TreeAutoBuildThreshold accepts a positive count and round-trips its value`` (raw : int) =
        match TreeAutoBuildThreshold.tryCreate raw with
        | Ok v -> Assert.Equal(raw, v.value)
        | Error e -> Assert.Fail($"expected Ok, got %A{e}")

    [<Theory>]
    [<InlineData(0)>]
    [<InlineData(-1)>]
    [<InlineData(-100)>]
    let ``TreeAutoBuildThreshold rejects a non-positive count with the typed error carrying the value`` (raw : int) =
        match TreeAutoBuildThreshold.tryCreate raw with
        | Error (NonPositiveTreeAutoBuildThresholdErr v) -> Assert.Equal(raw, v)
        | Error e -> Assert.Fail($"expected NonPositiveTreeAutoBuildThresholdErr, got %A{e}")
        | Ok v -> Assert.Fail($"expected rejection, got Ok %A{v}")

    [<Theory>]
    [<InlineData(1)>]
    [<InlineData(8)>]
    [<InlineData(64)>]
    let ``ThicknessBucketCap accepts a positive cap and round-trips its value`` (raw : int) =
        match ThicknessBucketCap.tryCreate raw with
        | Ok v -> Assert.Equal(raw, v.value)
        | Error e -> Assert.Fail($"expected Ok, got %A{e}")

    [<Theory>]
    [<InlineData(0)>]
    [<InlineData(-1)>]
    [<InlineData(-100)>]
    let ``ThicknessBucketCap rejects a non-positive cap with the typed error carrying the value`` (raw : int) =
        match ThicknessBucketCap.tryCreate raw with
        | Error (NonPositiveThicknessBucketCapErr v) -> Assert.Equal(raw, v)
        | Error e -> Assert.Fail($"expected NonPositiveThicknessBucketCapErr, got %A{e}")
        | Ok v -> Assert.Fail($"expected rejection, got Ok %A{v}")

    [<Fact>]
    let ``KitHistoryLimit accepts a positive count, defaults to 100 and refuses a non-positive count with the typed error carrying the value`` () : unit =
        for raw in [ 1; 100; 5000 ] do
            match KitHistoryLimit.tryCreate raw with
            | Ok v -> Assert.Equal(raw, v.value)
            | Error e -> Assert.Fail($"expected Ok for {raw}, got %A{e}")

        Assert.Equal(100, KitHistoryLimit.defaultValue.value)

        for raw in [ 0; -1 ] do
            match KitHistoryLimit.tryCreate raw with
            | Error (NonPositiveKitHistoryLimitErr v) -> Assert.Equal(raw, v)
            | Error e -> Assert.Fail($"expected NonPositiveKitHistoryLimitErr for {raw}, got %A{e}")
            | Ok v -> Assert.Fail($"expected rejection of {raw}, got Ok %A{v}")

    [<Fact>]
    let ``a settings record assembled from validated values carries the validated thresholds`` () =
        // The inward-flow shape the composition root produces: every field elevated,
        // thresholds passing through tryCreate — constructed here with no provider
        // and no disk.
        let okOr (fallback : 'Setting) (result : Result<'Setting, WorkbenchSettingsError>) : 'Setting =
            match result with
            | Ok v -> v
            | Error _ -> fallback

        let assembled =
            {
                selectWindowModality = SelectWindowModality.create true
                treeAutoBuildThreshold = TreeAutoBuildThreshold.tryCreate 250 |> okOr TreeAutoBuildThreshold.defaultValue
                thicknessBucketCap = ThicknessBucketCap.tryCreate 12 |> okOr ThicknessBucketCap.defaultValue
                kitHistoryLimit = KitHistoryLimit.tryCreate 250 |> okOr KitHistoryLimit.defaultValue
            }
        Assert.Equal(ModalSelectWindows, assembled.selectWindowModality)
        Assert.Equal(250, assembled.treeAutoBuildThreshold.value)
        Assert.Equal(12, assembled.thicknessBucketCap.value)
        Assert.Equal(250, assembled.kitHistoryLimit.value)
