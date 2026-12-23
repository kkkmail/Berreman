namespace OpticalConstructor.Tests

open Berreman.Dispersion
open OpticalConstructor.Domain
open OpticalConstructor.Domain.Experiments
open OpticalConstructor.Domain.Kit
open OpticalConstructor.Domain.KitHistory
open OpticalConstructor.Domain.LibraryEntryFiles
open OpticalConstructor.Domain.Studies

/// Every case of each closed set with an int disk tag, in tag order (STL spec 0256 `.manual/002` A.2).
module ClosedSetCases =

    /// `first`, then the case `next` names after each one. Every `next` below is a match with no wildcard and FS0025 is
    /// an error in this project, so a case added later fails the build until it has its place in the walk.
    let private walkedFrom<'Tag> (first : 'Tag) (next : 'Tag -> 'Tag option) : 'Tag list =
        Some first |> List.unfold (Option.map (fun case -> case, next case))

    let everyLibraryEntryKind : LibraryEntryKind list =
        walkedFrom MaterialEntryKind (fun kind ->
            match kind with
            | MaterialEntryKind -> Some SampleEntryKind
            | SampleEntryKind -> Some SourceEntryKind
            | SourceEntryKind -> Some PolarizerEntryKind
            | PolarizerEntryKind -> Some DetectorEntryKind
            | DetectorEntryKind -> Some CategoryEntryKind
            | CategoryEntryKind -> Some ItemModelEntryKind
            | ItemModelEntryKind -> None)

    let everyTabulatedInterpolation : TabulatedInterpolation list =
        walkedFrom LinearInWaveLengthClamped (fun interpolation ->
            match interpolation with
            | LinearInWaveLengthClamped -> None)

    let everyPublishedIndexLaw : PublishedIndexLaw list =
        walkedFrom SiliconIndexLaw (fun law ->
            match law with
            | SiliconIndexLaw -> Some LangasiteOrdinaryIndexLaw
            | LangasiteOrdinaryIndexLaw -> Some LangasiteExtraordinaryIndexLaw
            | LangasiteExtraordinaryIndexLaw -> None)

    let everyPublishedGyrationLaw : PublishedGyrationLaw list =
        walkedFrom LangasiteGyrationLaw (fun law ->
            match law with
            | LangasiteGyrationLaw -> None)

    let everyKitStar : KitStar list =
        walkedFrom StarredKit (fun star ->
            match star with
            | StarredKit -> Some UnstarredKit
            | UnstarredKit -> None)

    let everyExperimentRole : ExperimentRole list =
        walkedFrom ScienceRun (fun role ->
            match role with
            | ScienceRun -> Some CalibrationRun
            | CalibrationRun -> Some DarkRun
            | DarkRun -> Some DriftCheckRun
            | DriftCheckRun -> Some DiagnosticRun
            | DiagnosticRun -> Some IgnoredRun
            | IgnoredRun -> Some PlannedRun
            | PlannedRun -> None)

    let everyDataDelimiter : DataDelimiter list =
        walkedFrom CommaDelimiter (fun delimiter ->
            match delimiter with
            | CommaDelimiter -> Some SemicolonDelimiter
            | SemicolonDelimiter -> Some TabDelimiter
            | TabDelimiter -> None)

    let everyHeaderRowChoice : HeaderRowChoice list =
        walkedFrom HeaderOnFirstRow (fun header ->
            match header with
            | HeaderOnFirstRow -> Some NoHeaderRow
            | NoHeaderRow -> None)

    let everyByteOrderMark : ByteOrderMark list =
        walkedFrom ByteOrderMarkPresent (fun mark ->
            match mark with
            | ByteOrderMarkPresent -> Some ByteOrderMarkAbsent
            | ByteOrderMarkAbsent -> None)

    let everyScanColumnUnit : ScanColumnUnit list =
        walkedFrom DegreeColumnUnit (fun columnUnit ->
            match columnUnit with
            | DegreeColumnUnit -> Some RadianColumnUnit
            | RadianColumnUnit -> Some NanometerColumnUnit
            | NanometerColumnUnit -> Some MicrometerColumnUnit
            | MicrometerColumnUnit -> Some ElectronVoltColumnUnit
            | ElectronVoltColumnUnit -> Some WavenumberColumnUnit
            | WavenumberColumnUnit -> None)

    let everyScanReading : ScanReading list =
        walkedFrom RawDialReading (fun reading ->
            match reading with
            | RawDialReading -> Some PhysicalScanValue
            | PhysicalScanValue -> None)

    let everyParameterScope : ParameterScope list =
        walkedFrom ItemScope (fun scope ->
            match scope with
            | ItemScope -> Some MaterialScope
            | MaterialScope -> Some SessionBlockScope
            | SessionBlockScope -> Some ExperimentScope
            | ExperimentScope -> None)

    let everyFitMode : FitMode list =
        walkedFrom JointFit (fun mode ->
            match mode with
            | JointFit -> Some StagedFit
            | StagedFit -> None)

    let everyFitStage : FitRuns.FitStage list =
        walkedFrom FitRuns.JointStage (fun stage ->
            match stage with
            | FitRuns.JointStage -> Some FitRuns.CalibrationStage
            | FitRuns.CalibrationStage -> Some FitRuns.ObjectStage
            | FitRuns.ObjectStage -> None)

    let everyCalibrationUse : CalibrationUse list =
        walkedFrom CalibrationHeldFixed (fun calibrationUse ->
            match calibrationUse with
            | CalibrationHeldFixed -> Some CalibrationAsPrior
            | CalibrationAsPrior -> None)

    let everyStudyEngineKind : FitRuns.StudyEngineKind list =
        walkedFrom FitRuns.LinearStudyEngine (fun engine ->
            match engine with
            | FitRuns.LinearStudyEngine -> Some FitRuns.NonlinearStudyEngine
            | FitRuns.NonlinearStudyEngine -> None)
