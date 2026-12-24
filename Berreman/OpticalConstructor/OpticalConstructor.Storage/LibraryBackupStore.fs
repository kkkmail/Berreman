namespace OpticalConstructor.Storage

open System
open System.Globalization
open System.IO
open System.Text.RegularExpressions
open Microsoft.Data.Sqlite
open OpticalConstructor.Domain.LibraryBackup
open OpticalConstructor.Storage.Errors
open OpticalConstructor.Storage.LibraryDatabaseStore
open Softellect.Sys
open Softellect.Sys.Primitives

module LibraryBackupStore =

    type LibraryBackupTime =
        | LibraryBackupTime of DateTime

        member this.value : DateTime = let (LibraryBackupTime time) = this in time

        static member private stampFormat : string = "yyyyMMdd-HHmmss"

        member this.fileStamp : string = this.value.ToString(LibraryBackupTime.stampFormat, CultureInfo.InvariantCulture)

        static member tryCreate (stamp : string) : LibraryBackupTime option =
            match DateTime.TryParseExact(stamp, LibraryBackupTime.stampFormat, CultureInfo.InvariantCulture, DateTimeStyles.None) with
            | true, time -> Some (LibraryBackupTime time)
            | false, _ -> None

    type private LibraryBackupSequence =
        | LibraryBackupSequence of int

        member this.value : int = let (LibraryBackupSequence number) = this in number
        static member first : LibraryBackupSequence = LibraryBackupSequence 1
        member this.next : LibraryBackupSequence = LibraryBackupSequence (this.value + 1)

        member this.fileSuffix : string =
            if this = LibraryBackupSequence.first then String.Empty
            else "-" + this.value.ToString(CultureInfo.InvariantCulture)

        static member tryCreate (suffix : string) : LibraryBackupSequence option =
            if String.IsNullOrEmpty suffix then Some LibraryBackupSequence.first
            else
                match Int32.TryParse(suffix, NumberStyles.None, CultureInfo.InvariantCulture) with
                | true, number when number >= 2 -> Some (LibraryBackupSequence number)
                | _ -> None

    type LibraryBackupName with

        /// The backup's file in the backups folder.
        member private this.fileIn (backups : FolderName) : FileName = (FileName this.value).combine backups

    type FileName with

        /// Copies this closed library's file to the backup, then deletes it and its SQLite sidecars (spec 0050 S2.4).
        member private this.moveLibraryTo (backup : FileName) : unit =
            File.Copy(this.value, backup.value)
            File.Delete(this.value)
            for suffix in [ "-wal"; "-shm"; "-journal" ] do
                File.Delete($"{this.value}{suffix}")

    type private LibraryBackupFileInfo =
        {
            time : LibraryBackupTime
            sequence : LibraryBackupSequence
        }

        member this.name : LibraryBackupName = LibraryBackupName $"library-{this.time.fileStamp}{this.sequence.fileSuffix}.db"

        static member nextName (backups : FolderName) (time : LibraryBackupTime) : LibraryBackupName =
            let rec firstAvailable (sequence : LibraryBackupSequence) : LibraryBackupName =
                let info : LibraryBackupFileInfo =
                    {
                        time = time
                        sequence = sequence
                    }
                let name = info.name
                let file = name.fileIn backups
                if File.Exists(file.value) || Directory.Exists(file.value) then firstAvailable sequence.next
                else name
            firstAvailable LibraryBackupSequence.first

        static member tryOfFile (file : FileName) : LibraryBackupFileInfo option =
            let matched = Regex.Match(Path.GetFileName(file.value), @"\Alibrary-([0-9]{8}-[0-9]{6})(?:-([2-9]|[1-9][0-9]+))?\.db\z")
            if matched.Success then
                match LibraryBackupTime.tryCreate matched.Groups[1].Value, LibraryBackupSequence.tryCreate matched.Groups[2].Value with
                | Some time, Some sequence ->
                    Some
                        {
                            time = time
                            sequence = sequence
                        }
                | _ -> None
            else None

    type LibraryBackupProxy with

        static member createInDatabase (database : LibraryDatabase) (backups : FolderName) (now : unit -> LibraryBackupTime) : LibraryBackupProxy =
            let nextBackupName () : LibraryBackupName =
                LibraryBackupFileInfo.nextName backups (now ())

            let listBackups () : Result<LibraryBackupName list, LibraryBackupError> =
                try
                    Directory.GetFiles(backups.value)
                    |> Array.choose (fun path ->
                        let file = FileName path
                        LibraryBackupFileInfo.tryOfFile file)
                    |> Array.sortByDescending (fun info -> info.time, info.sequence)
                    |> Array.map (fun info -> info.name)
                    |> Array.toList
                    |> Ok
                with
                | :? DirectoryNotFoundException -> Ok []
                | error -> Error (LibraryBackupFailedErr $"'{backups.value}': {error.Message}")

            {
                backUpLibrary =
                    fun () ->
                        try
                            Directory.CreateDirectory(backups.value) |> ignore
                            let name = nextBackupName ()
                            database.vacuumInto (name.fileIn backups)
                            |> Result.mapError (fun error -> LibraryBackupFailedErr error.describe)
                            |> Result.map (fun () -> name)
                        with error -> Error (LibraryBackupFailedErr $"'{backups.value}': {error.Message}")
                listBackups = listBackups
                restoreLibrary =
                    fun name ->
                        listBackups ()
                        |> Result.bind (fun listed ->
                            if not (List.contains name listed) then Error (UnknownLibraryBackupErr $"'{name.value}'")
                            else
                                try
                                    let before = nextBackupName ()
                                    database.restoreFrom (name.fileIn backups) (before.fileIn backups)
                                    |> Result.mapError (fun error -> LibraryRestoreFailedErr error.describe)
                                    |> Result.map (fun () -> before)
                                with error -> Error (LibraryRestoreFailedErr $"'{backups.value}': {error.Message}"))
            }

    type LibraryDatabase with

        /// The full path of the library's file, read from the connection string alone; touches no file (spec 0050 S5.3).
        /// None for an in-memory library (`:memory:` or `Mode=Memory`) or a connection string that names no file.
        /// The driver and `Path.GetFullPath` throw on malformed text.
        static member tryFileOf (connectionString : ConnectionString) : FileName option =
            try
                let builder = connectionString.newSqliteBuilder ()
                if builder.DataSource = ":memory:" || builder.Mode = SqliteOpenMode.Memory || String.IsNullOrEmpty builder.DataSource then None
                else
                    let file = FileName (Path.GetFullPath(builder.DataSource))
                    Some file
            with _ -> None

        /// Copies a closed library into Backups before replacing it with an empty stamped library (spec 0050 S2.4).
        /// In-memory and missing libraries are created without a backup; a failed copy leaves the old files intact.
        static member recreate (connectionString : ConnectionString) (backups : FolderName) (now : unit -> LibraryBackupTime) : Result<LibraryDatabase, StorageError> =
            try
                match LibraryDatabase.tryFileOf connectionString with
                | Some file when File.Exists(file.value) ->
                    Directory.CreateDirectory(backups.value) |> ignore
                    let name = LibraryBackupFileInfo.nextName backups (now ())
                    file.moveLibraryTo (name.fileIn backups)
                | Some _
                | None -> ()
                LibraryDatabase.openOrCreate connectionString
                |> Result.mapError (function
                    | LibraryDatabaseExn error when (error :? IOException) || (error :? UnauthorizedAccessException) -> FileIoExn error
                    | error -> error)
            with error -> Error (FileIoExn error)
