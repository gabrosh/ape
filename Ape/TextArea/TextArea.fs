module TextArea

open System

open BuffersRegistry
open Commands.InCommands
open CompletionItems
open CompletionUtils
open ConsoleKeys
open Context
open DataTypes
open ITextAreaBuffer
open Settings
open TextAreaBuffer
open TextAreaBufferExtract
open TextAreaExtract
open UserMessages
open WrappedRef

let (|CanBeInserted|_|) key =
    match keyToChar key with
    | Some c when Utils.canBeDisplayed c || c = Utils.charTab ->
        Some c
    | _ ->
        None

/// Represents a single text area, which holds the text area buffers corresponding
/// to all opened files. One of the buffers is the current buffer. This class
/// transforms input keys to the corresponding commands and delegates the commands
/// to the current buffer. It also provides several methods related to rendering,
/// Undo/Redo, regular expression matching and buffer operations.

[<Sealed>]
type TextArea (
    myContextRef:        IWrappedRef<ConsoleContext>,
    myUserMessages:      UserMessages,
    inGlobalSettings:    Settings.Settings,
    inGlobalKeyMappings: KeyMappings.KeyMappings,
    inRegisters:         Registers.Registers,
    inGetIdentCompletionsFun: (unit -> Lines) -> GetCompletionsFun
) as this_ =
    let myBuffers = new BuffersRegistry (
        myContextRef, myUserMessages, inGlobalSettings, inGlobalKeyMappings, inRegisters
    )

    let mutable myBuffer = myBuffers.CurrentBuffer

    let myMainContextRef2 = new WrappedRef2<MainContext> (
        myBuffers.CurrentMainContextRef
    )

    let publishMainContext () =
        myMainContextRef2.WrappedRef <- myBuffers.CurrentMainContextRef

    let applyBufferSwitch () =
        myBuffer <- myBuffers.CurrentBuffer
        myBuffers.UpdateCurrentMainContext ()
        publishMainContext ()

    let handleContextChanged () = myBuffers.UpdateCurrentMainContext ()
    let myContextChangedDisposable =
        myContextRef.Subscribe handleContextChanged

    let myIdentCompletions = new CompletionItems (
        myContextRef, myUserMessages,
        inGetIdentCompletionsFun (fun () -> this_.Lines)
    )

    let myCompletions: CompletionItems = myIdentCompletions

    member _.CurrentSettings        = myBuffers.CurrentSettings
    member _.CurrentKeyMappings     = myBuffers.CurrentKeyMappings
    member _.CurrentMainContextRef  = myMainContextRef2 :> IWrappedRef<MainContext>

    member _.FilePath
        with get ()    = myBuffer.FilePath
        and  set value = myBuffer.FilePath <- value

    member _.BufferName
        with get ()    = myBuffer.BufferName
        and  set value = myBuffer.BufferName <- value

    member _.Lines                  = myBuffer.Lines
    member _.LinesForCompletion     = myBuffer.LinesForCompletion
    member _.IsReadOnly             = myBuffer.IsReadOnly
    member _.IsBufferChanged        = myBuffer.IsBufferChanged
    member _.IsDiskFileChanged      = myBuffer.IsDiskFileChanged     
    member _.HasUndoToRegister      = myBuffer.HasUndoToRegister
    member _.HasUndoLinesToRegister = myBuffer.HasUndoLinesToRegister
    member _.StatusChar             = myBuffer.StatusChar
    member _.IsSndSearch            = myBuffer.IsSndSearch

    member _.GetFirstChildBuffer () = myBuffer.GetFirstChild ()

    member _.ApplySettings () =
        myBuffers.UpdateCurrentMainContext ()

    member _.SwitchToPriSearch () =
        myBuffer.SwitchToPriSearch ()
    
    member _.ToggleSndSearch () =
        myBuffer.ToggleSndSearch ()
    
    // commands

    member _.PerformCommand
        (isNormalMode: bool) (isExtending: bool) (command: InCommand) (count: int) =

        myBuffer.PerformCommand isNormalMode isExtending command count

    // Completion

    member this.TAKD_Completion key =
        match key with
        | NoModif InputKey.Escape ->
            if this.IsInCompletion () then
                this.GoToFirstInCompletion ()
                this.ClearCompletions ()
                true
            else
                false
        | Ctrl InputKey.N         ->
            if not (this.IsInCompletion ()) then
                this.TrySetCompletion true
            this.GoToNextInCompletion ()
            true
        | Ctrl InputKey.P         ->
            this.GoToPreviousInCompletion ()
            true
        | Ctrl InputKey.Spacebar  ->
            if not (this.IsInCompletion ()) then
                this.TrySetCompletion false
                this.GoToNextInCompletion ()
            true

        | _ -> false

    // rendering

    member _.AdaptDisplayPosition () =
        let command = WrapLinesDepCommand AdaptDisplayPos
        myBuffer.PerformCommand true false command 1

    member _.GetDisplayRows () =
        myBuffer.GetDisplayRows ()

    member _.GetCursorPosForStatusArea () =
        myBuffer.GetCursorPosForStatusArea ()

    // Undo/Redo

    member _.RegisterUndo isStateVolatile =
        myBuffer.RegisterUndo isStateVolatile

    member _.ClearIsLastUndoVolatile () =
        myBuffer.ClearIsLastUndoVolatile ()

    member this.UndoCorruptedState () =
        myBuffer.UndoCorruptedState ()
        this.ClearCompletions ()

    // regular expression matching

    member _.SearchMatching regex isForward isExtending =
        myBuffer.SearchMatching regex isForward isExtending

    member _.ReSearchMatching () =
        myBuffer.ReSearchMatching ()

    member _.ClearSearchMatching () =
        myBuffer.ClearSearchMatching ()

    member this.ExtractMatching regex =
        this.WrapExtractAction (
            fun () -> myBuffer.ExtractMatching regex
        )

    member this.ReExtractMatching () =
        this.WrapExtractAction (
            fun () -> myBuffer.ReExtractMatching ()
        )

    member this.ClearExtractMatching () =
        this.WrapExtractAction (
            fun () -> myBuffer.ClearExtractMatching ()
        )

    member private this.WrapExtractAction action =
        match myBuffer with
        | :? TextAreaBuffer as parentBuffer ->
             if this.TryAddTextAreaBufferExtract parentBuffer then
                action ()
         | :? TextAreaExtract
         | :? TextAreaBufferExtract ->
             action ()
         | _ ->
             invalidOp ""

    member private this.TryAddTextAreaBufferExtract parentBuffer =
        let filePath = this.FilePath + FileUtils.extractFileExt

        if this.HasBufferWithBufferName filePath then
            this.ToBufferWithBufferName filePath
            myUserMessages.RegisterMessage (
                formatMessage WARNING_BUFFER_ALREADY_OPENED filePath
            )

            false
        else
            myBuffers.AddTextAreaBufferExtract
                filePath parentBuffer this.CurrentSettings
            applyBufferSwitch ()
            this.SetBufferExtractSettings () |> ignore

            true

    member _.SelectMatching regex =
        let command = SelectionsCommand (SelectMatching regex)
        myBuffer.PerformCommand true false command 1

    member _.KeepMatching regex =
        let command = SelectionsCommand (KeepMatching regex)
        myBuffer.PerformCommand true false command 1

    member _.DiscardMatching regex =
        let command = SelectionsCommand (DiscardMatching regex)
        myBuffer.PerformCommand true false command 1

    // buffer operations

    member this.EditFile filePath encoding strictEncoding quiet =
        myBuffers.AddTextAreaBuffer filePath
        applyBufferSwitch ()
        let result = this.SetBufferSettings encoding strictEncoding (Some "false")

        match result with
        | Ok ()   ->
            this.LoadTextAreaBuffer (myBuffer :?> TextAreaBuffer) quiet
        | Error e ->
            myUserMessages.RegisterMessage (makeErrorMessage e)

    member this.ViewFile filePath encoding strictEncoding quiet =
        myBuffers.AddTextAreaBuffer filePath
        applyBufferSwitch ()
        let result = this.SetBufferSettings encoding strictEncoding (Some "true")

        match result with
        | Ok ()   ->
            this.LoadTextAreaBuffer (myBuffer :?> TextAreaBuffer) quiet
        | Error e ->
            myUserMessages.RegisterMessage (makeErrorMessage e)

    member this.ExtractFile filePath encoding strictEncoding quiet =
        myBuffers.AddTextAreaExtract filePath
        applyBufferSwitch ()
        let result = this.SetExtractSettings encoding strictEncoding

        match result with
        | Ok ()   ->
            this.LoadTextAreaExtract (myBuffer :?> TextAreaExtract) quiet
        | Error e ->
            myUserMessages.RegisterMessage (makeErrorMessage e)

    member private this.LoadTextAreaBuffer buffer quiet =
        match this.LoadFileAux buffer with
        | Ok () ->
            ()
        | Error e ->
            if not quiet then
                myUserMessages.RegisterMessage (
                    UserMessages.makeWarningMessage e
                )

    member private this.LoadTextAreaExtract buffer quiet =
        match this.LoadFileAux buffer with
        | Ok () ->
            ()
        | Error e ->
            if not quiet then
                myUserMessages.RegisterMessage (
                    UserMessages.makeWarningMessage e
                )

    /// Loads file to given TextAreaBuffer.
    member private this.LoadFileAux (buffer: TextAreaBuffer)  =
        let settings = myBuffers.GetBufferSettings buffer

        let encoding       = getValueString settings Name.encoding
        let strictEncoding = getValueBool   settings Name.strictEncoding

        match buffer.LoadFile encoding strictEncoding with
        | Ok (fileFormat, endsWithNewLine) ->
            let newLineAtEof = if isSingleEmptyLine this.Lines then true else endsWithNewLine

            let fileFormat   = valueToString (FileFormat fileFormat)
            let newLineAtEof = valueToString (Bool newLineAtEof)

            setValue settings (Some Scope.buffer) Name.fileFormat fileFormat
                |> ignore
            setValue settings (Some Scope.buffer) Name.newLineAtEof newLineAtEof
                |> ignore

            Ok ()

        | Error e ->
            Error e

    /// Loads file to given TextAreaExtract.
    member private this.LoadFileAux (buffer: TextAreaExtract)  =
        let settings = myBuffers.GetBufferSettings buffer

        let encoding       = getValueString settings Name.encoding
        let strictEncoding = getValueBool   settings Name.strictEncoding

        match buffer.LoadFile encoding strictEncoding with
        | Ok (fileFormat, endsWithNewLine) ->
            let newLineAtEof = if isSingleEmptyLine this.Lines then true else endsWithNewLine

            let fileFormat   = valueToString (FileFormat fileFormat)
            let newLineAtEof = valueToString (Bool newLineAtEof)

            setValue settings (Some Scope.buffer) Name.fileFormat fileFormat
                |> ignore
            setValue settings (Some Scope.buffer) Name.newLineAtEof newLineAtEof
                |> ignore

            Ok ()

        | Error e ->
            Error e

    member this.Reload () =
        match myBuffer with
        | :? TextAreaBuffer
        | :? TextAreaExtract ->
            this.ReloadBufferOrExtract myBuffer
        | :? TextAreaBufferExtract as buffer ->
            this.ReloadBufferExtract buffer
        | _ ->
            invalidOp ""

    member private this.ReloadBufferOrExtract (buffer: ITextAreaBuffer) =
        match this.ReloadBufferOrExtractAux buffer with
        | Ok ()   ->
            ()
        | Error e ->
            myUserMessages.RegisterMessage (
                UserMessages.makeWarningMessage e
            )

    member private _.ReloadBufferOrExtractAux (buffer: ITextAreaBuffer) =
        let settings = myBuffers.GetBufferSettings buffer

        let encoding       = getValueString settings Name.encoding
        let strictEncoding = getValueBool   settings Name.strictEncoding

        match buffer.Reload encoding strictEncoding with
        | Ok (fileFormat, endsWithNewLine) ->
            let newLineAtEof = if isSingleEmptyLine buffer.Lines then true else endsWithNewLine

            let fileFormat   = valueToString (FileFormat fileFormat)
            let newLineAtEof = valueToString (Bool newLineAtEof)

            setValue settings (Some Scope.buffer) Name.fileFormat fileFormat
                |> ignore
            setValue settings (Some Scope.buffer) Name.newLineAtEof newLineAtEof
                |> ignore

            Ok ()

        | Error e ->
            Error e

    member private _.ReloadBufferExtract (buffer: TextAreaBufferExtract) =
        buffer.Reload ()

    member this.WriteFile () =
        let readOnly     = getValueBool       this.CurrentSettings Name.readOnly
        let encoding     = getValueString     this.CurrentSettings Name.encoding
        let fileFormat   = getValueFileFormat this.CurrentSettings Name.fileFormat
        let newLineAtEof = getValueBool       this.CurrentSettings Name.newLineAtEof

        let endWithNewLine =
            if isSingleEmptyLine this.Lines then
                false
            else
                newLineAtEof

        if readOnly then
            myUserMessages.RegisterMessage ERROR_BUFFER_OPENED_AS_READ_ONLY
        else
            let result = myBuffer.WriteFile myBuffer.FilePath encoding fileFormat endWithNewLine

            match result with
            | Ok ()   ->
                ()
            | Error e ->
                myUserMessages.RegisterMessage (
                    UserMessages.makeErrorMessage e
                )

    member this.WriteFileAs filePath =
        let encoding     = getValueString     this.CurrentSettings Name.encoding
        let fileFormat   = getValueFileFormat this.CurrentSettings Name.fileFormat
        let newLineAtEof = getValueBool       this.CurrentSettings Name.newLineAtEof

        let endWithNewLine =
            if isSingleEmptyLine this.Lines then
                false
            else
                newLineAtEof

        let result = myBuffer.WriteFile filePath encoding fileFormat endWithNewLine

        match result with
        | Ok ()   ->
            myBuffer.FilePath <- filePath
        | Error e ->
            myUserMessages.RegisterMessage (
                UserMessages.makeErrorMessage e
            )

    member this.SetBufferSettings encoding strictEncoding isReadOnly =
        let results = seq {
            strictEncoding |> Option.map (
                setValue this.CurrentSettings (Some Scope.buffer) Name.strictEncoding
            )
        ;
            encoding       |> Option.map (
                setValue this.CurrentSettings (Some Scope.buffer) Name.encoding
            )
        ;
            isReadOnly     |> Option.map (
                setValue this.CurrentSettings (Some Scope.buffer) Name.readOnly
            )
        }

        let firstError = results |> Seq.tryPick (
            function
                | Some (Error e) -> Some e
                | _              -> None
        )

        match firstError with
        | Some e -> Error e
        | None   -> this.ApplySettings ()
                    Ok ()

    member private this.SetExtractSettings encoding strictEncoding =
        let results = seq {
            strictEncoding |> Option.map (
                setValue this.CurrentSettings (Some Scope.buffer) Name.strictEncoding
            )
        ;
            encoding       |> Option.map (
                setValue this.CurrentSettings (Some Scope.buffer) Name.encoding
            )
        ;
            Some "true"    |> Option.map (
                setValueAsFixed this.CurrentSettings (Some Scope.buffer) Name.readOnly
            )
        }

        let firstError = results |> Seq.tryPick (
            function
                | Some (Error e) -> Some e
                | _              -> None
        )

        match firstError with
        | Some e -> Error e
        | None   -> this.ApplySettings ()
                    Ok ()

    member private this.SetBufferExtractSettings () =
        let results = seq {
            Some "true" |> Option.map (
                setValueAsFixed this.CurrentSettings (Some Scope.extract) Name.readOnly
            )
        }

        let firstError = results |> Seq.tryPick (
            function
                | Some (Error e) -> Some e
                | _              -> None
        )

        match firstError with
        | Some e -> Error e
        | None   -> this.ApplySettings ()
                    Ok ()

    member _.DeleteBuffer () =
        myBuffers.DeleteBuffer ()
        applyBufferSwitch ()

    member _.ToBuffer buffer =
        myBuffers.ToBuffer buffer
        applyBufferSwitch ()

    member _.ToNextBuffer () =
        myBuffers.ToNextBuffer ()
        applyBufferSwitch ()

    member _.ToPrevBuffer () =
        myBuffers.ToPrevBuffer ()
        applyBufferSwitch ()

    member _.ToFirstBuffer () =
        myBuffers.ToFirstBuffer ()
        applyBufferSwitch ()

    member _.ToLastBuffer () =
        myBuffers.ToLastBuffer ()
        applyBufferSwitch ()

    member _.SetBufferAsFirst () =
        myBuffers.SetBufferAsFirst ()

    member _.SetBufferAsLast () =
        myBuffers.SetBufferAsLast ()

    member _.IsAnyBufferChanged () =
        myBuffers.IsAnyBufferChanged ()

    member _.ToFirstChangedBuffer () =
        myBuffers.ToFirstChanged ()
        applyBufferSwitch ()

    member _.HasBufferWithBufferName filePath =
        myBuffers.HasBufferWithBufferName filePath

    member _.ToBufferWithBufferName filePath =
        myBuffers.ToBufferWithBufferName filePath
        applyBufferSwitch ()

    // completions

    member _.IsInCompletion () =
        myCompletions.IsInCompletion ()

    member private this.TrySetCompletion onlyStartingWith =
        myCompletions.TrySet onlyStartingWith (
            seq {
                for selection in myBuffer.Selections.Items do
                    let cursor = selection.Cursor
                    myBuffer.Lines[cursor.line], cursor
            }
        )

    member private this.GoToFirstInCompletion () =
        this.GoToInCompletion (
            fun () -> myCompletions.GetFirst ()
        )

    member private this.GoToNextInCompletion () =
        this.GoToInCompletion (
            fun () -> myCompletions.GetNext ()
        )

    member private this.GoToPreviousInCompletion () =
        this.GoToInCompletion (
            fun () -> myCompletions.GetPrevious ()
        )

    member private this.GoToInCompletion getFun =
        let ret =
            match getFun () with
            | Some completionAction ->
                this.LoadCharsFromCompletion completionAction
            | None ->
                ()

        if not (myCompletions.IsInCompletion ()) then
            myCompletions.Clear ()

        ret

    member private _.LoadCharsFromCompletion (ca: CompletionAction) =
        let command = ModifyingCommand (DeletePrevChars ca.toDelete)
        myBuffer.PerformCommand false false command 1

        let command = ModifyingCommand (InsertChars ca.toInsert)
        myBuffer.PerformCommand false false command 1

    member _.GetCompletionsRow () =
        myCompletions.GetCompletionsRow ()

    member _.ClearCompletions () =
        myCompletions.Clear ()

    // IDisposable

    interface IDisposable with
        member _.Dispose () =
            myContextChangedDisposable.Dispose ()
            (myMainContextRef2 :> IDisposable).Dispose ()
            (myBuffers :> IDisposable).Dispose ()
