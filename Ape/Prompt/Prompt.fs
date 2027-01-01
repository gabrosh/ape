module Prompt

open System

open Commands.InCommands
open Common
open CompletionItems
open CompletionUtils
open ConsoleKeys
open Context
open PromptBuffer
open PromptHistory
open PromptStatus
open UserMessages
open WrappedRef

let (|CanBeInserted|_|) key =
    match keyToChar key with
    | Some c when Utils.canBeDisplayed c ->
        Some c
    | _ ->
        None

/// Represents a single prompt area, which holds a single prompt buffer. This
/// class transforms input keys to the corresponding commands and delegates the
/// commands to the buffer. It also provides several methods related to rendering,
/// Undo/Redo, and entering/leaving.

[<Sealed>]
type Prompt (
    inConsoleContextRef: IWrappedRef<ConsoleContext>,
    inMainContextRef:    IWrappedRef<MainContext>,
    inUserMessages:      UserMessages,
    inRegisters:         Registers.Registers,
    inGetCommandCompletionsFun: GetCompletionsFun,
    inGetIdentCompletionsFun:   GetCompletionsFun
) =
    let myExtraContextRef = WrappedRef (
        makeExtraContext (getPromptModeLength CommandPrompt)
    )

    let myBuffer = new PromptBuffer (
        inMainContextRef, myExtraContextRef, inUserMessages, inRegisters
    )

    let myRegexHistory   = PromptHistory ()
    let myCommandHistory = PromptHistory ()

    let mutable myHistory: PromptHistory option = None

    let myCommandCompletions = new CompletionItems (
        inConsoleContextRef, inUserMessages, inGetCommandCompletionsFun
    )

    let myIdentCompletions = new CompletionItems (
        inConsoleContextRef, inUserMessages, inGetIdentCompletionsFun
    )

    let mutable myCompletions: CompletionItems option = None

    member _.Line                   = myBuffer.Line
    member _.HasUndoToRegister      = myBuffer.HasUndoToRegister
    member _.HasUndoLinesToRegister = myBuffer.HasUndoLinesToRegister

    member _.IsCurrentFromHistory   = myHistory.Value.IsCurrentFromHistory

    member _.RegexHistory           = myRegexHistory
    member _.CommandHistory         = myCommandHistory

    // commands

    member _.PerformCommand
        (isNormalMode: bool) (isExtending: bool) (command: InCommand) =

        myBuffer.PerformCommand isNormalMode isExtending command

    // History, Completion

    member this.PKD_History key =
        match key with
        | NoModif InputKey.UpArrow   -> this.GoToPreviousInHistoryPart ()
                                        true
        | NoModif InputKey.DownArrow -> this.GoToNextInHistoryPart ()
                                        true
        | Ctrl    InputKey.UpArrow   -> this.GoToPreviousInHistory ()
                                        true
        | Ctrl    InputKey.DownArrow -> this.GoToNextInHistory ()
                                        true
        | _ -> false

    member this.PKD_Completion key =
        match key with
        | NoModif InputKey.Escape   ->
            if this.IsInCompletion () then
                this.GoToFirstInCompletion ()
                this.ClearCompletions ()
                true
            else
                false
        | Ctrl    InputKey.N
        | NoModif InputKey.Tab      ->
            if not (this.IsInCompletion ()) then
                this.TrySetCompletion true
            this.GoToNextInCompletion ()
            true
        | Ctrl    InputKey.P
        | Shift   InputKey.Tab      ->
            this.GoToPreviousInCompletion ()
            true
        | Ctrl    InputKey.Spacebar ->
            if not (this.IsInCompletion ()) then
                this.TrySetCompletion false
                this.GoToNextInCompletion ()
            true

        | _ -> false

    // rendering

    member _.AdaptDisplayPosition () =
        let command = WrapLinesDepCommand AdaptDisplayPos
        myBuffer.PerformCommand true false command

    member _.GetDisplayRows () =
        myBuffer.GetDisplayRows ()

    // Undo/Redo

    member _.RegisterUndo isStateVolatile =
        myBuffer.RegisterUndo isStateVolatile

    member _.ClearIsLastUndoVolatile () =
        myBuffer.ClearIsLastUndoVolatile ()

    member this.UndoCorruptedState () =
        myBuffer.UndoCorruptedState ()
        this.ClearCompletions ()

    // entering/leaving

    member _.WhenEntering promptType bufferName =
        myExtraContextRef.Value <-
            makeExtraContext (getPromptModeLength promptType)

        myBuffer.LoadString ""

        let history, historyPart, completions =
            match promptType with
            | SearchPrompt _
            | ExtractPrompt
            | SelectPrompt
            | KeepPrompt
            | DiscardPrompt -> (Some myRegexHistory   , Some bufferName , Some myIdentCompletions  )
            | CommandPrompt -> (Some myCommandHistory , None            , Some myCommandCompletions)

        myHistory     <- history
        myCompletions <- completions

        myHistory.Value.WhenEntering historyPart

    member _.WhenLeaving promptType bufferName isEscape toOverwrite =
        let historyPart =
            match promptType with
            | SearchPrompt _
            | ExtractPrompt
            | SelectPrompt
            | KeepPrompt
            | DiscardPrompt -> Some bufferName
            | CommandPrompt -> None

        myHistory.Value.WhenLeaving historyPart myBuffer.Line isEscape toOverwrite

        myHistory     <- None
        myCompletions <- None

    // history

    member private this.GoToPreviousInHistory () =
        this.GoToInHistory myHistory.Value.GetPrevious

    member private this.GoToNextInHistory () =
        this.GoToInHistory myHistory.Value.GetNext

    member private this.GoToPreviousInHistoryPart () =
        this.GoToInHistory myHistory.Value.GetPreviousInPart

    member private this.GoToNextInHistoryPart () =
        this.GoToInHistory myHistory.Value.GetNextInPart

    member private _.GoToInHistory getFun =
        match getFun () with
        | Some line -> myBuffer.LoadCharsFromHistory line
        | None      -> ()

    // completions

    member _.IsInCompletion () =
        myCompletions.Value.IsInCompletion ()

    member private this.TrySetCompletion onlyStartingWith =
        myCompletions.Value.TrySet onlyStartingWith (
            seq {
                myBuffer.Line, myBuffer.Main.Cursor
            }
        )

    member private this.GoToFirstInCompletion () =
        let completions = myCompletions.Value

        this.GoToInCompletion completions (
            fun () -> completions.GetFirst ()
        )

    member private this.GoToNextInCompletion () =
        let completions = myCompletions.Value

        this.GoToInCompletion completions (
            fun () -> completions.GetNext ()
        )

    member private this.GoToPreviousInCompletion () =
        let completions = myCompletions.Value

        this.GoToInCompletion completions (
            fun () -> completions.GetPrevious ()
        )

    member private this.GoToInCompletion completions getFun =
        let ret =
            match getFun () with
            | Some completionAction ->
                this.LoadCharsFromCompletion completionAction
            | None ->
                ()

        if not (completions.IsInCompletion ()) then
            completions.Clear ()

        ret

    member private _.LoadCharsFromCompletion (ca: CompletionAction) =
        let command = ModifyingCommand (DeletePrevChars ca.toDelete)
        myBuffer.PerformCommand false false command

        let command = ModifyingCommand (InsertChars ca.toInsert)
        myBuffer.PerformCommand false false command

    member _.GetCompletionsRow () =
        myCompletions.Value.GetCompletionsRow ()

    member _.ClearCompletions () =
        myCompletions.Value.Clear ()

    // IDisposable

    interface IDisposable with
        member _.Dispose () =
            (myBuffer :> IDisposable).Dispose ()

            (myCommandCompletions :> IDisposable).Dispose ()
            (myIdentCompletions   :> IDisposable).Dispose ()
