module Prompt

open System

open Commands.InCommands
open Common
open CompletionItems
open CompletionUtils
open ConsoleKeys
open Context
open DataTypes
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

let private performSome (command: InCommand option) f =
    match command with
    | Some command ->
        f command
        true
    | None ->
        false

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

    // Insert

    member _.PK_Insert key =
        let command =
            match key with

            | NoModif InputKey.LeftArrow  -> Some (CommonCommand       CursorLeft)
            | NoModif InputKey.RightArrow -> Some (CommonCommand       CursorRight)

            | Ctrl    InputKey.LeftArrow  -> Some (CommonCommand       CursorLeftAtWordStart)
            | Ctrl    InputKey.RightArrow -> Some (CommonCommand       CursorRightAtWordStart)

            | NoModif InputKey.Home       -> Some (CommonCommand       CursorHardLineStart)
            | NoModif InputKey.End        -> Some (CommonCommand       CursorHardLineEnd)
            | Ctrl    InputKey.Home       -> Some (WrapLinesDepCommand CursorSoftFileStart)
            | Ctrl    InputKey.End        -> Some (WrapLinesDepCommand CursorSoftFileEnd)

            | Ctrl    InputKey.Z          -> Some (CommonCommand       CursorToPairChar)

            | NoModif InputKey.Delete     -> Some (ModifyingCommand    DeleteChar)
            | NoModif InputKey.Backspace  -> Some (ModifyingCommand    DeletePrevChar)

            | CanBeInserted c             -> Some (ModifyingCommand    (InsertChar c))

            | _                           -> None

        performSome command (
            fun command -> myBuffer.PerformCommand false false command
        )

    // InsertPaste

    member _.PK_InsertPaste isUpper c =
        let command = ModifyingCommand (PasteBefore (SelectedRegister (isUpper, c)))
        myBuffer.PerformCommand false false command

    // NormalMain

    member private _.PK_NormalMain_Repeatable key =
        let F = false

        let isExtending, command =
            match key with

            | OptShift     InputKey.LeftArrow  s -> s , Some (CommonCommand     CursorLeft)
            | OptShift     InputKey.RightArrow s -> s , Some (CommonCommand     CursorRight)

            | OptShiftCtrl InputKey.LeftArrow  s -> s , Some (CommonCommand     CursorLeftAtWordStart)
            | OptShiftCtrl InputKey.RightArrow s -> s , Some (CommonCommand     CursorRightAtWordStart)

            | OptShift     InputKey.H          s -> s , Some (CommonCommand     CursorLeft)
            | OptShift     InputKey.L          s -> s , Some (CommonCommand     CursorRight)

            | OptShift     InputKey.W          s -> s , Some (CommonCommand     CursorRightBeforeWordStart)
            | OptShiftAlt  InputKey.W          s -> s , Some (CommonCommand     CursorLeftAfterWordEnd)
            | OptShift     InputKey.B          s -> s , Some (CommonCommand     CursorRightAtWordStart)
            | OptShiftAlt  InputKey.B          s -> s , Some (CommonCommand     CursorLeftAtWordStart)
            | OptShift     InputKey.E          s -> s , Some (CommonCommand     CursorRightAtWordEnd)
            | OptShiftAlt  InputKey.E          s -> s , Some (CommonCommand     CursorLeftAtWordEnd)

            | Alt          InputKey.D            -> F , Some (ModifyingCommand  Delete)
            | NoModif      InputKey.D            -> F , Some (ModifyingCommand  (YankAndDelete DefaultRegister))
            | Shift        InputKey.P            -> F , Some (ModifyingCommand  (PasteBefore DefaultRegister))
            | NoModif      InputKey.P            -> F , Some (ModifyingCommand  (PasteAfter DefaultRegister))
            | NoModif      InputKey.GreaterThan  -> F , Some (TextRangesCommand Indent)
            | NoModif      InputKey.LessThan     -> F , Some (TextRangesCommand Unindent)

            | NoModif      InputKey.U            -> F , Some (UndoRedoCommand   Undo)
            | Shift        InputKey.U            -> F , Some (UndoRedoCommand   UndoFast)
            | Alt          InputKey.U            -> F , Some (UndoRedoCommand   Redo)
            | ShiftAlt     InputKey.U            -> F , Some (UndoRedoCommand   RedoFast)

            | _                                  -> F , None

        performSome command (
            fun command -> myBuffer.PerformCommand true isExtending command
        )

    member private _.PK_NormalMain_NonRepeatable key =
        let F = false

        let isExtending, command =
            match key with

            | OptShift     InputKey.Home      s -> s , Some (CommonCommand       CursorHardLineStart)
            | OptShift     InputKey.End       s -> s , Some (CommonCommand       CursorHardLineEnd)

            | OptShiftAlt  InputKey.H         s -> s , Some (CommonCommand       CursorHardLineStart)
            | OptShiftAlt  InputKey.L         s -> s , Some (CommonCommand       CursorHardLineEnd)
            | OptShiftCtrl InputKey.H         s -> s , Some (WrapLinesDepCommand CursorSoftLineStart)
            | OptShiftCtrl InputKey.L         s -> s , Some (WrapLinesDepCommand CursorSoftLineEnd)

            | OptShiftCtrl InputKey.Z         s -> s , Some (CommonCommand       CursorToPairChar)

            | Alt          InputKey.Exclamation -> F , Some (CommonCommand       AssertNonWhiteSpace)
            | Alt          InputKey.Dollar      -> F , Some (CommonCommand       ClearInfoMessage)

            | NoModif      InputKey.Y           -> F , Some (ModifyingCommand    (Yank DefaultRegister))
            | Shift        InputKey.R           -> F , Some (ModifyingCommand    (Replace DefaultRegister))

            | NoModif      InputKey.Tilde       -> F , Some (TextRangesCommand   ToUppercase)
            | Alt          InputKey.Tilde       -> F , Some (TextRangesCommand   ToLowerCase)
            | Ctrl         InputKey.X           -> F , Some (TextRangesCommand   RegexEscape)

            | NoModif      InputKey.Percent     -> F , Some (SelectionsCommand   SelectWholeBuffer)
            | NoModif      InputKey.X           -> F , Some (SelectionsCommand   ExpandToFullLines)
            | NoModif      InputKey.Semicolon   -> F , Some (SelectionsCommand   ReduceToCursor)
            | Alt          InputKey.Colon       -> F , Some (SelectionsCommand   ForwardDirection)
            | Alt          InputKey.Semicolon   -> F , Some (SelectionsCommand   FlipDirection)

            | _                                 -> F , None

        performSome command (
            fun command -> myBuffer.PerformCommand true isExtending command
        )

    member this.PK_NormalMain key =
        (this.PK_NormalMain_Repeatable key) ||
        (this.PK_NormalMain_NonRepeatable key)

    member _.PK_NormalMain_BeforeInsert key =
        let command =
            match key with

            | NoModif InputKey.I -> Some (ModifyingCommand EnterInserting)
            | NoModif InputKey.A -> Some (ModifyingCommand EnterAppending)
            | Shift   InputKey.I -> Some (ModifyingCommand EnterInsertingAtSol)
            | Shift   InputKey.A -> Some (ModifyingCommand EnterAppendingAtEol)

            | Alt     InputKey.C -> Some (ModifyingCommand Delete)
            | NoModif InputKey.C -> Some (ModifyingCommand (YankAndDelete DefaultRegister))

            | _                  -> None

        performSome command (
            fun command -> myBuffer.PerformCommand false false command
        )

    // NormalRegister

    member private _.PK_NormalRegister_Repeatable key register =
        let command =
            match key with
            | NoModif InputKey.Y when Registers.isUpperRegister register
                                 -> Some (ModifyingCommand (Yank register))

            | NoModif InputKey.D -> Some (ModifyingCommand (YankAndDelete register))
            | Shift   InputKey.P -> Some (ModifyingCommand (PasteBefore register))
            | NoModif InputKey.P -> Some (ModifyingCommand (PasteAfter register))

            | _                  -> None

        performSome command (
            fun command -> myBuffer.PerformCommand true false command
        )

    member private _.PK_NormalRegister_NonRepeatable key register =
        let command =
            match key with
            | NoModif InputKey.Y when not (Registers.isUpperRegister register)
                                 -> Some (ModifyingCommand (Yank register))

            | Shift   InputKey.R -> Some (ModifyingCommand (Replace register))

            | _                  -> None

        performSome command (
            fun command -> myBuffer.PerformCommand true false command
        )

    member this.PK_NormalRegister key register =
        (this.PK_NormalRegister_Repeatable key register) ||
        (this.PK_NormalRegister_NonRepeatable key register)

    member _.PK_NormalRegister_BeforeInsert key register =
        let command =
            match key with
            | NoModif InputKey.C -> Some (ModifyingCommand (YankAndDelete register))
            | _                  -> None

        performSome command (
            fun command -> myBuffer.PerformCommand false false command
        )

    // NormalFindChar, NormalFillWithChar, NormalGoTo

    member _.PK_NormalFindChar c isExtending state =
        let command =
            match state with
            | LeftToCharState     -> CommonCommand (CursorLeftToChar     c)
            | LeftUntilCharState  -> CommonCommand (CursorLeftUntilChar  c)
            | RightToCharState    -> CommonCommand (CursorRightToChar    c)
            | RightUntilCharState -> CommonCommand (CursorRightUntilChar c)

        myBuffer.PerformCommand true isExtending command

    member _.PK_NormalFillWithChar c =
        let command = TextRangesCommand (FillWithChar c)
        myBuffer.PerformCommand true false command

    member _.PK_NormalGoTo key isExtending =
        let F = false
        let e = isExtending

        let isExtending, command =
            match key with
            | OptShift InputKey.L s -> e || s , Some (CommonCommand CursorBeforeEol)
            | _                     -> F      , None

        performSome command (
            fun command -> myBuffer.PerformCommand true isExtending command
        )

    // History, Completion

    member this.PK_History key =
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

    member this.PK_Completion key =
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
