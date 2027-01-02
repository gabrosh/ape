module PromptKeyDispatching

open Commands.AreaCommands
open Commands.InCommands
open Common
open ConsoleKeys
open DataTypes
open Prompt

let private performSome<'T> (command: 'T option) f =
    match command with
    | Some command ->
        f command
        true
    | None ->
        false

// Insert

let PKD_Insert (prompt: Prompt) key =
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

        | CanBeInserted_Prompt c      -> Some (ModifyingCommand    (InsertChar c))

        | _                           -> None

    performSome command (
        fun command -> prompt.PerformCommand false false command
    )

// InsertPaste

let PKD_InsertPaste (prompt: Prompt) isUpper c =
    let command = ModifyingCommand (PasteBefore (SelectedRegister (isUpper, c)))
    prompt.PerformCommand false false command

// NormalMain

let private PKD_NormalMain_Repeatable (prompt: Prompt) key =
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
        fun command -> prompt.PerformCommand true isExtending command
    )

let private PKD_NormalMain_NonRepeatable (prompt: Prompt) key =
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
        fun command -> prompt.PerformCommand true isExtending command
    )

let PKD_NormalMain (prompt: Prompt) key =
    (PKD_NormalMain_Repeatable prompt key) ||
    (PKD_NormalMain_NonRepeatable prompt key)

let PKD_NormalMain_BeforeInsert (prompt: Prompt) key =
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
        fun command -> prompt.PerformCommand false false command
    )

// NormalRegister

let private PKD_NormalRegister_Repeatable (prompt: Prompt) key register =
    let command =
        match key with
        | NoModif InputKey.Y when Registers.isUpperRegister register
                             -> Some (ModifyingCommand (Yank register))

        | NoModif InputKey.D -> Some (ModifyingCommand (YankAndDelete register))
        | Shift   InputKey.P -> Some (ModifyingCommand (PasteBefore register))
        | NoModif InputKey.P -> Some (ModifyingCommand (PasteAfter register))

        | _                  -> None

    performSome command (
        fun command -> prompt.PerformCommand true false command
    )

let private PKD_NormalRegister_NonRepeatable (prompt: Prompt) key register =
    let command =
        match key with
        | NoModif InputKey.Y when not (Registers.isUpperRegister register)
                             -> Some (ModifyingCommand (Yank register))

        | Shift   InputKey.R -> Some (ModifyingCommand (Replace register))

        | _                  -> None

    performSome command (
        fun command -> prompt.PerformCommand true false command
    )

let PKD_NormalRegister (prompt: Prompt) key register =
    (PKD_NormalRegister_Repeatable prompt key register) ||
    (PKD_NormalRegister_NonRepeatable prompt key register)

let PKD_NormalRegister_BeforeInsert (prompt: Prompt) key register =
    let command =
        match key with
        | NoModif InputKey.C -> Some (ModifyingCommand (YankAndDelete register))
        | _                  -> None

    performSome command (
        fun command -> prompt.PerformCommand false false command
    )

// NormalFindChar, NormalFillWithChar, NormalGoTo

let PKD_NormalFindChar (prompt: Prompt) c isExtending state =
    let command =
        match state with
        | LeftToCharState     -> CommonCommand (CursorLeftToChar     c)
        | LeftUntilCharState  -> CommonCommand (CursorLeftUntilChar  c)
        | RightToCharState    -> CommonCommand (CursorRightToChar    c)
        | RightUntilCharState -> CommonCommand (CursorRightUntilChar c)

    prompt.PerformCommand true isExtending command

let PKD_NormalFillWithChar (prompt: Prompt) c =
    let command = TextRangesCommand (FillWithChar c)
    prompt.PerformCommand true false command

let PKD_NormalGoTo (prompt: Prompt) key isExtending =
    let F = false
    let e = isExtending

    let isExtending, command =
        match key with
        | OptShift InputKey.L s -> e || s , Some (CommonCommand CursorBeforeEol)
        | _                     -> F      , None

    performSome command (
        fun command -> prompt.PerformCommand true isExtending command
    )

// Completion

let PKD_Completion (prompt: Prompt) key =
    let command =
        match key with
        | Ctrl    InputKey.Spacebar when not prompt.IsInCompletion
                                    -> Some EnterExtendedCompletion

        | NoModif InputKey.Escape   when prompt.IsInCompletion
                                    -> Some LeaveCompletion
        | Ctrl    InputKey.N
        | NoModif InputKey.Tab      -> Some GoToNextInCompletion

        | Ctrl    InputKey.P
        | Shift   InputKey.Tab      -> Some GoToPreviousInCompletion

        | _                         -> None

    performSome command (
        fun command -> prompt.PerformCompletionCommand command
    )

// History

let PKD_History (prompt: Prompt) key =
    let command =
        match key with
        | NoModif InputKey.UpArrow   -> Some GoToPreviousInHistoryPart
        | NoModif InputKey.DownArrow -> Some GoToNextInHistoryPart
        | Ctrl    InputKey.UpArrow   -> Some GoToPreviousInHistory
        | Ctrl    InputKey.DownArrow -> Some GoToNextInHistory

        | _                          -> None

    performSome command (
        fun command -> prompt.PerformHistoryCommand command
    )
