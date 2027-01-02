module TextAreaKeyDispatching

open Commands.AreaCommands
open Commands.InCommands
open Common
open ConsoleKeys
open DataTypes
open Registers
open LineRendering
open TextArea

let private performSome<'T> (command: 'T option) f =
    match command with
    | Some command ->
        f command
        true
    | None ->
        false

    // Insert

let TAKD_Insert (textArea: TextArea) key =
    let command =
        match key with

        | NoModif InputKey.LeftArrow  -> Some (CommonCommand       CursorLeft)
        | NoModif InputKey.RightArrow -> Some (CommonCommand       CursorRight)
        | NoModif InputKey.UpArrow    -> Some (WrapLinesDepCommand CursorHardUp)
        | NoModif InputKey.DownArrow  -> Some (WrapLinesDepCommand CursorHardDown)
        | Ctrl    InputKey.UpArrow    -> Some (WrapLinesDepCommand CursorSoftUp)
        | Ctrl    InputKey.DownArrow  -> Some (WrapLinesDepCommand CursorSoftDown)
        | NoModif InputKey.PageUp     -> Some (WrapLinesDepCommand ScrollPageUp)
        | NoModif InputKey.PageDown   -> Some (WrapLinesDepCommand ScrollPageDown)

        | Ctrl    InputKey.LeftArrow  -> Some (CommonCommand       CursorLeftAtWordStart)
        | Ctrl    InputKey.RightArrow -> Some (CommonCommand       CursorRightAtWordStart)

        | NoModif InputKey.Home       -> Some (CommonCommand       CursorHardLineStart)
        | NoModif InputKey.End        -> Some (CommonCommand       CursorHardLineEnd)
        | Ctrl    InputKey.Home       -> Some (WrapLinesDepCommand CursorSoftFileStart)
        | Ctrl    InputKey.End        -> Some (WrapLinesDepCommand CursorSoftFileEnd)

        | Ctrl    InputKey.Z          -> Some (CommonCommand       CursorToPairChar)

        | Ctrl    InputKey.Enter      -> Some (ModifyingCommand    InsertNewLine)
        | NoModif InputKey.Enter      -> Some (ModifyingCommand    InsertNewLineIndent)
        | NoModif InputKey.Delete     -> Some (ModifyingCommand    DeleteChar)
        | NoModif InputKey.Backspace  -> Some (ModifyingCommand    DeletePrevChar)

        | CanBeInserted_TextArea c    -> Some (ModifyingCommand    (InsertChar c))

        | _                           -> None

    performSome command (
        fun command -> textArea.PerformCommand false false command 1
    )

// InsertPaste

let TAKD_InsertPaste (textArea: TextArea) isUpper c =
    let command = ModifyingCommand (PasteBefore (SelectedRegister (isUpper, c)))
    textArea.PerformCommand false false command 1

// NormalMain

let private TAKD_NormalMain_Repeatable (textArea: TextArea) key count =
    let F = false

    let isExtending, command =
        match key with

        | OptShift     InputKey.LeftArrow  s -> s , Some (CommonCommand       CursorLeft)
        | OptShift     InputKey.RightArrow s -> s , Some (CommonCommand       CursorRight)
        | OptShift     InputKey.UpArrow    s -> s , Some (WrapLinesDepCommand CursorHardUp)
        | OptShift     InputKey.DownArrow  s -> s , Some (WrapLinesDepCommand CursorHardDown)
        | OptShiftCtrl InputKey.UpArrow    s -> s , Some (WrapLinesDepCommand CursorSoftUp)
        | OptShiftCtrl InputKey.DownArrow  s -> s , Some (WrapLinesDepCommand CursorSoftDown)
        | OptShift     InputKey.PageUp     s -> s , Some (WrapLinesDepCommand ScrollPageUp)
        | OptShift     InputKey.PageDown   s -> s , Some (WrapLinesDepCommand ScrollPageDown)

        | OptShiftCtrl InputKey.LeftArrow  s -> s , Some (CommonCommand       CursorLeftAtWordStart)
        | OptShiftCtrl InputKey.RightArrow s -> s , Some (CommonCommand       CursorRightAtWordStart)

        | OptShift     InputKey.H          s -> s , Some (CommonCommand       CursorLeft)
        | OptShift     InputKey.L          s -> s , Some (CommonCommand       CursorRight)
        | OptShift     InputKey.K          s -> s , Some (WrapLinesDepCommand CursorHardUp)
        | OptShift     InputKey.J          s -> s , Some (WrapLinesDepCommand CursorHardDown)
        | OptShiftCtrl InputKey.K          s -> s , Some (WrapLinesDepCommand CursorSoftUp)
        | OptShiftCtrl InputKey.J          s -> s , Some (WrapLinesDepCommand CursorSoftDown)
        | OptShiftAlt  InputKey.K          s -> s , Some (WrapLinesDepCommand ScrollPageUp)
        | OptShiftAlt  InputKey.J          s -> s , Some (WrapLinesDepCommand ScrollPageDown)

        | OptShift     InputKey.W          s -> s , Some (CommonCommand       CursorRightBeforeWordStart)
        | OptShiftAlt  InputKey.W          s -> s , Some (CommonCommand       CursorLeftAfterWordEnd)
        | OptShift     InputKey.B          s -> s , Some (CommonCommand       CursorRightAtWordStart)
        | OptShiftAlt  InputKey.B          s -> s , Some (CommonCommand       CursorLeftAtWordStart)
        | OptShift     InputKey.E          s -> s , Some (CommonCommand       CursorRightAtWordEnd)
        | OptShiftAlt  InputKey.E          s -> s , Some (CommonCommand       CursorLeftAtWordEnd)

        | OptShift     InputKey.N          s -> s , Some (CommonCommand       (CursorToNextMatch false))
        | OptShiftAlt  InputKey.N          s -> s , Some (CommonCommand       (CursorToPrevMatch false))

        | Alt          InputKey.D            -> F , Some (ModifyingCommand    Delete)
        | NoModif      InputKey.D            -> F , Some (ModifyingCommand    (YankAndDelete DefaultRegister))
        | Shift        InputKey.P            -> F , Some (ModifyingCommand    (PasteBefore DefaultRegister))
        | NoModif      InputKey.P            -> F , Some (ModifyingCommand    (PasteAfter DefaultRegister))
        | NoModif      InputKey.GreaterThan  -> F , Some (TextRangesCommand   Indent)
        | NoModif      InputKey.LessThan     -> F , Some (TextRangesCommand   Unindent)

        | Shift        InputKey.C            -> F , Some (SelectionsCommand   CopyLastDown)
        | ShiftAlt     InputKey.C            -> F , Some (SelectionsCommand   CopyFirstUp)
        | Alt          InputKey.Comma        -> F , Some (SelectionsCommand   RemoveMain)
        | NoModif      InputKey.LeftRound    -> F , Some (SelectionsCommand   RotateUp)
        | NoModif      InputKey.RightRound   -> F , Some (SelectionsCommand   RotateDown)

        | NoModif      InputKey.U            -> F , Some (UndoRedoCommand     Undo)
        | Shift        InputKey.U            -> F , Some (UndoRedoCommand     UndoFast)
        | Alt          InputKey.U            -> F , Some (UndoRedoCommand     Redo)
        | ShiftAlt     InputKey.U            -> F , Some (UndoRedoCommand     RedoFast)

        | _                                  -> F , None

    performSome command (
        fun command -> textArea.PerformCommand true isExtending command count
    )

let private TAKD_NormalMain_NonRepeatable (textArea: TextArea) (registers: Registers) key =
    let F = false

    let isExtending, command =
        match key with

        | OptShift     InputKey.Home      s -> s , Some (CommonCommand       CursorHardLineStart)
        | OptShift     InputKey.End       s -> s , Some (CommonCommand       CursorHardLineEnd)
        | OptShiftCtrl InputKey.Home      s -> s , Some (WrapLinesDepCommand CursorSoftFileStart)
        | OptShiftCtrl InputKey.End       s -> s , Some (WrapLinesDepCommand CursorSoftFileEnd)

        | OptShiftAlt  InputKey.H         s -> s , Some (CommonCommand       CursorHardLineStart)
        | OptShiftAlt  InputKey.L         s -> s , Some (CommonCommand       CursorHardLineEnd)
        | OptShiftCtrl InputKey.H         s -> s , Some (WrapLinesDepCommand CursorSoftLineStart)
        | OptShiftCtrl InputKey.L         s -> s , Some (WrapLinesDepCommand CursorSoftLineEnd)

        | OptShiftCtrl InputKey.Z         s -> s , Some (CommonCommand       CursorToPairChar)

        | Alt          InputKey.Exclamation -> F , Some (CommonCommand       AssertNonWhiteSpace)
        | Alt          InputKey.Dollar      -> F , Some (CommonCommand       ClearInfoMessage)

        | NoModif      InputKey.Y           -> F , Some (ModifyingCommand    (Yank DefaultRegister))
        | Shift        InputKey.R           -> F , Some (ModifyingCommand    (Replace DefaultRegister))
        | NoModif      InputKey.Caret       -> F , Some (ModifyingCommand    AlignSelections)

        | NoModif      InputKey.Tilde       -> F , Some (TextRangesCommand   ToUppercase)
        | Alt          InputKey.Tilde       -> F , Some (TextRangesCommand   ToLowerCase)
        | NoModif      InputKey.At          -> F , Some (TextRangesCommand   TabsToSpaces)
        | Alt          InputKey.At          -> F , Some (TextRangesCommand   SpacesToTabs)
        | Ctrl         InputKey.X           -> F , Some (TextRangesCommand   RegexEscape)

        | NoModif      InputKey.Percent     -> F , Some (SelectionsCommand   SelectWholeBuffer)
        | Alt          InputKey.Percent     -> F , Some (SelectionsCommand   InvertSelections)
        | NoModif      InputKey.Dollar      -> F , Some (SelectionsCommand   SplitOnLineStarts)
        | NoModif      InputKey.Underscore  -> F , Some (SelectionsCommand   MergeContiguous)
        | NoModif      InputKey.X           -> F , Some (SelectionsCommand   ExpandToFullLines)
        | Alt          InputKey.X           -> F , Some (SelectionsCommand   TrimToFullLines)
        | NoModif      InputKey.Semicolon   -> F , Some (SelectionsCommand   ReduceToCursor)
        | Alt          InputKey.Colon       -> F , Some (SelectionsCommand   ForwardDirection)
        | Alt          InputKey.Semicolon   -> F , Some (SelectionsCommand   FlipDirection)
        | NoModif      InputKey.Comma       -> F , Some (SelectionsCommand   KeepOnlyMain)
        | NoModif      InputKey.Ampersand   -> F , Some (SelectionsCommand   RemoveLessIndented)
        | Alt          InputKey.Ampersand   -> F , Some (SelectionsCommand   RemoveMoreIndented)
        | Alt          InputKey.M           -> F , Some (SelectionsCommand   (Store DefaultRegister))
        | NoModif      InputKey.M           -> F , Some (SelectionsCommand   (Load DefaultRegister))
        | Ctrl         InputKey.M           -> F , Some (SelectionsCommand   (RemoveStored DefaultRegister))

        | NoModif      InputKey.Plus        -> let count = registers.GetSlotsCount DefaultRegister
                                               let count = count |> Option.defaultValue 1
                                               F , Some (SelectionsCommand (Multiply count))

        | _                                 -> F , None

    performSome command (
        fun command -> textArea.PerformCommand true isExtending command 1
    )

let TAKD_NormalMain (textArea: TextArea) (registers: Registers) key count =
    if count = 1 then
        (TAKD_NormalMain_Repeatable textArea key count) ||
        (TAKD_NormalMain_NonRepeatable textArea registers key)
    else
        (TAKD_NormalMain_Repeatable textArea key count)

let TAKD_NormalMain_BeforeInsert (textArea: TextArea) key =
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
        fun command -> textArea.PerformCommand false false command 1
    )

// NormalRegister

let private TAKD_NormalRegister_Repeatable (textArea: TextArea) key count register =
    let command =
        match key with
        | NoModif InputKey.Y when isUpperRegister register
                             -> Some (ModifyingCommand (Yank register))

        | NoModif InputKey.D -> Some (ModifyingCommand (YankAndDelete register))
        | Shift   InputKey.P -> Some (ModifyingCommand (PasteBefore register))
        | NoModif InputKey.P -> Some (ModifyingCommand (PasteAfter register))

        | _                  -> None

    performSome command (
        fun command -> textArea.PerformCommand true false command count
    )

let private TAKD_NormalRegister_NonRepeatable (textArea: TextArea) (registers: Registers) key register =
    let command =
        match key with
        | NoModif InputKey.Y    when not (isUpperRegister register)
                                -> Some (ModifyingCommand  (Yank register))

        | Shift   InputKey.R    -> Some (ModifyingCommand  (Replace register))

        | Ctrl    InputKey.U    when not (isUpperRegister register)
                                -> Some (UndoRedoCommand   (AddName register))

        | Alt     InputKey.M    when not (isUpperRegister register)
                                -> Some (SelectionsCommand (Store register))

        | NoModif InputKey.M    when not (isUpperRegister register)
                                -> Some (SelectionsCommand (Load register))

        | Ctrl    InputKey.M    when not (isUpperRegister register)
                                -> Some (SelectionsCommand (RemoveStored register))

        | NoModif InputKey.Plus -> let count = registers.GetSlotsCount register
                                   let count = count |> Option.defaultValue 1
                                   Some (SelectionsCommand (Multiply count))

        | NoModif InputKey.U    when not (isUpperRegister register)
                                -> Some (UndoRedoCommand   (UndoNamed register))

        | Alt     InputKey.U    when not (isUpperRegister register)
                                -> Some (UndoRedoCommand   (RedoNamed register))

        | _                     -> None

    performSome command (
        fun command -> textArea.PerformCommand true false command 1
    )

let TAKD_NormalRegister (textArea: TextArea) (registers: Registers) key count register =
    if count = 1 then
        (TAKD_NormalRegister_Repeatable textArea key count register) ||
        (TAKD_NormalRegister_NonRepeatable textArea registers key register)
    else
        (TAKD_NormalRegister_Repeatable textArea key count register)

let TAKD_NormalRegister_BeforeInsert (textArea: TextArea) key register =
    let command =
        match key with
        | NoModif InputKey.C -> Some (ModifyingCommand (YankAndDelete register))
        | _                  -> None

    performSome command (
        fun command -> textArea.PerformCommand false false command 1
    )

// NormalCount, NormalFindChar, NormalFillWithChar, NormalGoTo

let TAKD_NormalCount (textArea: TextArea) key count =
    let F = false

    let isExtending, command =
        match key with
        | OptShift InputKey.G s  -> let line = userPosToPos count
                                    s , Some (WrapLinesDepCommand (CursorHardToLine line))

        | NoModif  InputKey.Plus -> F , Some (SelectionsCommand (Multiply count))

        | _                      -> F , None

    performSome command (
        fun command -> textArea.PerformCommand true isExtending command 1
    )

let TAKD_NormalFindChar (textArea: TextArea) c count isExtending state =
    let command =
        match state with
        | LeftToCharState     -> CommonCommand (CursorLeftToChar     c)
        | LeftUntilCharState  -> CommonCommand (CursorLeftUntilChar  c)
        | RightToCharState    -> CommonCommand (CursorRightToChar    c)
        | RightUntilCharState -> CommonCommand (CursorRightUntilChar c)

    textArea.PerformCommand true isExtending command count

let TAKD_NormalFillWithChar (textArea: TextArea) c =
    let command = TextRangesCommand (FillWithChar c)
    textArea.PerformCommand true false command 1

let TAKD_NormalGoTo (textArea: TextArea) key isExtending =
    let F = false
    let e = isExtending

    let isExtending, command =
        match key with
        | OptShift    InputKey.G s -> e || s , Some (WrapLinesDepCommand CursorSoftFileStart)
        | OptShift    InputKey.E s -> e || s , Some (WrapLinesDepCommand CursorSoftFileEnd)
        | OptShift    InputKey.L s -> e || s , Some (CommonCommand       CursorBeforeEol)
        | OptShiftAlt InputKey.N s -> e || s , Some (CommonCommand       CursorToFirstMatch)
        | OptShift    InputKey.N s -> e || s , Some (CommonCommand       CursorToLastMatch)
        | _                        -> F      , None

    performSome command (
        fun command -> textArea.PerformCommand true isExtending command 1
    )

let TAKD_NormalView (textArea: TextArea) key =
    let command =
        match key with
        | NoModif InputKey.V -> Some (WrapLinesDepCommand CenterVertically)
        | NoModif InputKey.H -> Some (WrapLinesDepCommand CenterHorizontally)
        | NoModif InputKey.T -> Some (WrapLinesDepCommand ScrollCursorTop)
        | NoModif InputKey.B -> Some (WrapLinesDepCommand ScrollCursorBottom)
        | NoModif InputKey.L -> Some (WrapLinesDepCommand ScrollCursorLeft)
        | NoModif InputKey.R -> Some (WrapLinesDepCommand ScrollCursorRight)
        | _                  -> None

    performSome command (
        fun command -> textArea.PerformCommand true false command 1
    )

// Completion

let TAKD_Completion (textArea: TextArea) key =
    let command =
        match key with
        | Ctrl    InputKey.Spacebar when not textArea.IsInCompletion
                                    -> Some EnterExtendedCompletion

        | NoModif InputKey.Escape   when textArea.IsInCompletion
                                    -> Some LeaveCompletion

        | Ctrl    InputKey.N        -> Some GoToNextInCompletion

        | Ctrl    InputKey.P        -> Some GoToPreviousInCompletion

        | _                         -> None

    performSome command (
        fun command -> textArea.PerformCompletionCommand command
    )
