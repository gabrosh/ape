module KeyDispatching

open System

open Common
open ConsoleKeys
open DataTypes
open Prompt
open PromptExecution
open PromptKeyDispatching
open Registers
open TextArea
open TextAreaKeyDispatching
open UserMessages

type DispatchingResult =
    | NextMode of Mode  // command performed, change mode
    | KeepMode          // command performed, keep the old mode
    | NoChange          // nothing performed, keep the old mode
    | Exit              // exit the application

let (|Performed|_|) mode result =
    match result with
    | NextMode nextMode -> Some nextMode
    | KeepMode          -> Some mode
    | _                 -> None

// functions related to key mappings

let getKeyMappingsMode mode =
    match mode with
    | NormalMode NormalMainState ->
        Some KeyMappings.Mode.normal

    | InsertMode InsertMainState ->
        Some KeyMappings.Mode.insert

    | PromptNormalMode (_, PromptNormalMainState) ->
        Some KeyMappings.Mode.promptNormal

    | PromptInsertMode (_, PromptInsertMainState) ->
        Some KeyMappings.Mode.promptInsert

    | _ ->
        None

let isKeyMappingsMode mode =
    getKeyMappingsMode mode |> Option.isSome

let getKeySequence keyMappings mode keyPrefix key =
    match getKeyMappingsMode mode with
    | Some mode' ->
        KeyMappings.getKeySequence keyMappings (mode', keyPrefix, key)
            |> Option.map List.ofArray
    | None       ->
        None

// auxiliary functions for key dispatching

let private (|IsRegisterChar|_|) key =
    match keyToChar key with
    | Some c when isRegisterChar c
        -> Some c
    | _
        -> None

let private inputKeyToChar (inputKey: InputKey) =
    char (LanguagePrimitives.EnumToValue inputKey)

let private parseCharAsDigit c =
    Int32.Parse (c.ToString ())

let private (|IsDigit|_|) key =
    match key with
    | NoModif inputKey ->
        let c = inputKeyToChar inputKey
        if not (System.Char.IsDigit c) then
            None
        else
            let digit = parseCharAsDigit c
            Some digit
    | _ ->
        None

let private (|IsDigitNon0|_|) key =
    match key with
    | NoModif inputKey ->
        let c = inputKeyToChar inputKey
        if not (System.Char.IsDigit c) then
            None
        else
            let digit = parseCharAsDigit c
            if digit = 0 then
                None
            else
                Some digit
    | _ ->
        None

let private addCountDigit count digit =
    let newCount = 10 * count + digit
    if newCount / 10 = count then
        NormalMode (CountState newCount)
    else
        NormalMode (CountState count)

let private deleteCountDigit count =
    let newCount = count / 10
    if newCount <> 0 then
        NormalMode (CountState newCount)
    else
        NormalMode NormalMainState

let private selectRegister count isUpper =
    NormalMode (RegisterState (count, ToSelectRegisterState isUpper))

let private selectedRegister count isUpper c =
    NormalMode (RegisterState (count, SelectedRegisterState (isUpper, c)))

let private findChar count isExtending state =
    NormalMode (FindCharState (count, isExtending, state))

let private enterPrompt (prompt: Prompt) (textArea: TextArea) promptType =
    prompt.WhenEntering promptType textArea.BufferName
    PromptInsertMode (promptType, PromptInsertMainState)

let private leavePrompt (prompt: Prompt) (textArea: TextArea) promptType isEscape toOverwrite =
    prompt.WhenLeaving promptType textArea.BufferName isEscape toOverwrite

let private promptSelectRegister promptType isUpper =
    PromptNormalMode (promptType, PromptRegisterState (ToSelectRegisterState isUpper))

let private promptSelectedRegister promptType isUpper c =
    PromptNormalMode (promptType, PromptRegisterState (SelectedRegisterState (isUpper, c)))

let private promptFindChar promptType isExtending state =
    PromptNormalMode (promptType, PromptFindCharState (isExtending, state))

// key dispatching in various editor modes

let private dispatchNormalMain
    (_userMessages: UserMessages.UserMessages)
    (textArea: TextArea) (prompt: Prompt) (registers: Registers)
    key =

    match key with
    | NoModif     InputKey.Colon        -> NextMode (enterPrompt prompt textArea CommandPrompt)

    | NoModif     InputKey.Slash        -> NextMode (enterPrompt prompt textArea (SearchPrompt (true , false)))

    | Alt         InputKey.Slash        -> NextMode (enterPrompt prompt textArea (SearchPrompt (false, false)))

    | NoModif     InputKey.Question     -> NextMode (enterPrompt prompt textArea (SearchPrompt (true , true )))

    | Alt         InputKey.Question     -> NextMode (enterPrompt prompt textArea (SearchPrompt (false, true )))

    | NoModif     InputKey.Backslash    -> NextMode (enterPrompt prompt textArea ExtractPrompt)

    | NoModif     InputKey.S            -> NextMode (enterPrompt prompt textArea SelectPrompt )

    | Shift       InputKey.S            -> NextMode (enterPrompt prompt textArea KeepPrompt   )

    | ShiftAlt    InputKey.S            -> NextMode (enterPrompt prompt textArea DiscardPrompt)

    | IsDigitNon0 digit                 -> NextMode (addCountDigit 0 digit)

    | OptShift    InputKey.G s          -> NextMode (NormalMode (GoToState s))
    | NoModif     InputKey.V            -> NextMode (NormalMode ViewState)

    | OptShiftAlt InputKey.F s          -> NextMode (findChar 0 s LeftToCharState    )
    | OptShiftAlt InputKey.T s          -> NextMode (findChar 0 s LeftUntilCharState )
    | OptShift    InputKey.F s          -> NextMode (findChar 0 s RightToCharState   )
    | OptShift    InputKey.T s          -> NextMode (findChar 0 s RightUntilCharState)

    | NoModif     InputKey.R            -> NextMode (NormalMode FillWithCharState)

    | NoModif     InputKey.Apostrophe   -> NextMode (selectRegister 0 false)
    | NoModif     InputKey.Quotation    -> NextMode (selectRegister 0 true )

    | Alt         InputKey.Z            -> textArea.SwitchToPriSearch ()
                                           NextMode (NormalMode NormalMainState)

    | NoModif     InputKey.Z            -> textArea.ToggleSndSearch ()
                                           NextMode (NormalMode NormalMainState)

    | _ when TAKD_NormalMain textArea registers key 1
                                        -> KeepMode

    | _ when TAKD_NormalMain_BeforeInsert textArea key
                                        -> if not textArea.IsReadOnly then
                                               NextMode (InsertMode InsertMainState)
                                           else
                                               NextMode (NormalMode NormalMainState)

    | _                                 -> NoChange

let private dispatchNormalCount (textArea: TextArea) (registers: Registers) key count =
    match key with
    | NoModif     InputKey.Escape       -> NextMode (NormalMode NormalMainState)

    | IsDigit digit                     -> NextMode (addCountDigit count digit)

    | NoModif     InputKey.Backspace    -> NextMode (deleteCountDigit count)

    | NoModif     InputKey.V
        when count <= 1                 -> NextMode (NormalMode ViewState)

    | OptShiftAlt InputKey.F s          -> NextMode (findChar count s LeftToCharState    )
    | OptShiftAlt InputKey.T s          -> NextMode (findChar count s LeftUntilCharState )
    | OptShift    InputKey.F s          -> NextMode (findChar count s RightToCharState   )
    | OptShift    InputKey.T s          -> NextMode (findChar count s RightUntilCharState)

    | NoModif     InputKey.Apostrophe   -> NextMode (selectRegister count false)
    | NoModif     InputKey.Quotation    -> NextMode (selectRegister count true )

    | NoModif     InputKey.R
        when count <= 1                 -> NextMode (NormalMode FillWithCharState)

    | _ when TAKD_NormalCount textArea key count
                                        -> NextMode (NormalMode NormalMainState)

    | _ when TAKD_NormalMain textArea registers key count
                                        -> NextMode (NormalMode NormalMainState)

    | _ when count <= 1 &&
             TAKD_NormalMain_BeforeInsert textArea key
                                        -> NextMode (InsertMode InsertMainState)

    | _                                 -> NoChange

let private dispatchNormalRegister (textArea: TextArea) (registers: Registers) key count state =
    match state with

    | ToSelectRegisterState isUpper
     -> match key with
        | NoModif InputKey.Escape       -> NextMode (NormalMode NormalMainState)

        | IsRegisterChar c              -> NextMode (selectedRegister count isUpper c)

        | _                             -> NoChange

    | SelectedRegisterState (isUpper, c)
     -> match key with
        | NoModif InputKey.Escape       -> NextMode (NormalMode NormalMainState)
        | NoModif InputKey.Backspace    -> NextMode (selectRegister count isUpper)

        | _ when TAKD_NormalRegister textArea registers key (max 1 count) (SelectedRegister (isUpper, c))
                                        -> NextMode (NormalMode NormalMainState)

        | _ when count <= 1 &&
                 TAKD_NormalRegister_BeforeInsert textArea key (SelectedRegister (isUpper, c))
                                        -> if not textArea.IsReadOnly then
                                               NextMode (InsertMode InsertMainState)
                                           else
                                               NextMode (NormalMode NormalMainState)

        | _                             -> NoChange

let private dispatchNormalFindChar (textArea: TextArea) key count isExtending state =
    match key with
    | NoModif InputKey.Escape           -> NextMode (NormalMode NormalMainState)

    | CanBeInserted c                   -> TAKD_NormalFindChar textArea c (max 1 count) isExtending state
                                           NextMode (NormalMode NormalMainState)

    | _                                 -> NoChange

let private dispatchNormalFillWithChar (textArea: TextArea) key =
    match key with
    | NoModif InputKey.Escape           -> NextMode (NormalMode NormalMainState)

    | CanBeInserted c                   -> TAKD_NormalFillWithChar textArea c
                                           NextMode (NormalMode NormalMainState)

    | _                                 -> NoChange

let private dispatchNormalGoTo (textArea: TextArea) key isExtending =
    match key with
    | NoModif InputKey.Escape           -> NextMode (NormalMode NormalMainState)

    | _ when TAKD_NormalGoTo textArea key isExtending
                                        -> NextMode (NormalMode NormalMainState)

    | _                                 -> NoChange

let private dispatchNormalView (textArea: TextArea) key =
    match key with
    | NoModif InputKey.Escape           -> NextMode (NormalMode NormalMainState)

    | _ when TAKD_NormalView textArea key
                                        -> NextMode (NormalMode NormalMainState)

    | _                                 -> NoChange

let private dispatchInsertMain (textArea: TextArea) key =
    match key with
    | NoModif      InputKey.Escape
        when not (textArea.IsInCompletion ())
                                        -> textArea.ClearCompletions ()
                                           NextMode (NormalMode NormalMainState)

    | OptShiftCtrl InputKey.R s         -> textArea.ClearCompletions ()
                                           NextMode (InsertMode (InsertPasteState s))

    | _ when TAKD_Insert textArea key
                                        -> textArea.ClearCompletions ()
                                           KeepMode

    | _ when textArea.TAKD_Completion key
                                        -> KeepMode

    | _                                 -> NoChange

let private dispatchInsertPaste (textArea: TextArea) key isUpper =
    match key with
    | NoModif InputKey.Escape           -> NextMode (InsertMode InsertMainState)

    | CanBeInserted c                   -> TAKD_InsertPaste textArea isUpper c
                                           NextMode (InsertMode InsertMainState)

    | _                                 -> NoChange

let private dispatchPromptNormalMain
    (userMessages: UserMessages)
    (textArea: TextArea) (prompt: Prompt) (registers: Registers)
    promptType key =

    match key with
    | OptShift    InputKey.Escape s     -> leavePrompt prompt textArea promptType true s
                                           NextMode (NormalMode NormalMainState)

    | OptShift    InputKey.Enter s      -> let promptLine = charsToString prompt.Line
                                           let isCurrentFromHistory = prompt.IsCurrentFromHistory
                                           leavePrompt prompt textArea promptType false s
                                           let toExit =
                                               executePrompt userMessages textArea registers promptType
                                                             promptLine isCurrentFromHistory s
                                           if toExit then Exit else NextMode (NormalMode NormalMainState)

    | OptShift    InputKey.G s          -> NextMode (PromptNormalMode (promptType, PromptGoToState s))

    | OptShiftAlt InputKey.F s          -> NextMode (promptFindChar promptType s LeftToCharState    )
    | OptShiftAlt InputKey.T s          -> NextMode (promptFindChar promptType s LeftUntilCharState )
    | OptShift    InputKey.F s          -> NextMode (promptFindChar promptType s RightToCharState   )
    | OptShift    InputKey.T s          -> NextMode (promptFindChar promptType s RightUntilCharState)

    | NoModif     InputKey.R            -> NextMode (PromptNormalMode (promptType, PromptFillWithCharState))

    | NoModif     InputKey.Apostrophe   -> NextMode (promptSelectRegister promptType false)
    | NoModif     InputKey.Quotation    -> NextMode (promptSelectRegister promptType true )

    | Alt         InputKey.Z            -> textArea.SwitchToPriSearch ()
                                           KeepMode

    | NoModif     InputKey.Z            -> textArea.ToggleSndSearch ()
                                           KeepMode

    | _ when PKD_NormalMain prompt key  -> KeepMode

    | _ when prompt.PKD_History key     -> KeepMode

    | _ when PKD_NormalMain_BeforeInsert prompt key
                                        -> NextMode (PromptInsertMode (promptType, PromptInsertMainState))

    | _                                 -> NoChange

let private dispatchPromptNormalRegister (prompt: Prompt) promptType key state =
    match state with

    | ToSelectRegisterState isUpper
     -> match key with
        | NoModif InputKey.Escape       -> NextMode (PromptNormalMode (promptType, PromptNormalMainState))

        | IsRegisterChar c              -> NextMode (promptSelectedRegister promptType isUpper c)

        | _                             -> NoChange

    | SelectedRegisterState (isUpper, c)
     -> match key with
        | NoModif InputKey.Escape       -> NextMode (PromptNormalMode (promptType, PromptNormalMainState))
        | NoModif InputKey.Backspace    -> NextMode (promptSelectRegister promptType isUpper)

        | _ when PKD_NormalRegister prompt key (SelectedRegister (isUpper, c))
                                        -> NextMode (PromptNormalMode (promptType, PromptNormalMainState))

        | _ when PKD_NormalRegister_BeforeInsert prompt key (SelectedRegister (isUpper, c))
                                        -> NextMode (PromptInsertMode (promptType, PromptInsertMainState))

        | _                             -> NoChange

let private dispatchPromptNormalFindChar (prompt: Prompt) promptType key isExtending state =
    match key with
    | NoModif InputKey.Escape           -> NextMode (PromptNormalMode (promptType, PromptNormalMainState))

    | CanBeInserted c                   -> PKD_NormalFindChar prompt c isExtending state
                                           NextMode (PromptNormalMode (promptType, PromptNormalMainState))

    | _                                 -> NoChange

let private dispatchPromptNormalFillWithChar (prompt: Prompt) promptType key =
    match key with
    | NoModif InputKey.Escape           -> NextMode (PromptNormalMode (promptType, PromptNormalMainState))

    | CanBeInserted c                   -> PKD_NormalFillWithChar prompt c
                                           NextMode (PromptNormalMode (promptType, PromptNormalMainState))

    | _                                 -> NoChange

let private dispatchPromptNormalGoTo (prompt: Prompt) promptType key isExtending =
    match key with
    | NoModif InputKey.Escape           -> NextMode (PromptNormalMode (promptType, PromptNormalMainState))

    | _ when PKD_NormalGoTo prompt key isExtending
                                        -> NextMode (PromptNormalMode (promptType, PromptNormalMainState))

    | _                                 -> NoChange

let private dispatchPromptInsertMain
    (userMessages: UserMessages)
    (textArea: TextArea) (prompt: Prompt) (registers: Registers)
    promptType key =

    match key with
    | Alt          InputKey.Q           -> prompt.ClearCompletions ()
                                           NextMode (PromptNormalMode (promptType, PromptNormalMainState))

    | OptShiftCtrl InputKey.R s         -> prompt.ClearCompletions ()
                                           NextMode (PromptInsertMode (promptType, (PromptInsertPasteState s)))

    | OptShift     InputKey.Escape s
        when not (prompt.IsInCompletion ())
                                        -> prompt.ClearCompletions ()
                                           leavePrompt prompt textArea promptType true s
                                           NextMode (NormalMode NormalMainState)

    | OptShift     InputKey.Enter s     -> let promptLine = charsToString prompt.Line
                                           let isCurrentFromHistory = prompt.IsCurrentFromHistory
                                           prompt.ClearCompletions ()
                                           leavePrompt prompt textArea promptType false s
                                           let toExit =
                                               executePrompt userMessages textArea registers promptType
                                                             promptLine isCurrentFromHistory s
                                           if toExit then Exit else NextMode (NormalMode NormalMainState)

    | _ when PKD_Insert prompt key      -> prompt.ClearCompletions ()
                                           KeepMode

    | _ when prompt.PKD_History key     -> prompt.ClearCompletions ()
                                           KeepMode

    | _ when prompt.PKD_Completion key  -> KeepMode

    | _                                 -> NoChange

let private dispatchPromptInsertPaste (prompt: Prompt) promptType key isUpper =
    match key with
    | NoModif InputKey.Escape           -> NextMode (PromptInsertMode (promptType, PromptInsertMainState))

    | CanBeInserted c                   -> PKD_InsertPaste prompt isUpper c
                                           NextMode (PromptInsertMode (promptType, PromptInsertMainState))

    | _                                 -> NoChange

/// Dispatches single key to textArea or prompt according to mode.
let dispatchKey userMessages textArea prompt registers mode key =
    match mode with
    | NormalMode NormalMainState
        -> dispatchNormalMain               userMessages textArea prompt registers key

    | NormalMode (CountState count)
        -> dispatchNormalCount              textArea registers key count

    | NormalMode (RegisterState (count, state))
        -> dispatchNormalRegister           textArea registers key count state

    | NormalMode (FindCharState (count, isExtending, state))
        -> dispatchNormalFindChar           textArea key count isExtending state

    | NormalMode FillWithCharState
        -> dispatchNormalFillWithChar       textArea key

    | NormalMode (GoToState isExtending)
        -> dispatchNormalGoTo               textArea key isExtending

    | NormalMode ViewState
        -> dispatchNormalView               textArea key

    | InsertMode InsertMainState
        -> dispatchInsertMain               textArea key

    | InsertMode (InsertPasteState isUpper)
        -> dispatchInsertPaste              textArea key isUpper

    | PromptNormalMode (promptType, PromptNormalMainState)
        -> dispatchPromptNormalMain         userMessages textArea prompt registers promptType key

    | PromptNormalMode (promptType, PromptRegisterState state)
        -> dispatchPromptNormalRegister     prompt promptType key state

    | PromptNormalMode (promptType, PromptFindCharState (isExtending, state))
        -> dispatchPromptNormalFindChar     prompt promptType key isExtending state

    | PromptNormalMode (promptType, PromptFillWithCharState)
        -> dispatchPromptNormalFillWithChar prompt promptType key

    | PromptNormalMode (promptType, PromptGoToState isExtending)
        -> dispatchPromptNormalGoTo         prompt promptType key isExtending
    
    | PromptInsertMode (promptType, PromptInsertMainState)
        -> dispatchPromptInsertMain         userMessages textArea prompt registers promptType key
    
    | PromptInsertMode (promptType, PromptInsertPasteState isUpper)
        -> dispatchPromptInsertPaste        prompt promptType key isUpper
