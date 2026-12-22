module TextAreaDispatcher

open System

open Commands.InCommands
open Common
open Context
open DataTypes
open IMatchRanges
open UserMessages
open WrappedRef

open CommonPerformer
open ModifyingPerformer
open NoWrapLinesPerformer
open SelectionsPerformer
open TextRangesPerformer
open UndoRedoPerformer
open WrapLinesPerformer

let private castWrapLinesDepPerformer performer =
    performer :> ICommandsPerformer<WrapLinesDepCommand> ,
    performer :> IDisplayRenderer

let private getWrapLinesDepInterfaces
    (contextRef: IWrappedRef<AreaContext>) lines matchRanges =

    if contextRef.Value.wrapLines then
        castWrapLinesDepPerformer (new WrapLinesPerformer   (contextRef, lines, matchRanges))
    else
        castWrapLinesDepPerformer (new NoWrapLinesPerformer (contextRef, lines, matchRanges))

[<Sealed>]
type TextAreaDispatcher (
    myContextRef:    IWrappedRef<MainContext>,
    inUserMessages:  UserMessages,
    myLines:         Lines,
    inRegisters:     Registers.Registers,
    inSelections:    Selections.Selections,
    inSelsRegisters: SelectionsRegisters.SelectionsRegisters,
    inWantedColumns: Helpers.WantedColumns,
    myMatchRanges:   IMatchRanges,
    inUndoProvider:  UndoProvider.UndoProvider
) =
    let myAreaContextRef = WrappedRef (
        makeTextAreaContext myContextRef.Value (myMatchRanges.GetHighestOrigLine ())
    )

    let myCommonPerformer = new CommonPerformer (
        myAreaContextRef, inUserMessages, myLines, myMatchRanges
    )
    let myModifyingPerformer = new ModifyingPerformer (
        myAreaContextRef, myLines, inRegisters
    )
    let myTextRangesPerformer = new TextRangesPerformer (
        myAreaContextRef, myLines
    )
    let mySelectionsPerformer = SelectionsPerformer (
        inUserMessages, myLines, inSelections, inSelsRegisters, inUndoProvider
    )
    let myUndoRedoPerformer = UndoRedoPerformer (
        myLines, inSelections, inSelsRegisters, inWantedColumns, inUndoProvider
    )

    // Both fields hold reference to the same object.
    let mutable myWrapLinesDepPerformer, myDisplayRenderer =
        getWrapLinesDepInterfaces myAreaContextRef myLines myMatchRanges

    let handleContextChanged () =
        (myWrapLinesDepPerformer :?> IDisposable).Dispose ()
        myAreaContextRef.Value <-
            makeTextAreaContext myContextRef.Value (myMatchRanges.GetHighestOrigLine ())
        let a, b =
            getWrapLinesDepInterfaces myAreaContextRef myLines myMatchRanges

        myWrapLinesDepPerformer <- a
        myDisplayRenderer       <- b

    let myContextChangedDisposable =
        myContextRef.Subscribe handleContextChanged

    member _.CommonPerformer       = myCommonPerformer
    member _.ModifyingPerformer    = myModifyingPerformer
    member _.TextRangesPerformer   = myTextRangesPerformer
    member _.SelectionsPerformer   = mySelectionsPerformer
    member _.UndoRedoPerformer     = myUndoRedoPerformer
    member _.WrapLinesDepPerformer = myWrapLinesDepPerformer
    member _.DisplayRenderer       = myDisplayRenderer

    // main functionality

    member _.PerformCommand inState command =
        match command with
        | CommonCommand       x ->
            myCommonPerformer.PerformCommand inState x
        | WrapLinesDepCommand x ->
            myWrapLinesDepPerformer.PerformCommand inState x
        | _                     ->
            invalidOp ""

    member _.GetCharWantedColumns =
        myDisplayRenderer.GetCharWantedColumns

    member _.GetWantedColumnsActions command isSingleSelection =
        match command with
        | CommonCommand       x ->
            myCommonPerformer.GetWantedColumnsActions x isSingleSelection
        | WrapLinesDepCommand x ->
            myWrapLinesDepPerformer.GetWantedColumnsActions x isSingleSelection
        | _                     ->
            invalidOp ""

    member _.ApplyChangedLinesCountIfNeeded () =
        let lastLineNumber = myMatchRanges.GetHighestOrigLine ()

        if myAreaContextRef.Value.lastLineNumber <> lastLineNumber then
            myAreaContextRef.Value <-
                makeTextAreaContext myContextRef.Value lastLineNumber
            
    // IDisposable

    interface IDisposable with
        member _.Dispose () =
            myContextChangedDisposable.Dispose ()
            (myCommonPerformer       :>  IDisposable).Dispose ()
            (myModifyingPerformer    :>  IDisposable).Dispose ()
            (myTextRangesPerformer   :>  IDisposable).Dispose ()
            (myWrapLinesDepPerformer :?> IDisposable).Dispose ()
