module TextAreaRenderer

open Common
open IMatchRanges
open PositionClassifier

type TextAreaRenderer (
    mySelections:  Selections.Selections,
    myMatchRanges: IMatchRanges,
    myDispatcher:  TextAreaDispatcher.TextAreaDispatcher
) =
    member _.GetDisplayRows displayPos =
        let endLine =
            myDispatcher.DisplayRenderer.GetLastDisplayedLine displayPos
        let mainCursor, cursors, selectionRanges =
            mySelections.GetSelectedRangesAndCursors displayPos.line endLine
        let matchRanges =
            myMatchRanges.GetInIntervalFromAllGroups displayPos.line endLine

        let classifier = PositionClassifier (
            mainCursor, cursors, selectionRanges, matchRanges
        )

        myDispatcher.DisplayRenderer.GetDisplayRows displayPos classifier
