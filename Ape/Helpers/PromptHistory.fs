module PromptHistory

open DataTypes

type HistoryPart = string

type HistoryItem = {
    parts: Set<HistoryPart>
    line:  Chars
}

let isItemGettable (historyPart: HistoryPart option) (itemParts: Set<HistoryPart>) =
    itemParts.Count = 0 || historyPart.IsNone ||
    (
        Set.contains historyPart.Value itemParts
    )

let rec getPreviousRec (historyPart: HistoryPart option) (items: ResizeArray<HistoryItem>) index =
    if index >= 0 then
        let item = items[index]
        if isItemGettable historyPart item.parts then
            Some (index, item.line)
        else
            getPreviousRec historyPart items (index - 1)
    else
        None

let rec getNextRec (historyPart: HistoryPart option) (items: ResizeArray<HistoryItem>) index =
    if index < items.Count then
        let item = items[index]
        if isItemGettable historyPart item.parts then
            Some (index, item.line)
        else
            getNextRec historyPart items (index + 1)
    elif index = items.Count then
        Some (index, Chars.Empty)
    else
        None

/// PromptHistory maintains history for one category of prompts.
/// The history itself is changed only when leaving the prompt.

type PromptHistory () =
    let myItems = ResizeArray<HistoryItem> ()

    let mutable myCurrent       = 0    
    let mutable myLastWriteTime = System.DateTime.MinValue 

    let mutable myHistoryPart   = None

    /// true if the current line comes from the history.
    member _.IsCurrentFromHistory =
        myCurrent < myItems.Count

    // only for testing purposes

    member _.ItemLines = myItems |> Seq.map _.line

    member _.ItemLinesWithPart (historyPart: HistoryPart) =
        myItems
        |> Seq.filter (
            fun item -> Set.contains historyPart item.parts
        )
        |> Seq.map _.line

    // time of the last write to the history 
    member _.LastWriteTime = myLastWriteTime

    /// To be called when entering the prompt.
    member this.WhenEntering (historyPart: HistoryPart option) =
        myHistoryPart <- historyPart

    /// To be called when leaving the prompt.
    /// If toOverwrite is true, it possibly removes current line from the history.
    /// Then if line is not empty, it adds line to the history.
    /// Finally, it sets the non-existing empty line after the end of the history
    /// as current line.
    member this.WhenLeaving
        (historyPart: HistoryPart option) (line: Chars) isEscape toOverwrite =

        let toOverwrite' = toOverwrite && myCurrent < myItems.Count

        let toModifyHistory =
            if toOverwrite' then
                true
            elif line.IsEmpty then
                false
            elif myCurrent = myItems.Count then
                true
            elif isEscape then
                myItems[myCurrent].line <> line
            else
                true

        if toModifyHistory then
            if toOverwrite' then
                this.ModifyOrRemoveOldItem historyPart
            if not line.IsEmpty then
                this.AddNewItem historyPart line
            this.UpdateLastWriteTime ()

        myCurrent <- myItems.Count

        myHistoryPart <- None

    member private _.ModifyOrRemoveOldItem (historyPart: HistoryPart option) =
        match historyPart with
        | Some part ->
            let parts = myItems[myCurrent].parts
            
            if parts.Count = 0 then
                // generic parts covering all historyPaths
                myItems.RemoveAt myCurrent
            elif Seq.contains part parts then                    
                if parts.Count = 1 then
                    // parts containing only the given historyPart
                    myItems.RemoveAt myCurrent
                else
                    // parts containing also other historyParts
                    myItems[myCurrent] <- {
                        myItems[myCurrent] with
                            parts = Set.remove part parts
                    }
        | None ->
            // no historyParts in this PromptHistory instance
            myItems.RemoveAt myCurrent
    
    member private _.AddNewItem (historyPart: HistoryPart option) (line: Chars) =
        let newParts = historyPart |> Option.toList |> Set

        let index = myItems.FindIndex (fun item -> item.line = line)

        let newParts' =
            if index <> - 1 then
                let item = myItems[index]
                myItems.RemoveAt index
                Set.union newParts item.parts
            else
                newParts

        myItems.Add { parts = newParts'; line  = line }

    /// Returns the previous line from the history.
    member this.GetPrevious () =
        match getPreviousRec None myItems (myCurrent - 1) with
        | Some (index, line) ->
            myCurrent <- index
            Some line
        | None -> None

    /// Returns the next line from the history.
    member this.GetNext () =
        match getNextRec None myItems (myCurrent + 1) with
        | Some (index, line) ->
            myCurrent <- index
            Some line
        | None -> None
            
    /// Returns the previous line from the history part.
    member this.GetPreviousInPart () =
        match getPreviousRec myHistoryPart myItems (myCurrent - 1) with
        | Some (index, line) ->
            myCurrent <- index
            Some line
        | None -> None

    /// Returns the next line from the history part.
    member this.GetNextInPart () =
        match getNextRec myHistoryPart myItems (myCurrent + 1) with
        | Some (index, line) ->
            myCurrent <- index
            Some line
        | None -> None
            
    /// Gets all lines from the history.
    member _.GetAll () =
        myItems |> Seq.map _.line |> Lines

    /// Sets all lines to the history.
    member this.SetAll (lines: Lines) =
        let itemsNew = 
            lines
            |> Seq.filter (fun line -> not line.IsEmpty)
            |> Seq.distinct
            |> Seq.map (
                fun line ->
                    let parts =
                        myItems
                        |> Seq.tryFind (fun item -> item.line = line)
                        |> Option.map _.parts
                        |> Option.defaultValue (Set [])
                    { parts = parts; line = line }
            )
            |> ResizeArray

        myItems.Clear ()        
        myItems.AddRange itemsNew
        
        this.UpdateLastWriteTime ()

        myCurrent <- myItems.Count

    member private _.UpdateLastWriteTime () =
        myLastWriteTime <- System.DateTime.Now
        