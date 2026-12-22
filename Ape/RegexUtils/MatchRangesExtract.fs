module MatchRangesExtract

open System.Collections.Generic

open BinarySearch
open DataTypes
open LineMatchClassifier
open MatchRanges
open Position
open RegexUtils
open TextRanges
open UserMessages

type ExtractState = {
    mutable lastRegex: string option
    mutable isCleared: bool
    mutable isSearchInExtract: bool
}

type ExtractStates = {
    states: ExtractState array
    parent: SearchStates
}
with
    member this.Item
        with get index       = this.states[index]
        and  set index value = this.states[index] <- value

    member this.ActiveState = this.states[this.parent.activeStateInd]
          
    member this.AreAllCleared =
        this.states[0].isCleared && this.states[1].isCleared

let ExtractStates_Default parent = {
    states = [|
        {
            lastRegex = None
            isCleared = true
            isSearchInExtract = false
        }
        {
            lastRegex = None
            isCleared = true
            isSearchInExtract = false
        }
    |]
    parent = parent
}

/// MatchRangesExtract adds the "extract" functionality to MatchRanges.

let private lineToExtractLine (lineExtractToLine: ResizeArray<int>) line =
    let result =
        findFirstEqOrGtInSortedArray (compareTo line) lineExtractToLine

    match result with
    | Some m -> m
    | _      -> lineExtractToLine.Count - 1

type MatchRangesExtract (
    myUserMessages: UserMessages,
    myLines:        Lines,
    myLinesExtract: Lines,
    inSearchStates: SearchStates
) as thisCtor =
    inherit MatchRanges (myUserMessages, myLines, inSearchStates)

    let myExtractStates = ExtractStates_Default inSearchStates

    /// Translates index in myLinesExtract to index in myLines.
    let myLineNumbers = ResizeArray<int> ()

    do
        thisCtor.Update ()

    new (
        inUserMessages: UserMessages, inLines: Lines, inLinesExtract: Lines
    ) =
        MatchRangesExtract (
            inUserMessages, inLines, inLinesExtract,
            SearchStates_Default ()
        )

    new (
        inUserMessages: UserMessages, inLines: Lines, inLinesExtract: Lines,
        inMatchRanges: MatchRanges
    ) =
        MatchRangesExtract (
            inUserMessages, inLines, inLinesExtract,
            inMatchRanges.SearchStates.Clone ()
        )

    // public properties

    member _.AreAllClearedExtract = myExtractStates.AreAllCleared

    member this.ExtractStatusChar =
        let isByPrimary   = not myExtractStates[0].isCleared
        let isBySecondary = not myExtractStates[1].isCleared
        
        match isByPrimary, isBySecondary with
        | true , true  -> 'B'
        | true , false -> '1'
        | false, true  -> '2'
        | false, false -> '.'

    // virtual

    override this.Search (regex: string) =
        match tryMakeRegexObject regex with
        | Ok regexObject ->
            myExtractStates.ActiveState.isSearchInExtract <- true

            this.SearchNormal this.SearchStates.ActiveState myLinesExtract regex regexObject
        | Error e ->
            myUserMessages.RegisterMessage (makeErrorMessage e)

    override this.ClearSearch () =
        myExtractStates.ActiveState.isSearchInExtract <- true

        this.ClearSearchNormal this.SearchStates.ActiveState
    
    override this.ReSearch () =
        myExtractStates.ActiveState.isSearchInExtract <- true

        this.ReSearchNormal this.SearchStates.ActiveState myLinesExtract
    
    override this.UpdateAfterChange () =
        let activeStates, inactiveStates = this.GetStates ()
        
        if not this.AreAllClearedExtract then
            this.HandleSearchesAndUpdate activeStates inactiveStates
        else
            this.ClearSearchAux (fst activeStates  )
            this.ClearSearchAux (fst inactiveStates)
            
            this.Update ()
            
            this.SearchAuxIfNotCleared (fst activeStates  ) myLinesExtract
            this.SearchAuxIfNotCleared (fst inactiveStates) myLinesExtract

    override this.ToOrigLine line =
        this.LineExtractToLine line

    override this.FromOrigLine line =
        this.LineToLineExtract line

    override this.GetHighestOrigLine () =
        this.LineExtractToLine (myLinesExtract.Count - 1)

    // extract

    /// Extracts lines from myLines according to given regex.
    member this.Extract (regex: string) =
        match tryMakeRegexObject regex with
        | Ok _regexObject ->
            let activeStates, inactiveStates = this.GetStates ()        
            let searchState, extractState = activeStates
            
            searchState.lastRegex <- Some regex
            searchState.isCleared <- false

            // (not isCleared) => (lastRegex <> None)
            extractState.lastRegex <- searchState.lastRegex
            extractState.isCleared <- false
            extractState.isSearchInExtract <- false
            
            this.HandleSearchesAndUpdate activeStates inactiveStates
        | Error e ->
            myUserMessages.RegisterMessage (makeErrorMessage e)
            
    /// Extracts lines from myLines according to the regex used in the last call to Search or Extract.
    member this.ReExtract () =
        let activeStates, inactiveStates = this.GetStates ()                
        let searchState, extractState = activeStates

        if not searchState.isCleared then        
            // (not isCleared) => (lastRegex <> None)
            extractState.lastRegex <- searchState.lastRegex
            extractState.isCleared <- false
            extractState.isSearchInExtract <- false
        else
            myUserMessages.RegisterMessage WARNING_NOTHING_TO_EXTRACT

        this.HandleSearchesAndUpdate activeStates inactiveStates

    /// Clears the extract and searches for the regex used in the last calls to Search or Extract.
    member this.ClearExtract () =
        let activeStates, inactiveStates = this.GetStates ()        
        let _searchState, extractState = activeStates

        extractState.isCleared <- true
                    
        this.HandleSearchesAndUpdate activeStates inactiveStates

    // auxiliary

    member private this.GetStates () :
        (SearchState * ExtractState) * (SearchState * ExtractState)
      =
        (
            this.SearchStates[this.SearchStates.activeStateInd],
            myExtractStates[this.SearchStates.activeStateInd]
        ),
        (
            this.SearchStates[this.SearchStates.inactiveStateInd],
            myExtractStates[this.SearchStates.inactiveStateInd]
        )

    member private this.HandleSearchesAndUpdate activeStates inactiveStates =             
        this.HandleSearchBeforeUpdate activeStates
        this.HandleSearchBeforeUpdate inactiveStates
        
        this.Update ()
        
        this.HandleSearchAfterUpdate activeStates
        this.HandleSearchAfterUpdate inactiveStates

    member private this.HandleSearchBeforeUpdate (searchState, extractState) =
        if not extractState.isCleared then
            // (not isCleared) => (lastRegex <> None)
            let regex = extractState.lastRegex |> Option.get

            this.SearchAux searchState myLines regex (makeRegexObject regex)
        else
            this.ClearSearchAux searchState
    
    member private this.HandleSearchAfterUpdate (searchState, extractState) =
        if extractState.isCleared || extractState.isSearchInExtract then
            if not searchState.isCleared then
                // (not isCleared) => (lastRegex <> None)
                let regex = searchState.lastRegex |> Option.get

                this.SearchAux searchState myLinesExtract regex (makeRegexObject regex)
            else
                this.ClearSearchAux searchState
                        
    member private this.Update () =
        if not this.AreAllClearedExtract && (
            this.GetMainGroupCountAux this.SearchStates[0] <> 0 ||
            this.GetMainGroupCountAux this.SearchStates[1] <> 0
        ) then
            this.UpdateForSomeMatches ()

            this.SearchStates[0].textRanges <-
                this.GetTextRangesForExtract this.SearchStates[0].textRanges
            this.SearchStates[1].textRanges <-
                this.GetTextRangesForExtract this.SearchStates[1].textRanges
        else
            this.UpdateForNoMatches ()

    member private this.UpdateForSomeMatches () =
        myLinesExtract.Clear ()
        myLineNumbers.Clear ()

        let matchRanges = this.GetAllFromAllGroups ()

        let classifier = LineMatchClassifier matchRanges

        for line, chars in myLines |> Seq.indexed do
            let lineClass = classifier.Classify line
            match lineClass with
            | LineMatch _ ->
                myLinesExtract.Add chars
                myLineNumbers.Add line
            | LineOther   ->
                ()

    member private this.UpdateForNoMatches () =
        myLinesExtract.Clear ()
        myLineNumbers.Clear ()

        myLinesExtract.AddLines myLines

    /// Gets TextRanges corresponding to myLinesExtract.
    member private this.GetTextRangesForExtract textRanges =
        let result = Dictionary<string, TextRanges> ()

        for item in textRanges do
            let name, textRanges = item.Key, item.Value
            let newTextRanges = TextRanges textRanges.Count
            result[name] <- newTextRanges

            for textRange in textRanges do
                newTextRanges.Add (this.TransformTextRange textRange)

        result

    member private this.TransformTextRange textRange =
        {
            first = {
                line = this.LineToLineExtract textRange.first.line
                char = textRange.first.char
            }
            last  = {
                line = this.LineToLineExtract textRange.last.line
                char = textRange.last.char
            }
        }

    member _.LineExtractToLine line =
        if myLineNumbers.Count <> 0 then
            myLineNumbers[line]
        else
            line

    member _.LineToLineExtract line =
        if myLineNumbers.Count <> 0 then
            lineToExtractLine myLineNumbers line
        else
            line
