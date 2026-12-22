module IMatchRanges

open TextRanges

type IMatchRanges =

    abstract member GetInIntervalFromAllGroups:
        startLine: int -> endLine: int
     -> (int * TextRanges) array

    abstract member GetMainGroupCount:
        unit
     -> int

    abstract member GetAllFromMainGroup:
        unit
     -> TextRanges

    abstract member ToOrigLine:
        int
     -> int

    abstract member FromOrigLine:
        int
     -> int

    abstract member GetHighestOrigLine:
        unit
     -> int

