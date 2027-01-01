module LineRendering

// types and functions used for rendering

type CursorPosForStatusArea = {
    selectionsCount: int
    line:            int
    char_:           int
    firstColumn:     int
    columnsCount:    int
}

/// Converts position to user position.
let posToUserPos x =
    x + 1

/// Converts user position to position.
let userPosToPos x =
    x - 1

/// Returns decimal width of given number (ignoring the sign).
let private getDecimalWidth (a: int) =
    if a = 0 then
        1
    else
        let mutable m = a
        let mutable n = 0

        while m <> 0 do
            n <- n + 1
            m <- m / 10

        n

/// Returns width of the "line indicator" column of the text area.
let getLineIndicatorWidth
    showLineNumbers wrapLines showLineWraps
    (lastLine: int) =

    if showLineNumbers then
        let lineNumber = posToUserPos lastLine
        (getDecimalWidth lineNumber) + 1
    elif wrapLines && showLineWraps then
        1 + 1
    else
        0

/// Returns "line number" string.
let getLineNumberString lineNumbersWidth (line: int) =
    let lineNumber = posToUserPos line
    let s = lineNumber.ToString () + " "
    s.PadLeft lineNumbersWidth

/// Returns "line wrap" string.
let getLineWrapString () =
    "│ "

/// Returns filling string for the "line indicator" column of the text area.
let getLineIndicatorFillString (lineNumbersWidth: int) =
    "".PadLeft lineNumbersWidth
