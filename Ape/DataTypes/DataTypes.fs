module DataTypes

open System
open System.Collections.Immutable

open ColorSchemes

// custom exceptions

type RegexMatchTimeoutException (message: string) =
    inherit Exception(message)

/// int type supplement for accessing int's static members.
type IntType = int

type Chars = Lines.Chars
type Lines = Lines.Lines

/// Converts position to user position.
let posToUserPos x =
    x + 1

/// Converts user position to position.
let userPosToPos x =
    x - 1

/// Converts string to Chars.
let stringToChars (s: string) : Chars =
    ImmutableArray.Create<char> (s.AsSpan ())

/// Converts single char to Chars.
let charToChars (c: char) : Chars =
    ImmutableArray.Create<char> c

/// Converts Chars to string.
let charsToString (chars: Chars) =
    chars.AsSpan().ToString()

/// Returns true if lines contains only a single empty line.
let isSingleEmptyLine (lines: Lines) =
    lines.Count = 1 && lines[0].IsEmpty

/// Returns true if the last line of given lines is empty.
let hasLastEmptyLine (lines: Lines) =
    lines[lines.Count - 1].IsEmpty

/// Removes the last line of given lines.
let trimLastLine (lines: Lines) =
    let itemsCount = lines.Count - 1
    Lines (lines |> Seq.take itemsCount, itemsCount)

/// Removes the last line of given lines if it is empty.
let trimLastEmptyLine (lines: Lines) =
    if hasLastEmptyLine lines then
        trimLastLine lines
    else
        lines

/// Returns width of the "line indicator" column of the text area.
let getLineIndicatorWidthAux
    showLineNumbers wrapLines showLineWraps
    (lastLine: int) =

    if showLineNumbers then
        let lineNumber = posToUserPos lastLine
        (Utils.getDecimalWidth lineNumber) + 1
    elif wrapLines && showLineWraps then
        1 + 1
    else
        0

/// Returns "line number" string.
let getLineNumberStringAux lineNumbersWidth (line: int) =
    let lineNumber = posToUserPos line
    let s = lineNumber.ToString () + " "
    s.PadLeft lineNumbersWidth

/// Returns "line wrap" string.
let getLineWrapStringAux () =
    "│ "

/// Returns filling string for the "line indicator" column of the text area.
let getLineIndicatorFillStringAux (lineNumbersWidth: int) =
    "".PadLeft lineNumbersWidth

[<Struct>]
type CharOption =
    | Char of char
    | EOL
    | NoChar

[<Struct>]
type DisplayChar = {
    c:      char
    colors: CharColors
}

type CursorPosForStatusArea = {
    selectionsCount: int
    line:            int
    char_:           int
    firstColumn:     int
    columnsCount:    int
}

[<Struct>]
type RegisterSelection =
    | DefaultRegister
    | SelectedRegister of isUpper: bool * c: char
