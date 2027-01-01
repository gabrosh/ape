module CharRendering

// frequently used characters' definitions

let charAfterEOL = ' '
let charAfterEOF = '~'

// types and functions used for rendering

[<Struct>]
type CharOption =
    | Char of char
    | EOL
    | NoChar

[<Struct>]
type DisplayChar = {
    c:      char
    colors: ColorSchemes.CharColors
}

/// Returns number of spaces for filling a <tab> starting at column.
let getTabSpaces tabStop column =
    tabStop - column % tabStop

/// Returns character to be displayed for given cOpt.
let getCharToDisplay cOpt =
    match cOpt with
    | Char c when c = Utils.charTab -> Utils.charSpace
    | Char c                        -> c
    | EOL                           -> charAfterEOL
    | NoChar                        -> charAfterEOL

/// Returns colors for normal characters of line in or after linesCount.
let getNormalColors (colorScheme: ColorSchemes.Scheme) line linesCount =
    if line < linesCount then
        colorScheme.normal
    else
        colorScheme.lineAfterEof

/// Returns the main cursor color corresponding to given cOpt.
let getMainCursorColors (colorScheme: ColorSchemes.Scheme) cOpt =
    match cOpt with
    | EOL -> colorScheme.mainCursorAtEol
    | _   -> colorScheme.mainCursor

/// Returns non-main cursor color corresponding to given cOpt.
let getNonMainCursorColors (colorScheme: ColorSchemes.Scheme) cOpt =
    match cOpt with
    | EOL -> colorScheme.nonMainCursorAtEol
    | _   -> colorScheme.nonMainCursor
