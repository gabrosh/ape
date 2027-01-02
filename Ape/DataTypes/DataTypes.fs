module DataTypes

open System
open System.Collections.Immutable

/// base class of all custom exceptions
type ApeCustomException (message: string) =
    inherit Exception(message)

type Chars = Lines.Chars
type Lines = Lines.Lines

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

[<Struct>]
type RegisterSelection =
    | DefaultRegister
    | SelectedRegister of isUpper: bool * c: char
