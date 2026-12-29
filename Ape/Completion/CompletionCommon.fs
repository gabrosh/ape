module CompletionCommon

open System

open CommandArgs
open CompletionUtils
open StringInCompl

// empty context
type CompletionContext = unit

type CompleteFun =
    // context -> argsMap -> onlyStartingWith -> stringInCompl
    //     -> completions
    CompletionContext -> ArgsMap -> bool -> StringInCompl
        -> Completion seq

/// Indicates that completion is not available for the command.
let complete_none: CompleteFun list =
    []

/// Returns a new sequence with strings containing commandInCompl (ignoring case), wrapped in Completed.
let keepCommandsContaining
    (onlyStartingWith: bool) (commandInCompl: string) (seq: string seq) : Completion seq =

    let result1 = seq |> Seq.filter (
        fun s -> (
            s.StartsWith (commandInCompl, StringComparison.OrdinalIgnoreCase)
        )
    )

    let result =
        if onlyStartingWith then
            result1
        else
            let result2 = seq |> Seq.filter (
                fun s -> (
                    s.Contains (commandInCompl, StringComparison.OrdinalIgnoreCase)
                    && not (
                        s.StartsWith (commandInCompl, StringComparison.OrdinalIgnoreCase)
                    )
                )
            )

            [result1; result2] |> Seq.concat

    result |> Seq.map Completed

/// Returns a new sequence with strings containing argInCompl.unescaped (ignoring case), adjusted and wrapped in Both.
let keepArgsContaining
    (onlyStartingWith: bool) (argInCompl: StringInCompl) (seq: string seq) : Completion seq =

    let result1 = seq |> Seq.filter (
        fun s -> (
            s.StartsWith (argInCompl.unescaped, StringComparison.OrdinalIgnoreCase)
        )
    )

    let result =
        if onlyStartingWith then
            result1
        else
            let result2 = seq |> Seq.filter (
                fun s -> (
                    s.Contains (argInCompl.unescaped, StringComparison.OrdinalIgnoreCase)
                    && not (
                        s.StartsWith (argInCompl.unescaped, StringComparison.OrdinalIgnoreCase)
                    )
                )
            )

            [result1; result2] |> Seq.concat

    result |> Seq.map (
        fun s -> Both (
            s, [| s |> adjustCompletedWithSuffix argInCompl.quoteType |]
        )
    )

/// Returns a new sequence with all strings, adjusted and wrapped in Both.
let private wrapInBoth (argInCompl: StringInCompl) (seq: string seq) =
    seq |> Seq.map (
        fun s -> Both (
            s, [| s |> adjustCompletedWithSuffix argInCompl.quoteType |]
        )
    )

/// Returns suggested encodings according to argInCompl.
let getSuggestedEncodings (onlyStartingWith: bool) (argInCompl: StringInCompl) =
    if argInCompl.unescaped.Length <> 0 then
        FileUtils.encodingsArray
        |> keepArgsContaining onlyStartingWith argInCompl
    else
        FileUtils.suggestedEncodings
        |> wrapInBoth argInCompl
