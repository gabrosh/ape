module CompletionBasic

open System

open CommandArgs
open Common
open CompletionCommon
open CompletionUtils
open ExecutionCommon
open FilePathUtils
open StringInCompl

let private getPattern (unescaped: string) =
    let toComplete = handleHomePrefix unescaped

    let fileName = IO.Path.GetFileName toComplete

    if fileName.Contains "*" || fileName.Contains "?" then
        toComplete
    else
        toComplete + "*"

let private getPathForEnumerate (dirName: string) (dirNameIsEmpty: bool) =
    if dirNameIsEmpty then
        "."
    else
        dirName

let private transformEnumerateEntry (dirNameIsEmpty: bool) (entry: string) =
    if dirNameIsEmpty then
        entry.Substring 2
    else
        entry

let private adjustFilePaths
    (quoteType: QuoteType) (firstWithoutSuffix: bool) (filePaths: string array) =
    
    let boundary = if firstWithoutSuffix then 1 else 0
    
    filePaths
    |> Seq.indexed
    |> Seq.map (fun (i, s) ->
        if i < boundary then
            adjustCompletedWithoutSuffix quoteType s
        else
            adjustCompletedWithSuffix quoteType s
    )
    |> Seq.toArray

/// Returns the filePath completion taking into account all files and directories
/// matching given pattern.
let private getRealFilePathCompletions (argInCompl: StringInCompl) =
    let unescaped = argInCompl.unescaped
    let quoteType = argInCompl.quoteType

    let pattern = getPattern unescaped

    let dirName = IO.Path.GetDirectoryName pattern
    let dirNameIsEmpty = (dirName = "")

    let path = getPathForEnumerate dirName dirNameIsEmpty
    let searchPattern = IO.Path.GetFileName pattern

    try
        let filePaths =
            IO.Directory.EnumerateFileSystemEntries (path, searchPattern)
            |> Seq.map (transformEnumerateEntry dirNameIsEmpty)
            |> Seq.toArray
            |> Array.sort

        let n = filePaths.Length

        if n = 0 then
            seq { ForList "#filePath" }
        elif n = 1 then
            let completed = filePaths |> adjustFilePaths quoteType false
            seq { Both ($"#filePath:{n}", completed) }
        else
            let commonPrefix = getCommonPrefix filePaths

            if equalsWithOsCaseSensitiveness commonPrefix unescaped ||
               equalsWithOsCaseSensitiveness commonPrefix filePaths[0]
            then
                let completed = filePaths |> adjustFilePaths quoteType false
                seq { Both ($"#filePath:{n}", completed) }
            else
                let filePaths = Array.append [| commonPrefix |] filePaths
                let completed = filePaths |> adjustFilePaths quoteType true
                seq { Both ($"#filePath:+{n}", completed) }
    with
        | :? IO.IOException                         // could not find a part of the path
        | :? System.UnauthorizedAccessException ->  // access to the path is denied
            seq { ForList "#filePath" }

let private getVirtualFilePathCompletions (argInCompl: StringInCompl) =
    let unescaped = argInCompl.unescaped
    let quoteType = argInCompl.quoteType

    let virtualFilePaths = [|
        RegexHistoryFileName
        CommandHistoryFileName
    |]
    
    let filePaths =
        virtualFilePaths
        |> Seq.filter (fun s -> s.StartsWith unescaped)
        |> Seq.toArray
        |> Array.sort
    
    let n = filePaths.Length
            
    if n = 0 then
        seq { ForList "#filePath" }
    elif n = 1 then
        let completed = filePaths |> adjustFilePaths quoteType false
        seq { Both ($"#filePath:{n}", completed) }
    else
        let commonPrefix = getCommonPrefix filePaths

        if equalsCaseSensitive commonPrefix unescaped ||
           equalsCaseSensitive commonPrefix filePaths[0]
        then
            let completed = filePaths |> adjustFilePaths quoteType false
            seq { Both ($"#filePath:{n}", completed) }
        else
            let filePaths = Array.append [| commonPrefix |] filePaths
            let completed = filePaths |> adjustFilePaths quoteType true
            seq { Both ($"#filePath:+{n}", completed) }
   
let private getFilePathCompletions (argInCompl: StringInCompl) =
    if argInCompl.unescaped.StartsWith "<" then
        getVirtualFilePathCompletions argInCompl
    else
        getRealFilePathCompletions argInCompl

// execCfg

let complete_execCfg_cfgName
    _context (_argsMap: ArgsMap) (onlyStartingWith: bool) (argInCompl: StringInCompl) =

    IO.Directory.EnumerateFiles (
        cfgFilesDir, "*" + cfgFileExt
    )
    |> Seq.map (
        fun filePath -> IO.Path.GetFileNameWithoutExtension filePath
    )
    |> keepArgsContaining onlyStartingWith argInCompl

let complete_execCfg: CompleteFun list = [
    complete_execCfg_cfgName
]

// write, write!

let complete_writeAux_filePath
    _context (_argsMap: ArgsMap) (_onlyStartingWith: bool) (argInCompl: StringInCompl) =

    getFilePathCompletions argInCompl

let complete_writeAux: CompleteFun list = [
    complete_writeAux_filePath
]

let complete_write     = complete_writeAux
let complete_writeBang = complete_writeAux

// edit, edit!, view, view!, extract, extract!

let check_editView (argsMap: ArgsMap) =
    let strictEncoding = argsMap["strictEncoding"]
    let encoding       = argsMap["encoding"      ]

    let has0 = strictEncoding |> Option.map ValueParsing.parseBool
    let has1 = encoding       |> Option.map ValueParsing.parseEncoding

    match has0, has1 with
    | Some (Error _), _
    | _, Some (Error _)
        -> false
    | _
        -> true

let complete_editViewExtract_strictEncoding
    _context (argsMap: ArgsMap) (onlyStartingWith: bool) (argInCompl: StringInCompl) =

    if check_editView argsMap then
        seq { "false"; "true" }
        |> keepArgsContaining onlyStartingWith argInCompl
    else
        noCompletions

let complete_editViewExtract_encoding
    _context (argsMap: ArgsMap) (onlyStartingWith: bool) (argInCompl: StringInCompl) =

    if check_editView argsMap then
        getSuggestedEncodings onlyStartingWith argInCompl
    else
        noCompletions

let complete_editViewExtract_filePath
    _context (argsMap: ArgsMap) (_onlyStartingWith: bool) (argInCompl: StringInCompl) =

    if check_editView argsMap then
        getFilePathCompletions argInCompl
    else
        noCompletions

let complete_editViewExtract: CompleteFun list = [
    complete_editViewExtract_strictEncoding
    complete_editViewExtract_encoding
    complete_editViewExtract_filePath
]

let complete_edit        = complete_editViewExtract
let complete_editBang    = complete_editViewExtract
let complete_view        = complete_editViewExtract
let complete_viewBang    = complete_editViewExtract
let complete_extract     = complete_editViewExtract
let complete_extractBang = complete_editViewExtract

// bufferName

let complete_bufferName_bufferName
    _context (_argsMap: ArgsMap) (_onlyStartingWith: bool) (_argInCompl: StringInCompl) =

    seq { ForList "#bufferName" }

let complete_bufferName: CompleteFun list = [
    complete_bufferName_bufferName
]
