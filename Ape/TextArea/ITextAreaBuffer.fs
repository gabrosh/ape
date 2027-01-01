module ITextAreaBuffer

open System

open CharRendering
open Commands.InCommands
open DataTypes
open LineRendering
open Selections

type ITextAreaBuffer =
    inherit IDisposable

    // properties

    abstract member FilePath: string
        with get, set

    abstract member BufferName: string
        with get, set

    abstract member Lines:                  Lines
    abstract member LinesForCompletion:     Lines
    abstract member Selections:             Selections
    abstract member IsReadOnly:             bool
    abstract member IsBufferChanged:        bool option
    abstract member IsDiskFileChanged:      bool option
    abstract member HasUndoToRegister:      bool
    abstract member HasUndoLinesToRegister: bool
    abstract member IsSndSearch:            bool
    abstract member StatusChar:             char    

    // commands

    abstract member PerformCommand:
        isNormalMode: bool -> isExtending: bool -> command: InCommand -> count: int
     -> unit

    // rendering

    abstract member GetDisplayRows:
        unit
     -> ResizeArray<ResizeArray<DisplayChar>>

    abstract member GetCursorPosForStatusArea:
        unit
     -> CursorPosForStatusArea

    // search matching

    abstract member SearchMatching:
        regex: string -> isForward: bool -> isExtending: bool
     -> unit

    abstract member ReSearchMatching:
        unit -> unit

    abstract member ClearSearchMatching:
        unit -> unit

    abstract member ExtractMatching:
        regex: string
     -> unit

    abstract member ReExtractMatching:
        unit -> unit

    abstract member ClearExtractMatching:
        unit -> unit

    abstract member SwitchToPriSearch:
        unit -> unit
    
    abstract member ToggleSndSearch:
        unit -> unit
    
    // Undo/Redo

    abstract member RegisterUndo:
        isStateVolatile: bool
     -> unit

    abstract member ClearIsLastUndoVolatile:
        unit -> unit

    abstract member UndoCorruptedState:
        unit -> unit

    // others

    abstract member Reload:
        encoding: string -> strictEncoding: bool
     -> Result<FileUtils.FileFormat * bool, string>

    abstract member WriteFile:
        filePath: string -> encoding: string -> fileFormat: FileUtils.FileFormat -> endWithNewLine: bool
     -> Result<unit, string>

    abstract member GetFirstChild:
        unit
     -> ITextAreaBuffer option
