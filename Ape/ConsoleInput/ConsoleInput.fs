module ConsoleInput

open System
open System.Collections.Concurrent
open System.Threading

open ConsoleKeys
open ConsoleInterop_Common
open ConsoleInterop_Specific

let private windowSizePollingInterval = 100  // ms

/// ConsoleInput represents next input key, new console window size after
/// resizing the console window, a fatal exception or a non-fatal exception.

type ConsoleInput =
    | KeyboardInputRead    of Key
    | WindowSizeChanged    of WindowSize
    | FatalExceptionCaught of Exception
    | ExceptionCaught      of Exception

/// ConsoleInputSource provides ConsoleInput values.

type ConsoleInputSource () as this_ =
    let myWindowSizeLock     = Object ()
    let mutable myWindowSize = consoleInterop.GetConsoleWindowSize ()

    let mutable myUseKittyKeys = false  
    
    let myQueue = new BlockingCollection<ConsoleInput> ()

    let myInputKeyThread   = Thread this_.InputKeyWorker
    let myWindowSizeThread = Thread this_.WindowSizeWorker

    do
        myInputKeyThread.IsBackground <- true
        myInputKeyThread.Start ()

        myWindowSizeThread.IsBackground <- true
        myWindowSizeThread.Start ()

    /// Initializes the console.
    member _.Initialize useKittyKeys =
        if useKittyKeys then
            myUseKittyKeys <- KittyKeys.initialize ()            
        myUseKittyKeys

    /// Deinitializes the console.
    member _.Deinitialize () =
        if myUseKittyKeys then
            KittyKeys.deinitialize ()
            myUseKittyKeys <- false

    /// Returns the current size of the console window.
    member _.GetWindowSize () =
        let mutable lockWasTaken = false
        try
            Monitor.Enter (myWindowSizeLock, &lockWasTaken)
            myWindowSize
        finally
            if lockWasTaken then
                Monitor.Exit myWindowSizeLock

    /// Takes one ConsoleInput item from the internal queue.
    member _.TakeInput () =
        myQueue.Take ()

    member private _.InputKeyWorker () =
        while true do
            try
                let key =
                    if myUseKittyKeys then
                        KittyKeys.readKey ()
                    else
                        GenttyKeys.readKey ()

                if key <> CharNoModif '\x00' then
                    myQueue.Add (KeyboardInputRead key)
            with
                | :? ConsoleKeys.FatalException as ex ->
                    myQueue.Add (FatalExceptionCaught ex)
                | ex ->
                    myQueue.Add (ExceptionCaught ex)

    member private this.WindowSizeWorker () =
        while true do
            match this.GetWindowSizeIfChanged () with
            | Some windowSize ->
                myQueue.Add (WindowSizeChanged windowSize)
            | None ->
                ()

            Thread.Sleep windowSizePollingInterval

    member private _.GetWindowSizeIfChanged () =
        let windowSize = consoleInterop.GetConsoleWindowSize ()

        let mutable lockWasTaken = false
        try
            Monitor.Enter (myWindowSizeLock, &lockWasTaken)
            if windowSize = myWindowSize then
                None
            else
                myWindowSize <- windowSize
                Some myWindowSize
        finally
            if lockWasTaken then
                Monitor.Exit myWindowSizeLock
