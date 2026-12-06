module PromptHistoryTest

open NUnit.Framework

open DataTypes
open PromptHistory

[<TestFixture>]
type PromptHistoryTest () =

    let myHistoryPart = None

    // basic operations, without overwrite -------------------------------------

    [<Test>]
    member _.GetPrevious_GetNext () =
        let history = PromptHistory ()

        Assert.IsFalse  history.IsCurrentFromHistory

        history.WhenLeaving myHistoryPart (stringToChars "a") false false
        history.WhenLeaving myHistoryPart (stringToChars "b") false false

        Assert.AreEqual (
            [
                stringToChars "a"
                stringToChars "b"
            ],
            history.ItemLines
        )

        Assert.IsFalse  history.IsCurrentFromHistory

        Assert.AreEqual (Some (stringToChars "b"), history.GetPrevious ())

        Assert.IsTrue   history.IsCurrentFromHistory

        Assert.AreEqual (Some (stringToChars "a"), history.GetPrevious ())
        Assert.AreEqual (None                    , history.GetPrevious ())

        Assert.IsTrue   history.IsCurrentFromHistory

        Assert.AreEqual (Some (stringToChars "b"), history.GetNext     ())

        Assert.IsTrue   history.IsCurrentFromHistory

        Assert.AreEqual (Some (Chars.Empty      ), history.GetNext     ())

        Assert.IsFalse  history.IsCurrentFromHistory

        Assert.AreEqual (None                    , history.GetNext     ())

        Assert.IsFalse  history.IsCurrentFromHistory

    // advanced operations, without overwrite ----------------------------------

    [<Test>]
    member _.WhenLeaving_NoOperation_NotHistoryLine () =
        let history = PromptHistory ()

        history.WhenLeaving myHistoryPart (stringToChars "a") false false
        history.WhenLeaving myHistoryPart (stringToChars "b") false false
        history.WhenLeaving myHistoryPart (stringToChars "c") false false

        history.WhenLeaving myHistoryPart (stringToChars "" ) false false

        Assert.AreEqual (
            [
                stringToChars "a"
                stringToChars "b"
                stringToChars "c"
            ],
            history.ItemLines
        )

    [<Test>]
    member _.WhenLeaving_NoOperation_HistoryLine () =
        let history = PromptHistory ()

        history.WhenLeaving myHistoryPart (stringToChars "a") false false
        history.WhenLeaving myHistoryPart (stringToChars "b") false false
        history.WhenLeaving myHistoryPart (stringToChars "c") false false

        history.GetPrevious () |> ignore
        history.GetPrevious () |> ignore
        history.WhenLeaving myHistoryPart (stringToChars "" ) false false

        Assert.AreEqual (
            [
                stringToChars "a"
                stringToChars "b"
                stringToChars "c"
            ],
            history.ItemLines
        )

    [<Test>]
    member _.WhenLeaving_Add_NotHistoryLine () =
        let history = PromptHistory ()

        history.WhenLeaving myHistoryPart (stringToChars "a") false false
        history.WhenLeaving myHistoryPart (stringToChars "b") false false
        history.WhenLeaving myHistoryPart (stringToChars "c") false false

        history.WhenLeaving myHistoryPart (stringToChars "x") false false

        Assert.AreEqual (
            [
                stringToChars "a"
                stringToChars "b"
                stringToChars "c"
                stringToChars "x"
            ],
            history.ItemLines
        )

    [<Test>]
    member _.WhenLeaving_Add_NotHistoryLine_RemoveDuplicates () =
        let history = PromptHistory ()

        history.WhenLeaving myHistoryPart (stringToChars "a") false false
        history.WhenLeaving myHistoryPart (stringToChars "b") false false
        history.WhenLeaving myHistoryPart (stringToChars "c") false false

        history.WhenLeaving myHistoryPart (stringToChars "a") false false

        Assert.AreEqual (
            [
                stringToChars "b"
                stringToChars "c"
                stringToChars "a"
            ],
            history.ItemLines
        )

    [<Test>]
    member _.WhenLeaving_Add_HistoryLine () =
        let history = PromptHistory ()

        history.WhenLeaving myHistoryPart (stringToChars "a") false false
        history.WhenLeaving myHistoryPart (stringToChars "b") false false
        history.WhenLeaving myHistoryPart (stringToChars "c") false false

        history.GetPrevious () |> ignore
        history.GetPrevious () |> ignore
        history.WhenLeaving myHistoryPart (stringToChars "x") false false

        Assert.AreEqual (
            [
                stringToChars "a"
                stringToChars "b"
                stringToChars "c"
                stringToChars "x"
            ],
            history.ItemLines
        )

    [<Test>]
    member _.WhenLeaving_Add_HistoryLine_RemoveDuplicates () =
        let history = PromptHistory ()

        history.WhenLeaving myHistoryPart (stringToChars "a") false false
        history.WhenLeaving myHistoryPart (stringToChars "b") false false
        history.WhenLeaving myHistoryPart (stringToChars "c") false false

        history.GetPrevious () |> ignore
        history.GetPrevious () |> ignore
        history.WhenLeaving myHistoryPart (stringToChars "a") false false

        Assert.AreEqual (
            [
                stringToChars "b"
                stringToChars "c"
                stringToChars "a"
            ],
            history.ItemLines
        )

    // advanced operations, with overwrite -------------------------------------

    [<Test>]
    member _.WhenLeaving_Remove_NotHistoryLine () =
        let history = PromptHistory ()

        history.WhenLeaving myHistoryPart (stringToChars "a") false false
        history.WhenLeaving myHistoryPart (stringToChars "b") false false
        history.WhenLeaving myHistoryPart (stringToChars "c") false false

        history.WhenLeaving myHistoryPart (stringToChars "" ) false true

        Assert.AreEqual (
            [
                stringToChars "a"
                stringToChars "b"
                stringToChars "c"
            ],
            history.ItemLines
        )

    [<Test>]
    member _.WhenLeaving_Remove_HistoryLine () =
        let history = PromptHistory ()

        history.WhenLeaving myHistoryPart (stringToChars "a") false false
        history.WhenLeaving myHistoryPart (stringToChars "b") false false
        history.WhenLeaving myHistoryPart (stringToChars "c") false false

        history.GetPrevious () |> ignore
        history.GetPrevious () |> ignore
        history.WhenLeaving myHistoryPart (stringToChars "" ) false true

        Assert.AreEqual (
            [
                stringToChars "a"
                stringToChars "c"
            ],
            history.ItemLines
        )

    [<Test>]
    member _.WhenLeaving_Update_NotHistoryLine () =
        let history = PromptHistory ()

        history.WhenLeaving myHistoryPart (stringToChars "a") false false
        history.WhenLeaving myHistoryPart (stringToChars "b") false false
        history.WhenLeaving myHistoryPart (stringToChars "c") false false

        history.WhenLeaving myHistoryPart (stringToChars "x") false true

        Assert.AreEqual (
            [
                stringToChars "a"
                stringToChars "b"
                stringToChars "c"
                stringToChars "x"
            ],
            history.ItemLines
        )

    [<Test>]
    member _.WhenLeaving_Update_NotHistoryLine_RemoveDuplicates () =
        let history = PromptHistory ()

        history.WhenLeaving myHistoryPart (stringToChars "a") false false
        history.WhenLeaving myHistoryPart (stringToChars "b") false false
        history.WhenLeaving myHistoryPart (stringToChars "c") false false

        history.WhenLeaving myHistoryPart (stringToChars "a") false true

        Assert.AreEqual (
            [
                stringToChars "b"
                stringToChars "c"
                stringToChars "a"
            ],
            history.ItemLines
        )

    [<Test>]
    member _.WhenLeaving_Update_HistoryLine () =
        let history = PromptHistory ()

        history.WhenLeaving myHistoryPart (stringToChars "a") false false
        history.WhenLeaving myHistoryPart (stringToChars "b") false false
        history.WhenLeaving myHistoryPart (stringToChars "c") false false

        history.GetPrevious () |> ignore
        history.GetPrevious () |> ignore
        history.WhenLeaving myHistoryPart (stringToChars "x") false true

        Assert.AreEqual (
            [
                stringToChars "a"
                stringToChars "c"
                stringToChars "x"
            ],
            history.ItemLines
        )

    [<Test>]
    member _.WhenLeaving_Update_HistoryLine_RemoveDuplicates () =
        let history = PromptHistory ()

        history.WhenLeaving myHistoryPart (stringToChars "a") false false
        history.WhenLeaving myHistoryPart (stringToChars "b") false false
        history.WhenLeaving myHistoryPart (stringToChars "c") false false

        history.GetPrevious () |> ignore
        history.GetPrevious () |> ignore
        history.WhenLeaving myHistoryPart (stringToChars "a") false true

        Assert.AreEqual (
            [
                stringToChars "c"
                stringToChars "a"
            ],
            history.ItemLines
        )
