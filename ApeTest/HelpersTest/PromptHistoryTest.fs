module PromptHistoryTest

open NUnit.Framework

open DataTypes
open PromptHistory

[<TestFixture>]
type PromptHistoryTest () =

    let myPart1 = "part1"
    let myPart2 = "part2"

    let myPartNone  = None
    let myPartSome1 = Some myPart1
    let myPartSome2 = Some myPart2

    let assertLines (expectedLines: string seq) (actualLines: Chars seq) =
        Assert.AreEqual (
            expectedLines |> Seq.map stringToChars, actualLines
        )

    // basic operations --------------------------------------------------------

    [<Test>]
    member _.GetPrevious_GetNext () =
        let history = PromptHistory ()

        Assert.IsFalse  history.IsCurrentFromHistory

        history.WhenLeaving myPartSome1 (stringToChars "a1") false false
        history.WhenLeaving myPartSome1 (stringToChars "x" ) false false
        history.WhenLeaving myPartSome2 (stringToChars "a2") false false
        history.WhenLeaving myPartSome2 (stringToChars "x" ) false false
        history.WhenLeaving myPartNone  (stringToChars "y" ) false false

        assertLines ["a1"; "x"            ] (history.ItemLinesWithPart myPart1)
        assertLines ["a2"; "x"            ] (history.ItemLinesWithPart myPart2)
        assertLines ["a1"; "a2"; "x" ; "y"] (history.ItemLines                )

        history.WhenEntering myPartSome1

        Assert.IsFalse  history.IsCurrentFromHistory

        Assert.AreEqual (Some (stringToChars "y" ), history.GetPrevious ())

        Assert.IsTrue   history.IsCurrentFromHistory

        Assert.AreEqual (Some (stringToChars "x" ), history.GetPrevious ())

        Assert.IsTrue   history.IsCurrentFromHistory

        Assert.AreEqual (Some (stringToChars "a2"), history.GetPrevious ())

        Assert.IsTrue   history.IsCurrentFromHistory

        Assert.AreEqual (Some (stringToChars "a1"), history.GetPrevious ())
        Assert.AreEqual (None                     , history.GetPrevious ())

        Assert.IsTrue   history.IsCurrentFromHistory

        Assert.AreEqual (Some (stringToChars "a2"), history.GetNext     ())

        Assert.IsTrue   history.IsCurrentFromHistory

        Assert.AreEqual (Some (stringToChars "x" ), history.GetNext     ())

        Assert.IsTrue   history.IsCurrentFromHistory

        Assert.AreEqual (Some (stringToChars "y" ), history.GetNext     ())

        Assert.IsTrue   history.IsCurrentFromHistory

        Assert.AreEqual (Some (Chars.Empty       ), history.GetNext     ())

        Assert.IsFalse  history.IsCurrentFromHistory

        Assert.AreEqual (None                     , history.GetNext     ())

        Assert.IsFalse  history.IsCurrentFromHistory

    [<Test>]
    member _.GetPreviousInPart_GetNextInPart () =
        let history = PromptHistory ()

        Assert.IsFalse  history.IsCurrentFromHistory

        history.WhenLeaving myPartSome1 (stringToChars "a1") false false
        history.WhenLeaving myPartSome1 (stringToChars "x" ) false false
        history.WhenLeaving myPartSome2 (stringToChars "a2") false false
        history.WhenLeaving myPartSome2 (stringToChars "x" ) false false
        history.WhenLeaving myPartNone  (stringToChars "y" ) false false

        assertLines ["a1"; "x"            ] (history.ItemLinesWithPart myPart1)
        assertLines ["a2"; "x"            ] (history.ItemLinesWithPart myPart2)
        assertLines ["a1"; "a2"; "x" ; "y"] (history.ItemLines                )

        history.WhenEntering myPartSome1

        Assert.IsFalse  history.IsCurrentFromHistory

        Assert.AreEqual (Some (stringToChars "y" ), history.GetPreviousInPart ())

        Assert.IsTrue   history.IsCurrentFromHistory

        Assert.AreEqual (Some (stringToChars "x" ), history.GetPreviousInPart ())

        Assert.IsTrue   history.IsCurrentFromHistory

        Assert.AreEqual (Some (stringToChars "a1"), history.GetPreviousInPart ())
        Assert.AreEqual (None                     , history.GetPreviousInPart ())

        Assert.IsTrue   history.IsCurrentFromHistory

        Assert.AreEqual (Some (stringToChars "x" ), history.GetNextInPart     ())

        Assert.IsTrue   history.IsCurrentFromHistory

        Assert.AreEqual (Some (stringToChars "y" ), history.GetNextInPart     ())

        Assert.IsTrue   history.IsCurrentFromHistory

        Assert.AreEqual (Some (Chars.Empty       ), history.GetNextInPart     ())

        Assert.IsFalse  history.IsCurrentFromHistory

        Assert.AreEqual (None                     , history.GetNextInPart     ())

        Assert.IsFalse  history.IsCurrentFromHistory

    // advanced operations, without overwrite, empty ---------------------------

    [<TestCase(false)>]
    [<TestCase(true )>]
    member _.WhenLeaving_NotOverwrite_Empty_NotHistoryLine isEscape =
        let history = PromptHistory ()

        history.WhenLeaving myPartNone (stringToChars "a") false false
        history.WhenLeaving myPartNone (stringToChars "b") false false
        history.WhenLeaving myPartNone (stringToChars "c") false false

        history.WhenLeaving myPartNone (stringToChars "" ) isEscape false

        assertLines ["a"; "b"; "c"] (history.ItemLines)

    [<TestCase(false)>]
    [<TestCase(true )>]
    member _.WhenLeaving_NotOverwrite_Empty_HistoryLine isEscape =
        let history = PromptHistory ()

        history.WhenLeaving myPartNone (stringToChars "a") false false
        history.WhenLeaving myPartNone (stringToChars "b") false false
        history.WhenLeaving myPartNone (stringToChars "c") false false

        history.GetPrevious () |> ignore
        history.GetPrevious () |> ignore
        history.WhenLeaving myPartNone (stringToChars "" ) isEscape false

        assertLines ["a"; "b"; "c"] (history.ItemLines)

    // advanced operations, without overwrite, not empty -----------------------

    [<TestCase(false)>]
    [<TestCase(true )>]
    member _.WhenLeaving_NotOverwrite_NotEmpty_NotHistoryLine isEscape =
        let history = PromptHistory ()

        history.WhenLeaving myPartNone (stringToChars "a") false false
        history.WhenLeaving myPartNone (stringToChars "b") false false
        history.WhenLeaving myPartNone (stringToChars "c") false false

        history.WhenLeaving myPartNone (stringToChars "x") isEscape false

        assertLines ["a"; "b"; "c"; "x"] (history.ItemLines)

        history.WhenLeaving myPartNone (stringToChars "a") isEscape false

        assertLines ["b"; "c"; "x"; "a"] (history.ItemLines)

    [<TestCase(false)>]
    [<TestCase(true )>]
    member _.WhenLeaving_NotOverwrite_NotEmpty_HistoryLine isEscape =
        let history = PromptHistory ()

        history.WhenLeaving myPartNone (stringToChars "a") false false
        history.WhenLeaving myPartNone (stringToChars "b") false false
        history.WhenLeaving myPartNone (stringToChars "c") false false

        history.GetPrevious () |> ignore
        history.GetPrevious () |> ignore
        history.WhenLeaving myPartNone (stringToChars "x") isEscape false

        assertLines ["a"; "b"; "c"; "x"] (history.ItemLines)

        history.GetPrevious () |> ignore
        history.GetPrevious () |> ignore
        history.WhenLeaving myPartNone (stringToChars "a") isEscape false

        assertLines ["b"; "c"; "x"; "a"] (history.ItemLines)

        history.GetPrevious () |> ignore
        history.GetPrevious () |> ignore
        history.WhenLeaving myPartNone (stringToChars "x") isEscape false

        assertLines
            (
                if not isEscape then
                    ["b"; "c"; "a"; "x"]
                else
                    ["b"; "c"; "x"; "a"]
            )
            history.ItemLines

    // advanced operations, with overwrite, empty ------------------------------

    [<TestCase(false)>]
    [<TestCase(true )>]
    member _.WhenLeaving_Overwrite_Empty_NotHistoryLine isEscape =
        let history = PromptHistory ()

        history.WhenLeaving myPartNone (stringToChars "a") false false
        history.WhenLeaving myPartNone (stringToChars "b") false false
        history.WhenLeaving myPartNone (stringToChars "c") false false

        history.WhenLeaving myPartNone (stringToChars "" ) isEscape true

        assertLines ["a"; "b"; "c"] (history.ItemLines)

    [<TestCase(false)>]
    [<TestCase(true )>]
    member _.WhenLeaving_Overwrite_Empty_HistoryLine isEscape =
        let history = PromptHistory ()

        history.WhenLeaving myPartNone (stringToChars "a") false false
        history.WhenLeaving myPartNone (stringToChars "b") false false
        history.WhenLeaving myPartNone (stringToChars "c") false false

        history.GetPrevious () |> ignore
        history.GetPrevious () |> ignore
        history.WhenLeaving myPartNone (stringToChars "" ) isEscape true

        assertLines ["a"; "c"] (history.ItemLines)

    // advanced operations, with overwrite, not empty --------------------------

    [<TestCase(false)>]
    [<TestCase(true )>]
    member _.WhenLeaving_Overwrite_NotEmpty_NotHistoryLine isEscape =
        let history = PromptHistory ()

        history.WhenLeaving myPartNone (stringToChars "a") false false
        history.WhenLeaving myPartNone (stringToChars "b") false false
        history.WhenLeaving myPartNone (stringToChars "c") false false

        history.WhenLeaving myPartNone (stringToChars "x") isEscape true

        assertLines ["a"; "b"; "c"; "x"] (history.ItemLines)

        history.WhenLeaving myPartNone (stringToChars "a") isEscape true

        assertLines ["b"; "c"; "x"; "a"] (history.ItemLines)

    [<TestCase(false)>]
    [<TestCase(true )>]
    member _.WhenLeaving_Overwrite_NotEmpty_HistoryLine isEscape =
        let history = PromptHistory ()

        history.WhenLeaving myPartNone (stringToChars "a") false false
        history.WhenLeaving myPartNone (stringToChars "b") false false
        history.WhenLeaving myPartNone (stringToChars "c") false false

        history.GetPrevious () |> ignore
        history.GetPrevious () |> ignore
        history.WhenLeaving myPartNone (stringToChars "x") isEscape true

        assertLines ["a"; "c"; "x"] (history.ItemLines)

        history.GetPrevious () |> ignore
        history.GetPrevious () |> ignore
        history.WhenLeaving myPartNone (stringToChars "a") isEscape true

        assertLines ["x"; "a"     ] (history.ItemLines)

        history.GetPrevious () |> ignore
        history.GetPrevious () |> ignore
        history.WhenLeaving myPartNone (stringToChars "x") isEscape true

        assertLines ["a"; "x"     ] (history.ItemLines)

    // advanced operations, history parts --------------------------------------

    [<Test>]
    member _.WhenLeaving_HistoryParts_WithoutNone () =
        let history = PromptHistory ()

        history.WhenLeaving myPartSome1 (stringToChars "a1") false false
        history.WhenLeaving myPartSome1 (stringToChars "b1") false false
        history.WhenLeaving myPartSome1 (stringToChars "x" ) false false
        history.WhenLeaving myPartSome1 (stringToChars "y" ) false false
        history.WhenLeaving myPartSome2 (stringToChars "a2") false false
        history.WhenLeaving myPartSome2 (stringToChars "x" ) false false
        history.WhenLeaving myPartSome2 (stringToChars "y" ) false false

        assertLines ["a1"; "b1"; "x" ; "y"             ] (history.ItemLinesWithPart myPart1)
        assertLines ["a2"; "x" ; "y"                   ] (history.ItemLinesWithPart myPart2)
        assertLines ["a1"; "b1"; "a2"; "x" ; "y"       ] (history.ItemLines                )

        history.WhenLeaving myPartSome1 (stringToChars "a1") false false

        assertLines ["b1"; "x" ; "y" ; "a1"            ] (history.ItemLinesWithPart myPart1)
        assertLines ["a2"; "x" ; "y"                   ] (history.ItemLinesWithPart myPart2)
        assertLines ["b1"; "a2"; "x" ; "y" ; "a1"      ] (history.ItemLines                )

        history.WhenLeaving myPartSome1 (stringToChars "y" ) false false

        assertLines ["b1"; "x" ; "a1"; "y"             ] (history.ItemLinesWithPart myPart1)
        assertLines ["a2"; "x" ; "y"                   ] (history.ItemLinesWithPart myPart2)
        assertLines ["b1"; "a2"; "x" ; "a1"; "y"       ] (history.ItemLines                )

        history.WhenLeaving myPartSome1 (stringToChars "c1") false false

        assertLines ["b1"; "x" ; "a1"; "y" ; "c1"      ] (history.ItemLinesWithPart myPart1)
        assertLines ["a2"; "x" ; "y"                   ] (history.ItemLinesWithPart myPart2)
        assertLines ["b1"; "a2"; "x" ; "a1"; "y" ; "c1"] (history.ItemLines                )

    [<Test>]
    member _.WhenLeaving_HistoryParts_WithNone () =
        let history = PromptHistory ()

        history.WhenLeaving myPartSome1 (stringToChars "a1") false false
        history.WhenLeaving myPartSome1 (stringToChars "b1") false false
        history.WhenLeaving myPartSome2 (stringToChars "a2") false false
        history.WhenLeaving myPartNone  (stringToChars "x" ) false false
        history.WhenLeaving myPartNone  (stringToChars "y" ) false false

        assertLines ["a1"; "b1"                        ] (history.ItemLinesWithPart myPart1)
        assertLines ["a2";                             ] (history.ItemLinesWithPart myPart2)
        assertLines ["a1"; "b1"; "a2"; "x" ; "y"       ] (history.ItemLines                )

        history.WhenLeaving myPartSome1 (stringToChars "a1") false false

        assertLines ["b1"; "a1"                        ] (history.ItemLinesWithPart myPart1)
        assertLines ["a2";                             ] (history.ItemLinesWithPart myPart2)
        assertLines ["b1"; "a2"; "x" ; "y" ; "a1"      ] (history.ItemLines                )

        history.WhenLeaving myPartSome1 (stringToChars "y" ) false false

        assertLines ["b1"; "a1"; "y"                   ] (history.ItemLinesWithPart myPart1)
        assertLines ["a2";                             ] (history.ItemLinesWithPart myPart2)
        assertLines ["b1"; "a2"; "x" ; "a1"; "y"       ] (history.ItemLines                )

        history.WhenLeaving myPartSome1 (stringToChars "c1") false false

        assertLines ["b1"; "a1"; "y" ; "c1"            ] (history.ItemLinesWithPart myPart1)
        assertLines ["a2";                             ] (history.ItemLinesWithPart myPart2)
        assertLines ["b1"; "a2"; "x" ; "a1"; "y" ; "c1"] (history.ItemLines                )

    [<Test>]
    member _.SetLines () =
        let history = PromptHistory ()

        history.WhenLeaving myPartSome1 (stringToChars "a1") false false
        history.WhenLeaving myPartSome1 (stringToChars "x" ) false false
        history.WhenLeaving myPartSome2 (stringToChars "a2") false false
        history.WhenLeaving myPartSome2 (stringToChars "x" ) false false
        history.WhenLeaving myPartNone  (stringToChars "y" ) false false

        assertLines ["a1"; "x"             ] (history.ItemLinesWithPart myPart1)
        assertLines ["a2"; "x"             ] (history.ItemLinesWithPart myPart2)
        assertLines ["a1"; "a2"; "x" ; "y" ] (history.ItemLines                )

        history.SetAll (
            ["x"; "y"; "z"; "a1"]
            |> Seq.map stringToChars
            |> Lines
        )

        assertLines ["x" ; "a1"            ] (history.ItemLinesWithPart myPart1)
        assertLines ["x" ;                 ] (history.ItemLinesWithPart myPart2)
        assertLines ["x" ; "y" ; "z" ; "a1"] (history.ItemLines                )
