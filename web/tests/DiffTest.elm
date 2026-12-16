module DiffTest exposing (suite)

import Array
import Diff exposing (DiffLine(..), diffLines, newLines, splitLines)
import Expect
import Fuzz exposing (Fuzzer)
import Test exposing (Test, describe, fuzz2, test)


reconstructOld : List DiffLine -> List String
reconstructOld lines =
    List.filterMap
        (\line ->
            case line of
                Context _ _ txt ->
                    Just txt

                Removed _ txt ->
                    Just txt

                Added _ _ ->
                    Nothing
        )
        lines


reconstructNew : List DiffLine -> List String
reconstructNew lines =
    List.filterMap
        (\line ->
            case line of
                Context _ _ txt ->
                    Just txt

                Removed _ _ ->
                    Nothing

                Added _ txt ->
                    Just txt
        )
        lines


oldNumbersSequential : List DiffLine -> Bool
oldNumbersSequential lines =
    let
        nums =
            List.filterMap Diff.oldLineNum lines
    in
    nums == List.range 1 (List.length nums)


newNumbersSequential : List DiffLine -> Bool
newNumbersSequential lines =
    let
        nums =
            List.filterMap Diff.newLineNum lines
    in
    nums == List.range 1 (List.length nums)


textBufferFuzzer : Fuzzer String
textBufferFuzzer =
    let
        lineFuzzer =
            Fuzz.oneOfValues [ "alpha", "beta", "gamma", "delta", "", "  indented" ]
    in
    Fuzz.listOfLengthBetween 0 25 lineFuzzer
        |> Fuzz.map (String.join "\n")


suite : Test
suite =
    describe "Diff"
        [ test "identical content produces only context lines" <|
            \_ ->
                diffLines "a\nb\nc" "a\nb\nc"
                    |> Expect.equal
                        [ Context 1 1 "a"
                        , Context 2 2 "b"
                        , Context 3 3 "c"
                        ]
        , test "single line replacement tracks old and new line numbers" <|
            \_ ->
                diffLines "one\ntwo\nthree" "one\nTWO\nthree"
                    |> Expect.equal
                        [ Context 1 1 "one"
                        , Removed 2 "two"
                        , Added 2 "TWO"
                        , Context 3 3 "three"
                        ]
        , test "insertion shifts downstream newLine numbers" <|
            \_ ->
                diffLines "first\nlast" "first\nmid1\nmid2\nlast"
                    |> Expect.equal
                        [ Context 1 1 "first"
                        , Added 2 "mid1"
                        , Added 3 "mid2"
                        , Context 2 4 "last"
                        ]
        , test "trailing newline does not add a phantom blank line" <|
            \_ ->
                diffLines "a\nb\n" "a\nb"
                    |> Expect.equal
                        [ Context 1 1 "a"
                        , Context 2 2 "b"
                        ]
        , test "CRLF is normalized cleanly" <|
            \_ ->
                diffLines "a\u{000D}\nb\u{000D}\n" "a\nb\n"
                    |> Expect.equal
                        [ Context 1 1 "a"
                        , Context 2 2 "b"
                        ]
        , test "empty inputs produce empty list" <|
            \_ ->
                diffLines "" ""
                    |> Expect.equal []
        , test "newLines produces 1-based lines without trailing blank" <|
            \_ ->
                newLines "alpha\nbeta\n"
                    |> Expect.equal
                        [ Context 1 1 "alpha"
                        , Context 2 2 "beta"
                        ]
        , test "handles 2000-line file with edits near top and bottom quickly" <|
            \_ ->
                let
                    baseLines =
                        List.range 1 2000 |> List.map (\n -> "line " ++ String.fromInt n)

                    editedLines =
                        baseLines
                            |> List.indexedMap
                                (\idx txt ->
                                    if idx == 5 then
                                        "EDITED TOP"

                                    else if idx == 1994 then
                                        "EDITED BOTTOM"

                                    else
                                        txt
                                )

                    diff =
                        diffLines (String.join "\n" baseLines) (String.join "\n" editedLines)
                in
                Expect.all
                    [ \d -> Expect.equal (Array.toList (splitLines (String.join "\n" baseLines))) (reconstructOld d)
                    , \d -> Expect.equal (Array.toList (splitLines (String.join "\n" editedLines))) (reconstructNew d)
                    , \d -> Expect.equal True (oldNumbersSequential d)
                    , \d -> Expect.equal True (newNumbersSequential d)
                    ]
                    diff
        , test "short-circuits fallback quickly when length delta exceeds edit cap with shared prefix and suffix" <|
            \_ ->
                let
                    before =
                        "header\nold-only\nfooter"

                    after =
                        ("header" :: (List.range 1 2000 |> List.map (\n -> "new-" ++ String.fromInt n)) ++ [ "footer" ])
                            |> String.join "\n"

                    diff =
                        diffLines before after
                in
                Expect.all
                    [ \d -> Expect.equal (Array.toList (splitLines before)) (reconstructOld d)
                    , \d -> Expect.equal (Array.toList (splitLines after)) (reconstructNew d)
                    , \d -> Expect.equal True (oldNumbersSequential d)
                    , \d -> Expect.equal True (newNumbersSequential d)
                    ]
                    diff
        , fuzz2 textBufferFuzzer textBufferFuzzer "diff always reproduces both inputs with sequential line numbers" <|
            \before after ->
                let
                    diff =
                        diffLines before after
                in
                Expect.all
                    [ \d -> Expect.equal (Array.toList (splitLines before)) (reconstructOld d)
                    , \d -> Expect.equal (Array.toList (splitLines after)) (reconstructNew d)
                    , \d -> Expect.equal True (oldNumbersSequential d)
                    , \d -> Expect.equal True (newNumbersSequential d)
                    ]
                    diff
        ]
