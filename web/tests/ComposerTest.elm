module ComposerTest exposing (suite)

import Array
import Chunk exposing (EditOrigin(..))
import Dict
import Diff exposing (Side(..))
import Expect
import Session
import Session.Composer as Composer
import Session.Model as SessionModel exposing (Interaction(..))
import Session.Placement as Placement
import Session.Turn as Turn
import Set
import Test exposing (Test, describe, test)
import TestHelpers exposing (addLineNote, sampleSession)


suite : Test
suite =
    describe "Session.Composer & Placement"
        [ test "clicking gutter with non-empty draft preserves draft instead of wiping it" <|
            \_ ->
                let
                    ( s1, _ ) =
                        Composer.startDrag "c1" NewSide 1 False sampleSession

                    ( s2, _ ) =
                        Composer.endDrag s1

                    s3 =
                        Composer.setComposerDraft "Important unsaved draft" s2

                    ( s4, _ ) =
                        Composer.startDrag "c1" NewSide 2 False s3
                in
                case s4.interaction of
                    Composing comp ->
                        Expect.all
                            [ \_ -> Expect.equal "Important unsaved draft" comp.draft
                            , \_ -> Expect.equal True comp.draftGuardNotice
                            ]
                            ()

                    _ ->
                        Expect.fail "Expected Composing to remain active"
        , test "stale FinishCloseComposer token cannot close a newly opened composer" <|
            \_ ->
                let
                    ( s1, _ ) =
                        Composer.openChunkNote "c1" sampleSession

                    ( s2, maybeToken ) =
                        Composer.cancelComposer s1

                    token =
                        Maybe.withDefault 0 maybeToken

                    ( s3, _ ) =
                        Composer.openChunkNote "c1" s2

                    s4 =
                        Composer.finishCloseComposer token s3
                in
                case s4.interaction of
                    Composing _ ->
                        Expect.pass

                    _ ->
                        Expect.fail "Stale close token should not clear a new composer"
        , test "resolving a thread collapses it and reopening expands it" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Fix typo"

                    s2 =
                        Composer.toggleResolveThread "th-1" s1

                    s3 =
                        Composer.toggleResolveThread "th-1" s2

                    isResolved s =
                        s.threads |> List.head |> Maybe.map .resolved |> Maybe.withDefault False
                in
                Expect.all
                    [ \_ -> Expect.equal True (isResolved s2)
                    , \_ -> Expect.equal True (Set.member "th-1" s2.collapsedThreads)
                    , \_ -> Expect.equal False (isResolved s3)
                    , \_ -> Expect.equal False (Set.member "th-1" s3.collapsedThreads)
                    ]
                    ()
        , test "applyHighlights stores matching rev and ignores stale rev" <|
            \_ ->
                let
                    validHl =
                        { chunkId = "c1"
                        , rev = 0
                        , language = Just "typescript"
                        , oldLines = Array.fromList [ [ { cls = "tok-keyword", text = "const" } ] ]
                        , newLines = Array.fromList [ [ { cls = "tok-keyword", text = "const" } ] ]
                        }

                    staleHl =
                        { validHl | rev = 99 }

                    s1 =
                        Session.applyHighlights [ staleHl ] sampleSession

                    s2 =
                        Session.applyHighlights [ validHl ] s1
                in
                Expect.all
                    [ \_ -> Expect.equal Nothing (Dict.get "c1" s1.highlights)
                    , \_ -> Expect.equal (Just validHl) (Dict.get "c1" s2.highlights)
                    ]
                    ()
        , test "draft guard expands collapsed chunk holding active composer" <|
            \_ ->
                let
                    ( s1, _ ) =
                        Composer.openChunkNote "c1" sampleSession

                    s2 =
                        s1
                            |> Composer.setComposerDraft "Hidden draft"
                            |> Composer.toggleChunk "c1"

                    ( s3, _ ) =
                        Composer.startDrag "c1" NewSide 1 False s2
                in
                Expect.all
                    [ \_ -> Expect.equal True (Set.member "c1" s2.collapsedChunks)
                    , \_ -> Expect.equal False (Set.member "c1" s3.collapsedChunks)
                    ]
                    ()
        , test "applyChunkEdit rejects stale baseRev and edits during an active turn" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Busy check"

                    staleRes =
                        SessionModel.applyChunkEdit
                            { chunkId = "c1"
                            , baseRev = 99
                            , nextBase = Just "const a = 1;\nconst b = 2;\n"
                            , nextCurrent = "stale"
                            , origin = FromHuman
                            }
                            s1

                    sBusy =
                        case Turn.prepareTurn s1 of
                            Just prepared ->
                                s1 |> Turn.markTurnSending prepared |> Turn.confirmTurnSent

                            Nothing ->
                                s1

                    busyRes =
                        SessionModel.applyChunkEdit
                            { chunkId = "c1"
                            , baseRev = 0
                            , nextBase = Just "const a = 1;\nconst b = 2;\n"
                            , nextCurrent = "during turn"
                            , origin = FromHuman
                            }
                            sBusy
                in
                Expect.all
                    [ \_ ->
                        case staleRes of
                            Err _ ->
                                Expect.pass

                            Ok _ ->
                                Expect.fail "Expected stale baseRev to fail"
                    , \_ ->
                        case busyRes of
                            Err _ ->
                                Expect.pass

                            Ok _ ->
                                Expect.fail "Expected edit during active turn to fail"
                    ]
                    ()
        , test "detaching an active composer places it in topItems of ChunkPlacement" <|
            \_ ->
                let
                    ( d1, _ ) =
                        Composer.startDrag "c1" NewSide 2 False sampleSession

                    ( d2, _ ) =
                        Composer.endDrag d1

                    s1 =
                        Composer.setComposerDraft "Unsaved note on line 2" d2
                in
                case
                    SessionModel.applyChunkEdit
                        { chunkId = "c1"
                        , baseRev = 0
                        , nextBase = Just "const a = 1;\nconst b = 2;\n"
                        , nextCurrent = "const a = 1;\nconst totallyNew = 99;\n"
                        , origin = FromHuman
                        }
                        s1
                of
                    Ok ( s2, chunk2 ) ->
                        let
                            placement =
                                Placement.placementForChunk chunk2 s2

                            top =
                                Placement.topItems placement

                            row2 =
                                Placement.rowItems ( NewSide, 2 ) placement
                        in
                        Expect.all
                            [ \_ -> Expect.equal (Just "Unsaved note on line 2") (Maybe.map .draft top.composer)
                            , \_ -> Expect.equal Nothing row2.composer
                            ]
                            ()

                    Err err ->
                        Expect.fail ("Expected applyChunkEdit to succeed: " ++ err)
        ]
