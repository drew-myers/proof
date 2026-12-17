module AnchorTest exposing (suite)

import Anchor exposing (Anchor(..), AnchorPosition(..))
import Chunk exposing (Chunk, EditOrigin(..))
import Diff exposing (Side(..))
import Expect
import Test exposing (Test, describe, test)


makeChunk : Maybe String -> String -> Int -> Chunk
makeChunk base current rev =
    { id = "c1"
    , title = "src/example.ts"
    , language = Just "typescript"
    , base = base
    , current = current
    , rev = rev
    , lines = Chunk.chunkLines base current
    , agentSeen = { rev = 0, current = current }
    }


suite : Test
suite =
    describe "Anchor"
        [ test "shifts downstream NewSide anchors and preserves untouched OldSide anchors" <|
            \_ ->
                let
                    base =
                        Just "line 1\nold line 2\nline 3\nline 4\nline 5"

                    oldChunk =
                        makeChunk base "line 1\nnew line 2\nline 3\nline 4\nline 5" 0

                    nextChunk =
                        makeChunk base "line 1\nnew line 2a\nnew line 2b\nnew line 2c\nline 3\nline 4\nline 5" 1

                    ctx =
                        Anchor.buildReconcileContext oldChunk nextChunk FromHuman

                    beforeAnchor =
                        Anchor.makeLineAnchor (Just oldChunk) NewSide 1 1

                    afterAnchor =
                        Anchor.makeLineAnchor (Just oldChunk) NewSide 4 5

                    oldAnchor =
                        Anchor.makeLineAnchor (Just oldChunk) OldSide 2 2
                in
                Expect.all
                    [ \_ ->
                        Expect.equal
                            (LineAnchor
                                { origin = { side = NewSide, rev = 0, startLine = 1, endLine = 1, quotedLines = [ "line 1" ] }
                                , position = Attached { side = NewSide, startLine = 1, endLine = 1 }
                                }
                            )
                            (Anchor.reconcile ctx (Just "th-1") beforeAnchor)
                    , \_ ->
                        Expect.equal
                            (LineAnchor
                                { origin = { side = NewSide, rev = 0, startLine = 4, endLine = 5, quotedLines = [ "line 4", "line 5" ] }
                                , position = Attached { side = NewSide, startLine = 6, endLine = 7 }
                                }
                            )
                            (Anchor.reconcile ctx (Just "th-2") afterAnchor)
                    , \_ ->
                        Expect.equal
                            (LineAnchor
                                { origin = { side = OldSide, rev = 0, startLine = 2, endLine = 2, quotedLines = [ "old line 2" ] }
                                , position = Attached { side = OldSide, startLine = 2, endLine = 2 }
                                }
                            )
                            (Anchor.reconcile ctx (Just "th-3") oldAnchor)
                    ]
                    ()
        , test "promoted OldSide anchor preserves original OldSide label if it later detaches" <|
            \_ ->
                let
                    base =
                        Just "const a = 1;\nconst b = 2;\n"

                    rev0 =
                        makeChunk base "const a = 1;\nconst b = 3;\n" 0

                    -- Rev 1: restore b = 2 -> OldSide line 2 becomes Context (NewSide line 2)
                    rev1 =
                        makeChunk base "const a = 1;\nconst b = 2;\n" 1

                    -- Rev 2: replace b = 2 with completely unrelated line -> anchor detaches
                    rev2 =
                        makeChunk base "const a = 1;\nconst z = 99;\n" 2

                    originAnchor =
                        Anchor.makeLineAnchor (Just rev0) OldSide 2 2

                    afterRestore =
                        Anchor.reconcile
                            (Anchor.buildReconcileContext rev0 rev1 (FromProposal { threadId = "th-1", messageId = "msg-2", followAnchor = True }))
                            (Just "th-1")
                            originAnchor

                    afterDetach =
                        Anchor.reconcile
                            (Anchor.buildReconcileContext rev1 rev2 FromHuman)
                            (Just "th-1")
                            afterRestore
                in
                Expect.all
                    [ \_ ->
                        Expect.equal
                            (LineAnchor
                                { origin = { side = OldSide, rev = 0, startLine = 2, endLine = 2, quotedLines = [ "const b = 2;" ] }
                                , position = Attached { side = NewSide, startLine = 2, endLine = 2 }
                                }
                            )
                            afterRestore
                    , \_ ->
                        Expect.equal
                            (LineAnchor
                                { origin = { side = OldSide, rev = 0, startLine = 2, endLine = 2, quotedLines = [ "const b = 2;" ] }
                                , position = Detached { atRev = 2 }
                                }
                            )
                            afterDetach
                    , \_ -> Expect.equal "old L2 · detached" (Anchor.formatLabel afterDetach)
                    ]
                    ()
        , test "same-thread patch follows replacement while external human edit detaches when no substantive line survives" <|
            \_ ->
                let
                    rev0 =
                        makeChunk Nothing "alpha\nbeta\ngamma\ndelta" 0

                    rev1 =
                        makeChunk Nothing "alpha\ngamma\ndelta-v2\nepsilon" 1

                    th1 =
                        Anchor.makeLineAnchor (Just rev0) NewSide 2 2

                    th2 =
                        Anchor.makeLineAnchor (Just rev0) NewSide 4 4

                    ctx =
                        Anchor.buildReconcileContext rev0 rev1 (FromProposal { threadId = "th-2", messageId = "msg-2", followAnchor = True })
                in
                Expect.all
                    [ \_ ->
                        Expect.equal
                            (LineAnchor
                                { origin = { side = NewSide, rev = 0, startLine = 2, endLine = 2, quotedLines = [ "beta" ] }
                                , position = Detached { atRev = 1 }
                                }
                            )
                            (Anchor.reconcile ctx (Just "th-1") th1)
                    , \_ ->
                        Expect.equal
                            (LineAnchor
                                { origin = { side = NewSide, rev = 0, startLine = 4, endLine = 4, quotedLines = [ "delta" ] }
                                , position = Attached { side = NewSide, startLine = 3, endLine = 4 }
                                }
                            )
                            (Anchor.reconcile ctx (Just "th-2") th2)
                    , \_ -> Expect.equal True (Anchor.isEdited rev1 (Anchor.reconcile ctx (Just "th-2") th2))
                    ]
                    ()
        , test "ensureValidRow detaches an anchor pointing to a nonexistent row" <|
            \_ ->
                let
                    chunk =
                        makeChunk Nothing "only one line" 2

                    bogus =
                        LineAnchor
                            { origin = { side = NewSide, rev = 0, startLine = 10, endLine = 12, quotedLines = [ "gone" ] }
                            , position = Attached { side = NewSide, startLine = 10, endLine = 12 }
                            }
                in
                Expect.equal
                    (LineAnchor
                        { origin = { side = NewSide, rev = 0, startLine = 10, endLine = 12, quotedLines = [ "gone" ] }
                        , position = Detached { atRev = 2 }
                        }
                    )
                    (Anchor.ensureValidRow chunk bogus)
        , test "makeAgentAnchor handles chunk, line range, OldSide context promotion, and out-of-bounds" <|
            \_ ->
                let
                    chunk =
                        makeChunk
                            (Just "const a = 1;\nconst b = 2;\nconst c = 3;\n")
                            "const a = 1;\nconst b = 9;\nconst c = 3;\n"
                            0
                in
                Expect.all
                    [ \_ -> Expect.equal ChunkAnchor (Anchor.makeAgentAnchor chunk Nothing)
                    , \_ ->
                        Expect.equal
                            (LineAnchor
                                { origin = { side = NewSide, rev = 0, startLine = 2, endLine = 2, quotedLines = [ "const b = 9;" ] }
                                , position = Attached { side = NewSide, startLine = 2, endLine = 2 }
                                }
                            )
                            (Anchor.makeAgentAnchor chunk (Just { side = NewSide, startLine = 2, endLine = 2 }))
                    , \_ ->
                        Expect.equal
                            (LineAnchor
                                { origin = { side = OldSide, rev = 0, startLine = 2, endLine = 2, quotedLines = [ "const b = 2;" ] }
                                , position = Attached { side = OldSide, startLine = 2, endLine = 2 }
                                }
                            )
                            (Anchor.makeAgentAnchor chunk (Just { side = OldSide, startLine = 2, endLine = 2 }))
                    , \_ ->
                        -- OldSide pointing at an unchanged context line promotes cleanly to NewSide
                        Expect.equal
                            (LineAnchor
                                { origin = { side = OldSide, rev = 0, startLine = 1, endLine = 1, quotedLines = [ "const a = 1;" ] }
                                , position = Attached { side = NewSide, startLine = 1, endLine = 1 }
                                }
                            )
                            (Anchor.makeAgentAnchor chunk (Just { side = OldSide, startLine = 1, endLine = 1 }))
                    , \_ ->
                        Expect.equal
                            (LineAnchor
                                { origin = { side = NewSide, rev = 0, startLine = 99, endLine = 99, quotedLines = [] }
                                , position = Detached { atRev = 0 }
                                }
                            )
                            (Anchor.makeAgentAnchor chunk (Just { side = NewSide, startLine = 99, endLine = 99 }))
                    ]
                    ()
        , test "makeAgentAnchor remaps NewSide lines when chunk was edited since agentSeen" <|
            \_ ->
                let
                    baseChunk =
                        makeChunk Nothing "alpha\nbeta\ngamma\n" 0

                    editedChunk =
                        { baseChunk
                            | rev = 1
                            , current = "header 1\nheader 2\nalpha\nbeta\nreplaced\n"
                            , lines = Chunk.chunkLines Nothing "header 1\nheader 2\nalpha\nbeta\nreplaced\n"
                        }
                in
                Expect.all
                    [ \_ ->
                        -- Line 2 ("beta") shifted down by 2 lines after the user edited in Helix
                        Expect.equal
                            (LineAnchor
                                { origin = { side = NewSide, rev = 0, startLine = 2, endLine = 2, quotedLines = [ "beta" ] }
                                , position = Attached { side = NewSide, startLine = 4, endLine = 4 }
                                }
                            )
                            (Anchor.makeAgentAnchor editedChunk (Just { side = NewSide, startLine = 2, endLine = 2 }))
                    , \_ ->
                        -- Line 3 ("gamma") was overwritten -> detaches with original quote from agentSeen
                        Expect.equal
                            (LineAnchor
                                { origin = { side = NewSide, rev = 0, startLine = 3, endLine = 3, quotedLines = [ "gamma" ] }
                                , position = Detached { atRev = 1 }
                                }
                            )
                            (Anchor.makeAgentAnchor editedChunk (Just { side = NewSide, startLine = 3, endLine = 3 }))
                    ]
                    ()
        ]
