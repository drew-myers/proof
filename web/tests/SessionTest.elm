module SessionTest exposing (suite)

import Anchor exposing (Anchor(..), AnchorPosition(..))
import Array
import Chunk exposing (EditOrigin(..))
import Codec.Storage as StorageCodec
import Dict
import Diff exposing (Side(..))
import Expect
import Json.Decode as Decode
import Prompt
import Proposal
    exposing
        ( ProposalApplicability(..)
        , ProposalChange(..)
        , ProposalDecision(..)
        , ReplaceBaseline(..)
        )
import Session
import Session.Composer as Composer
import Session.Model as SessionModel
    exposing
        ( AgentStatus(..)
        , Interaction(..)
        , Message(..)
        , SessionEvent(..)
        , SessionModel
        , TurnState(..)
        )
import Session.Placement as Placement
import Session.Proposals as Proposals
import Session.Turn as Turn
import Set
import Test exposing (Test, describe, test)


sampleSession : SessionModel
sampleSession =
    Session.fromInit
        { sessionId = "prf_test"
        , title = "Sample Review"
        , chunks =
            [ { id = "c1"
              , title = "src/app.ts"
              , language = Nothing
              , base = Just "const a = 1;\nconst b = 2;\n"
              , current = "const a = 1;\nconst b = 3;\n"
              }
            ]
        , agentStatus = AgentIdle
        , events = []
        }
        Nothing


addLineNote : SessionModel -> String -> SessionModel
addLineNote session body =
    let
        ( s1, _ ) =
            Composer.startDrag "c1" NewSide 2 False session

        ( s2, _ ) =
            Composer.endDrag s1

        s3 =
            Composer.setComposerDraft body s2
    in
    Composer.submitComposer s3


sendAndDeliver : List SessionModel.ThreadReply -> SessionModel -> SessionModel
sendAndDeliver replies session =
    case Turn.prepareTurn session of
        Nothing ->
            session

        Just prepared ->
            let
                sent =
                    session
                        |> Turn.markTurnSending prepared
                        |> Turn.confirmTurnSent

                ( polling, maybeTurnId ) =
                    Turn.beginPoll sent

                turnId =
                    Maybe.withDefault 0 maybeTurnId
            in
            Turn.handleStatusPoll
                turnId
                (Ok
                    { agentStatus = AgentIdle
                    , events = [ AgentResponseEvent (session.lastAppliedSeq + 1) { responses = replies } ]
                    }
                )
                polling


suite : Test
suite =
    describe "Session & Prompt"
        [ test "failed POST keeps notes queued for retry" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Should b be 3?"

                    s3 =
                        case Turn.prepareTurn s1 of
                            Just prepared ->
                                s1
                                    |> Turn.markTurnSending prepared
                                    |> Turn.failTurnPost "Network error"

                            Nothing ->
                                s1
                in
                Expect.all
                    [ \s -> Expect.equal 1 (SessionModel.countPendingMessages s.threads)
                    , \s -> Expect.equal Idle s.turnState
                    ]
                    s3
        , test "agent settling without replying restores queued notes" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Any thoughts?"

                    s2 =
                        case Turn.prepareTurn s1 of
                            Just prepared ->
                                s1
                                    |> Turn.markTurnSending prepared
                                    |> Turn.confirmTurnSent

                            Nothing ->
                                s1

                    ( s2Polling, maybeTurnId ) =
                        Turn.beginPoll s2

                    turnId =
                        Maybe.withDefault 0 maybeTurnId

                    s3 =
                        Turn.handleStatusPoll turnId (Ok { agentStatus = AgentIdle, events = [] }) s2Polling
                in
                Expect.all
                    [ \s -> Expect.equal 1 (SessionModel.countPendingMessages s.threads)
                    , \s -> Expect.equal Idle s.turnState
                    , \s -> Expect.notEqual Nothing s.error
                    ]
                    s3
        , test "multiple proof_respond events in one turn are all applied before idle" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Check this"

                    s2 =
                        case Turn.prepareTurn s1 of
                            Just prepared ->
                                s1
                                    |> Turn.markTurnSending prepared
                                    |> Turn.confirmTurnSent

                            Nothing ->
                                s1

                    ( s2Polling, maybeTurnId ) =
                        Turn.beginPoll s2

                    turnId =
                        Maybe.withDefault 0 maybeTurnId

                    s3 =
                        Turn.handleStatusPoll
                            turnId
                            (Ok
                                { agentStatus = AgentThinking
                                , events = [ AgentResponseEvent 1 { responses = [ { threadId = "th-1", body = "First reply", proposal = Nothing } ] } ]
                                }
                            )
                            s2Polling

                    ( s3Polling, _ ) =
                        Turn.beginPoll s3

                    s4 =
                        Turn.handleStatusPoll
                            turnId
                            (Ok
                                { agentStatus = AgentIdle
                                , events = [ AgentResponseEvent 2 { responses = [ { threadId = "th-1", body = "Second reply", proposal = Nothing } ] } ]
                                }
                            )
                            s3Polling

                    msgCount =
                        s4.threads |> List.head |> Maybe.map (.messages >> List.length) |> Maybe.withDefault 0
                in
                Expect.all
                    [ \_ -> Expect.notEqual Idle s3.turnState
                    , \_ -> Expect.equal Idle s4.turnState
                    , \_ -> Expect.equal 3 msgCount
                    , \_ -> Expect.equal 2 s4.lastAppliedSeq
                    ]
                    ()
        , test "late StatusPolled while Idle is ignored" <|
            \_ ->
                let
                    s2 =
                        Turn.handleStatusPoll
                            99
                            (Ok { agentStatus = AgentThinking, events = [] })
                            sampleSession
                in
                Expect.equal Idle s2.turnState
        , test "clicking gutter with non-empty draft preserves draft instead of wiping it" <|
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
        , test "Turn.prepareTurn and Prompt.formatTurnPrompt capture exact threadIds and messageIds" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Check line 2"
                in
                case Turn.prepareTurn s1 of
                    Just prepared ->
                        let
                            prompt =
                                Prompt.formatTurnPrompt s1 prepared
                        in
                        Expect.all
                            [ \_ -> Expect.equal [ "th-1" ] prepared.threadIds
                            , \_ -> Expect.equal (Dict.singleton "th-1" [ "msg-1" ]) prepared.pendingByThread
                            , \_ -> Expect.equal True (String.contains "const b = 3;" prompt)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Expected prepareTurn to return Just"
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
        , test "agent reply auto-expands a collapsed thread" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Check this"
                            |> Composer.toggleThread "th-1"

                    s2 =
                        Turn.applyEvents
                            [ AgentResponseEvent 1 { responses = [ { threadId = "th-1", body = "Looks good", proposal = Nothing } ] } ]
                            s1
                in
                Expect.all
                    [ \_ -> Expect.equal True (Set.member "th-1" s1.collapsedThreads)
                    , \_ -> Expect.equal False (Set.member "th-1" s2.collapsedThreads)
                    ]
                    ()
        , test "Prompt.formatFinishPrompt includes open and resolved sections" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Open question"

                    ( s2, _ ) =
                        Composer.openChunkNote "c1" s1

                    s3 =
                        Composer.setComposerDraft "Already agreed" s2

                    s4 =
                        Composer.submitComposer s3

                    s5 =
                        Composer.toggleResolveThread "th-2" s4

                    finishPrompt =
                        Prompt.formatFinishPrompt s5
                in
                Expect.all
                    [ \_ -> Expect.equal True (String.contains "Proof review finalized:" finishPrompt)
                    , \_ -> Expect.equal True (String.contains "## Open threads" finishPrompt)
                    , \_ -> Expect.equal True (String.contains "## Resolved threads" finishPrompt)
                    , \_ -> Expect.equal True (String.contains "Open question" finishPrompt)
                    , \_ -> Expect.equal True (String.contains "Already agreed" finishPrompt)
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
        , test "two threads with only one replied requeues only the unanswered thread" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "First note"

                    ( s2, _ ) =
                        Composer.openChunkNote "c1" s1

                    s3 =
                        Composer.setComposerDraft "Second note" s2

                    s4 =
                        Composer.submitComposer s3

                    s5 =
                        case Turn.prepareTurn s4 of
                            Just prepared ->
                                s4
                                    |> Turn.markTurnSending prepared
                                    |> Turn.confirmTurnSent

                            Nothing ->
                                s4

                    ( s5Polling, maybeTurnId ) =
                        Turn.beginPoll s5

                    turnId =
                        Maybe.withDefault 0 maybeTurnId

                    s6 =
                        Turn.handleStatusPoll
                            turnId
                            (Ok
                                { agentStatus = AgentIdle
                                , events = [ AgentResponseEvent 1 { responses = [ { threadId = "th-1", body = "Replied to 1", proposal = Nothing } ] } ]
                                }
                            )
                            s5Polling
                in
                Expect.all
                    [ \_ -> Expect.equal 1 (SessionModel.countPendingMessages s6.threads)
                    , \_ -> Expect.equal Idle s6.turnState
                    , \_ -> Expect.equal True (Maybe.map (String.contains "th-2") s6.error |> Maybe.withDefault False)
                    ]
                    ()
        , test "reloading after agent settled without replying requeues persisted pending messages" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Survive reload"

                    s2 =
                        case Turn.prepareTurn s1 of
                            Just prepared ->
                                s1
                                    |> Turn.markTurnSending prepared
                                    |> Turn.confirmTurnSent

                            Nothing ->
                                s1

                    reloaded =
                        Session.fromInit
                            { sessionId = s2.sessionId
                            , title = s2.title
                            , chunks =
                                [ { id = "c1"
                                  , title = "src/app.ts"
                                  , language = Nothing
                                  , base = Just "const a = 1;\nconst b = 2;\n"
                                  , current = "const a = 1;\nconst b = 3;\n"
                                  }
                                ]
                            , agentStatus = AgentIdle
                            , events = []
                            }
                            (Just (Session.toPersisted s2))
                in
                Expect.all
                    [ \_ -> Expect.equal 1 (SessionModel.countPendingMessages reloaded.threads)
                    , \_ -> Expect.equal Idle reloaded.turnState
                    , \_ -> Expect.notEqual Nothing reloaded.error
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
        , test "resolved thread with unsent note is excluded from Agent Turn until reopened" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Resolved early"
                            |> Composer.toggleResolveThread "th-1"

                    s2 =
                        Composer.toggleResolveThread "th-1" s1
                in
                Expect.all
                    [ \_ -> Expect.equal 0 (SessionModel.countPendingMessages s1.threads)
                    , \_ -> Expect.equal Nothing (Turn.prepareTurn s1)
                    , \_ -> Expect.equal 1 (SessionModel.countPendingMessages s2.threads)
                    , \_ -> Expect.equal (Just [ "th-1" ]) (Turn.prepareTurn s2 |> Maybe.map .threadIds)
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
        , test "accepting one patch keeps disjoint patch applicable and marks overlapping patch outdated" <|
            \_ ->
                let
                    initSess =
                        Session.fromInit
                            { sessionId = "prf_props"
                            , title = "Proposals"
                            , chunks =
                                [ { id = "c1"
                                  , title = "src/app.ts"
                                  , language = Just "typescript"
                                  , base = Just "a\nb\nc\nd\ne"
                                  , current = "a\nb\nc\nd\ne"
                                  }
                                ]
                            , agentStatus = AgentIdle
                            , events = []
                            }
                            Nothing

                    addNewNote lineNum body sess =
                        let
                            ( a, _ ) =
                                Composer.startDrag "c1" NewSide lineNum False sess

                            ( b, _ ) =
                                Composer.endDrag a
                        in
                        Composer.submitComposer (Composer.setComposerDraft body b)

                    s1 =
                        initSess
                            |> addNewNote 1 "Change a"
                            |> addNewNote 1 "Also change a"
                            |> addNewNote 5 "Change e"

                    s2 =
                        sendAndDeliver
                            [ { threadId = "th-1"
                              , body = "Patch a"
                              , proposal = Just (PatchChange { oldText = "a\nb", newText = "a1\na2\nb" })
                              }
                            , { threadId = "th-2"
                              , body = "Conflicting patch a"
                              , proposal = Just (PatchChange { oldText = "a\nb", newText = "a_alt\nb" })
                              }
                            , { threadId = "th-3"
                              , body = "Patch e"
                              , proposal = Just (PatchChange { oldText = "d\ne", newText = "d\ne_fixed" })
                              }
                            ]
                            s1

                    getProp threadId sess =
                        sess.threads
                            |> List.filter (\t -> t.id == threadId)
                            |> List.head
                            |> Maybe.andThen
                                (\t ->
                                    t.messages
                                        |> List.filterMap
                                            (\m ->
                                                case m of
                                                    AgentMessage rec ->
                                                        rec.proposal |> Maybe.map (\p -> ( t, rec.id, p ))

                                                    UserMessage _ ->
                                                        Nothing
                                            )
                                        |> List.head
                                )
                in
                case Proposals.acceptProposal "th-1" "msg-4" s2 of
                    Ok ( s3, chunkAfterFirst ) ->
                        let
                            conflictApp =
                                getProp "th-2" s3
                                    |> Maybe.map (\( th, mid, p ) -> Proposal.evaluate { threadId = th.id, messageId = mid, anchor = th.anchor } chunkAfterFirst p)

                            disjointApp =
                                getProp "th-3" s3
                                    |> Maybe.map (\( th, mid, p ) -> Proposal.evaluate { threadId = th.id, messageId = mid, anchor = th.anchor } chunkAfterFirst p)
                        in
                        case Proposals.acceptProposal "th-3" "msg-6" s3 of
                            Ok ( s4, chunkAfterSecond ) ->
                                Expect.all
                                    [ \_ -> Expect.equal "a1\na2\nb\nc\nd\ne" chunkAfterFirst.current
                                    , \_ -> Expect.equal (Just ProposalOutdated) conflictApp
                                    , \_ ->
                                        case disjointApp of
                                            Just (ProposalApplicable info) ->
                                                Expect.equal (Just ( 5, 6 )) info.lineRange

                                            other ->
                                                Expect.fail ("Expected ProposalApplicable, got " ++ Debug.toString other)
                                    , \_ -> Expect.equal "a1\na2\nb\nc\nd\ne_fixed" chunkAfterSecond.current
                                    , \_ -> Expect.equal 2 chunkAfterSecond.rev
                                    , \_ ->
                                        Expect.equal
                                            (Just (ProposalAccepted { appliedAtRev = 1 }))
                                            (getProp "th-1" s4 |> Maybe.map (\( _, _, p ) -> p.decision))
                                    ]
                                    ()

                            Err err ->
                                Expect.fail ("Expected second disjoint accept to succeed: " ++ err)

                    Err err ->
                        Expect.fail ("Expected first accept to succeed: " ++ err)
        , test "ambiguous patch uses proximity tie-breaker only within radius of 5 lines" <|
            \_ ->
                let
                    lines =
                        [ "top", "l2", "l3", "l4", "l5", "l6", "l7", "return null;", "l9", "l10", "l11", "return null;" ]

                    initSess =
                        Session.fromInit
                            { sessionId = "prf_ambig"
                            , title = "Ambiguity"
                            , chunks =
                                [ { id = "c1"
                                  , title = "src/dup.ts"
                                  , language = Nothing
                                  , base = Nothing
                                  , current = String.join "\n" lines
                                  }
                                ]
                            , agentStatus = AgentIdle
                            , events = []
                            }
                            Nothing

                    prop =
                        { change = PatchChange { oldText = "return null;", newText = "return undefined;" }
                        , targetRev = 0
                        , decision = ProposalPending
                        }

                    farAnchor =
                        LineAnchor
                            { origin = { side = NewSide, rev = 0, startLine = 1, endLine = 1, quotedLines = [ "top" ] }
                            , position = Attached { side = NewSide, startLine = 1, endLine = 1 }
                            }

                    nearAnchor =
                        LineAnchor
                            { origin = { side = NewSide, rev = 0, startLine = 12, endLine = 12, quotedLines = [ "return null;" ] }
                            , position = Attached { side = NewSide, startLine = 12, endLine = 12 }
                            }
                in
                case List.head initSess.chunks of
                    Just c ->
                        Expect.all
                            [ \_ -> Expect.equal (ProposalAmbiguous 2) (Proposal.evaluate { threadId = "th-1", messageId = "m1", anchor = ChunkAnchor } c prop)
                            , \_ -> Expect.equal (ProposalAmbiguous 2) (Proposal.evaluate { threadId = "th-1", messageId = "m1", anchor = farAnchor } c prop)
                            , \_ ->
                                case Proposal.evaluate { threadId = "th-1", messageId = "m1", anchor = nearAnchor } c prop of
                                    ProposalApplicable info ->
                                        Expect.equal (Just ( 12, 12 )) info.lineRange

                                    other ->
                                        Expect.fail ("Expected ProposalApplicable, got " ++ Debug.toString other)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Missing chunk"
        , test "patch tolerates trailing newline mismatch at end of file" <|
            \_ ->
                let
                    initSess =
                        Session.fromInit
                            { sessionId = "prf_eof"
                            , title = "EOF newline"
                            , chunks =
                                [ { id = "c1"
                                  , title = "src/eof.ts"
                                  , language = Nothing
                                  , base = Nothing
                                  , current = "const a = 1;\nconst b = 2;"
                                  }
                                ]
                            , agentStatus = AgentIdle
                            , events = []
                            }
                            Nothing

                    prop =
                        { change = PatchChange { oldText = "const b = 2;\n", newText = "const b = 3;\n" }
                        , targetRev = 0
                        , decision = ProposalPending
                        }
                in
                case List.head initSess.chunks of
                    Just c ->
                        case Proposal.evaluate { threadId = "th-1", messageId = "m1", anchor = ChunkAnchor } c prop of
                            ProposalApplicable info ->
                                Expect.equal "const a = 1;\nconst b = 3;" info.edit.nextCurrent

                            other ->
                                Expect.fail ("Expected ProposalApplicable at EOF, got " ++ Debug.toString other)

                    Nothing ->
                        Expect.fail "Missing chunk"
        , test "Prompt.formatTurnPrompt reports delta since agent's last seen rev after local edits" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "First turn"

                    s2 =
                        sendAndDeliver [ { threadId = "th-1", body = "Got it", proposal = Nothing } ] s1
                in
                case
                    SessionModel.applyChunkEdit
                        { chunkId = "c1"
                        , baseRev = 0
                        , nextBase = Just "const a = 1;\nconst b = 2;\n"
                        , nextCurrent = "const a = 1;\nconst b = 999;\n"
                        , origin = FromHuman
                        }
                        s2
                of
                    Ok ( s3, _ ) ->
                        let
                            s4 =
                                s3
                                    |> Composer.updateReplyDraft "th-1" "I tweaked b to 999"
                                    |> Composer.addReply "th-1"
                        in
                        case Turn.prepareTurn s4 of
                            Just prepared ->
                                let
                                    prompt =
                                        Prompt.formatTurnPrompt s4 prepared
                                in
                                Expect.all
                                    [ \_ -> Expect.equal True (String.contains "Changed since your last turn (rev 0 → rev 1)" prompt)
                                    , \_ -> Expect.equal True (String.contains "- const b = 3;" prompt)
                                    , \_ -> Expect.equal True (String.contains "+ const b = 999;" prompt)
                                    ]
                                    ()

                            Nothing ->
                                Expect.fail "Expected prepareTurn to succeed"

                    Err err ->
                        Expect.fail ("Expected applyChunkEdit to succeed: " ++ err)
        , test "rejecting, dismissing, and requesting fix update proposal decision and prompts cleanly" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Check b"

                    s2 =
                        sendAndDeliver
                            [ { threadId = "th-1"
                              , body = "Valid patch"
                              , proposal = Just (PatchChange { oldText = "const b = 3;", newText = "const b = 4;" })
                              }
                            , { threadId = "th-1"
                              , body = "Bad patch 1"
                              , proposal = Just (PatchChange { oldText = "nonexistent 1", newText = "x" })
                              }
                            , { threadId = "th-1"
                              , body = "Bad patch 2"
                              , proposal = Just (PatchChange { oldText = "nonexistent 2", newText = "y" })
                              }
                            ]
                            s1

                    ( s3, opened ) =
                        Proposals.startRejectProposal "th-1" "msg-2" s2

                    s4 =
                        s3
                            |> Proposals.setRejectReason "Keep b = 3 for backwards compatibility"
                            |> Proposals.submitRejectProposal
                            |> Proposals.dismissProposal "th-1" "msg-3"
                            |> Proposals.requestProposalFix "th-1" "msg-4"
                in
                case Turn.prepareTurn s4 of
                    Just prepared ->
                        let
                            prompt =
                                Prompt.formatTurnPrompt s4 prepared

                            reasonOccurrences =
                                String.indexes "Keep b = 3 for backwards compatibility" prompt |> List.length
                        in
                        Expect.all
                            [ \_ -> Expect.equal True opened
                            , \_ -> Expect.equal 1 reasonOccurrences
                            , \_ -> Expect.equal True (String.contains "REJECTED by user" prompt)
                            , \_ -> Expect.equal True (String.contains "DISMISSED by user" prompt)
                            , \_ -> Expect.equal True (String.contains "FIX REQUESTED by user" prompt)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Expected prepareTurn to succeed"
        , test "Codec round-trips Session.toPersisted exactly and discards unversioned snapshots while rejecting corrupt v2" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Change b to 5"

                    s2 =
                        sendAndDeliver
                            [ { threadId = "th-1"
                              , body = "Updating b to 5"
                              , proposal = Just (PatchChange { oldText = "const b = 3;", newText = "const b = 5;" })
                              }
                            ]
                            s1
                in
                case Proposals.acceptProposal "th-1" "msg-2" s2 of
                    Ok ( s3, _ ) ->
                        let
                            persisted =
                                Session.toPersisted s3

                            roundTrip =
                                StorageCodec.encodePersistedState persisted |> StorageCodec.decodePersistedState

                            unversioned =
                                """{ "threads": [], "nextThreadNum": 1 }"""
                                    |> Decode.decodeString Decode.value
                                    |> Result.andThen StorageCodec.decodePersistedState

                            corruptV2 =
                                """{ "version": 2, "chunkEdits": "bad" }"""
                                    |> Decode.decodeString Decode.value
                                    |> Result.andThen StorageCodec.decodePersistedState
                        in
                        Expect.all
                            [ \_ -> Expect.equal (Ok (Just persisted)) roundTrip
                            , \_ -> Expect.equal (Ok Nothing) unversioned
                            , \_ ->
                                case corruptV2 of
                                    Err _ ->
                                        Expect.pass

                                    Ok _ ->
                                        Expect.fail "Expected corrupt v2 snapshot to fail decoding"
                            ]
                            ()

                    Err err ->
                        Expect.fail ("Expected acceptProposal to succeed: " ++ err)
        ]
