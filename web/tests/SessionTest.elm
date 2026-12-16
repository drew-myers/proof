module SessionTest exposing (suite)

import Array
import Codec
import Dict
import Diff exposing (Side(..))
import Expect
import Json.Decode as Decode
import Prompt
import Session
    exposing
        ( AgentStatus(..)
        , Anchor(..)
        , Interaction(..)
        , Message(..)
        , ProposalApplicability(..)
        , ProposalDecision(..)
        , ProposalInput(..)
        , SessionEvent(..)
        , SessionModel
        , TurnState(..)
        )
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
        False


addLineNote : SessionModel -> String -> SessionModel
addLineNote session body =
    let
        ( s1, _ ) =
            Session.startDrag "c1" NewSide 2 False session

        ( s2, _ ) =
            Session.endDrag s1

        s3 =
            Session.setComposerDraft body s2

        ( s4, _ ) =
            Session.submitComposer s3
    in
    s4


suite : Test
suite =
    describe "Session & Prompt"
        [ test "failed POST keeps notes queued for retry" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Should b be 3?"

                    payload =
                        Prompt.buildTurnPayload s1

                    s2 =
                        Session.markTurnSending payload.pendingByThread s1

                    s3 =
                        Session.failTurnPost "Network error" s2
                in
                Expect.all
                    [ \s -> Expect.equal 1 (Session.countPendingMessages s.threads)
                    , \s -> Expect.equal Idle s.turnState
                    ]
                    s3
        , test "agent settling without replying restores queued notes" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Any thoughts?"

                    payload =
                        Prompt.buildTurnPayload s1

                    s2 =
                        s1
                            |> Session.markTurnSending payload.pendingByThread
                            |> Session.confirmTurnSent

                    ( s2Polling, maybeTurnId ) =
                        Session.beginPoll s2

                    turnId =
                        Maybe.withDefault 0 maybeTurnId

                    ( s3, _ ) =
                        Session.handleStatusPoll turnId (Ok { agentStatus = AgentIdle, events = [] }) s2Polling
                in
                Expect.all
                    [ \s -> Expect.equal 1 (Session.countPendingMessages s.threads)
                    , \s -> Expect.equal Idle s.turnState
                    , \s -> Expect.notEqual Nothing s.error
                    ]
                    s3
        , test "multiple proof_respond events in one turn are all applied before idle" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Check this"

                    payload =
                        Prompt.buildTurnPayload s1

                    s2 =
                        s1
                            |> Session.markTurnSending payload.pendingByThread
                            |> Session.confirmTurnSent

                    ( s2Polling, maybeTurnId ) =
                        Session.beginPoll s2

                    turnId =
                        Maybe.withDefault 0 maybeTurnId

                    ( s3, _ ) =
                        Session.handleStatusPoll
                            turnId
                            (Ok
                                { agentStatus = AgentThinking
                                , events = [ AgentResponseEvent 1 { responses = [ { threadId = "th-1", body = "First reply", proposal = Nothing } ] } ]
                                }
                            )
                            s2Polling

                    ( s3Polling, _ ) =
                        Session.beginPoll s3

                    ( s4, _ ) =
                        Session.handleStatusPoll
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
                    ( s2, _ ) =
                        Session.handleStatusPoll
                            99
                            (Ok { agentStatus = AgentThinking, events = [] })
                            sampleSession
                in
                Expect.equal Idle s2.turnState
        , test "clicking gutter with non-empty draft preserves draft instead of wiping it" <|
            \_ ->
                let
                    ( s1, _ ) =
                        Session.startDrag "c1" NewSide 1 False sampleSession

                    ( s2, _ ) =
                        Session.endDrag s1

                    s3 =
                        Session.setComposerDraft "Important unsaved draft" s2

                    ( s4, _ ) =
                        Session.startDrag "c1" NewSide 2 False s3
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
                        Session.openChunkNote "c1" sampleSession

                    ( s2, maybeToken ) =
                        Session.cancelComposer s1

                    token =
                        Maybe.withDefault 0 maybeToken

                    ( s3, _ ) =
                        Session.openChunkNote "c1" s2

                    s4 =
                        Session.finishCloseComposer token s3
                in
                case s4.interaction of
                    Composing _ ->
                        Expect.pass

                    _ ->
                        Expect.fail "Stale close token should not clear a new composer"
        , test "line anchor stores quoted lines and chunk rev" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Nice"

                    maybeAnchor =
                        s1.threads |> List.head |> Maybe.map .anchor
                in
                Expect.equal
                    (Just
                        (LineAnchor
                            { side = NewSide
                            , startLine = 2
                            , endLine = 2
                            , quotedLines = [ "const b = 3;" ]
                            , chunkRev = 0
                            }
                        )
                    )
                    maybeAnchor
        , test "Prompt.buildTurnPayload returns exact threadIds and messageIds" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Check line 2"

                    payload =
                        Prompt.buildTurnPayload s1
                in
                Expect.all
                    [ \_ -> Expect.equal [ "th-1" ] payload.threadIds
                    , \_ -> Expect.equal (Dict.singleton "th-1" [ "msg-1" ]) payload.pendingByThread
                    , \_ -> Expect.equal True (String.contains "const b = 3;" payload.prompt)
                    ]
                    ()
        , test "resolving a thread collapses it and reopening expands it" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Fix typo"

                    s2 =
                        Session.toggleResolveThread "th-1" s1

                    s3 =
                        Session.toggleResolveThread "th-1" s2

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
                            |> Session.toggleThread "th-1"

                    ( s2, _ ) =
                        Session.applyEvents
                            [ AgentResponseEvent 1 { responses = [ { threadId = "th-1", body = "Looks good", proposal = Nothing } ] } ]
                            s1
                in
                Expect.all
                    [ \_ -> Expect.equal True (Set.member "th-1" s1.collapsedThreads)
                    , \_ -> Expect.equal False (Set.member "th-1" s2.collapsedThreads)
                    ]
                    ()
        , test "Prompt.buildFinishPrompt includes open and resolved sections" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Open question"

                    ( s2, _ ) =
                        Session.openChunkNote "c1" s1

                    s3 =
                        Session.setComposerDraft "Already agreed" s2

                    ( s4, _ ) =
                        Session.submitComposer s3

                    s5 =
                        Session.toggleResolveThread "th-2" s4

                    finishPrompt =
                        Prompt.buildFinishPrompt s5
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
                        Session.openChunkNote "c1" s1

                    s3 =
                        Session.setComposerDraft "Second note" s2

                    ( s4, _ ) =
                        Session.submitComposer s3

                    payload =
                        Prompt.buildTurnPayload s4

                    s5 =
                        s4
                            |> Session.markTurnSending payload.pendingByThread
                            |> Session.confirmTurnSent

                    ( s5Polling, maybeTurnId ) =
                        Session.beginPoll s5

                    turnId =
                        Maybe.withDefault 0 maybeTurnId

                    ( s6, _ ) =
                        Session.handleStatusPoll
                            turnId
                            (Ok
                                { agentStatus = AgentIdle
                                , events = [ AgentResponseEvent 1 { responses = [ { threadId = "th-1", body = "Replied to 1", proposal = Nothing } ] } ]
                                }
                            )
                            s5Polling
                in
                Expect.all
                    [ \_ -> Expect.equal 1 (Session.countPendingMessages s6.threads)
                    , \_ -> Expect.equal Idle s6.turnState
                    , \_ -> Expect.equal True (Maybe.map (String.contains "th-2") s6.error |> Maybe.withDefault False)
                    ]
                    ()
        , test "unknown threadId reply does not clear real pending thread" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Real note"

                    payload =
                        Prompt.buildTurnPayload s1

                    s2 =
                        s1
                            |> Session.markTurnSending payload.pendingByThread
                            |> Session.confirmTurnSent

                    ( s2Polling, maybeTurnId ) =
                        Session.beginPoll s2

                    turnId =
                        Maybe.withDefault 0 maybeTurnId

                    ( s3, _ ) =
                        Session.handleStatusPoll
                            turnId
                            (Ok
                                { agentStatus = AgentIdle
                                , events = [ AgentResponseEvent 1 { responses = [ { threadId = "th-999", body = "Wrong id", proposal = Nothing } ] } ]
                                }
                            )
                            s2Polling
                in
                Expect.all
                    [ \_ -> Expect.equal 1 (Session.countPendingMessages s3.threads)
                    , \_ -> Expect.notEqual Nothing s3.error
                    ]
                    ()
        , test "reloading after agent settled without replying requeues persisted pending messages" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Survive reload"

                    payload =
                        Prompt.buildTurnPayload s1

                    s2 =
                        s1
                            |> Session.markTurnSending payload.pendingByThread
                            |> Session.confirmTurnSent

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
                            (Just
                                { chunkEdits = Dict.empty
                                , threads = s2.threads
                                , nextThreadNum = s2.nextThreadNum
                                , nextMsgNum = s2.nextMsgNum
                                , nextProposalNum = s2.nextProposalNum
                                , lastAppliedSeq = s2.lastAppliedSeq
                                , replyDrafts = s2.replyDrafts
                                , collapsedChunks = s2.collapsedChunks
                                , collapsedThreads = s2.collapsedThreads
                                , pendingByThread = s2.pendingByThread
                                }
                            )
                            False
                in
                Expect.all
                    [ \_ -> Expect.equal 1 (Session.countPendingMessages reloaded.threads)
                    , \_ -> Expect.equal True (Dict.isEmpty reloaded.pendingByThread)
                    , \_ -> Expect.notEqual Nothing reloaded.error
                    ]
                    ()
        , test "draft guard expands collapsed chunk holding active composer" <|
            \_ ->
                let
                    ( s1, _ ) =
                        Session.openChunkNote "c1" sampleSession

                    s2 =
                        s1
                            |> Session.setComposerDraft "Hidden draft"
                            |> Session.toggleChunk "c1"

                    ( s3, _ ) =
                        Session.startDrag "c1" NewSide 1 False s2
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
                            |> Session.toggleResolveThread "th-1"

                    s2 =
                        Session.toggleResolveThread "th-1" s1
                in
                Expect.all
                    [ \_ -> Expect.equal 0 (Session.countPendingMessages s1.threads)
                    , \_ -> Expect.equal [] (Prompt.buildTurnPayload s1).threadIds
                    , \_ -> Expect.equal 1 (Session.countPendingMessages s2.threads)
                    , \_ -> Expect.equal [ "th-1" ] (Prompt.buildTurnPayload s2).threadIds
                    ]
                    ()
        , test "applyChunkEdit shifts downstream NewSide anchors and preserves untouched OldSide anchors" <|
            \_ ->
                let
                    multiLineSession =
                        Session.fromInit
                            { sessionId = "prf_shift"
                            , title = "Anchor shift"
                            , chunks =
                                [ { id = "c1"
                                  , title = "src/example.ts"
                                  , language = Just "typescript"
                                  , base = Just "line 1\nold line 2\nline 3\nline 4\nline 5"
                                  , current = "line 1\nnew line 2\nline 3\nline 4\nline 5"
                                  }
                                ]
                            , agentStatus = AgentIdle
                            , events = []
                            }
                            Nothing
                            False

                    addNote side startLine endLine body sess =
                        let
                            ( a, _ ) =
                                Session.startDrag "c1" side startLine False sess

                            b =
                                Session.updateDrag "c1" side endLine a

                            ( c, _ ) =
                                Session.endDrag b

                            ( d, _ ) =
                                Session.submitComposer (Session.setComposerDraft body c)
                        in
                        d

                    s1 =
                        multiLineSession
                            |> addNote NewSide 1 1 "Before edit"
                            |> addNote NewSide 4 5 "After edit"
                            |> addNote OldSide 2 2 "Old line note"

                    edited =
                        Session.applyChunkEdit
                            { chunkId = "c1"
                            , nextBase = Just "line 1\nold line 2\nline 3\nline 4\nline 5"
                            , nextCurrent = "line 1\nnew line 2a\nnew line 2b\nnew line 2c\nline 3\nline 4\nline 5"
                            , sourceThreadId = Nothing
                            }
                            s1

                    anchorsOf sess =
                        List.map .anchor sess.threads
                in
                case edited of
                    Just ( s2, chunk2 ) ->
                        Expect.all
                            [ \_ -> Expect.equal 1 chunk2.rev
                            , \_ ->
                                Expect.equal
                                    [ LineAnchor { side = NewSide, startLine = 1, endLine = 1, quotedLines = [ "line 1" ], chunkRev = 0 }
                                    , LineAnchor { side = NewSide, startLine = 6, endLine = 7, quotedLines = [ "line 4", "line 5" ], chunkRev = 0 }
                                    , LineAnchor { side = OldSide, startLine = 2, endLine = 2, quotedLines = [ "old line 2" ], chunkRev = 0 }
                                    ]
                                    (anchorsOf s2)
                            , \_ ->
                                Expect.equal
                                    [ False, False, False ]
                                    (List.map (Session.isAnchorEdited chunk2) (anchorsOf s2))
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Expected applyChunkEdit to succeed"
        , test "applyChunkEdit detaches anchor when all anchored lines are deleted and flags edited lines" <|
            \_ ->
                let
                    baseSess =
                        Session.fromInit
                            { sessionId = "prf_detach"
                            , title = "Detach test"
                            , chunks =
                                [ { id = "c1"
                                  , title = "src/example.ts"
                                  , language = Nothing
                                  , base = Nothing
                                  , current = "alpha\nbeta\ngamma\ndelta"
                                  }
                                ]
                            , agentStatus = AgentIdle
                            , events = []
                            }
                            Nothing
                            False

                    addNewNote startLine endLine body sess =
                        let
                            ( a, _ ) =
                                Session.startDrag "c1" NewSide startLine False sess

                            b =
                                Session.updateDrag "c1" NewSide endLine a

                            ( c, _ ) =
                                Session.endDrag b

                            ( d, _ ) =
                                Session.submitComposer (Session.setComposerDraft body c)
                        in
                        d

                    s1 =
                        baseSess
                            |> addNewNote 2 2 "Delete me"
                            |> addNewNote 4 4 "Rewrite me"
                in
                case
                    Session.applyChunkEdit
                        { chunkId = "c1"
                        , nextBase = Nothing
                        , nextCurrent = "alpha\ngamma\ndelta-v2\nepsilon"
                        , sourceThreadId = Just "th-2"
                        }
                        s1
                of
                    Just ( s2, chunk2 ) ->
                        let
                            anchors =
                                List.map .anchor s2.threads

                            indexed =
                                Session.indexThreadsForChunk "c1" s2.threads
                        in
                        Expect.all
                            [ \_ ->
                                Expect.equal
                                    [ DetachedAnchor
                                        { originalSide = NewSide
                                        , originalStartLine = 2
                                        , originalEndLine = 2
                                        , quotedLines = [ "beta" ]
                                        , originalRev = 0
                                        , detachedAtRev = 1
                                        }
                                    , LineAnchor
                                        { side = NewSide
                                        , startLine = 3
                                        , endLine = 4
                                        , quotedLines = [ "delta" ]
                                        , chunkRev = 0
                                        }
                                    ]
                                    anchors
                            , \_ -> Expect.equal 1 (List.length indexed.chunkThreads)
                            , \_ ->
                                Expect.equal
                                    [ False, True ]
                                    (List.map (Session.isAnchorEdited chunk2) anchors)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Expected applyChunkEdit to succeed"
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
                            False

                    addNewNote lineNum body sess =
                        let
                            ( a, _ ) =
                                Session.startDrag "c1" NewSide lineNum False sess

                            ( b, _ ) =
                                Session.endDrag a

                            ( c, _ ) =
                                Session.submitComposer (Session.setComposerDraft body b)
                        in
                        c

                    s1 =
                        initSess
                            |> addNewNote 1 "Change a"
                            |> addNewNote 1 "Also change a"
                            |> addNewNote 5 "Change e"

                    ( s2, _ ) =
                        Session.applyEvents
                            [ AgentResponseEvent 1
                                { responses =
                                    [ { threadId = "th-1"
                                      , body = "Patch a"
                                      , proposal = Just (PatchProposalInput { oldText = "a\nb", newText = "a1\na2\nb" })
                                      }
                                    , { threadId = "th-2"
                                      , body = "Conflicting patch a"
                                      , proposal = Just (PatchProposalInput { oldText = "a\nb", newText = "a_alt\nb" })
                                      }
                                    , { threadId = "th-3"
                                      , body = "Patch e"
                                      , proposal = Just (PatchProposalInput { oldText = "d\ne", newText = "d\ne_fixed" })
                                      }
                                    ]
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
                                                        rec.proposal |> Maybe.map (\p -> ( t.anchor, p ))

                                                    UserMessage _ ->
                                                        Nothing
                                            )
                                        |> List.head
                                )
                in
                case Session.acceptProposal "th-1" "msg-4" s2 of
                    Ok ( s3, chunkAfterFirst ) ->
                        let
                            conflictApp =
                                getProp "th-2" s3
                                    |> Maybe.map (\( anc, p ) -> Session.evaluateProposal chunkAfterFirst anc p)

                            disjointApp =
                                getProp "th-3" s3
                                    |> Maybe.map (\( anc, p ) -> Session.evaluateProposal chunkAfterFirst anc p)
                        in
                        case Session.acceptProposal "th-3" "msg-6" s3 of
                            Ok ( s4, chunkAfterSecond ) ->
                                Expect.all
                                    [ \_ -> Expect.equal "a1\na2\nb\nc\nd\ne" chunkAfterFirst.current
                                    , \_ -> Expect.equal (Just ProposalOutdated) conflictApp
                                    , \_ ->
                                        Expect.equal
                                            (Just (PatchApplicable { startLine = 5, endLine = 6, nextCurrent = "a1\na2\nb\nc\nd\ne_fixed" }))
                                            disjointApp
                                    , \_ -> Expect.equal "a1\na2\nb\nc\nd\ne_fixed" chunkAfterSecond.current
                                    , \_ -> Expect.equal 2 chunkAfterSecond.rev
                                    , \_ ->
                                        Expect.equal
                                            (Just (ProposalAccepted { appliedAtRev = 1 }))
                                            (getProp "th-1" s4 |> Maybe.map (Tuple.second >> .decision))
                                    ]
                                    ()

                            Err err ->
                                Expect.fail ("Expected second disjoint accept to succeed: " ++ err)

                    Err err ->
                        Expect.fail ("Expected first accept to succeed: " ++ err)
        , test "ambiguous patch uses thread NewSide anchor proximity as tie-breaker" <|
            \_ ->
                let
                    initSess =
                        Session.fromInit
                            { sessionId = "prf_ambig"
                            , title = "Ambiguity"
                            , chunks =
                                [ { id = "c1"
                                  , title = "src/dup.ts"
                                  , language = Nothing
                                  , base = Nothing
                                  , current = "return null;\nconst x = 1;\nconst y = 2;\nreturn null;"
                                  }
                                ]
                            , agentStatus = AgentIdle
                            , events = []
                            }
                            Nothing
                            False

                    chunk =
                        initSess.chunks |> List.head

                    prop =
                        { id = "prop-1"
                        , change = Session.PatchChange { oldText = "return null;", newText = "return undefined;" }
                        , decision = ProposalPending
                        }

                    nearBottomAnchor =
                        LineAnchor
                            { side = NewSide
                            , startLine = 4
                            , endLine = 4
                            , quotedLines = [ "return null;" ]
                            , chunkRev = 0
                            }
                in
                case chunk of
                    Just c ->
                        Expect.all
                            [ \_ -> Expect.equal (ProposalAmbiguous 2) (Session.evaluateProposal c ChunkAnchor prop)
                            , \_ ->
                                Expect.equal
                                    (PatchApplicable
                                        { startLine = 4
                                        , endLine = 4
                                        , nextCurrent = "return null;\nconst x = 1;\nconst y = 2;\nreturn undefined;"
                                        }
                                    )
                                    (Session.evaluateProposal c nearBottomAnchor prop)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Missing chunk"
        , test "replace_chunk proposal updates mode/baseline and outdates sibling replace_chunk at same rev" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Rewrite as net-new"

                    ( s2, _ ) =
                        Session.applyEvents
                            [ AgentResponseEvent 1
                                { responses =
                                    [ { threadId = "th-1"
                                      , body = "Option A"
                                      , proposal = Just (ReplaceChunkProposalInput { base = Nothing, current = "export const b = 42;" })
                                      }
                                    , { threadId = "th-1"
                                      , body = "Option B"
                                      , proposal = Just (ReplaceChunkProposalInput { base = Just "old", current = "export const b = 99;" })
                                      }
                                    ]
                                }
                            ]
                            s1
                in
                case Session.acceptProposal "th-1" "msg-2" s2 of
                    Ok ( s3, chunk3 ) ->
                        let
                            secondProposal =
                                s3.threads
                                    |> List.head
                                    |> Maybe.andThen
                                        (\t ->
                                            t.messages
                                                |> List.filterMap
                                                    (\m ->
                                                        case m of
                                                            AgentMessage rec ->
                                                                if rec.id == "msg-3" then
                                                                    rec.proposal

                                                                else
                                                                    Nothing

                                                            UserMessage _ ->
                                                                Nothing
                                                    )
                                                |> List.head
                                        )
                        in
                        Expect.all
                            [ \_ -> Expect.equal False (Session.isChunkDiff chunk3)
                            , \_ -> Expect.equal "export const b = 42;" chunk3.current
                            , \_ -> Expect.equal 1 chunk3.rev
                            , \_ ->
                                Expect.equal
                                    (Just ProposalOutdated)
                                    (Maybe.map (Session.evaluateProposal chunk3 ChunkAnchor) secondProposal)
                            ]
                            ()

                    Err err ->
                        Expect.fail ("Expected replace_chunk accept to succeed: " ++ err)
        , test "rejecting a proposal requires a reason, queues a user message, and enables Agent Turn" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Check b"

                    ( s2, _ ) =
                        Session.applyEvents
                            [ AgentResponseEvent 1
                                { responses =
                                    [ { threadId = "th-1"
                                      , body = "Set b = 4"
                                      , proposal = Just (PatchProposalInput { oldText = "const b = 3;", newText = "const b = 4;" })
                                      }
                                    ]
                                }
                            ]
                            s1

                    -- Mark initial user message sent so only the rejection note is pending
                    s2Sent =
                        s2
                            |> Session.markTurnSending (Dict.singleton "th-1" [ "msg-1" ])
                            |> Session.confirmTurnSent
                            |> (\sess -> { sess | turnState = Idle, pendingByThread = Dict.empty })

                    ( s3, opened ) =
                        Session.startRejectProposal "th-1" "msg-2" s2Sent

                    ( s3Empty, submittedEmpty ) =
                        Session.submitRejectProposal s3

                    s4 =
                        Session.setRejectReason "Keep b = 3 for backwards compatibility" s3Empty

                    ( s5, submitted ) =
                        Session.submitRejectProposal s4

                    turnPayload =
                        Prompt.buildTurnPayload s5
                in
                Expect.all
                    [ \_ -> Expect.equal True opened
                    , \_ -> Expect.equal False submittedEmpty
                    , \_ -> Expect.equal True (Session.hasUnsavedDrafts s4)
                    , \_ -> Expect.equal True submitted
                    , \_ -> Expect.equal False (Session.hasUnsavedDrafts s5)
                    , \_ -> Expect.equal 1 (Session.countPendingMessages s5.threads)
                    , \_ -> Expect.equal [ "th-1" ] turnPayload.threadIds
                    , \_ -> Expect.equal True (String.contains "REJECTED by user" turnPayload.prompt)
                    , \_ -> Expect.equal True (String.contains "## Current chunk contents" turnPayload.prompt)
                    ]
                    ()
        , test "requestProposalFix queues a fix request for an outdated proposal" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Check b"

                    ( s2, _ ) =
                        Session.applyEvents
                            [ AgentResponseEvent 1
                                { responses =
                                    [ { threadId = "th-1"
                                      , body = "Bad patch"
                                      , proposal = Just (PatchProposalInput { oldText = "nonexistent line", newText = "const b = 4;" })
                                      }
                                    ]
                                }
                            ]
                            s1

                    s2Idle =
                        s2
                            |> Session.markTurnSending (Dict.singleton "th-1" [ "msg-1" ])
                            |> Session.confirmTurnSent
                            |> (\sess -> { sess | turnState = Idle, pendingByThread = Dict.empty })

                    ( s3, didRequest ) =
                        Session.requestProposalFix "th-1" "msg-2" s2Idle
                in
                Expect.all
                    [ \_ -> Expect.equal True didRequest
                    , \_ -> Expect.equal 1 (Session.countPendingMessages s3.threads)
                    ]
                    ()
        , test "Codec round-trips evolved chunk edits, proposals, and detached anchors and Prompt.buildFinishPrompt includes updated chunks" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Change b to 5"

                    ( s2, _ ) =
                        Session.applyEvents
                            [ AgentResponseEvent 1
                                { responses =
                                    [ { threadId = "th-1"
                                      , body = "Updating b to 5"
                                      , proposal = Just (PatchProposalInput { oldText = "const b = 3;", newText = "const b = 5;" })
                                      }
                                    ]
                                }
                            ]
                            s1
                in
                case Session.acceptProposal "th-1" "msg-2" s2 of
                    Ok ( s3, _ ) ->
                        let
                            encoded =
                                Codec.encodePersistedState s3

                            decodedResult =
                                Codec.decodePersistedState encoded

                            finishPrompt =
                                Prompt.buildFinishPrompt s3
                        in
                        case decodedResult of
                            Ok (Just persisted) ->
                                let
                                    reloaded =
                                        Session.fromInit
                                            { sessionId = s3.sessionId
                                            , title = s3.title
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
                                            (Just persisted)
                                            False

                                    reloadedChunk =
                                        List.head reloaded.chunks
                                in
                                Expect.all
                                    [ \_ -> Expect.equal (Just "const a = 1;\nconst b = 5;\n") (Maybe.map .current reloadedChunk)
                                    , \_ -> Expect.equal (Just 1) (Maybe.map .rev reloadedChunk)
                                    , \_ -> Expect.equal True (String.contains "## Updated chunk contents" finishPrompt)
                                    , \_ -> Expect.equal True (String.contains "const b = 5;" finishPrompt)
                                    , \_ -> Expect.equal True (String.contains "ACCEPTED by user at rev 1" finishPrompt)
                                    ]
                                    ()

                            Ok Nothing ->
                                Expect.fail "Expected persisted state to decode as Just"

                            Err err ->
                                Expect.fail ("Codec decode failed: " ++ Debug.toString err)

                    Err err ->
                        Expect.fail ("Expected acceptProposal to succeed: " ++ err)
        , test "acceptProposal is blocked while an agent turn is in progress" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Check b"

                    ( s2, _ ) =
                        Session.applyEvents
                            [ AgentResponseEvent 1
                                { responses =
                                    [ { threadId = "th-1"
                                      , body = "Set b = 4"
                                      , proposal = Just (PatchProposalInput { oldText = "const b = 3;", newText = "const b = 4;" })
                                      }
                                    ]
                                }
                            ]
                            s1

                    sBusy =
                        s2
                            |> Session.markTurnSending (Dict.singleton "th-1" [ "msg-1" ])
                            |> Session.confirmTurnSent
                in
                case Session.acceptProposal "th-1" "msg-2" sBusy of
                    Err _ ->
                        Expect.pass

                    Ok _ ->
                        Expect.fail "Expected acceptProposal to fail while polling"
        , test "applyChunkEdit reconciles an active Composing anchor" <|
            \_ ->
                let
                    ( s1, _ ) =
                        Session.startDrag "c1" NewSide 2 False sampleSession

                    ( s2, _ ) =
                        Session.endDrag s1
                in
                case
                    Session.applyChunkEdit
                        { chunkId = "c1"
                        , nextBase = Just "const a = 1;\nconst b = 2;\n"
                        , nextCurrent = "const header = 0;\nconst a = 1;\nconst b = 3;\n"
                        , sourceThreadId = Nothing
                        }
                        s2
                of
                    Just ( s3, _ ) ->
                        case s3.interaction of
                            Composing comp ->
                                Expect.equal
                                    (LineAnchor
                                        { side = NewSide
                                        , startLine = 3
                                        , endLine = 3
                                        , quotedLines = [ "const b = 3;" ]
                                        , chunkRev = 0
                                        }
                                    )
                                    comp.anchor

                            _ ->
                                Expect.fail "Expected Composing interaction to remain open"

                    Nothing ->
                        Expect.fail "Expected applyChunkEdit to succeed"
        , test "Codec.decodePersistedState remains backward-compatible with pre-proposal snapshots" <|
            \_ ->
                let
                    legacyJson =
                        """
                        {
                          "threads": [
                            {
                              "id": "th-1",
                              "chunkId": "c1",
                              "anchor": { "kind": "chunk" },
                              "resolved": false,
                              "messages": [
                                { "id": "msg-1", "author": "agent", "body": "Legacy reply" }
                              ]
                            }
                          ],
                          "nextThreadNum": 2,
                          "nextMsgNum": 2,
                          "lastAppliedSeq": 1,
                          "replyDrafts": {},
                          "collapsedChunks": [],
                          "collapsedThreads": [],
                          "pendingByThread": {}
                        }
                        """
                in
                case Decode.decodeString Decode.value legacyJson |> Result.andThen Codec.decodePersistedState of
                    Ok (Just persisted) ->
                        Expect.all
                            [ \_ -> Expect.equal Dict.empty persisted.chunkEdits
                            , \_ -> Expect.equal 1 persisted.nextProposalNum
                            , \_ -> Expect.equal 1 (List.length persisted.threads)
                            ]
                            ()

                    _ ->
                        Expect.fail "Expected legacy persisted JSON to decode cleanly"
        , test "replace_chunk with unrelated code detaches line threads even when blank lines or braces match" <|
            \_ ->
                let
                    authSess =
                        Session.fromInit
                            { sessionId = "prf_rewrite"
                            , title = "Rewrite detach"
                            , chunks =
                                [ { id = "c1"
                                  , title = "src/auth.ts"
                                  , language = Just "typescript"
                                  , base = Nothing
                                  , current = "function requireAuth(header: string) {\n  if (!header) {\n    throw new Error('missing');\n  }\n\n  return header;\n}"
                                  }
                                ]
                            , agentStatus = AgentIdle
                            , events = []
                            }
                            Nothing
                            False

                    ( d1, _ ) =
                        Session.startDrag "c1" NewSide 2 False authSess

                    d2 =
                        Session.updateDrag "c1" NewSide 5 d1

                    ( d3, _ ) =
                        Session.endDrag d2

                    ( s1, _ ) =
                        Session.submitComposer (Session.setComposerDraft "Check header" d3)

                    ( o1, _ ) =
                        Session.openChunkNote "c1" s1

                    ( s2, _ ) =
                        Session.submitComposer (Session.setComposerDraft "Rewrite as rate limiter" o1)

                    ( s3, _ ) =
                        Session.applyEvents
                            [ AgentResponseEvent 1
                                { responses =
                                    [ { threadId = "th-2"
                                      , body = "Swapped to token bucket"
                                      , proposal =
                                            Just
                                                (ReplaceChunkProposalInput
                                                    { base = Nothing
                                                    , current = "function allow(tokens: number) {\n  if (tokens < 1) {\n    return false;\n  }\n\n  return true;\n}"
                                                    }
                                                )
                                      }
                                    ]
                                }
                            ]
                            s2
                in
                case Session.acceptProposal "th-2" "msg-3" s3 of
                    Ok ( s4, _ ) ->
                        let
                            th1Anchor =
                                s4.threads |> List.head |> Maybe.map .anchor
                        in
                        Expect.equal
                            (Just
                                (DetachedAnchor
                                    { originalSide = NewSide
                                    , originalStartLine = 2
                                    , originalEndLine = 5
                                    , quotedLines = [ "  if (!header) {", "    throw new Error('missing');", "  }", "" ]
                                    , originalRev = 0
                                    , detachedAtRev = 1
                                    }
                                )
                            )
                            th1Anchor

                    Err err ->
                        Expect.fail ("Expected replace_chunk accept to succeed: " ++ err)
        ]
