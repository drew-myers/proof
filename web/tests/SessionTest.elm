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
        , AnchorPosition(..)
        , Interaction(..)
        , Message(..)
        , ProposalApplicability(..)
        , ProposalChange(..)
        , ProposalDecision(..)
        , ReplaceBaseline(..)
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


sendAndDeliver : List Session.ThreadReply -> SessionModel -> SessionModel
sendAndDeliver replies session =
    let
        payload =
            Prompt.buildTurnPayload session

        sent =
            session
                |> Session.markTurnSending payload.pendingByThread
                |> Session.confirmTurnSent

        ( polling, maybeTurnId ) =
            Session.beginPoll sent

        turnId =
            Maybe.withDefault 0 maybeTurnId

        ( delivered, _ ) =
            Session.handleStatusPoll
                turnId
                (Ok
                    { agentStatus = AgentIdle
                    , events = [ AgentResponseEvent (session.lastAppliedSeq + 1) { responses = replies } ]
                    }
                )
                polling
    in
    delivered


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
        , test "line anchor stores immutable origin and attached position" <|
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
                            , origin =
                                { rev = 0
                                , startLine = 2
                                , endLine = 2
                                , quotedLines = [ "const b = 3;" ]
                                }
                            , position = Attached { startLine = 2, endLine = 2 }
                            }
                        )
                    )
                    maybeAnchor
        , test "Prompt.buildTurnPayload returns exact threadIds and pending entries with chunkRev" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Check line 2"

                    payload =
                        Prompt.buildTurnPayload s1
                in
                Expect.all
                    [ \_ -> Expect.equal [ "th-1" ] payload.threadIds
                    , \_ -> Expect.equal (Dict.singleton "th-1" { msgIds = [ "msg-1" ], chunkRev = 0 }) payload.pendingByThread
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
                                    [ LineAnchor
                                        { side = NewSide
                                        , origin = { rev = 0, startLine = 1, endLine = 1, quotedLines = [ "line 1" ] }
                                        , position = Attached { startLine = 1, endLine = 1 }
                                        }
                                    , LineAnchor
                                        { side = NewSide
                                        , origin = { rev = 0, startLine = 4, endLine = 5, quotedLines = [ "line 4", "line 5" ] }
                                        , position = Attached { startLine = 6, endLine = 7 }
                                        }
                                    , LineAnchor
                                        { side = OldSide
                                        , origin = { rev = 0, startLine = 2, endLine = 2, quotedLines = [ "old line 2" ] }
                                        , position = Attached { startLine = 2, endLine = 2 }
                                        }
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
        , test "applyChunkEdit detaches deleted anchor while keeping origin intact and follows sourceThreadId replacement" <|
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
                                Session.indexThreadsForChunk chunk2 s2.threads
                        in
                        Expect.all
                            [ \_ ->
                                Expect.equal
                                    [ LineAnchor
                                        { side = NewSide
                                        , origin = { rev = 0, startLine = 2, endLine = 2, quotedLines = [ "beta" ] }
                                        , position = Detached { atRev = 1 }
                                        }
                                    , LineAnchor
                                        { side = NewSide
                                        , origin = { rev = 0, startLine = 4, endLine = 4, quotedLines = [ "delta" ] }
                                        , position = Attached { startLine = 3, endLine = 4 }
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
        , test "detaching after an earlier remap preserves original rev-0 startLine/endLine and quotedLines" <|
            \_ ->
                let
                    baseSess =
                        Session.fromInit
                            { sessionId = "prf_origin"
                            , title = "Origin rev consistency"
                            , chunks =
                                [ { id = "c1"
                                  , title = "src/app.ts"
                                  , language = Nothing
                                  , base = Nothing
                                  , current = "l1\nl2\nl3\nl4\nl5\nl6"
                                  }
                                ]
                            , agentStatus = AgentIdle
                            , events = []
                            }
                            Nothing
                            False

                    ( d1, _ ) =
                        Session.startDrag "c1" NewSide 2 False baseSess

                    d2 =
                        Session.updateDrag "c1" NewSide 5 d1

                    ( d3, _ ) =
                        Session.endDrag d2

                    ( s1, _ ) =
                        Session.submitComposer (Session.setComposerDraft "Check 2..5" d3)
                in
                -- Rev 1: same-thread patch shrinks lines 2..5 to 2 lines (2..3)
                case
                    Session.applyChunkEdit
                        { chunkId = "c1"
                        , nextBase = Nothing
                        , nextCurrent = "l1\nshortA\nshortB\nl6"
                        , sourceThreadId = Just "th-1"
                        }
                        s1
                of
                    Just ( s2, _ ) ->
                        -- Rev 2: external edit replaces shortA/shortB completely
                        case
                            Session.applyChunkEdit
                                { chunkId = "c1"
                                , nextBase = Nothing
                                , nextCurrent = "l1\nunrelated\nl6"
                                , sourceThreadId = Nothing
                                }
                                s2
                        of
                            Just ( s3, _ ) ->
                                let
                                    th1 =
                                        List.head s3.threads
                                in
                                Expect.all
                                    [ \_ ->
                                        Expect.equal
                                            (Just
                                                (LineAnchor
                                                    { side = NewSide
                                                    , origin = { rev = 0, startLine = 2, endLine = 5, quotedLines = [ "l2", "l3", "l4", "l5" ] }
                                                    , position = Detached { atRev = 2 }
                                                    }
                                                )
                                            )
                                            (Maybe.map .anchor th1)
                                    , \_ ->
                                        Expect.equal
                                            (Just "L2-L5 · detached")
                                            (Maybe.map (.anchor >> Prompt.formatAnchorLabel) th1)
                                    ]
                                    ()

                            Nothing ->
                                Expect.fail "Expected second edit to succeed"

                    Nothing ->
                        Expect.fail "Expected first edit to succeed"
        , test "restoring a removed line promotes an OldSide thread to NewSide so it stays visible" <|
            \_ ->
                let
                    ( d1, _ ) =
                        Session.startDrag "c1" OldSide 2 False sampleSession

                    ( d2, _ ) =
                        Session.endDrag d1

                    ( s1, _ ) =
                        Session.submitComposer (Session.setComposerDraft "Bring back b = 2" d2)

                    s2 =
                        sendAndDeliver
                            [ { threadId = "th-1"
                              , body = "Restoring b = 2"
                              , proposal = Just (PatchChange { oldText = "const b = 3;", newText = "const b = 2;" })
                              }
                            ]
                            s1
                in
                case Session.acceptProposal "th-1" "msg-2" s2 of
                    Ok ( s3, chunk3 ) ->
                        let
                            indexed =
                                Session.indexThreadsForChunk chunk3 s3.threads

                            th1Anchor =
                                s3.threads |> List.head |> Maybe.map .anchor
                        in
                        Expect.all
                            [ \_ ->
                                Expect.equal
                                    (Just
                                        (LineAnchor
                                            { side = NewSide
                                            , origin = { rev = 0, startLine = 2, endLine = 2, quotedLines = [ "const b = 2;" ] }
                                            , position = Attached { startLine = 2, endLine = 2 }
                                            }
                                        )
                                    )
                                    th1Anchor
                            , \_ -> Expect.equal 1 (Dict.get ( "new", 2 ) indexed.byRow |> Maybe.map List.length |> Maybe.withDefault 0)
                            , \_ -> Expect.equal 0 (List.length indexed.chunkThreads)
                            ]
                            ()

                    Err err ->
                        Expect.fail ("Expected acceptProposal to succeed: " ++ err)
        , test "detaching an active composer routes it off-row so it renders in topDrawer" <|
            \_ ->
                let
                    ( d1, _ ) =
                        Session.startDrag "c1" NewSide 2 False sampleSession

                    ( d2, _ ) =
                        Session.endDrag d1

                    s1 =
                        Session.setComposerDraft "Unsaved note on line 2" d2
                in
                case
                    Session.applyChunkEdit
                        { chunkId = "c1"
                        , nextBase = Just "const a = 1;\nconst b = 2;\n"
                        , nextCurrent = "const a = 1;\nconst totallyNew = 99;\n"
                        , sourceThreadId = Nothing
                        }
                        s1
                of
                    Just ( s2, chunk2 ) ->
                        case s2.interaction of
                            Composing comp ->
                                Expect.all
                                    [ \_ -> Expect.equal "Unsaved note on line 2" comp.draft
                                    , \_ -> Expect.equal False (Session.isAnchorAttachedToRow chunk2 comp.anchor)
                                    ]
                                    ()

                            _ ->
                                Expect.fail "Expected Composing to remain active"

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
                                                        rec.proposal |> Maybe.map (\p -> ( t, p ))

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
                                    |> Maybe.map (\( th, p ) -> Session.evaluateProposal chunkAfterFirst th p)

                            disjointApp =
                                getProp "th-3" s3
                                    |> Maybe.map (\( th, p ) -> Session.evaluateProposal chunkAfterFirst th p)
                        in
                        case Session.acceptProposal "th-3" "msg-6" s3 of
                            Ok ( s4, chunkAfterSecond ) ->
                                Expect.all
                                    [ \_ -> Expect.equal "a1\na2\nb\nc\nd\ne" chunkAfterFirst.current
                                    , \_ -> Expect.equal (Just ProposalOutdated) conflictApp
                                    , \_ ->
                                        Expect.equal
                                            (Just
                                                (ProposalApplicable
                                                    { edit =
                                                        { chunkId = "c1"
                                                        , nextBase = Just "a\nb\nc\nd\ne"
                                                        , nextCurrent = "a1\na2\nb\nc\nd\ne_fixed"
                                                        , sourceThreadId = Just "th-3"
                                                        }
                                                    , lineRange = Just ( 5, 6 )
                                                    , baselineNote = Nothing
                                                    }
                                                )
                                            )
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
        , test "ambiguous patch uses proximity tie-breaker only within radius of 5 lines" <|
            \_ ->
                let
                    lines =
                        [ "top"
                        , "l2"
                        , "l3"
                        , "l4"
                        , "l5"
                        , "l6"
                        , "l7"
                        , "return null;"
                        , "l9"
                        , "l10"
                        , "l11"
                        , "return null;"
                        ]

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
                            False

                    prop =
                        { change = PatchChange { oldText = "return null;", newText = "return undefined;" }
                        , targetRev = 0
                        , decision = ProposalPending
                        }

                    mkThread anchor =
                        { id = "th-1"
                        , chunkId = "c1"
                        , anchor = anchor
                        , resolved = False
                        , messages = []
                        }

                    farAnchor =
                        LineAnchor
                            { side = NewSide
                            , origin = { rev = 0, startLine = 1, endLine = 1, quotedLines = [ "top" ] }
                            , position = Attached { startLine = 1, endLine = 1 }
                            }

                    nearAnchor =
                        LineAnchor
                            { side = NewSide
                            , origin = { rev = 0, startLine = 12, endLine = 12, quotedLines = [ "return null;" ] }
                            , position = Attached { startLine = 12, endLine = 12 }
                            }
                in
                case List.head initSess.chunks of
                    Just c ->
                        Expect.all
                            [ \_ -> Expect.equal (ProposalAmbiguous 2) (Session.evaluateProposal c (mkThread ChunkAnchor) prop)
                            , \_ -> Expect.equal (ProposalAmbiguous 2) (Session.evaluateProposal c (mkThread farAnchor) prop)
                            , \_ ->
                                case Session.evaluateProposal c (mkThread nearAnchor) prop of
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
                            False

                    prop =
                        { change = PatchChange { oldText = "const b = 2;\n", newText = "const b = 3;\n" }
                        , targetRev = 0
                        , decision = ProposalPending
                        }

                    th =
                        { id = "th-1", chunkId = "c1", anchor = ChunkAnchor, resolved = False, messages = [] }
                in
                case List.head initSess.chunks of
                    Just c ->
                        case Session.evaluateProposal c th prop of
                            ProposalApplicable info ->
                                Expect.equal "const a = 1;\nconst b = 3;" info.edit.nextCurrent

                            other ->
                                Expect.fail ("Expected ProposalApplicable at EOF, got " ++ Debug.toString other)

                    Nothing ->
                        Expect.fail "Missing chunk"
        , test "replace_chunk KeepBaseline preserves diff baseline and stamps targetRev at send time" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Update b without swapping baseline"

                    s2 =
                        sendAndDeliver
                            [ { threadId = "th-1"
                              , body = "Keep baseline"
                              , proposal = Just (ReplaceChunkChange { baseline = KeepBaseline, current = "const a = 1;\nconst b = 42;\n" })
                              }
                            , { threadId = "th-1"
                              , body = "Option B"
                              , proposal = Just (ReplaceChunkChange { baseline = SetBaseline Nothing, current = "export const b = 99;" })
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
                                                                    rec.proposal |> Maybe.map (\p -> ( t, p ))

                                                                else
                                                                    Nothing

                                                            UserMessage _ ->
                                                                Nothing
                                                    )
                                                |> List.head
                                        )
                        in
                        Expect.all
                            [ \_ -> Expect.equal (Just "const a = 1;\nconst b = 2;\n") chunk3.base
                            , \_ -> Expect.equal "const a = 1;\nconst b = 42;\n" chunk3.current
                            , \_ -> Expect.equal 1 chunk3.rev
                            , \_ ->
                                Expect.equal
                                    (Just ProposalOutdated)
                                    (Maybe.map (\( t, p ) -> Session.evaluateProposal chunk3 t p) secondProposal)
                            ]
                            ()

                    Err err ->
                        Expect.fail ("Expected replace_chunk accept to succeed: " ++ err)
        , test "unsolicited/late replace_chunk reply without pendingByThread entry is marked outdated" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "First note"

                    -- Simulate reply arriving when pendingByThread was cleared (e.g. after lost-contact)
                    ( s2, _ ) =
                        Session.applyEvents
                            [ AgentResponseEvent 1
                                { responses =
                                    [ { threadId = "th-1"
                                      , body = "Late full rewrite"
                                      , proposal = Just (ReplaceChunkChange { baseline = SetBaseline Nothing, current = "late" })
                                      }
                                    ]
                                }
                            ]
                            s1
                in
                case Session.acceptProposal "th-1" "msg-2" s2 of
                    Err _ ->
                        Expect.pass

                    Ok _ ->
                        Expect.fail "Expected late replace_chunk without send-time rev to be outdated"
        , test "rejecting a proposal requires a reason, queues a user message, and does not duplicate reason in prompt" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Check b"

                    s2 =
                        sendAndDeliver
                            [ { threadId = "th-1"
                              , body = "Set b = 4"
                              , proposal = Just (PatchChange { oldText = "const b = 3;", newText = "const b = 4;" })
                              }
                            ]
                            s1

                    ( s3, opened ) =
                        Session.startRejectProposal "th-1" "msg-2" s2

                    ( s3Empty, submittedEmpty ) =
                        Session.submitRejectProposal s3

                    s4 =
                        Session.setRejectReason "Keep b = 3 for backwards compatibility" s3Empty

                    ( s5, submitted ) =
                        Session.submitRejectProposal s4

                    turnPayload =
                        Prompt.buildTurnPayload s5

                    reasonOccurrences =
                        String.indexes "Keep b = 3 for backwards compatibility" turnPayload.prompt |> List.length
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
                    , \_ -> Expect.equal 1 reasonOccurrences
                    , \_ -> Expect.equal True (String.contains "## Current chunk contents" turnPayload.prompt)
                    ]
                    ()
        , test "requestProposalFix and dismissProposal handle unmatchable proposals cleanly" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Check b"

                    s2 =
                        sendAndDeliver
                            [ { threadId = "th-1"
                              , body = "Bad patch 1"
                              , proposal = Just (PatchChange { oldText = "nonexistent line", newText = "const b = 4;" })
                              }
                            , { threadId = "th-1"
                              , body = "Bad patch 2"
                              , proposal = Just (PatchChange { oldText = "also nonexistent", newText = "const b = 5;" })
                              }
                            ]
                            s1

                    ( s3, didDismiss ) =
                        Session.dismissProposal "th-1" "msg-2" s2

                    ( s4, didRequest ) =
                        Session.requestProposalFix "th-1" "msg-3" s3

                    turnPrompt =
                        (Prompt.buildTurnPayload s4).prompt
                in
                Expect.all
                    [ \_ -> Expect.equal True didDismiss
                    , \_ -> Expect.equal True didRequest
                    , \_ -> Expect.equal 1 (Session.countPendingMessages s4.threads)
                    , \_ -> Expect.equal True (String.contains "DISMISSED by user" turnPrompt)
                    , \_ -> Expect.equal True (String.contains "FIX REQUESTED by user" turnPrompt)
                    ]
                    ()
        , test "Codec round-trips evolved chunk edits and proposals and Prompt.buildFinishPrompt includes updated chunks" <|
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

                    s2 =
                        sendAndDeliver
                            [ { threadId = "th-1"
                              , body = "Set b = 4"
                              , proposal = Just (PatchChange { oldText = "const b = 3;", newText = "const b = 4;" })
                              }
                            ]
                            s1

                    sBusy =
                        s2
                            |> Session.markTurnSending (Dict.singleton "th-1" { msgIds = [ "msg-1" ], chunkRev = 0 })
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
                                        , origin = { rev = 0, startLine = 2, endLine = 2, quotedLines = [ "const b = 3;" ] }
                                        , position = Attached { startLine = 3, endLine = 3 }
                                        }
                                    )
                                    comp.anchor

                            _ ->
                                Expect.fail "Expected Composing interaction to remain open"

                    Nothing ->
                        Expect.fail "Expected applyChunkEdit to succeed"
        , test "Codec.decodePersistedState stays backward-compatible yet rejects malformed optional fields" <|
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
                          "pendingByThread": { "th-1": ["msg-1"] }
                        }
                        """

                    corruptJson =
                        """
                        {
                          "chunkEdits": "not-an-object",
                          "threads": [],
                          "nextThreadNum": 1,
                          "nextMsgNum": 1,
                          "lastAppliedSeq": 0,
                          "replyDrafts": {}
                        }
                        """

                    decodeStr raw =
                        Decode.decodeString Decode.value raw |> Result.andThen Codec.decodePersistedState
                in
                Expect.all
                    [ \_ ->
                        case decodeStr legacyJson of
                            Ok (Just persisted) ->
                                Expect.all
                                    [ \_ -> Expect.equal Dict.empty persisted.chunkEdits
                                    , \_ -> Expect.equal 1 (List.length persisted.threads)
                                    , \_ -> Expect.equal (Just { msgIds = [ "msg-1" ], chunkRev = -1 }) (Dict.get "th-1" persisted.pendingByThread)
                                    ]
                                    ()

                            _ ->
                                Expect.fail "Expected legacy persisted JSON to decode cleanly"
                    , \_ ->
                        case decodeStr corruptJson of
                            Err _ ->
                                Expect.pass

                            Ok _ ->
                                Expect.fail "Expected malformed chunkEdits field to fail decoding"
                    ]
                    ()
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

                    s3 =
                        sendAndDeliver
                            [ { threadId = "th-2"
                              , body = "Swapped to token bucket"
                              , proposal =
                                    Just
                                        (ReplaceChunkChange
                                            { baseline = SetBaseline Nothing
                                            , current = "function allow(tokens: number) {\n  if (tokens < 1) {\n    return false;\n  }\n\n  return true;\n}"
                                            }
                                        )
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
                                (LineAnchor
                                    { side = NewSide
                                    , origin =
                                        { rev = 0
                                        , startLine = 2
                                        , endLine = 5
                                        , quotedLines = [ "  if (!header) {", "    throw new Error('missing');", "  }", "" ]
                                        }
                                    , position = Detached { atRev = 1 }
                                    }
                                )
                            )
                            th1Anchor

                    Err err ->
                        Expect.fail ("Expected replace_chunk accept to succeed: " ++ err)
        ]
