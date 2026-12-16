module SessionTest exposing (suite)

import Array
import Dict
import Diff exposing (Side(..))
import Expect
import Prompt
import Session
    exposing
        ( AgentStatus(..)
        , Anchor(..)
        , Interaction(..)
        , Message(..)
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
                                , events = [ AgentResponseEvent 1 { responses = [ { threadId = "th-1", body = "First reply" } ] } ]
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
                                , events = [ AgentResponseEvent 2 { responses = [ { threadId = "th-1", body = "Second reply" } ] } ]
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
                            [ AgentResponseEvent 1 { responses = [ { threadId = "th-1", body = "Looks good" } ] } ]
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
                                , events = [ AgentResponseEvent 1 { responses = [ { threadId = "th-1", body = "Replied to 1" } ] } ]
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
                                , events = [ AgentResponseEvent 1 { responses = [ { threadId = "th-999", body = "Wrong id" } ] } ]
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
                                { threads = s2.threads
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
        ]
