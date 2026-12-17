module TurnTest exposing (suite)

import Anchor exposing (Anchor(..), AnchorPosition(..))
import Diff exposing (Side(..))
import Expect
import Proposal exposing (ProposalChange(..))
import Session
import Session.Composer as Composer
import Session.Model as SessionModel
    exposing
        ( AgentStatus(..)
        , SessionEvent(..)
        , TurnState(..)
        )
import Session.Turn as Turn
import Set
import Test exposing (Test, describe, test)
import TestHelpers exposing (addLineNote, sampleSession)


suite : Test
suite =
    describe "Session.Turn"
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
        , test "proactive agent threads seed at init without duplicating on reload" <|
            \_ ->
                let
                    initPayload =
                        { sessionId = "prf_seed"
                        , title = "Seeded review"
                        , chunks =
                            [ { id = "c1"
                              , title = "src/app.ts"
                              , language = Just "typescript"
                              , base = Just "const a = 1;\nconst b = 2;\n"
                              , current = "const a = 1;\nconst b = 3;\n"
                              }
                            ]
                        , agentStatus = AgentIdle
                        , events =
                            [ AgentThreadsEvent 1
                                { threads =
                                    [ { chunkId = "c1"
                                      , body = "Consider making b configurable"
                                      , lineRange = Just { side = NewSide, startLine = 2, endLine = 2 }
                                      , proposal = Just (PatchChange { oldText = "const b = 3;", newText = "const b = 4;" })
                                      }
                                    , { chunkId = "c1"
                                      , body = "Overall structure looks good"
                                      , lineRange = Nothing
                                      , proposal = Nothing
                                      }
                                    ]
                                }
                            ]
                        }

                    firstLoad =
                        Session.fromInit initPayload Nothing

                    reloaded =
                        Session.fromInit initPayload (Just (Session.toPersisted firstLoad))
                in
                Expect.all
                    [ \_ -> Expect.equal 2 (List.length firstLoad.threads)
                    , \_ -> Expect.equal 1 firstLoad.lastAppliedSeq
                    , \_ -> Expect.equal 3 firstLoad.nextThreadNum
                    , \_ -> Expect.equal 0 (SessionModel.countPendingMessages firstLoad.threads)
                    , \_ -> Expect.equal False (SessionModel.hasUserActivity firstLoad)
                    , \_ -> Expect.equal 2 (List.length reloaded.threads)
                    , \_ -> Expect.equal firstLoad.threads reloaded.threads
                    ]
                    ()
        , test "proactive agent thread uncollapses chunk and supports user reply into Agent Turn" <|
            \_ ->
                let
                    collapsed =
                        Composer.toggleChunk "c1" sampleSession

                    withAgentThread =
                        Turn.applyEvents
                            [ AgentThreadsEvent 1
                                { threads =
                                    [ { chunkId = "c1"
                                      , body = "Watch out for line 2"
                                      , lineRange = Just { side = NewSide, startLine = 2, endLine = 2 }
                                      , proposal = Nothing
                                      }
                                    ]
                                }
                            ]
                            collapsed

                    withReply =
                        withAgentThread
                            |> Composer.updateReplyDraft "th-1" "Good catch, let's fix it"
                            |> Composer.addReply "th-1"
                in
                Expect.all
                    [ \_ -> Expect.equal True (Set.member "c1" collapsed.collapsedChunks)
                    , \_ -> Expect.equal False (Set.member "c1" withAgentThread.collapsedChunks)
                    , \_ -> Expect.equal False (SessionModel.hasUserActivity withAgentThread)
                    , \_ -> Expect.equal Nothing (Turn.prepareTurn withAgentThread)
                    , \_ -> Expect.equal True (SessionModel.hasUserActivity withReply)
                    , \_ -> Expect.equal (Just [ "th-1" ]) (Turn.prepareTurn withReply |> Maybe.map .threadIds)
                    , \_ ->
                        Expect.equal
                            (Just
                                (LineAnchor
                                    { origin = { side = NewSide, rev = 0, startLine = 2, endLine = 2, quotedLines = [ "const b = 3;" ] }
                                    , position = Attached { side = NewSide, startLine = 2, endLine = 2 }
                                    }
                                )
                            )
                            (withAgentThread.threads |> List.head |> Maybe.map .anchor)
                    ]
                    ()
        ]
