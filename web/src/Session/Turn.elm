module Session.Turn exposing
    ( applyEvents
    , beginPoll
    , confirmTurnSent
    , failTurnPost
    , handleStatusPoll
    , markTurnSending
    , prepareTurn
    , reconcileUnansweredOnIdle
    )

import Anchor
import Dict
import Proposal exposing (ProposalDecision(..))
import Session.Model
    exposing
        ( AgentStatus(..)
        , Message(..)
        , PreparedTurn
        , SessionEvent(..)
        , SessionModel
        , StatusPayload
        , Thread
        , TurnState(..)
        , hasUnsentUserMessage
        , isEditingChunk
        )
import Set exposing (Set)


prepareTurn : SessionModel -> Maybe PreparedTurn
prepareTurn session =
    if session.turnState /= Idle || isEditingChunk session.interaction then
        Nothing

    else
        let
            pendingThreads =
                List.filter (\t -> not t.resolved && hasUnsentUserMessage t) session.threads
        in
        if List.isEmpty pendingThreads then
            Nothing

        else
            let
                threadIds =
                    List.map .id pendingThreads

                unsentIdsFor thread =
                    thread.messages
                        |> List.filterMap
                            (\m ->
                                case m of
                                    UserMessage rec ->
                                        if not rec.sent then
                                            Just rec.id

                                        else
                                            Nothing

                                    AgentMessage _ ->
                                        Nothing
                            )

                pendingByThread =
                    pendingThreads
                        |> List.map (\t -> ( t.id, unsentIdsFor t ))
                        |> Dict.fromList

                pendingChunkIds =
                    pendingThreads
                        |> List.map .chunkId
                        |> Set.fromList

                sentSnapshots =
                    session.chunks
                        |> List.filter (\c -> Set.member c.id pendingChunkIds || c.rev /= c.agentSeen.rev)
                        |> List.map (\c -> ( c.id, { rev = c.rev, current = c.current } ))
                        |> Dict.fromList
            in
            Just
                { threadIds = threadIds
                , pendingByThread = pendingByThread
                , sentSnapshots = sentSnapshots
                }


setMessagesSent : Set String -> Bool -> List Thread -> List Thread
setMessagesSent targetIds sentFlag threads =
    List.map
        (\thread ->
            { thread
                | messages =
                    List.map
                        (\msg ->
                            case msg of
                                UserMessage rec ->
                                    if Set.member rec.id targetIds then
                                        UserMessage { rec | sent = sentFlag }

                                    else
                                        msg

                                AgentMessage _ ->
                                    msg
                        )
                        thread.messages
            }
        )
        threads


markTurnSending : PreparedTurn -> SessionModel -> SessionModel
markTurnSending prepared session =
    { session
        | turnState = Sending prepared
        , error = Nothing
    }


confirmTurnSent : SessionModel -> SessionModel
confirmTurnSent session =
    case session.turnState of
        Sending prepared ->
            let
                allIds =
                    prepared.pendingByThread
                        |> Dict.values
                        |> List.concat
                        |> Set.fromList

                updatedChunks =
                    List.map
                        (\c ->
                            case Dict.get c.id prepared.sentSnapshots of
                                Just snap ->
                                    { c | agentSeen = snap }

                                Nothing ->
                                    c
                        )
                        session.chunks
            in
            { session
                | chunks = updatedChunks
                , threads = setMessagesSent allIds True session.threads
                , nextTurnId = session.nextTurnId + 1
                , turnState =
                    Polling
                        { turnId = session.nextTurnId
                        , inFlight = False
                        , errorCount = 0
                        , pendingByThread = prepared.pendingByThread
                        }
            }

        _ ->
            session


failTurnPost : String -> SessionModel -> SessionModel
failTurnPost errMsg session =
    { session
        | turnState = Idle
        , error = Just ("Failed to send agent turn: " ++ errMsg)
    }


beginPoll : SessionModel -> ( SessionModel, Maybe Int )
beginPoll session =
    case session.turnState of
        Polling poll ->
            if poll.inFlight then
                ( session, Nothing )

            else
                ( { session | turnState = Polling { poll | inFlight = True } }
                , Just poll.turnId
                )

        _ ->
            ( session, Nothing )


reconcileUnansweredOnIdle : SessionModel -> SessionModel
reconcileUnansweredOnIdle session =
    case session.turnState of
        Polling poll ->
            if Dict.isEmpty poll.pendingByThread then
                { session | turnState = Idle }

            else
                let
                    unansweredIds =
                        poll.pendingByThread
                            |> Dict.values
                            |> List.concat
                            |> Set.fromList

                    missingThreads =
                        Dict.keys poll.pendingByThread |> String.join ", "

                    restoredThreads =
                        setMessagesSent unansweredIds False session.threads
                in
                { session
                    | threads = restoredThreads
                    , turnState = Idle
                    , error =
                        Just
                            ("Agent finished without replying to "
                                ++ missingThreads
                                ++ ". Your unanswered notes are queued to retry."
                            )
                }

        _ ->
            { session | turnState = Idle }


handleStatusPoll : Int -> Result String StatusPayload -> SessionModel -> SessionModel
handleStatusPoll pollTurnId result session =
    case session.turnState of
        Polling poll ->
            if poll.turnId /= pollTurnId then
                session

            else
                case result of
                    Ok payload ->
                        let
                            merged =
                                applyEvents payload.events session

                            nextPending =
                                case merged.turnState of
                                    Polling p ->
                                        p.pendingByThread

                                    _ ->
                                        Dict.empty
                        in
                        case payload.agentStatus of
                            AgentThinking ->
                                { merged
                                    | turnState =
                                        Polling
                                            { poll
                                                | inFlight = False
                                                , errorCount = 0
                                                , pendingByThread = nextPending
                                            }
                                    , error = Nothing
                                }

                            AgentIdle ->
                                if Dict.isEmpty nextPending then
                                    { merged | turnState = Idle, error = Nothing }

                                else
                                    reconcileUnansweredOnIdle merged

                    Err errMsg ->
                        let
                            nextErrors =
                                poll.errorCount + 1
                        in
                        if nextErrors >= 5 then
                            let
                                reconciled =
                                    reconcileUnansweredOnIdle session
                            in
                            { reconciled
                                | error = Just ("Lost contact with proof server: " ++ errMsg)
                            }

                        else
                            { session
                                | turnState = Polling { poll | inFlight = False, errorCount = nextErrors }
                                , error = Just ("Polling error: " ++ errMsg)
                            }

        _ ->
            session


applyEvents : List SessionEvent -> SessionModel -> SessionModel
applyEvents events session =
    let
        eventSeq ev =
            case ev of
                AgentResponseEvent seq _ ->
                    seq

                AgentThreadsEvent seq _ ->
                    seq

        freshEvents =
            events
                |> List.filter (\ev -> eventSeq ev > session.lastAppliedSeq)
                |> List.sortBy eventSeq

        stepEvent ev acc =
            case ev of
                AgentResponseEvent seq payload ->
                    let
                        chunkSeenRevs =
                            acc.chunks
                                |> List.map (\c -> ( c.id, c.agentSeen.rev ))
                                |> Dict.fromList

                        threadChunks =
                            acc.threads
                                |> List.map (\t -> ( t.id, t.chunkId ))
                                |> Dict.fromList

                        applied =
                            List.foldl
                                (\reply foldAcc ->
                                    case Dict.get reply.threadId threadChunks of
                                        Just chunkId ->
                                            let
                                                seenRev =
                                                    Dict.get chunkId chunkSeenRevs
                                                        |> Maybe.withDefault 0

                                                maybeProposal =
                                                    Maybe.map
                                                        (\change ->
                                                            { change = Proposal.normalizeChange change
                                                            , targetRev = seenRev
                                                            , decision = ProposalPending
                                                            }
                                                        )
                                                        reply.proposal

                                                replyMsg =
                                                    AgentMessage
                                                        { id = "msg-" ++ String.fromInt foldAcc.nextMsgNum
                                                        , body = reply.body
                                                        , proposal = maybeProposal
                                                        }

                                                patched =
                                                    List.map
                                                        (\thread ->
                                                            if thread.id == reply.threadId then
                                                                { thread | messages = thread.messages ++ [ replyMsg ] }

                                                            else
                                                                thread
                                                        )
                                                        foldAcc.threads
                                            in
                                            { threads = patched
                                            , nextMsgNum = foldAcc.nextMsgNum + 1
                                            , matchedIds = Set.insert reply.threadId foldAcc.matchedIds
                                            }

                                        Nothing ->
                                            foldAcc
                                )
                                { threads = acc.threads
                                , nextMsgNum = acc.nextMsgNum
                                , matchedIds = Set.empty
                                }
                                payload.responses

                        nextTurnState =
                            case acc.turnState of
                                Polling poll ->
                                    Polling
                                        { poll
                                            | pendingByThread = Set.foldl Dict.remove poll.pendingByThread applied.matchedIds
                                        }

                                other ->
                                    other
                    in
                    { acc
                        | threads = applied.threads
                        , nextMsgNum = applied.nextMsgNum
                        , collapsedThreads = Set.diff acc.collapsedThreads applied.matchedIds
                        , turnState = nextTurnState
                        , lastAppliedSeq = max acc.lastAppliedSeq seq
                    }

                AgentThreadsEvent seq payload ->
                    let
                        chunkMap =
                            acc.chunks
                                |> List.map (\c -> ( c.id, c ))
                                |> Dict.fromList

                        applied =
                            List.foldl
                                (\item foldAcc ->
                                    case Dict.get item.chunkId chunkMap of
                                        Just chunk ->
                                            let
                                                threadId =
                                                    "th-" ++ String.fromInt foldAcc.nextThreadNum

                                                msgId =
                                                    "msg-" ++ String.fromInt foldAcc.nextMsgNum

                                                anchor =
                                                    Anchor.makeAgentAnchor chunk item.lineRange

                                                maybeProposal =
                                                    Maybe.map
                                                        (\change ->
                                                            { change = Proposal.normalizeChange change
                                                            , targetRev = chunk.agentSeen.rev
                                                            , decision = ProposalPending
                                                            }
                                                        )
                                                        item.proposal

                                                newThread =
                                                    { id = threadId
                                                    , chunkId = item.chunkId
                                                    , anchor = anchor
                                                    , resolved = False
                                                    , messages =
                                                        [ AgentMessage
                                                            { id = msgId
                                                            , body = item.body
                                                            , proposal = maybeProposal
                                                            }
                                                        ]
                                                    }
                                            in
                                            { threads = foldAcc.threads ++ [ newThread ]
                                            , nextThreadNum = foldAcc.nextThreadNum + 1
                                            , nextMsgNum = foldAcc.nextMsgNum + 1
                                            , touchedChunks = Set.insert item.chunkId foldAcc.touchedChunks
                                            }

                                        Nothing ->
                                            foldAcc
                                )
                                { threads = acc.threads
                                , nextThreadNum = acc.nextThreadNum
                                , nextMsgNum = acc.nextMsgNum
                                , touchedChunks = Set.empty
                                }
                                payload.threads
                    in
                    { acc
                        | threads = applied.threads
                        , nextThreadNum = applied.nextThreadNum
                        , nextMsgNum = applied.nextMsgNum
                        , collapsedChunks = Set.diff acc.collapsedChunks applied.touchedChunks
                        , lastAppliedSeq = max acc.lastAppliedSeq seq
                    }
    in
    List.foldl stepEvent session freshEvents
