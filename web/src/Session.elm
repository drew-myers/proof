module Session exposing
    ( applyHighlights
    , fromInit
    , toPersisted
    )

import Anchor
import Chunk exposing (ChunkHighlights)
import Dict
import Diff
import Session.Model
    exposing
        ( AgentStatus(..)
        , InitPayload
        , Interaction(..)
        , PersistedState
        , SessionModel
        , TurnState(..)
        , emptyPersistedState
        )
import Session.Turn as Turn


toPersisted : SessionModel -> PersistedState
toPersisted session =
    let
        chunkEdits =
            session.chunks
                |> List.filter (\c -> c.rev > 0 || c.agentSeen.rev > 0)
                |> List.map
                    (\c ->
                        ( c.id
                        , { base = c.base
                          , current = c.current
                          , rev = c.rev
                          , agentSeen = c.agentSeen
                          }
                        )
                    )
                |> Dict.fromList

        pending =
            case session.turnState of
                Polling poll ->
                    poll.pendingByThread

                _ ->
                    Dict.empty
    in
    { chunkEdits = chunkEdits
    , threads = session.threads
    , nextThreadNum = session.nextThreadNum
    , nextMsgNum = session.nextMsgNum
    , lastAppliedSeq = session.lastAppliedSeq
    , replyDrafts = session.replyDrafts
    , collapsedChunks = session.collapsedChunks
    , collapsedThreads = session.collapsedThreads
    , pendingByThread = pending
    }


fromInit : InitPayload -> Maybe PersistedState -> SessionModel
fromInit payload maybeSaved =
    let
        saved =
            Maybe.withDefault emptyPersistedState maybeSaved

        chunks =
            List.map
                (\raw ->
                    let
                        initBase =
                            Maybe.map Diff.normalizeNewlines raw.base

                        initCurrent =
                            Diff.normalizeNewlines raw.current

                        live =
                            case Dict.get raw.id saved.chunkEdits of
                                Just savedChunk ->
                                    { base = Maybe.map Diff.normalizeNewlines savedChunk.base
                                    , current = Diff.normalizeNewlines savedChunk.current
                                    , rev = savedChunk.rev
                                    , agentSeen =
                                        { rev = savedChunk.agentSeen.rev
                                        , current = Diff.normalizeNewlines savedChunk.agentSeen.current
                                        }
                                    }

                                Nothing ->
                                    { base = initBase
                                    , current = initCurrent
                                    , rev = 0
                                    , agentSeen = { rev = 0, current = initCurrent }
                                    }
                    in
                    { id = raw.id
                    , title = raw.title
                    , language = raw.language
                    , base = live.base
                    , current = live.current
                    , rev = live.rev
                    , lines = Chunk.chunkLines live.base live.current
                    , agentSeen = live.agentSeen
                    }
                )
                payload.chunks

        chunkMap =
            chunks
                |> List.map (\c -> ( c.id, c ))
                |> Dict.fromList

        validatedThreads =
            List.map
                (\thread ->
                    case Dict.get thread.chunkId chunkMap of
                        Just chunk ->
                            { thread | anchor = Anchor.ensureValidRow chunk thread.anchor }

                        Nothing ->
                            thread
                )
                saved.threads

        initialTurnState =
            case payload.agentStatus of
                AgentThinking ->
                    Polling
                        { turnId = 1
                        , inFlight = False
                        , errorCount = 0
                        , pendingByThread = saved.pendingByThread
                        }

                AgentIdle ->
                    if Dict.isEmpty saved.pendingByThread then
                        Idle

                    else
                        Polling
                            { turnId = 1
                            , inFlight = False
                            , errorCount = 0
                            , pendingByThread = saved.pendingByThread
                            }

        baseSession =
            { sessionId = payload.sessionId
            , title = payload.title
            , chunks = chunks
            , threads = validatedThreads
            , nextThreadNum = saved.nextThreadNum
            , nextMsgNum = saved.nextMsgNum
            , nextCloseToken = 1
            , nextTurnId = 2
            , interaction = NoInteraction
            , replyDrafts = saved.replyDrafts
            , collapsedChunks = saved.collapsedChunks
            , collapsedThreads = saved.collapsedThreads
            , highlights = Dict.empty
            , lastAppliedSeq = saved.lastAppliedSeq
            , turnState = initialTurnState
            , error = Nothing
            }

        merged =
            Turn.applyEvents payload.events baseSession
    in
    case payload.agentStatus of
        AgentIdle ->
            Turn.reconcileUnansweredOnIdle merged

        AgentThinking ->
            merged


applyHighlights : List ChunkHighlights -> SessionModel -> SessionModel
applyHighlights incoming session =
    let
        chunkRevs =
            session.chunks
                |> List.map (\c -> ( c.id, c.rev ))
                |> Dict.fromList

        step hl acc =
            case Dict.get hl.chunkId chunkRevs of
                Just expectedRev ->
                    if hl.rev == expectedRev then
                        Dict.insert hl.chunkId hl acc

                    else
                        acc

                Nothing ->
                    acc
    in
    { session | highlights = List.foldl step session.highlights incoming }
