module Session.Model exposing
    ( ActiveComposer
    , AgentResponsePayload
    , AgentStatus(..)
    , AgentThreadsPayload
    , InitPayload
    , Interaction(..)
    , Message(..)
    , NewThreadAnchor
    , NewThreadInput
    , PersistedChunk
    , PersistedState
    , PreparedTurn
    , SessionEvent(..)
    , SessionModel
    , StatusPayload
    , Thread
    , ThreadReply
    , TurnState(..)
    , appendUserMessageToThread
    , applyChunkEdit
    , countPendingMessages
    , emptyPersistedState
    , findThread
    , guardActiveDraft
    , hasEditedChunks
    , hasNonEmptyDraft
    , hasUnsavedDrafts
    , hasUnsentUserMessage
    , hasUserActivity
    , isEditingChunk
    , isUnsentUserMessage
    , messageId
    )

import Anchor exposing (Anchor(..))
import Chunk exposing (AgentSnapshot, Chunk, ChunkEdit, ChunkHighlights)
import Dict exposing (Dict)
import Diff exposing (Side)
import Proposal exposing (Proposal, ProposalChange, ProposalDecision(..))
import Set exposing (Set)


type Message
    = UserMessage { id : String, body : String, sent : Bool }
    | AgentMessage { id : String, body : String, proposal : Maybe Proposal }


type alias Thread =
    { id : String
    , chunkId : String
    , anchor : Anchor
    , resolved : Bool
    , messages : List Message
    }


type alias ActiveComposer =
    { chunkId : String
    , anchor : Anchor
    , draft : String
    , closing : Bool
    , draftGuardNotice : Bool
    }


type alias PersistedChunk =
    { base : Maybe String
    , current : String
    , rev : Int
    , agentSeen : AgentSnapshot
    }


type Interaction
    = NoInteraction
    | Dragging
        { chunkId : String
        , side : Side
        , originLine : Int
        , currentLine : Int
        }
    | Composing
        { chunkId : String
        , anchor : Anchor
        , originLine : Maybe Int
        , draft : String
        , draftGuardNotice : Bool
        }
    | ClosingComposer
        { token : Int
        , chunkId : String
        , anchor : Anchor
        , draft : String
        }
    | RejectingProposal
        { threadId : String
        , messageId : String
        , reason : String
        , draftGuardNotice : Bool
        }
    | EditingChunk
        { chunkId : String
        , baseRev : Int
        , dirty : Bool
        , draftGuardNotice : Bool
        }


type AgentStatus
    = AgentIdle
    | AgentThinking


type alias PreparedTurn =
    { threadIds : List String
    , pendingByThread : Dict String (List String)
    , sentSnapshots : Dict String AgentSnapshot
    }


type TurnState
    = Idle
    | Sending PreparedTurn
    | Polling
        { turnId : Int
        , inFlight : Bool
        , errorCount : Int
        , pendingByThread : Dict String (List String)
        }


type alias ThreadReply =
    { threadId : String
    , body : String
    , proposal : Maybe ProposalChange
    }


type alias AgentResponsePayload =
    { responses : List ThreadReply
    }


type alias NewThreadAnchor =
    { side : Side
    , startLine : Int
    , endLine : Int
    }


type alias NewThreadInput =
    { chunkId : String
    , body : String
    , lineRange : Maybe NewThreadAnchor
    , proposal : Maybe ProposalChange
    }


type alias AgentThreadsPayload =
    { threads : List NewThreadInput
    }


type SessionEvent
    = AgentResponseEvent Int AgentResponsePayload
    | AgentThreadsEvent Int AgentThreadsPayload


type alias InitPayload =
    { sessionId : String
    , title : String
    , chunks : List { id : String, title : String, language : Maybe String, base : Maybe String, current : String }
    , agentStatus : AgentStatus
    , events : List SessionEvent
    }


type alias StatusPayload =
    { agentStatus : AgentStatus
    , events : List SessionEvent
    }


type alias PersistedState =
    { chunkEdits : Dict String PersistedChunk
    , threads : List Thread
    , nextThreadNum : Int
    , nextMsgNum : Int
    , lastAppliedSeq : Int
    , replyDrafts : Dict String String
    , collapsedChunks : Set String
    , collapsedThreads : Set String
    , pendingByThread : Dict String (List String)
    }


type alias SessionModel =
    { sessionId : String
    , title : String
    , chunks : List Chunk
    , threads : List Thread
    , nextThreadNum : Int
    , nextMsgNum : Int
    , nextCloseToken : Int
    , nextTurnId : Int
    , interaction : Interaction
    , replyDrafts : Dict String String
    , collapsedChunks : Set String
    , collapsedThreads : Set String
    , highlights : Dict String ChunkHighlights
    , lastAppliedSeq : Int
    , turnState : TurnState
    , error : Maybe String
    }


emptyPersistedState : PersistedState
emptyPersistedState =
    { chunkEdits = Dict.empty
    , threads = []
    , nextThreadNum = 1
    , nextMsgNum = 1
    , lastAppliedSeq = 0
    , replyDrafts = Dict.empty
    , collapsedChunks = Set.empty
    , collapsedThreads = Set.empty
    , pendingByThread = Dict.empty
    }


hasEditedChunks : SessionModel -> Bool
hasEditedChunks session =
    List.any (\c -> c.rev > 0) session.chunks


hasUserActivity : SessionModel -> Bool
hasUserActivity session =
    List.any
        (\thread ->
            thread.resolved
                || List.any
                    (\msg ->
                        case msg of
                            UserMessage _ ->
                                True

                            AgentMessage rec ->
                                case rec.proposal of
                                    Just prop ->
                                        prop.decision /= ProposalPending

                                    Nothing ->
                                        False
                    )
                    thread.messages
        )
        session.threads


messageId : Message -> String
messageId msg =
    case msg of
        UserMessage rec ->
            rec.id

        AgentMessage rec ->
            rec.id


isUnsentUserMessage : Message -> Bool
isUnsentUserMessage msg =
    case msg of
        UserMessage rec ->
            not rec.sent

        AgentMessage _ ->
            False


hasUnsentUserMessage : Thread -> Bool
hasUnsentUserMessage thread =
    List.any isUnsentUserMessage thread.messages


countPendingMessages : List Thread -> Int
countPendingMessages threads =
    threads
        |> List.filter (not << .resolved)
        |> List.concatMap .messages
        |> List.filter isUnsentUserMessage
        |> List.length


isEditingChunk : Interaction -> Bool
isEditingChunk interaction =
    case interaction of
        EditingChunk _ ->
            True

        _ ->
            False


hasNonEmptyDraft : Interaction -> Bool
hasNonEmptyDraft interaction =
    case interaction of
        Composing comp ->
            not (String.isEmpty (String.trim comp.draft))

        RejectingProposal rej ->
            not (String.isEmpty (String.trim rej.reason))

        EditingChunk ed ->
            ed.dirty

        _ ->
            False


hasUnsavedDrafts : SessionModel -> Bool
hasUnsavedDrafts session =
    let
        hasReplyDraft =
            session.replyDrafts
                |> Dict.values
                |> List.any (\draft -> not (String.isEmpty (String.trim draft)))
    in
    hasNonEmptyDraft session.interaction || hasReplyDraft


findThread : String -> List Thread -> Maybe Thread
findThread threadId threads =
    threads
        |> List.filter (\t -> t.id == threadId)
        |> List.head


guardActiveDraft : SessionModel -> SessionModel
guardActiveDraft session =
    case session.interaction of
        Composing comp ->
            { session
                | interaction = Composing { comp | draftGuardNotice = True }
                , collapsedChunks = Set.remove comp.chunkId session.collapsedChunks
            }

        RejectingProposal rej ->
            let
                nextCollapsedChunks =
                    case findThread rej.threadId session.threads of
                        Just thread ->
                            Set.remove thread.chunkId session.collapsedChunks

                        Nothing ->
                            session.collapsedChunks
            in
            { session
                | interaction = RejectingProposal { rej | draftGuardNotice = True }
                , collapsedChunks = nextCollapsedChunks
                , collapsedThreads = Set.remove rej.threadId session.collapsedThreads
            }

        EditingChunk ed ->
            { session
                | interaction = EditingChunk { ed | draftGuardNotice = True }
                , collapsedChunks = Set.remove ed.chunkId session.collapsedChunks
            }

        _ ->
            session


appendUserMessageToThread : String -> String -> SessionModel -> SessionModel
appendUserMessageToThread threadId body session =
    let
        msgId =
            "msg-" ++ String.fromInt session.nextMsgNum

        newMsg =
            UserMessage { id = msgId, body = body, sent = False }

        updatedThreads =
            List.map
                (\thread ->
                    if thread.id == threadId then
                        { thread
                            | messages = thread.messages ++ [ newMsg ]
                            , resolved = False
                        }

                    else
                        thread
                )
                session.threads
    in
    { session
        | threads = updatedThreads
        , nextMsgNum = session.nextMsgNum + 1
        , collapsedThreads = Set.remove threadId session.collapsedThreads
    }


{-| Single authoritative transition for mutating a chunk's text or baseline.
Enforces turn-idle and baseRev preconditions, recomputes diff lines, increments
rev, and reconciles all anchors on threads and active composer interactions.
-}
applyChunkEdit : ChunkEdit -> SessionModel -> Result String ( SessionModel, Chunk )
applyChunkEdit edit session =
    if session.turnState /= Idle then
        Err "Cannot edit a chunk while an agent turn is in progress."

    else
        case Chunk.find edit.chunkId session.chunks of
            Nothing ->
                Err "Target chunk not found."

            Just oldChunk ->
                if oldChunk.rev /= edit.baseRev then
                    Err
                        ("Chunk changed since this edit was prepared (expected rev "
                            ++ String.fromInt edit.baseRev
                            ++ ", current rev "
                            ++ String.fromInt oldChunk.rev
                            ++ ")."
                        )

                else
                    let
                        nextBase =
                            Maybe.map Diff.normalizeNewlines edit.nextBase

                        nextCurrent =
                            Diff.normalizeNewlines edit.nextCurrent

                        nextRev =
                            oldChunk.rev + 1

                        updatedChunk =
                            { oldChunk
                                | base = nextBase
                                , current = nextCurrent
                                , rev = nextRev
                                , lines = Chunk.chunkLines nextBase nextCurrent
                            }

                        reconcileCtx =
                            Anchor.buildReconcileContext oldChunk updatedChunk edit.origin

                        nextChunks =
                            List.map
                                (\c ->
                                    if c.id == edit.chunkId then
                                        updatedChunk

                                    else
                                        c
                                )
                                session.chunks

                        nextThreads =
                            List.map
                                (\thread ->
                                    if thread.chunkId == edit.chunkId then
                                        { thread | anchor = Anchor.reconcile reconcileCtx (Just thread.id) thread.anchor }

                                    else
                                        thread
                                )
                                session.threads

                        nextInteraction =
                            case session.interaction of
                                Composing comp ->
                                    if comp.chunkId == edit.chunkId then
                                        Composing { comp | anchor = Anchor.reconcile reconcileCtx Nothing comp.anchor }

                                    else
                                        session.interaction

                                ClosingComposer closing ->
                                    if closing.chunkId == edit.chunkId then
                                        ClosingComposer { closing | anchor = Anchor.reconcile reconcileCtx Nothing closing.anchor }

                                    else
                                        session.interaction

                                Dragging drag ->
                                    if drag.chunkId == edit.chunkId then
                                        NoInteraction

                                    else
                                        session.interaction

                                _ ->
                                    session.interaction
                    in
                    Ok
                        ( { session
                            | chunks = nextChunks
                            , threads = nextThreads
                            , interaction = nextInteraction
                          }
                        , updatedChunk
                        )
