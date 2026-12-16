module Session exposing
    ( ActiveComposer
    , AgentResponsePayload
    , AgentStatus(..)
    , ChunkPlacement
    , InitPayload
    , Interaction(..)
    , Message(..)
    , PersistedChunk
    , PersistedState
    , PreparedTurn
    , SessionEvent(..)
    , SessionModel
    , StatusPayload
    , Thread
    , ThreadReply
    , TurnState(..)
    , acceptProposal
    , addReply
    , applyChunkEdit
    , applyEvents
    , applyHighlights
    , beginPoll
    , cancelComposer
    , cancelRejectProposal
    , confirmTurnSent
    , countPendingMessages
    , dismissProposal
    , endDrag
    , failTurnPost
    , finishCloseComposer
    , fromInit
    , handleStatusPoll
    , hasEditedChunks
    , hasUnsavedDrafts
    , hasUnsentUserMessage
    , isRowSelected
    , markTurnSending
    , messageId
    , openChunkNote
    , placementForChunk
    , prepareTurn
    , requestProposalFix
    , revealActiveDraftGuard
    , rowItems
    , setComposerDraft
    , setRejectReason
    , startDrag
    , startRejectProposal
    , submitComposer
    , submitRejectProposal
    , toPersisted
    , toggleChunk
    , toggleResolveThread
    , toggleThread
    , topItems
    , updateDrag
    , updateReplyDraft
    )

import Anchor exposing (Anchor(..), AnchorPosition(..))
import Chunk exposing (AgentSnapshot, Chunk, ChunkEdit, ChunkHighlights)
import Dict exposing (Dict)
import Diff exposing (Side(..))
import Proposal
    exposing
        ( Proposal
        , ProposalApplicability(..)
        , ProposalChange
        , ProposalDecision(..)
        )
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


type ChunkPlacement
    = ChunkPlacement
        { topThreads : List Thread
        , topComposer : Maybe ActiveComposer
        , threadsByRow : Dict ( String, Int ) (List Thread)
        , composerByRow : Dict ( String, Int ) ActiveComposer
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


type SessionEvent
    = AgentResponseEvent Int AgentResponsePayload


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
            applyEvents payload.events baseSession
    in
    case payload.agentStatus of
        AgentIdle ->
            reconcileUnansweredOnIdle merged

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


hasEditedChunks : SessionModel -> Bool
hasEditedChunks session =
    List.any (\c -> c.rev > 0) session.chunks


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


hasNonEmptyDraft : Interaction -> Bool
hasNonEmptyDraft interaction =
    case interaction of
        Composing comp ->
            not (String.isEmpty (String.trim comp.draft))

        RejectingProposal rej ->
            not (String.isEmpty (String.trim rej.reason))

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


revealActiveDraftGuard : SessionModel -> SessionModel
revealActiveDraftGuard session =
    if hasNonEmptyDraft session.interaction then
        let
            guarded =
                guardActiveDraft session

            errMsg =
                case guarded.interaction of
                    Composing _ ->
                        "Add or cancel your unsaved draft before finishing."

                    RejectingProposal _ ->
                        "Submit or cancel your rejection note before finishing."

                    _ ->
                        "Add or clear your unsaved reply draft before finishing."
        in
        { guarded | error = Just errMsg }

    else
        { session | error = Just "Add or clear your unsaved reply draft before finishing." }


findThread : String -> List Thread -> Maybe Thread
findThread threadId threads =
    threads
        |> List.filter (\t -> t.id == threadId)
        |> List.head



-- INTERACTIONS & COMPOSING


startDrag : String -> Side -> Int -> Bool -> SessionModel -> ( SessionModel, Bool )
startDrag chunkId side lineNum shiftKey session =
    case ( shiftKey, session.interaction ) of
        ( True, Composing existing ) ->
            if existing.chunkId == chunkId then
                case existing.anchor of
                    LineAnchor info ->
                        case info.position of
                            Attached pos ->
                                if pos.side == side then
                                    let
                                        origin =
                                            Maybe.withDefault pos.startLine existing.originLine

                                        nextAnchor =
                                            Anchor.makeLineAnchor (Chunk.find chunkId session.chunks) side origin lineNum
                                    in
                                    ( { session
                                        | interaction =
                                            Composing
                                                { existing
                                                    | anchor = nextAnchor
                                                    , originLine = Just origin
                                                    , draftGuardNotice = False
                                                }
                                      }
                                    , True
                                    )

                                else
                                    startFreshOrGuard chunkId side lineNum session

                            Detached _ ->
                                startFreshOrGuard chunkId side lineNum session

                    ChunkAnchor ->
                        startFreshOrGuard chunkId side lineNum session

            else
                startFreshOrGuard chunkId side lineNum session

        _ ->
            startFreshOrGuard chunkId side lineNum session


startFreshOrGuard : String -> Side -> Int -> SessionModel -> ( SessionModel, Bool )
startFreshOrGuard chunkId side lineNum session =
    if hasNonEmptyDraft session.interaction then
        ( guardActiveDraft session, True )

    else
        ( { session
            | interaction =
                Dragging
                    { chunkId = chunkId
                    , side = side
                    , originLine = lineNum
                    , currentLine = lineNum
                    }
          }
        , False
        )


updateDrag : String -> Side -> Int -> SessionModel -> SessionModel
updateDrag chunkId side lineNum session =
    case session.interaction of
        Dragging drag ->
            if drag.chunkId == chunkId && drag.side == side then
                { session | interaction = Dragging { drag | currentLine = lineNum } }

            else
                session

        _ ->
            session


endDrag : SessionModel -> ( SessionModel, Bool )
endDrag session =
    case session.interaction of
        Dragging drag ->
            let
                anchor =
                    Anchor.makeLineAnchor (Chunk.find drag.chunkId session.chunks) drag.side drag.originLine drag.currentLine
            in
            ( { session
                | interaction =
                    Composing
                        { chunkId = drag.chunkId
                        , anchor = anchor
                        , originLine = Just drag.originLine
                        , draft = ""
                        , draftGuardNotice = False
                        }
              }
            , True
            )

        _ ->
            ( session, False )


openChunkNote : String -> SessionModel -> ( SessionModel, Bool )
openChunkNote chunkId session =
    if hasNonEmptyDraft session.interaction then
        ( guardActiveDraft session, True )

    else
        ( { session
            | interaction =
                Composing
                    { chunkId = chunkId
                    , anchor = ChunkAnchor
                    , originLine = Nothing
                    , draft = ""
                    , draftGuardNotice = False
                    }
          }
        , True
        )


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

        _ ->
            session


setComposerDraft : String -> SessionModel -> SessionModel
setComposerDraft textValue session =
    case session.interaction of
        Composing comp ->
            { session
                | interaction =
                    Composing
                        { comp
                            | draft = textValue
                            , draftGuardNotice = False
                        }
            }

        _ ->
            session


submitComposer : SessionModel -> SessionModel
submitComposer session =
    case session.interaction of
        Composing comp ->
            let
                trimmed =
                    String.trim comp.draft
            in
            if String.isEmpty trimmed then
                session

            else
                let
                    threadId =
                        "th-" ++ String.fromInt session.nextThreadNum

                    msgId =
                        "msg-" ++ String.fromInt session.nextMsgNum

                    newThread =
                        { id = threadId
                        , chunkId = comp.chunkId
                        , anchor = comp.anchor
                        , resolved = False
                        , messages =
                            [ UserMessage { id = msgId, body = trimmed, sent = False } ]
                        }
                in
                { session
                    | threads = session.threads ++ [ newThread ]
                    , nextThreadNum = session.nextThreadNum + 1
                    , nextMsgNum = session.nextMsgNum + 1
                    , interaction = NoInteraction
                }

        _ ->
            session


cancelComposer : SessionModel -> ( SessionModel, Maybe Int )
cancelComposer session =
    case session.interaction of
        Composing comp ->
            let
                token =
                    session.nextCloseToken
            in
            ( { session
                | nextCloseToken = token + 1
                , interaction =
                    ClosingComposer
                        { token = token
                        , chunkId = comp.chunkId
                        , anchor = comp.anchor
                        , draft = comp.draft
                        }
              }
            , Just token
            )

        _ ->
            ( session, Nothing )


finishCloseComposer : Int -> SessionModel -> SessionModel
finishCloseComposer token session =
    case session.interaction of
        ClosingComposer closing ->
            if closing.token == token then
                { session | interaction = NoInteraction }

            else
                session

        _ ->
            session


updateReplyDraft : String -> String -> SessionModel -> SessionModel
updateReplyDraft threadId textValue session =
    { session | replyDrafts = Dict.insert threadId textValue session.replyDrafts }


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


addReply : String -> SessionModel -> SessionModel
addReply threadId session =
    let
        trimmed =
            Dict.get threadId session.replyDrafts
                |> Maybe.withDefault ""
                |> String.trim
    in
    if String.isEmpty trimmed then
        session

    else
        session
            |> appendUserMessageToThread threadId trimmed
            |> (\s -> { s | replyDrafts = Dict.remove threadId s.replyDrafts })


toggleChunk : String -> SessionModel -> SessionModel
toggleChunk chunkId session =
    let
        nextCollapsed =
            if Set.member chunkId session.collapsedChunks then
                Set.remove chunkId session.collapsedChunks

            else
                Set.insert chunkId session.collapsedChunks
    in
    { session | collapsedChunks = nextCollapsed }


toggleThread : String -> SessionModel -> SessionModel
toggleThread threadId session =
    let
        nextCollapsed =
            if Set.member threadId session.collapsedThreads then
                Set.remove threadId session.collapsedThreads

            else
                Set.insert threadId session.collapsedThreads
    in
    { session | collapsedThreads = nextCollapsed }


toggleResolveThread : String -> SessionModel -> SessionModel
toggleResolveThread threadId session =
    let
        wasResolved =
            findThread threadId session.threads
                |> Maybe.map .resolved
                |> Maybe.withDefault False

        nowResolved =
            not wasResolved

        updatedThreads =
            List.map
                (\thread ->
                    if thread.id == threadId then
                        { thread | resolved = nowResolved }

                    else
                        thread
                )
                session.threads

        nextCollapsed =
            if nowResolved then
                Set.insert threadId session.collapsedThreads

            else
                Set.remove threadId session.collapsedThreads
    in
    { session
        | threads = updatedThreads
        , collapsedThreads = nextCollapsed
    }



-- CHUNK EDITS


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



-- PROPOSALS


withPendingProposal :
    String
    -> String
    -> SessionModel
    -> (Chunk -> Thread -> Proposal -> Result String a)
    -> Result String a
withPendingProposal threadId targetMsgId session fn =
    if session.turnState /= Idle then
        Err "Cannot act on a proposal while an agent turn is in progress."

    else
        case findThread threadId session.threads of
            Nothing ->
                Err "Thread not found."

            Just thread ->
                let
                    maybeProposal =
                        thread.messages
                            |> List.filterMap
                                (\msg ->
                                    case msg of
                                        AgentMessage rec ->
                                            if rec.id == targetMsgId then
                                                rec.proposal

                                            else
                                                Nothing

                                        UserMessage _ ->
                                            Nothing
                                )
                            |> List.head
                in
                case maybeProposal of
                    Nothing ->
                        Err "Proposal not found."

                    Just proposal ->
                        if proposal.decision /= ProposalPending then
                            Err "Proposal has already been decided."

                        else
                            case Chunk.find thread.chunkId session.chunks of
                                Nothing ->
                                    Err "Target chunk not found."

                                Just chunk ->
                                    fn chunk thread proposal


setProposalDecision : String -> String -> ProposalDecision -> List Thread -> List Thread
setProposalDecision threadId targetMsgId decision threads =
    List.map
        (\thread ->
            if thread.id == threadId then
                { thread
                    | messages =
                        List.map
                            (\msg ->
                                case msg of
                                    AgentMessage rec ->
                                        if rec.id == targetMsgId then
                                            AgentMessage
                                                { rec
                                                    | proposal =
                                                        Maybe.map (\p -> { p | decision = decision }) rec.proposal
                                                }

                                        else
                                            msg

                                    UserMessage _ ->
                                        msg
                            )
                            thread.messages
                }

            else
                thread
        )
        threads


clearMatchingRejection : String -> String -> Interaction -> Interaction
clearMatchingRejection threadId targetMsgId interaction =
    case interaction of
        RejectingProposal rej ->
            if rej.threadId == threadId && rej.messageId == targetMsgId then
                NoInteraction

            else
                interaction

        _ ->
            interaction


acceptProposal : String -> String -> SessionModel -> Result String ( SessionModel, Chunk )
acceptProposal threadId targetMsgId session =
    withPendingProposal threadId targetMsgId session <|
        \chunk thread proposal ->
            case Proposal.evaluate { threadId = thread.id, messageId = targetMsgId, anchor = thread.anchor } chunk proposal of
                ProposalApplicable info ->
                    applyChunkEdit info.edit session
                        |> Result.map
                            (\( editedSession, updatedChunk ) ->
                                ( { editedSession
                                    | threads =
                                        setProposalDecision
                                            threadId
                                            targetMsgId
                                            (ProposalAccepted { appliedAtRev = updatedChunk.rev })
                                            editedSession.threads
                                    , interaction = clearMatchingRejection threadId targetMsgId editedSession.interaction
                                    , error = Nothing
                                  }
                                , updatedChunk
                                )
                            )

                ProposalAmbiguous count ->
                    Err ("Proposed edit matched " ++ String.fromInt count ++ " places in this chunk.")

                ProposalOutdated ->
                    Err "Proposed edit no longer matches the current chunk."


startRejectProposal : String -> String -> SessionModel -> ( SessionModel, Bool )
startRejectProposal threadId targetMsgId session =
    case withPendingProposal threadId targetMsgId session (\_ _ _ -> Ok ()) of
        Err _ ->
            ( session, False )

        Ok () ->
            case session.interaction of
                RejectingProposal rej ->
                    if rej.threadId == threadId && rej.messageId == targetMsgId then
                        ( session, True )

                    else if hasNonEmptyDraft session.interaction then
                        ( guardActiveDraft session, True )

                    else
                        ( { session
                            | interaction =
                                RejectingProposal
                                    { threadId = threadId
                                    , messageId = targetMsgId
                                    , reason = ""
                                    , draftGuardNotice = False
                                    }
                          }
                        , True
                        )

                _ ->
                    if hasNonEmptyDraft session.interaction then
                        ( guardActiveDraft session, True )

                    else
                        ( { session
                            | interaction =
                                RejectingProposal
                                    { threadId = threadId
                                    , messageId = targetMsgId
                                    , reason = ""
                                    , draftGuardNotice = False
                                    }
                          }
                        , True
                        )


setRejectReason : String -> SessionModel -> SessionModel
setRejectReason textValue session =
    case session.interaction of
        RejectingProposal rej ->
            { session
                | interaction =
                    RejectingProposal
                        { rej
                            | reason = textValue
                            , draftGuardNotice = False
                        }
            }

        _ ->
            session


cancelRejectProposal : SessionModel -> SessionModel
cancelRejectProposal session =
    case session.interaction of
        RejectingProposal _ ->
            { session | interaction = NoInteraction }

        _ ->
            session


submitRejectProposal : SessionModel -> SessionModel
submitRejectProposal session =
    case session.interaction of
        RejectingProposal rej ->
            let
                trimmed =
                    String.trim rej.reason
            in
            if String.isEmpty trimmed then
                session

            else
                case withPendingProposal rej.threadId rej.messageId session (\_ _ _ -> Ok ()) of
                    Ok () ->
                        { session
                            | threads = setProposalDecision rej.threadId rej.messageId ProposalRejected session.threads
                            , interaction = NoInteraction
                        }
                            |> appendUserMessageToThread rej.threadId trimmed

                    Err _ ->
                        { session | interaction = NoInteraction }

        _ ->
            session


dismissProposal : String -> String -> SessionModel -> SessionModel
dismissProposal threadId targetMsgId session =
    case
        withPendingProposal threadId targetMsgId session <|
            \chunk thread proposal ->
                case Proposal.evaluate { threadId = thread.id, messageId = targetMsgId, anchor = thread.anchor } chunk proposal of
                    ProposalApplicable _ ->
                        Err "Applicable proposals cannot be dismissed."

                    _ ->
                        Ok ()
    of
        Ok () ->
            { session
                | threads = setProposalDecision threadId targetMsgId ProposalDismissed session.threads
                , interaction = clearMatchingRejection threadId targetMsgId session.interaction
            }

        Err _ ->
            session


requestProposalFix : String -> String -> SessionModel -> SessionModel
requestProposalFix threadId targetMsgId session =
    case
        withPendingProposal threadId targetMsgId session <|
            \chunk thread proposal ->
                case Proposal.evaluate { threadId = thread.id, messageId = targetMsgId, anchor = thread.anchor } chunk proposal of
                    ProposalOutdated ->
                        Ok "Your proposed edit could not be applied because it no longer matches the current chunk text. Please propose an updated edit against the current code."

                    ProposalAmbiguous count ->
                        Ok
                            ("Your proposed edit matched "
                                ++ String.fromInt count
                                ++ " places in this chunk. Please include a bit more surrounding context in `oldText` so it matches uniquely."
                            )

                    ProposalApplicable _ ->
                        Err "Proposal is already applicable."
    of
        Ok userBody ->
            { session
                | threads = setProposalDecision threadId targetMsgId ProposalFixRequested session.threads
                , interaction = clearMatchingRejection threadId targetMsgId session.interaction
            }
                |> appendUserMessageToThread threadId userBody

        Err _ ->
            session



-- TURN LIFECYCLE & EVENTS


prepareTurn : SessionModel -> Maybe PreparedTurn
prepareTurn session =
    if session.turnState /= Idle then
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
    in
    List.foldl stepEvent session freshEvents



-- ROW SELECTION & PLACEMENT


isRowSelected : Interaction -> String -> ( Side, Int ) -> Bool
isRowSelected interaction chunkId ( side, lineNum ) =
    case interaction of
        Dragging drag ->
            drag.chunkId
                == chunkId
                && drag.side
                == side
                && lineNum
                >= min drag.originLine drag.currentLine
                && lineNum
                <= max drag.originLine drag.currentLine

        Composing comp ->
            if comp.chunkId == chunkId then
                case comp.anchor of
                    LineAnchor info ->
                        case info.position of
                            Attached pos ->
                                pos.side == side && lineNum >= pos.startLine && lineNum <= pos.endLine

                            Detached _ ->
                                False

                    ChunkAnchor ->
                        False

            else
                False

        _ ->
            False


activeComposerForChunk : String -> Interaction -> Maybe ActiveComposer
activeComposerForChunk chunkId interaction =
    case interaction of
        Composing comp ->
            if comp.chunkId == chunkId then
                Just
                    { chunkId = comp.chunkId
                    , anchor = comp.anchor
                    , draft = comp.draft
                    , closing = False
                    , draftGuardNotice = comp.draftGuardNotice
                    }

            else
                Nothing

        ClosingComposer closing ->
            if closing.chunkId == chunkId then
                Just
                    { chunkId = closing.chunkId
                    , anchor = closing.anchor
                    , draft = closing.draft
                    , closing = True
                    , draftGuardNotice = False
                    }

            else
                Nothing

        _ ->
            Nothing


placementForChunk : Chunk -> SessionModel -> ChunkPlacement
placementForChunk chunk session =
    let
        validRows =
            Chunk.validRowKeys chunk

        placeThread thread acc =
            if thread.chunkId /= chunk.id then
                acc

            else
                case Anchor.attachedEndRow thread.anchor of
                    Just ( side, endLine ) ->
                        let
                            key =
                                ( Chunk.sideKey side, endLine )
                        in
                        if Set.member key validRows then
                            let
                                existing =
                                    Dict.get key acc.threadsByRow |> Maybe.withDefault []
                            in
                            { acc | threadsByRow = Dict.insert key (existing ++ [ thread ]) acc.threadsByRow }

                        else
                            { acc | topThreads = acc.topThreads ++ [ thread ] }

                    Nothing ->
                        { acc | topThreads = acc.topThreads ++ [ thread ] }

        threadPlacement =
            List.foldl placeThread { topThreads = [], threadsByRow = Dict.empty } session.threads

        ( topComposer, composerByRow ) =
            case activeComposerForChunk chunk.id session.interaction of
                Nothing ->
                    ( Nothing, Dict.empty )

                Just comp ->
                    case Anchor.attachedEndRow comp.anchor of
                        Just ( side, endLine ) ->
                            let
                                key =
                                    ( Chunk.sideKey side, endLine )
                            in
                            if Set.member key validRows then
                                ( Nothing, Dict.singleton key comp )

                            else
                                ( Just comp, Dict.empty )

                        Nothing ->
                            ( Just comp, Dict.empty )
    in
    ChunkPlacement
        { topThreads = threadPlacement.topThreads
        , topComposer = topComposer
        , threadsByRow = threadPlacement.threadsByRow
        , composerByRow = composerByRow
        }


topItems : ChunkPlacement -> { threads : List Thread, composer : Maybe ActiveComposer }
topItems (ChunkPlacement data) =
    { threads = data.topThreads
    , composer = data.topComposer
    }


rowItems : ( Side, Int ) -> ChunkPlacement -> { threads : List Thread, composer : Maybe ActiveComposer }
rowItems ( side, lineNum ) (ChunkPlacement data) =
    let
        key =
            ( Chunk.sideKey side, lineNum )
    in
    { threads = Dict.get key data.threadsByRow |> Maybe.withDefault []
    , composer = Dict.get key data.composerByRow
    }
