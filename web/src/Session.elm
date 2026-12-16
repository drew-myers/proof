module Session exposing
    ( AgentResponsePayload
    , AgentStatus(..)
    , Anchor(..)
    , Chunk
    , ChunkEdit
    , ChunkHighlights
    , InitPayload
    , Interaction(..)
    , Message(..)
    , PersistedChunk
    , PersistedState
    , Proposal
    , ProposalApplicability(..)
    , ProposalChange(..)
    , ProposalDecision(..)
    , ProposalInput(..)
    , SessionEvent(..)
    , SessionModel
    , StatusPayload
    , SyntaxToken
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
    , chunkLines
    , confirmTurnSent
    , countPendingMessages
    , endDrag
    , evaluateProposal
    , failTurnPost
    , findChunk
    , finishCloseComposer
    , fromInit
    , handleStatusPoll
    , hasEditedChunks
    , hasUnsavedDrafts
    , hasUnsentUserMessage
    , indexThreadsForChunk
    , isAnchorEdited
    , isChunkDiff
    , isRowSelected
    , markTurnSending
    , messageId
    , openChunkNote
    , quoteLinesForAnchor
    , requestProposalFix
    , setComposerDraft
    , setRejectReason
    , startDrag
    , startRejectProposal
    , submitComposer
    , submitRejectProposal
    , toggleChunk
    , toggleResolveThread
    , toggleThread
    , updateDrag
    , updateReplyDraft
    )

import Array exposing (Array)
import Char
import Dict exposing (Dict)
import Diff exposing (DiffLine(..), Side(..))
import Set exposing (Set)


type Anchor
    = ChunkAnchor
    | LineAnchor
        { side : Side
        , startLine : Int
        , endLine : Int
        , quotedLines : List String
        , chunkRev : Int
        }
    | DetachedAnchor
        { originalSide : Side
        , originalStartLine : Int
        , originalEndLine : Int
        , quotedLines : List String
        , originalRev : Int
        , detachedAtRev : Int
        }


type ProposalInput
    = PatchProposalInput
        { oldText : String
        , newText : String
        }
    | ReplaceChunkProposalInput
        { base : Maybe String
        , current : String
        }


type ProposalChange
    = PatchChange
        { oldText : String
        , newText : String
        }
    | ReplaceChunkChange
        { base : Maybe String
        , current : String
        , targetRev : Int
        }


type ProposalDecision
    = ProposalPending
    | ProposalAccepted { appliedAtRev : Int }
    | ProposalRejected { reason : String }


type alias Proposal =
    { id : String
    , change : ProposalChange
    , decision : ProposalDecision
    }


type ProposalApplicability
    = PatchApplicable
        { startLine : Int
        , endLine : Int
        , nextCurrent : String
        }
    | ReplaceApplicable
    | ProposalAmbiguous Int
    | ProposalOutdated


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


type alias SyntaxToken =
    { cls : String
    , text : String
    }


type alias ChunkHighlights =
    { chunkId : String
    , rev : Int
    , language : Maybe String
    , oldLines : Array (List SyntaxToken)
    , newLines : Array (List SyntaxToken)
    }


type alias Chunk =
    { id : String
    , title : String
    , language : Maybe String
    , initialBase : Maybe String
    , initialCurrent : String
    , base : Maybe String
    , current : String
    , rev : Int
    , lines : List DiffLine
    }


type alias ChunkEdit =
    { chunkId : String
    , nextBase : Maybe String
    , nextCurrent : String
    , sourceThreadId : Maybe String
    }


type alias PersistedChunk =
    { base : Maybe String
    , current : String
    , rev : Int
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


type TurnState
    = Idle
    | Sending (Dict String (List String))
    | Polling
        { turnId : Int
        , inFlight : Bool
        , errorCount : Int
        }


type alias ThreadReply =
    { threadId : String
    , body : String
    , proposal : Maybe ProposalInput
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
    , nextProposalNum : Int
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
    , nextProposalNum : Int
    , nextCloseToken : Int
    , nextTurnId : Int
    , interaction : Interaction
    , replyDrafts : Dict String String
    , collapsedChunks : Set String
    , collapsedThreads : Set String
    , pendingByThread : Dict String (List String)
    , highlights : Dict String ChunkHighlights
    , lastAppliedSeq : Int
    , turnState : TurnState
    , error : Maybe String
    , storageCorrupt : Bool
    }


normalizeNewlines : String -> String
normalizeNewlines raw =
    raw
        |> String.replace "\u{000D}\n" "\n"
        |> String.replace "\u{000D}" "\n"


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


chunkLines : Maybe String -> String -> List DiffLine
chunkLines maybeBase current =
    case maybeBase of
        Just base ->
            Diff.diffLines base current

        Nothing ->
            Diff.newLines current


isChunkDiff : Chunk -> Bool
isChunkDiff chunk =
    chunk.base /= Nothing


hasEditedChunks : SessionModel -> Bool
hasEditedChunks session =
    List.any (\c -> c.rev > 0) session.chunks


fromInit : InitPayload -> Maybe PersistedState -> Bool -> SessionModel
fromInit payload maybeSaved storageCorrupt =
    let
        savedChunkEdits =
            maybeSaved
                |> Maybe.map .chunkEdits
                |> Maybe.withDefault Dict.empty

        chunks =
            List.map
                (\raw ->
                    let
                        initBase =
                            Maybe.map normalizeNewlines raw.base

                        initCurrent =
                            normalizeNewlines raw.current

                        ( liveBase, liveCurrent, liveRev ) =
                            case Dict.get raw.id savedChunkEdits of
                                Just savedChunk ->
                                    ( Maybe.map normalizeNewlines savedChunk.base
                                    , normalizeNewlines savedChunk.current
                                    , savedChunk.rev
                                    )

                                Nothing ->
                                    ( initBase, initCurrent, 0 )
                    in
                    { id = raw.id
                    , title = raw.title
                    , language = raw.language
                    , initialBase = initBase
                    , initialCurrent = initCurrent
                    , base = liveBase
                    , current = liveCurrent
                    , rev = liveRev
                    , lines = chunkLines liveBase liveCurrent
                    }
                )
                payload.chunks

        initialTurnState =
            case payload.agentStatus of
                AgentThinking ->
                    Polling
                        { turnId = 1
                        , inFlight = False
                        , errorCount = 0
                        }

                AgentIdle ->
                    Idle

        baseSession =
            case maybeSaved of
                Just saved ->
                    { sessionId = payload.sessionId
                    , title = payload.title
                    , chunks = chunks
                    , threads = saved.threads
                    , nextThreadNum = saved.nextThreadNum
                    , nextMsgNum = saved.nextMsgNum
                    , nextProposalNum = saved.nextProposalNum
                    , nextCloseToken = 1
                    , nextTurnId = 2
                    , interaction = NoInteraction
                    , replyDrafts = saved.replyDrafts
                    , collapsedChunks = saved.collapsedChunks
                    , collapsedThreads = saved.collapsedThreads
                    , pendingByThread = saved.pendingByThread
                    , highlights = Dict.empty
                    , lastAppliedSeq = saved.lastAppliedSeq
                    , turnState = initialTurnState
                    , error = Nothing
                    , storageCorrupt = storageCorrupt
                    }

                Nothing ->
                    { sessionId = payload.sessionId
                    , title = payload.title
                    , chunks = chunks
                    , threads = []
                    , nextThreadNum = 1
                    , nextMsgNum = 1
                    , nextProposalNum = 1
                    , nextCloseToken = 1
                    , nextTurnId = 2
                    , interaction = NoInteraction
                    , replyDrafts = Dict.empty
                    , collapsedChunks = Set.empty
                    , collapsedThreads = Set.empty
                    , pendingByThread = Dict.empty
                    , highlights = Dict.empty
                    , lastAppliedSeq = 0
                    , turnState = initialTurnState
                    , error = Nothing
                    , storageCorrupt = storageCorrupt
                    }

        ( merged, _ ) =
            applyEvents payload.events baseSession
    in
    case payload.agentStatus of
        AgentIdle ->
            reconcileUnansweredOnIdle merged

        AgentThinking ->
            merged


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


hasUnsavedDrafts : SessionModel -> Bool
hasUnsavedDrafts session =
    let
        hasReplyDraft =
            session.replyDrafts
                |> Dict.values
                |> List.any (\draft -> not (String.isEmpty (String.trim draft)))
    in
    hasNonEmptyDraft session.interaction || hasReplyDraft


findChunk : String -> List Chunk -> Maybe Chunk
findChunk chunkId chunks =
    chunks
        |> List.filter (\c -> c.id == chunkId)
        |> List.head


findThread : String -> List Thread -> Maybe Thread
findThread threadId threads =
    threads
        |> List.filter (\t -> t.id == threadId)
        |> List.head


quoteLinesForAnchor : Chunk -> Side -> Int -> Int -> List String
quoteLinesForAnchor chunk side startLine endLine =
    chunk.lines
        |> List.filterMap
            (\line ->
                let
                    maybeNum =
                        case side of
                            OldSide ->
                                Diff.oldLineNum line

                            NewSide ->
                                Diff.newLineNum line
                in
                case maybeNum of
                    Just n ->
                        if n >= startLine && n <= endLine then
                            Just (Diff.lineText line)

                        else
                            Nothing

                    Nothing ->
                        Nothing
            )


isAnchorEdited : Chunk -> Anchor -> Bool
isAnchorEdited chunk anchor =
    case anchor of
        LineAnchor info ->
            if List.isEmpty info.quotedLines then
                False

            else
                quoteLinesForAnchor chunk info.side info.startLine info.endLine /= info.quotedLines

        ChunkAnchor ->
            False

        DetachedAnchor _ ->
            False


makeLineAnchor : List Chunk -> String -> Side -> Int -> Int -> Anchor
makeLineAnchor chunks chunkId side a b =
    let
        startLine =
            min a b

        endLine =
            max a b
    in
    case findChunk chunkId chunks of
        Just chunk ->
            LineAnchor
                { side = side
                , startLine = startLine
                , endLine = endLine
                , quotedLines = quoteLinesForAnchor chunk side startLine endLine
                , chunkRev = chunk.rev
                }

        Nothing ->
            LineAnchor
                { side = side
                , startLine = startLine
                , endLine = endLine
                , quotedLines = []
                , chunkRev = 0
                }


hasNonEmptyDraft : Interaction -> Bool
hasNonEmptyDraft interaction =
    case interaction of
        Composing comp ->
            not (String.isEmpty (String.trim comp.draft))

        RejectingProposal rej ->
            not (String.isEmpty (String.trim rej.reason))

        _ ->
            False


startDrag : String -> Side -> Int -> Bool -> SessionModel -> ( SessionModel, Bool )
startDrag chunkId side lineNum shiftKey session =
    case ( shiftKey, session.interaction ) of
        ( True, Composing existing ) ->
            if existing.chunkId == chunkId then
                case existing.anchor of
                    LineAnchor info ->
                        if info.side == side then
                            let
                                origin =
                                    Maybe.withDefault info.startLine existing.originLine

                                nextAnchor =
                                    makeLineAnchor session.chunks chunkId side origin lineNum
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

                    _ ->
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
                    makeLineAnchor session.chunks drag.chunkId drag.side drag.originLine drag.currentLine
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


submitComposer : SessionModel -> ( SessionModel, Bool )
submitComposer session =
    case session.interaction of
        Composing comp ->
            let
                trimmed =
                    String.trim comp.draft
            in
            if String.isEmpty trimmed then
                ( session, False )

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
                ( { session
                    | threads = session.threads ++ [ newThread ]
                    , nextThreadNum = session.nextThreadNum + 1
                    , nextMsgNum = session.nextMsgNum + 1
                    , interaction = NoInteraction
                  }
                , True
                )

        _ ->
            ( session, False )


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


addReply : String -> SessionModel -> ( SessionModel, Bool )
addReply threadId session =
    let
        trimmed =
            Dict.get threadId session.replyDrafts
                |> Maybe.withDefault ""
                |> String.trim
    in
    if String.isEmpty trimmed then
        ( session, False )

    else
        let
            msgId =
                "msg-" ++ String.fromInt session.nextMsgNum

            newMsg =
                UserMessage { id = msgId, body = trimmed, sent = False }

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
        ( { session
            | threads = updatedThreads
            , nextMsgNum = session.nextMsgNum + 1
            , replyDrafts = Dict.remove threadId session.replyDrafts
            , collapsedThreads = Set.remove threadId session.collapsedThreads
          }
        , True
        )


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
            session.threads
                |> List.filter (\t -> t.id == threadId)
                |> List.head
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



-- CHUNK EDITS & ANCHOR RECONCILIATION


{-| Single authoritative transition for mutating a chunk's text or baseline.
Recomputes diff lines, increments the revision, and reconciles all anchors on
threads and active composer interactions for that chunk.
-}
applyChunkEdit : ChunkEdit -> SessionModel -> Maybe ( SessionModel, Chunk )
applyChunkEdit edit session =
    case findChunk edit.chunkId session.chunks of
        Nothing ->
            Nothing

        Just oldChunk ->
            let
                nextBase =
                    Maybe.map normalizeNewlines edit.nextBase

                nextCurrent =
                    normalizeNewlines edit.nextCurrent

                nextRev =
                    oldChunk.rev + 1

                updatedChunk =
                    { oldChunk
                        | base = nextBase
                        , current = nextCurrent
                        , rev = nextRev
                        , lines = chunkLines nextBase nextCurrent
                    }

                newSideMap =
                    if oldChunk.current == nextCurrent then
                        Nothing

                    else
                        Just (buildLineRemap (Diff.diffLines oldChunk.current nextCurrent))

                oldSideRemap followReplacement anchor =
                    if oldChunk.base == nextBase then
                        anchor

                    else
                        case ( oldChunk.base, nextBase ) of
                            ( Just oldB, Just newB ) ->
                                remapAnchorWithMap (buildLineRemap (Diff.diffLines oldB newB)) nextRev followReplacement anchor

                            _ ->
                                detachLineAnchor nextRev anchor

                reconcileAnchor maybeThreadId anchor =
                    let
                        followReplacement =
                            case ( edit.sourceThreadId, maybeThreadId ) of
                                ( Just srcId, Just tid ) ->
                                    srcId == tid

                                _ ->
                                    False
                    in
                    case anchor of
                        ChunkAnchor ->
                            ChunkAnchor

                        DetachedAnchor _ ->
                            anchor

                        LineAnchor info ->
                            case info.side of
                                NewSide ->
                                    case newSideMap of
                                        Just lineMap ->
                                            remapAnchorWithMap lineMap nextRev followReplacement anchor

                                        Nothing ->
                                            anchor

                                OldSide ->
                                    oldSideRemap followReplacement anchor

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
                                { thread | anchor = reconcileAnchor (Just thread.id) thread.anchor }

                            else
                                thread
                        )
                        session.threads

                nextInteraction =
                    case session.interaction of
                        Composing comp ->
                            if comp.chunkId == edit.chunkId then
                                Composing { comp | anchor = reconcileAnchor Nothing comp.anchor }

                            else
                                session.interaction

                        ClosingComposer closing ->
                            if closing.chunkId == edit.chunkId then
                                ClosingComposer { closing | anchor = reconcileAnchor Nothing closing.anchor }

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
            Just
                ( { session
                    | chunks = nextChunks
                    , threads = nextThreads
                    , interaction = nextInteraction
                  }
                , updatedChunk
                )


type LineMapEntry
    = LineSurvived Int String
    | LineReplaced Int Int
    | LineDeleted


buildLineRemap : List DiffLine -> Dict Int LineMapEntry
buildLineRemap diff =
    let
        flush removedNums addedNums acc =
            let
                entry =
                    case ( List.minimum addedNums, List.maximum addedNums ) of
                        ( Just lo, Just hi ) ->
                            LineReplaced lo hi

                        _ ->
                            LineDeleted
            in
            List.foldl (\oldN dict -> Dict.insert oldN entry dict) acc removedNums

        step line ( removedNums, addedNums, acc ) =
            case line of
                Context oldN newN txt ->
                    let
                        flushed =
                            flush removedNums addedNums acc
                    in
                    ( [], [], Dict.insert oldN (LineSurvived newN txt) flushed )

                Removed oldN _ ->
                    ( oldN :: removedNums, addedNums, acc )

                Added newN _ ->
                    ( removedNums, newN :: addedNums, acc )

        ( endRem, endAdd, endAcc ) =
            List.foldl step ( [], [], Dict.empty ) diff
    in
    flush endRem endAdd endAcc


isSubstantiveLine : String -> Bool
isSubstantiveLine txt =
    String.any Char.isAlphaNum txt


remapAnchorWithMap : Dict Int LineMapEntry -> Int -> Bool -> Anchor -> Anchor
remapAnchorWithMap lineMap nextRev followReplacement anchor =
    case anchor of
        LineAnchor info ->
            let
                entries =
                    List.range info.startLine info.endLine
                        |> List.filterMap (\oldN -> Dict.get oldN lineMap)

                hadSubstantiveOriginal =
                    List.any isSubstantiveLine info.quotedLines

                hasSubstantiveSurvival =
                    List.any
                        (\entry ->
                            case entry of
                                LineSurvived _ txt ->
                                    if hadSubstantiveOriginal then
                                        isSubstantiveLine txt

                                    else
                                        True

                                _ ->
                                    False
                        )
                        entries
            in
            if not hasSubstantiveSurvival && not followReplacement then
                detachLineAnchor nextRev anchor

            else
                let
                    spanOf entry =
                        case entry of
                            LineSurvived newN _ ->
                                Just ( newN, newN )

                            LineReplaced lo hi ->
                                if followReplacement then
                                    Just ( lo, hi )

                                else
                                    Nothing

                            LineDeleted ->
                                Nothing

                    spans =
                        List.filterMap spanOf entries

                    starts =
                        List.map Tuple.first spans

                    ends =
                        List.map Tuple.second spans
                in
                case ( List.minimum starts, List.maximum ends ) of
                    ( Just nextStart, Just nextEnd ) ->
                        LineAnchor
                            { info
                                | startLine = nextStart
                                , endLine = nextEnd
                            }

                    _ ->
                        detachLineAnchor nextRev anchor

        _ ->
            anchor


detachLineAnchor : Int -> Anchor -> Anchor
detachLineAnchor nextRev anchor =
    case anchor of
        LineAnchor info ->
            DetachedAnchor
                { originalSide = info.side
                , originalStartLine = info.startLine
                , originalEndLine = info.endLine
                , quotedLines = info.quotedLines
                , originalRev = info.chunkRev
                , detachedAtRev = nextRev
                }

        _ ->
            anchor



-- PROPOSALS


countNewlines : String -> Int
countNewlines str =
    String.foldl
        (\ch acc ->
            if ch == '\n' then
                acc + 1

            else
                acc
        )
        0
        str


buildPatchMatch : String -> String -> String -> Int -> { startLine : Int, endLine : Int, nextCurrent : String }
buildPatchMatch current oldText newText idx =
    let
        before =
            String.slice 0 idx current

        after =
            String.slice (idx + String.length oldText) (String.length current) current

        startLine =
            1 + countNewlines before

        trimmedOld =
            if String.endsWith "\n" oldText then
                String.dropRight 1 oldText

            else
                oldText

        endLine =
            startLine + countNewlines trimmedOld
    in
    { startLine = startLine
    , endLine = endLine
    , nextCurrent = before ++ newText ++ after
    }


spanDistance : Int -> Int -> Int -> Int -> Int
spanDistance aStart aEnd bStart bEnd =
    if aEnd < bStart then
        bStart - aEnd

    else if bEnd < aStart then
        aStart - bEnd

    else
        0


evaluateProposal : Chunk -> Anchor -> Proposal -> ProposalApplicability
evaluateProposal chunk threadAnchor proposal =
    case proposal.change of
        PatchChange patch ->
            let
                oldText =
                    normalizeNewlines patch.oldText

                newText =
                    normalizeNewlines patch.newText
            in
            if String.isEmpty oldText then
                if String.isEmpty chunk.current then
                    PatchApplicable
                        { startLine = 1
                        , endLine = 1
                        , nextCurrent = newText
                        }

                else
                    ProposalOutdated

            else
                case String.indexes oldText chunk.current of
                    [] ->
                        ProposalOutdated

                    [ idx ] ->
                        PatchApplicable (buildPatchMatch chunk.current oldText newText idx)

                    many ->
                        case threadAnchor of
                            LineAnchor info ->
                                if info.side == NewSide then
                                    let
                                        scored =
                                            many
                                                |> List.map
                                                    (\idx ->
                                                        let
                                                            match =
                                                                buildPatchMatch chunk.current oldText newText idx

                                                            dist =
                                                                spanDistance match.startLine match.endLine info.startLine info.endLine
                                                        in
                                                        ( dist, match )
                                                    )
                                                |> List.sortBy Tuple.first
                                    in
                                    case scored of
                                        ( bestDist, bestMatch ) :: ( secondDist, _ ) :: _ ->
                                            if bestDist < secondDist then
                                                PatchApplicable bestMatch

                                            else
                                                ProposalAmbiguous (List.length many)

                                        _ ->
                                            ProposalAmbiguous (List.length many)

                                else
                                    ProposalAmbiguous (List.length many)

                            _ ->
                                ProposalAmbiguous (List.length many)

        ReplaceChunkChange rep ->
            if chunk.rev == rep.targetRev then
                ReplaceApplicable

            else
                ProposalOutdated


findProposalMessage : String -> String -> List Thread -> Maybe ( Thread, Proposal )
findProposalMessage threadId targetMsgId threads =
    findThread threadId threads
        |> Maybe.andThen
            (\thread ->
                thread.messages
                    |> List.filterMap
                        (\msg ->
                            case msg of
                                AgentMessage rec ->
                                    if rec.id == targetMsgId then
                                        rec.proposal |> Maybe.map (\prop -> ( thread, prop ))

                                    else
                                        Nothing

                                UserMessage _ ->
                                    Nothing
                        )
                    |> List.head
            )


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
    if session.turnState /= Idle then
        Err "Cannot accept a proposal while an agent turn is in progress."

    else
        case findProposalMessage threadId targetMsgId session.threads of
            Nothing ->
                Err "Proposal not found."

            Just ( thread, proposal ) ->
                if proposal.decision /= ProposalPending then
                    Err "Proposal has already been decided."

                else
                    case findChunk thread.chunkId session.chunks of
                        Nothing ->
                            Err "Target chunk not found."

                        Just chunk ->
                            let
                                maybeEdit =
                                    case ( proposal.change, evaluateProposal chunk thread.anchor proposal ) of
                                        ( PatchChange _, PatchApplicable match ) ->
                                            Ok
                                                { chunkId = chunk.id
                                                , nextBase = chunk.base
                                                , nextCurrent = match.nextCurrent
                                                , sourceThreadId = Just thread.id
                                                }

                                        ( ReplaceChunkChange rep, ReplaceApplicable ) ->
                                            Ok
                                                { chunkId = chunk.id
                                                , nextBase = rep.base
                                                , nextCurrent = rep.current
                                                , sourceThreadId = Nothing
                                                }

                                        ( _, ProposalAmbiguous count ) ->
                                            Err ("Proposed edit matched " ++ String.fromInt count ++ " places in this chunk.")

                                        _ ->
                                            Err "Proposed edit no longer matches the current chunk."
                            in
                            case maybeEdit of
                                Err errMsg ->
                                    Err errMsg

                                Ok edit ->
                                    case applyChunkEdit edit session of
                                        Nothing ->
                                            Err "Could not apply edit to chunk."

                                        Just ( editedSession, updatedChunk ) ->
                                            let
                                                decidedThreads =
                                                    setProposalDecision
                                                        threadId
                                                        targetMsgId
                                                        (ProposalAccepted { appliedAtRev = updatedChunk.rev })
                                                        editedSession.threads
                                            in
                                            Ok
                                                ( { editedSession
                                                    | threads = decidedThreads
                                                    , interaction = clearMatchingRejection threadId targetMsgId editedSession.interaction
                                                    , error = Nothing
                                                  }
                                                , updatedChunk
                                                )


startRejectProposal : String -> String -> SessionModel -> ( SessionModel, Bool )
startRejectProposal threadId targetMsgId session =
    if session.turnState /= Idle then
        ( session, False )

    else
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
                    case findProposalMessage threadId targetMsgId session.threads of
                        Just ( _, proposal ) ->
                            if proposal.decision == ProposalPending then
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

                            else
                                ( session, False )

                        Nothing ->
                            ( session, False )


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


submitRejectProposal : SessionModel -> ( SessionModel, Bool )
submitRejectProposal session =
    if session.turnState /= Idle then
        ( session, False )

    else
        case session.interaction of
            RejectingProposal rej ->
                let
                    trimmed =
                        String.trim rej.reason
                in
                if String.isEmpty trimmed then
                    ( session, False )

                else
                    case findProposalMessage rej.threadId rej.messageId session.threads of
                        Just ( _, proposal ) ->
                            if proposal.decision == ProposalPending then
                                let
                                    msgId =
                                        "msg-" ++ String.fromInt session.nextMsgNum

                                    userNote =
                                        UserMessage { id = msgId, body = trimmed, sent = False }

                                    decidedThreads =
                                        setProposalDecision
                                            rej.threadId
                                            rej.messageId
                                            (ProposalRejected { reason = trimmed })
                                            session.threads
                                            |> List.map
                                                (\thread ->
                                                    if thread.id == rej.threadId then
                                                        { thread
                                                            | messages = thread.messages ++ [ userNote ]
                                                            , resolved = False
                                                        }

                                                    else
                                                        thread
                                                )
                                in
                                ( { session
                                    | threads = decidedThreads
                                    , nextMsgNum = session.nextMsgNum + 1
                                    , collapsedThreads = Set.remove rej.threadId session.collapsedThreads
                                    , interaction = NoInteraction
                                  }
                                , True
                                )

                            else
                                ( { session | interaction = NoInteraction }, False )

                        Nothing ->
                            ( { session | interaction = NoInteraction }, False )

            _ ->
                ( session, False )


requestProposalFix : String -> String -> SessionModel -> ( SessionModel, Bool )
requestProposalFix threadId targetMsgId session =
    if session.turnState /= Idle then
        ( session, False )

    else
        case findProposalMessage threadId targetMsgId session.threads of
            Just ( thread, proposal ) ->
                if proposal.decision /= ProposalPending then
                    ( session, False )

                else
                    case findChunk thread.chunkId session.chunks of
                        Nothing ->
                            ( session, False )

                        Just chunk ->
                            let
                                maybeFixText =
                                    case evaluateProposal chunk thread.anchor proposal of
                                        ProposalOutdated ->
                                            Just
                                                ( "Outdated — requested updated proposal."
                                                , "Your proposed edit could not be applied because it no longer matches the current chunk text. Please propose an updated edit against the current code."
                                                )

                                        ProposalAmbiguous count ->
                                            Just
                                                ( "Ambiguous (" ++ String.fromInt count ++ " matches) — requested more specific proposal."
                                                , "Your proposed edit matched "
                                                    ++ String.fromInt count
                                                    ++ " places in this chunk. Please include a bit more surrounding context in `oldText` so it matches uniquely."
                                                )

                                        _ ->
                                            Nothing
                            in
                            case maybeFixText of
                                Nothing ->
                                    ( session, False )

                                Just ( rejectReason, userBody ) ->
                                    let
                                        msgId =
                                            "msg-" ++ String.fromInt session.nextMsgNum

                                        userNote =
                                            UserMessage { id = msgId, body = userBody, sent = False }

                                        updatedThreads =
                                            setProposalDecision
                                                threadId
                                                targetMsgId
                                                (ProposalRejected { reason = rejectReason })
                                                session.threads
                                                |> List.map
                                                    (\t ->
                                                        if t.id == threadId then
                                                            { t
                                                                | messages = t.messages ++ [ userNote ]
                                                                , resolved = False
                                                            }

                                                        else
                                                            t
                                                    )
                                    in
                                    ( { session
                                        | threads = updatedThreads
                                        , nextMsgNum = session.nextMsgNum + 1
                                        , collapsedThreads = Set.remove threadId session.collapsedThreads
                                        , interaction = clearMatchingRejection threadId targetMsgId session.interaction
                                      }
                                    , True
                                    )

            Nothing ->
                ( session, False )



-- TURN LIFECYCLE & EVENTS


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


markTurnSending : Dict String (List String) -> SessionModel -> SessionModel
markTurnSending pendingMap session =
    { session
        | turnState = Sending pendingMap
        , error = Nothing
    }


confirmTurnSent : SessionModel -> SessionModel
confirmTurnSent session =
    case session.turnState of
        Sending pendingMap ->
            let
                allIds =
                    pendingMap
                        |> Dict.values
                        |> List.concat
                        |> Set.fromList

                mergedPending =
                    Dict.foldl
                        (\tid ids acc ->
                            let
                                existing =
                                    Dict.get tid acc |> Maybe.withDefault []
                            in
                            Dict.insert tid (existing ++ ids) acc
                        )
                        session.pendingByThread
                        pendingMap
            in
            { session
                | threads = setMessagesSent allIds True session.threads
                , pendingByThread = mergedPending
                , nextTurnId = session.nextTurnId + 1
                , turnState =
                    Polling
                        { turnId = session.nextTurnId
                        , inFlight = False
                        , errorCount = 0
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
    if Dict.isEmpty session.pendingByThread then
        { session | turnState = Idle }

    else
        let
            unansweredIds =
                session.pendingByThread
                    |> Dict.values
                    |> List.concat
                    |> Set.fromList

            missingThreads =
                Dict.keys session.pendingByThread |> String.join ", "

            restoredThreads =
                setMessagesSent unansweredIds False session.threads
        in
        { session
            | threads = restoredThreads
            , pendingByThread = Dict.empty
            , turnState = Idle
            , error =
                Just
                    ("Agent finished without replying to "
                        ++ missingThreads
                        ++ ". Your unanswered notes are queued to retry."
                    )
        }


handleStatusPoll : Int -> Result String StatusPayload -> SessionModel -> ( SessionModel, Bool )
handleStatusPoll pollTurnId result session =
    case session.turnState of
        Polling poll ->
            if poll.turnId /= pollTurnId then
                ( session, False )

            else
                case result of
                    Ok payload ->
                        let
                            ( merged, receivedCount ) =
                                applyEvents payload.events session
                        in
                        case payload.agentStatus of
                            AgentThinking ->
                                ( { merged
                                    | turnState =
                                        Polling
                                            { poll
                                                | inFlight = False
                                                , errorCount = 0
                                            }
                                    , error = Nothing
                                  }
                                , receivedCount > 0
                                )

                            AgentIdle ->
                                if Dict.isEmpty merged.pendingByThread then
                                    ( { merged | turnState = Idle, error = Nothing }
                                    , receivedCount > 0
                                    )

                                else
                                    ( reconcileUnansweredOnIdle merged
                                    , True
                                    )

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
                            ( { reconciled
                                | error = Just ("Lost contact with proof server: " ++ errMsg)
                              }
                            , not (Dict.isEmpty session.pendingByThread)
                            )

                        else
                            ( { session
                                | turnState = Polling { poll | inFlight = False, errorCount = nextErrors }
                                , error = Just ("Polling error: " ++ errMsg)
                              }
                            , False
                            )

        _ ->
            ( session, False )


applyEvents : List SessionEvent -> SessionModel -> ( SessionModel, Int )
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

        stepEvent ev ( acc, count ) =
            case ev of
                AgentResponseEvent seq payload ->
                    let
                        chunkRevs =
                            acc.chunks
                                |> List.map (\c -> ( c.id, c.rev ))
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
                                                currentRev =
                                                    Dict.get chunkId chunkRevs |> Maybe.withDefault 0

                                                ( maybeProposal, updatedPropNum ) =
                                                    case reply.proposal of
                                                        Just (PatchProposalInput patch) ->
                                                            ( Just
                                                                { id = "prop-" ++ String.fromInt foldAcc.nextProposalNum
                                                                , change =
                                                                    PatchChange
                                                                        { oldText = normalizeNewlines patch.oldText
                                                                        , newText = normalizeNewlines patch.newText
                                                                        }
                                                                , decision = ProposalPending
                                                                }
                                                            , foldAcc.nextProposalNum + 1
                                                            )

                                                        Just (ReplaceChunkProposalInput rep) ->
                                                            ( Just
                                                                { id = "prop-" ++ String.fromInt foldAcc.nextProposalNum
                                                                , change =
                                                                    ReplaceChunkChange
                                                                        { base = Maybe.map normalizeNewlines rep.base
                                                                        , current = normalizeNewlines rep.current
                                                                        , targetRev = currentRev
                                                                        }
                                                                , decision = ProposalPending
                                                                }
                                                            , foldAcc.nextProposalNum + 1
                                                            )

                                                        Nothing ->
                                                            ( Nothing, foldAcc.nextProposalNum )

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
                                            , nextProposalNum = updatedPropNum
                                            , matchedIds = Set.insert reply.threadId foldAcc.matchedIds
                                            }

                                        Nothing ->
                                            foldAcc
                                )
                                { threads = acc.threads
                                , nextMsgNum = acc.nextMsgNum
                                , nextProposalNum = acc.nextProposalNum
                                , matchedIds = Set.empty
                                }
                                payload.responses

                        nextCollapsedThreads =
                            Set.diff acc.collapsedThreads applied.matchedIds

                        nextPendingByThread =
                            Set.foldl Dict.remove acc.pendingByThread applied.matchedIds
                    in
                    ( { acc
                        | threads = applied.threads
                        , nextMsgNum = applied.nextMsgNum
                        , nextProposalNum = applied.nextProposalNum
                        , collapsedThreads = nextCollapsedThreads
                        , pendingByThread = nextPendingByThread
                        , lastAppliedSeq = max acc.lastAppliedSeq seq
                      }
                    , count + 1
                    )
    in
    List.foldl stepEvent ( session, 0 ) freshEvents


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
                        info.side == side && lineNum >= info.startLine && lineNum <= info.endLine

                    _ ->
                        False

            else
                False

        NoInteraction ->
            False

        ClosingComposer _ ->
            False

        RejectingProposal _ ->
            False


indexThreadsForChunk :
    String
    -> List Thread
    -> { chunkThreads : List Thread, byRow : Dict ( String, Int ) (List Thread) }
indexThreadsForChunk chunkId threads =
    let
        sideKey s =
            case s of
                OldSide ->
                    "old"

                NewSide ->
                    "new"

        step thread acc =
            if thread.chunkId /= chunkId then
                acc

            else
                case thread.anchor of
                    ChunkAnchor ->
                        { acc | chunkThreads = acc.chunkThreads ++ [ thread ] }

                    DetachedAnchor _ ->
                        { acc | chunkThreads = acc.chunkThreads ++ [ thread ] }

                    LineAnchor info ->
                        let
                            key =
                                ( sideKey info.side, info.endLine )

                            existing =
                                Dict.get key acc.byRow |> Maybe.withDefault []
                        in
                        { acc | byRow = Dict.insert key (existing ++ [ thread ]) acc.byRow }
    in
    List.foldl step { chunkThreads = [], byRow = Dict.empty } threads
