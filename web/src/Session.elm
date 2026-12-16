module Session exposing
    ( AgentResponsePayload
    , AgentStatus(..)
    , Anchor(..)
    , Chunk
    , ChunkHighlights
    , InitPayload
    , Interaction(..)
    , Message(..)
    , PersistedState
    , SessionEvent(..)
    , SessionModel
    , StatusPayload
    , SyntaxToken
    , Thread
    , ThreadReply
    , TurnState(..)
    , addReply
    , applyEvents
    , applyHighlights
    , cancelComposer
    , chunkLines
    , confirmTurnSent
    , countPendingMessages
    , endDrag
    , failTurnPost
    , finishCloseComposer
    , fromInit
    , handleStatusPoll
    , hasUnsentUserMessage
    , indexThreadsForChunk
    , isChunkDiff
    , isRowSelected
    , markTurnSending
    , messageId
    , openChunkNote
    , quoteLinesForAnchor
    , setComposerDraft
    , startDrag
    , submitComposer
    , toggleChunk
    , toggleResolveThread
    , toggleThread
    , updateDrag
    , updateReplyDraft
    )

import Array exposing (Array)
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


type Message
    = UserMessage { id : String, body : String, sent : Bool }
    | AgentMessage { id : String, body : String }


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
    , base : Maybe String
    , current : String
    , rev : Int
    , lines : List DiffLine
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


type AgentStatus
    = AgentIdle
    | AgentThinking


type TurnState
    = Idle
    | Sending (List String)
    | Polling
        { sentMsgIds : List String
        , receivedAny : Bool
        , errorCount : Int
        }


type alias ThreadReply =
    { threadId : String
    , body : String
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
    { threads : List Thread
    , nextThreadNum : Int
    , nextMsgNum : Int
    , lastAppliedSeq : Int
    , replyDrafts : Dict String String
    , collapsedChunks : Set String
    , collapsedThreads : Set String
    }


type alias SessionModel =
    { sessionId : String
    , title : String
    , chunks : List Chunk
    , threads : List Thread
    , nextThreadNum : Int
    , nextMsgNum : Int
    , nextCloseToken : Int
    , interaction : Interaction
    , replyDrafts : Dict String String
    , collapsedChunks : Set String
    , collapsedThreads : Set String
    , highlights : Dict String ChunkHighlights
    , lastAppliedSeq : Int
    , turnState : TurnState
    , error : Maybe String
    , storageCorrupt : Bool
    }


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


fromInit : InitPayload -> Maybe PersistedState -> Bool -> SessionModel
fromInit payload maybeSaved storageCorrupt =
    let
        chunks =
            List.map
                (\raw ->
                    { id = raw.id
                    , title = raw.title
                    , language = raw.language
                    , base = raw.base
                    , current = raw.current
                    , rev = 0
                    , lines = chunkLines raw.base raw.current
                    }
                )
                payload.chunks

        initialTurnState =
            case payload.agentStatus of
                AgentThinking ->
                    Polling
                        { sentMsgIds = []
                        , receivedAny = False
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
                    , nextCloseToken = 1
                    , interaction = NoInteraction
                    , replyDrafts = saved.replyDrafts
                    , collapsedChunks = saved.collapsedChunks
                    , collapsedThreads = saved.collapsedThreads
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
                    , nextCloseToken = 1
                    , interaction = NoInteraction
                    , replyDrafts = Dict.empty
                    , collapsedChunks = Set.empty
                    , collapsedThreads = Set.empty
                    , highlights = Dict.empty
                    , lastAppliedSeq = 0
                    , turnState = initialTurnState
                    , error = Nothing
                    , storageCorrupt = storageCorrupt
                    }

        ( merged, _ ) =
            applyEvents payload.events baseSession
    in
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
        |> List.concatMap .messages
        |> List.filter isUnsentUserMessage
        |> List.length


findChunk : String -> List Chunk -> Maybe Chunk
findChunk chunkId chunks =
    chunks
        |> List.filter (\c -> c.id == chunkId)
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

                    ChunkAnchor ->
                        startFreshOrGuard chunkId side lineNum session

            else
                startFreshOrGuard chunkId side lineNum session

        _ ->
            startFreshOrGuard chunkId side lineNum session


startFreshOrGuard : String -> Side -> Int -> SessionModel -> ( SessionModel, Bool )
startFreshOrGuard chunkId side lineNum session =
    if hasNonEmptyDraft session.interaction then
        ( { session
            | interaction =
                case session.interaction of
                    Composing comp ->
                        Composing { comp | draftGuardNotice = True }

                    other ->
                        other
          }
        , True
        )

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
        ( { session
            | interaction =
                case session.interaction of
                    Composing comp ->
                        Composing { comp | draftGuardNotice = True }

                    other ->
                        other
          }
        , True
        )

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


markTurnSending : List String -> SessionModel -> SessionModel
markTurnSending msgIds session =
    { session
        | turnState = Sending msgIds
        , error = Nothing
    }


confirmTurnSent : SessionModel -> SessionModel
confirmTurnSent session =
    case session.turnState of
        Sending msgIds ->
            { session
                | threads = setMessagesSent (Set.fromList msgIds) True session.threads
                , turnState =
                    Polling
                        { sentMsgIds = msgIds
                        , receivedAny = False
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


handleStatusPoll : Result String StatusPayload -> SessionModel -> ( SessionModel, Bool )
handleStatusPoll result session =
    case session.turnState of
        Polling poll ->
            case result of
                Ok payload ->
                    let
                        ( merged, receivedCount ) =
                            applyEvents payload.events session

                        receivedAny =
                            poll.receivedAny || receivedCount > 0
                    in
                    case payload.agentStatus of
                        AgentThinking ->
                            ( { merged
                                | turnState =
                                    Polling
                                        { poll
                                            | receivedAny = receivedAny
                                            , errorCount = 0
                                        }
                                , error = Nothing
                              }
                            , receivedCount > 0
                            )

                        AgentIdle ->
                            if receivedAny || List.isEmpty poll.sentMsgIds then
                                ( { merged | turnState = Idle, error = Nothing }
                                , receivedCount > 0
                                )

                            else
                                -- Agent settled without calling proof_respond: restore queued notes so nothing is lost.
                                let
                                    restoredThreads =
                                        setMessagesSent (Set.fromList poll.sentMsgIds) False merged.threads
                                in
                                ( { merged
                                    | threads = restoredThreads
                                    , turnState = Idle
                                    , error = Just "Agent finished its turn without posting a reply in proof. Your notes are still queued to retry."
                                  }
                                , True
                                )

                Err errMsg ->
                    let
                        nextErrors =
                            poll.errorCount + 1
                    in
                    if nextErrors >= 5 then
                        let
                            restoredThreads =
                                if poll.receivedAny then
                                    session.threads

                                else
                                    setMessagesSent (Set.fromList poll.sentMsgIds) False session.threads
                        in
                        ( { session
                            | threads = restoredThreads
                            , turnState = Idle
                            , error = Just ("Lost contact with proof server: " ++ errMsg)
                          }
                        , not poll.receivedAny && not (List.isEmpty poll.sentMsgIds)
                        )

                    else
                        ( { session
                            | turnState = Polling { poll | errorCount = nextErrors }
                            , error = Just ("Polling error: " ++ errMsg)
                          }
                        , False
                        )

        _ ->
            -- Ignore late poll responses once we are no longer polling.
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
                        ( nextThreads, nextMsgNum ) =
                            List.foldl
                                (\reply ( threadsAcc, msgNumAcc ) ->
                                    let
                                        replyMsg =
                                            AgentMessage
                                                { id = "msg-" ++ String.fromInt msgNumAcc
                                                , body = reply.body
                                                }

                                        patched =
                                            List.map
                                                (\thread ->
                                                    if thread.id == reply.threadId then
                                                        { thread | messages = thread.messages ++ [ replyMsg ] }

                                                    else
                                                        thread
                                                )
                                                threadsAcc
                                    in
                                    ( patched, msgNumAcc + 1 )
                                )
                                ( acc.threads, acc.nextMsgNum )
                                payload.responses

                        repliedIds =
                            List.map .threadId payload.responses |> Set.fromList

                        nextCollapsedThreads =
                            Set.diff acc.collapsedThreads repliedIds
                    in
                    ( { acc
                        | threads = nextThreads
                        , nextMsgNum = nextMsgNum
                        , collapsedThreads = nextCollapsedThreads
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

                    ChunkAnchor ->
                        False

            else
                False

        NoInteraction ->
            False

        ClosingComposer _ ->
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
