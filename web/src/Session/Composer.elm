module Session.Composer exposing
    ( addReply
    , cancelComposer
    , endDrag
    , finishCloseComposer
    , openChunkNote
    , revealActiveDraftGuard
    , setComposerDraft
    , startDrag
    , submitComposer
    , toggleChunk
    , toggleResolveThread
    , toggleThread
    , updateDrag
    , updateReplyDraft
    )

import Anchor exposing (Anchor(..), AnchorPosition(..))
import Chunk
import Dict
import Diff exposing (Side)
import Session.Model
    exposing
        ( Interaction(..)
        , Message(..)
        , SessionModel
        , appendUserMessageToThread
        , findThread
        , guardActiveDraft
        , hasNonEmptyDraft
        , isEditingChunk
        )
import Set


revealActiveDraftGuard : SessionModel -> SessionModel
revealActiveDraftGuard session =
    if isEditingChunk session.interaction || hasNonEmptyDraft session.interaction then
        let
            guarded =
                guardActiveDraft session

            errMsg =
                case guarded.interaction of
                    Composing _ ->
                        "Add or cancel your unsaved draft before finishing."

                    RejectingProposal _ ->
                        "Submit or cancel your rejection note before finishing."

                    EditingChunk _ ->
                        "Apply (:wq) or cancel (:q!) your chunk edit before finishing."

                    _ ->
                        "Add or clear your unsaved reply draft before finishing."
        in
        { guarded | error = Just errMsg }

    else
        { session | error = Just "Add or clear your unsaved reply draft before finishing." }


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
