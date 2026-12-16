module Session.Editor exposing
    ( cancelEditChunk
    , commitEditChunk
    , setEditDirty
    , startEditChunk
    )

import Chunk exposing (Chunk, EditOrigin(..))
import Diff
import Session.Model
    exposing
        ( Interaction(..)
        , SessionModel
        , TurnState(..)
        , applyChunkEdit
        , guardActiveDraft
        , hasNonEmptyDraft
        )
import Set


startEditChunk : String -> SessionModel -> ( SessionModel, Bool )
startEditChunk chunkId session =
    if session.turnState /= Idle then
        ( session, False )

    else
        case session.interaction of
            EditingChunk ed ->
                if ed.chunkId == chunkId then
                    ( { session | collapsedChunks = Set.remove chunkId session.collapsedChunks }
                    , False
                    )

                else if ed.dirty then
                    ( guardActiveDraft session, False )

                else
                    openEditorFor chunkId session

            _ ->
                if hasNonEmptyDraft session.interaction then
                    ( guardActiveDraft session, False )

                else
                    openEditorFor chunkId session


openEditorFor : String -> SessionModel -> ( SessionModel, Bool )
openEditorFor chunkId session =
    case Chunk.find chunkId session.chunks of
        Nothing ->
            ( session, False )

        Just chunk ->
            ( { session
                | interaction =
                    EditingChunk
                        { chunkId = chunk.id
                        , baseRev = chunk.rev
                        , dirty = False
                        , draftGuardNotice = False
                        }
                , collapsedChunks = Set.remove chunk.id session.collapsedChunks
                , error = Nothing
              }
            , True
            )


setEditDirty : String -> Bool -> SessionModel -> SessionModel
setEditDirty chunkId dirty session =
    case session.interaction of
        EditingChunk ed ->
            if ed.chunkId == chunkId then
                { session
                    | interaction =
                        EditingChunk
                            { ed
                                | dirty = dirty
                                , draftGuardNotice = False
                            }
                }

            else
                session

        _ ->
            session


cancelEditChunk : String -> SessionModel -> SessionModel
cancelEditChunk chunkId session =
    case session.interaction of
        EditingChunk ed ->
            if ed.chunkId == chunkId then
                { session | interaction = NoInteraction }

            else
                session

        _ ->
            session


commitEditChunk : String -> String -> SessionModel -> Result String ( SessionModel, Maybe Chunk )
commitEditChunk chunkId rawText session =
    case session.interaction of
        EditingChunk ed ->
            if ed.chunkId /= chunkId then
                Err "Editor session does not match target chunk."

            else
                case Chunk.find chunkId session.chunks of
                    Nothing ->
                        Err "Target chunk not found."

                    Just chunk ->
                        let
                            normalized =
                                Diff.normalizeNewlines rawText
                        in
                        if normalized == chunk.current then
                            Ok ( { session | interaction = NoInteraction }, Nothing )

                        else
                            applyChunkEdit
                                { chunkId = chunk.id
                                , baseRev = ed.baseRev
                                , nextBase = chunk.base
                                , nextCurrent = normalized
                                , origin = FromHuman
                                }
                                session
                                |> Result.map
                                    (\( editedSession, updatedChunk ) ->
                                        ( { editedSession
                                            | interaction = NoInteraction
                                            , error = Nothing
                                          }
                                        , Just updatedChunk
                                        )
                                    )

        _ ->
            Err "No active chunk editor."
