module Session.Placement exposing
    ( ChunkPlacement
    , isRowSelected
    , placementForChunk
    , rowItems
    , topItems
    )

import Anchor exposing (Anchor(..), AnchorPosition(..))
import Chunk exposing (Chunk)
import Dict exposing (Dict)
import Diff exposing (Side)
import Session.Model exposing (ActiveComposer, Interaction(..), SessionModel, Thread)
import Set


type ChunkPlacement
    = ChunkPlacement
        { topThreads : List Thread
        , topComposer : Maybe ActiveComposer
        , threadsByRow : Dict ( String, Int ) (List Thread)
        , composerByRow : Dict ( String, Int ) ActiveComposer
        }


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
