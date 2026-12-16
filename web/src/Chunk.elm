module Chunk exposing
    ( AgentSnapshot
    , Chunk
    , ChunkEdit
    , ChunkHighlights
    , EditOrigin(..)
    , SyntaxToken
    , chunkLines
    , find
    , isDiff
    , quoteLines
    , sideKey
    , validRowKeys
    )

import Array exposing (Array)
import Diff exposing (DiffLine(..), Side(..))
import Set exposing (Set)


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


type alias AgentSnapshot =
    { rev : Int
    , current : String
    }


type EditOrigin
    = FromProposal
        { threadId : String
        , messageId : String
        , followAnchor : Bool
        }
    | FromHuman


type alias ChunkEdit =
    { chunkId : String
    , baseRev : Int
    , nextBase : Maybe String
    , nextCurrent : String
    , origin : EditOrigin
    }


type alias Chunk =
    { id : String
    , title : String
    , language : Maybe String
    , base : Maybe String
    , current : String
    , rev : Int
    , lines : List DiffLine
    , agentSeen : AgentSnapshot
    }


chunkLines : Maybe String -> String -> List DiffLine
chunkLines maybeBase current =
    case maybeBase of
        Just base ->
            Diff.diffLines base current

        Nothing ->
            Diff.newLines current


isDiff : Chunk -> Bool
isDiff chunk =
    chunk.base /= Nothing


find : String -> List Chunk -> Maybe Chunk
find chunkId chunks =
    chunks
        |> List.filter (\c -> c.id == chunkId)
        |> List.head


sideKey : Side -> String
sideKey side =
    case side of
        OldSide ->
            "old"

        NewSide ->
            "new"


validRowKeys : Chunk -> Set ( String, Int )
validRowKeys chunk =
    chunk.lines
        |> List.map
            (\line ->
                let
                    ( side, lineNum ) =
                        Diff.lineAnchor line
                in
                ( sideKey side, lineNum )
            )
        |> Set.fromList


quoteLines : Chunk -> Side -> Int -> Int -> List String
quoteLines chunk side startLine endLine =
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
