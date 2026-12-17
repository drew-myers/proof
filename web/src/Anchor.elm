module Anchor exposing
    ( Anchor(..)
    , AnchorOrigin
    , AnchorPosition(..)
    , ReconcileContext
    , attachedEndRow
    , buildReconcileContext
    , ensureValidRow
    , formatLabel
    , isEdited
    , makeAgentAnchor
    , makeLineAnchor
    , reconcile
    )

import Array
import Char
import Chunk exposing (Chunk, EditOrigin(..))
import Dict exposing (Dict)
import Diff exposing (DiffHunk(..), DiffLine(..), Side(..))
import Set exposing (Set)


type alias AnchorOrigin =
    { side : Side
    , rev : Int
    , startLine : Int
    , endLine : Int
    , quotedLines : List String
    }


type AnchorPosition
    = Attached { side : Side, startLine : Int, endLine : Int }
    | Detached { atRev : Int }


type Anchor
    = ChunkAnchor
    | LineAnchor
        { origin : AnchorOrigin
        , position : AnchorPosition
        }


type LineMapEntry
    = LineSurvived Int String
    | LineReplaced Int Int
    | LineDeleted


type alias ReconcileContext =
    { nextRev : Int
    , origin : EditOrigin
    , newSideMap : Maybe (Dict Int LineMapEntry)
    , oldSideMap : Maybe (Dict Int LineMapEntry)
    , baseRemoved : Bool
    , removedOlds : Set Int
    , contextOldToNew : Dict Int Int
    , validRows : Set ( String, Int )
    }


makeLineAnchor : Maybe Chunk -> Side -> Int -> Int -> Anchor
makeLineAnchor maybeChunk side a b =
    let
        startLine =
            min a b

        endLine =
            max a b
    in
    case maybeChunk of
        Just chunk ->
            LineAnchor
                { origin =
                    { side = side
                    , rev = chunk.rev
                    , startLine = startLine
                    , endLine = endLine
                    , quotedLines = Chunk.quoteLines chunk side startLine endLine
                    }
                , position = Attached { side = side, startLine = startLine, endLine = endLine }
                }

        Nothing ->
            LineAnchor
                { origin =
                    { side = side
                    , rev = 0
                    , startLine = startLine
                    , endLine = endLine
                    , quotedLines = []
                    }
                , position = Attached { side = side, startLine = startLine, endLine = endLine }
                }


makeAgentAnchor : Chunk -> Maybe { side : Side, startLine : Int, endLine : Int } -> Anchor
makeAgentAnchor chunk maybeRange =
    case maybeRange of
        Nothing ->
            ChunkAnchor

        Just range ->
            let
                lo =
                    min range.startLine range.endLine

                hi =
                    max range.startLine range.endLine
            in
            if range.side == NewSide && chunk.rev /= chunk.agentSeen.rev then
                let
                    seenLines =
                        Diff.splitLines chunk.agentSeen.current

                    quoted =
                        List.range lo hi
                            |> List.filterMap (\n -> Array.get (n - 1) seenLines)

                    initialAnchor =
                        LineAnchor
                            { origin =
                                { side = NewSide
                                , rev = chunk.agentSeen.rev
                                , startLine = lo
                                , endLine = hi
                                , quotedLines = quoted
                                }
                            , position = Attached { side = NewSide, startLine = lo, endLine = hi }
                            }

                    lineMap =
                        buildLineRemap (Diff.diffLines chunk.agentSeen.current chunk.current)
                in
                initialAnchor
                    |> remapWithMap lineMap chunk.rev False
                    |> ensureValidRow chunk

            else
                let
                    rawAnchor =
                        makeLineAnchor (Just chunk) range.side lo hi

                    promoted =
                        if range.side == OldSide then
                            let
                                ( removedOlds, contextOldToNew ) =
                                    indexOldLines chunk.lines
                            in
                            promoteOldWithIndex removedOlds contextOldToNew chunk.rev rawAnchor

                        else
                            rawAnchor
                in
                ensureValidRow chunk promoted


attachedEndRow : Anchor -> Maybe ( Side, Int )
attachedEndRow anchor =
    case anchor of
        LineAnchor info ->
            case info.position of
                Attached pos ->
                    Just ( pos.side, pos.endLine )

                Detached _ ->
                    Nothing

        ChunkAnchor ->
            Nothing


isEdited : Chunk -> Anchor -> Bool
isEdited chunk anchor =
    case anchor of
        LineAnchor info ->
            case info.position of
                Attached pos ->
                    if List.isEmpty info.origin.quotedLines then
                        False

                    else
                        Chunk.quoteLines chunk pos.side pos.startLine pos.endLine /= info.origin.quotedLines

                Detached _ ->
                    False

        ChunkAnchor ->
            False


formatLineRange : Side -> Int -> Int -> String
formatLineRange side startLine endLine =
    let
        sidePrefix =
            case side of
                OldSide ->
                    "old "

                NewSide ->
                    ""
    in
    if startLine == endLine then
        sidePrefix ++ "L" ++ String.fromInt startLine

    else
        sidePrefix ++ "L" ++ String.fromInt startLine ++ "-L" ++ String.fromInt endLine


formatLabel : Anchor -> String
formatLabel anchor =
    case anchor of
        ChunkAnchor ->
            "chunk"

        LineAnchor info ->
            case info.position of
                Attached pos ->
                    formatLineRange pos.side pos.startLine pos.endLine

                Detached _ ->
                    formatLineRange info.origin.side info.origin.startLine info.origin.endLine ++ " · detached"


buildLineRemap : List DiffLine -> Dict Int LineMapEntry
buildLineRemap diff =
    let
        step hunk acc =
            case hunk of
                ContextHunk ctxLines ->
                    List.foldl
                        (\c dict -> Dict.insert c.oldLine (LineSurvived c.newLine c.text) dict)
                        acc
                        ctxLines

                EditHunk editHunk ->
                    let
                        addedNums =
                            List.map .newLine editHunk.added

                        entry =
                            case ( List.minimum addedNums, List.maximum addedNums ) of
                                ( Just lo, Just hi ) ->
                                    LineReplaced lo hi

                                _ ->
                                    LineDeleted
                    in
                    List.foldl
                        (\r dict -> Dict.insert r.oldLine entry dict)
                        acc
                        editHunk.removed
    in
    List.foldl step Dict.empty (Diff.groupHunks diff)


buildReconcileContext : Chunk -> Chunk -> EditOrigin -> ReconcileContext
buildReconcileContext oldChunk updatedChunk editOrigin =
    let
        newSideMap =
            if oldChunk.current == updatedChunk.current then
                Nothing

            else
                Just (buildLineRemap (Diff.diffLines oldChunk.current updatedChunk.current))

        ( oldSideMap, baseRemoved ) =
            if oldChunk.base == updatedChunk.base then
                ( Nothing, False )

            else
                case ( oldChunk.base, updatedChunk.base ) of
                    ( Just oldB, Just newB ) ->
                        ( Just (buildLineRemap (Diff.diffLines oldB newB)), False )

                    _ ->
                        ( Nothing, True )

        ( removedOlds, contextOldToNew ) =
            indexOldLines updatedChunk.lines
    in
    { nextRev = updatedChunk.rev
    , origin = editOrigin
    , newSideMap = newSideMap
    , oldSideMap = oldSideMap
    , baseRemoved = baseRemoved
    , removedOlds = removedOlds
    , contextOldToNew = contextOldToNew
    , validRows = Chunk.validRowKeys updatedChunk
    }


shouldFollowReplacement : EditOrigin -> Maybe String -> Bool
shouldFollowReplacement editOrigin maybeThreadId =
    case ( editOrigin, maybeThreadId ) of
        ( FromProposal info, Just tid ) ->
            info.followAnchor && info.threadId == tid

        ( FromHuman, _ ) ->
            False

        _ ->
            False


reconcile : ReconcileContext -> Maybe String -> Anchor -> Anchor
reconcile ctx maybeThreadId anchor =
    let
        followReplacement =
            shouldFollowReplacement ctx.origin maybeThreadId

        remapped =
            case anchor of
                ChunkAnchor ->
                    ChunkAnchor

                LineAnchor info ->
                    case info.position of
                        Detached _ ->
                            anchor

                        Attached pos ->
                            case pos.side of
                                NewSide ->
                                    case ctx.newSideMap of
                                        Just lineMap ->
                                            remapWithMap lineMap ctx.nextRev followReplacement anchor

                                        Nothing ->
                                            anchor

                                OldSide ->
                                    let
                                        afterBase =
                                            if ctx.baseRemoved then
                                                detach ctx.nextRev anchor

                                            else
                                                case ctx.oldSideMap of
                                                    Just lineMap ->
                                                        remapWithMap lineMap ctx.nextRev followReplacement anchor

                                                    Nothing ->
                                                        anchor
                                    in
                                    promoteRestoredOld ctx afterBase
    in
    ensureValidRowWithKeys ctx.validRows ctx.nextRev remapped


ensureValidRow : Chunk -> Anchor -> Anchor
ensureValidRow chunk anchor =
    ensureValidRowWithKeys (Chunk.validRowKeys chunk) chunk.rev anchor


ensureValidRowWithKeys : Set ( String, Int ) -> Int -> Anchor -> Anchor
ensureValidRowWithKeys validRows currentRev anchor =
    case anchor of
        LineAnchor info ->
            case info.position of
                Attached pos ->
                    if Set.member ( Chunk.sideKey pos.side, pos.endLine ) validRows then
                        anchor

                    else
                        LineAnchor { info | position = Detached { atRev = currentRev } }

                Detached _ ->
                    anchor

        ChunkAnchor ->
            ChunkAnchor


indexOldLines : List DiffLine -> ( Set Int, Dict Int Int )
indexOldLines lines =
    List.foldl
        (\line ( remAcc, ctxAcc ) ->
            case line of
                Removed oldN _ ->
                    ( Set.insert oldN remAcc, ctxAcc )

                Context oldN newN _ ->
                    ( remAcc, Dict.insert oldN newN ctxAcc )

                Added _ _ ->
                    ( remAcc, ctxAcc )
        )
        ( Set.empty, Dict.empty )
        lines


promoteRestoredOld : ReconcileContext -> Anchor -> Anchor
promoteRestoredOld ctx anchor =
    promoteOldWithIndex ctx.removedOlds ctx.contextOldToNew ctx.nextRev anchor


promoteOldWithIndex : Set Int -> Dict Int Int -> Int -> Anchor -> Anchor
promoteOldWithIndex removedOlds contextOldToNew nextRev anchor =
    case anchor of
        LineAnchor info ->
            case info.position of
                Attached pos ->
                    if pos.side /= OldSide then
                        anchor

                    else if Set.member pos.endLine removedOlds then
                        anchor

                    else
                        let
                            promotedNewNums =
                                List.range pos.startLine pos.endLine
                                    |> List.filterMap (\oldN -> Dict.get oldN contextOldToNew)
                        in
                        case ( List.minimum promotedNewNums, List.maximum promotedNewNums ) of
                            ( Just newStart, Just newEnd ) ->
                                LineAnchor
                                    { info
                                        | position = Attached { side = NewSide, startLine = newStart, endLine = newEnd }
                                    }

                            _ ->
                                detach nextRev anchor

                Detached _ ->
                    anchor

        ChunkAnchor ->
            ChunkAnchor


isSubstantiveLine : String -> Bool
isSubstantiveLine txt =
    String.any Char.isAlphaNum txt


remapWithMap : Dict Int LineMapEntry -> Int -> Bool -> Anchor -> Anchor
remapWithMap lineMap nextRev followReplacement anchor =
    case anchor of
        LineAnchor info ->
            case info.position of
                Detached _ ->
                    anchor

                Attached pos ->
                    let
                        entries =
                            List.range pos.startLine pos.endLine
                                |> List.filterMap (\oldN -> Dict.get oldN lineMap)

                        hadSubstantiveOriginal =
                            List.any isSubstantiveLine info.origin.quotedLines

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
                        detach nextRev anchor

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
                                        | position =
                                            Attached
                                                { side = pos.side
                                                , startLine = nextStart
                                                , endLine = nextEnd
                                                }
                                    }

                            _ ->
                                detach nextRev anchor

        ChunkAnchor ->
            ChunkAnchor


detach : Int -> Anchor -> Anchor
detach nextRev anchor =
    case anchor of
        LineAnchor info ->
            LineAnchor { info | position = Detached { atRev = nextRev } }

        ChunkAnchor ->
            ChunkAnchor
