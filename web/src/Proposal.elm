module Proposal exposing
    ( Proposal
    , ProposalApplicability(..)
    , ProposalChange(..)
    , ProposalDecision(..)
    , ReplaceBaseline(..)
    , evaluate
    , normalizeChange
    )

import Anchor exposing (Anchor(..), AnchorPosition(..))
import Chunk exposing (Chunk, ChunkEdit, EditOrigin(..))
import Diff exposing (Side(..))


type ReplaceBaseline
    = KeepBaseline
    | SetBaseline (Maybe String)


type ProposalChange
    = PatchChange
        { oldText : String
        , newText : String
        }
    | ReplaceChunkChange
        { baseline : ReplaceBaseline
        , current : String
        }


type ProposalDecision
    = ProposalPending
    | ProposalAccepted { appliedAtRev : Int }
    | ProposalRejected
    | ProposalDismissed
    | ProposalFixRequested


type alias Proposal =
    { change : ProposalChange
    , targetRev : Int
    , decision : ProposalDecision
    }


type ProposalApplicability
    = ProposalApplicable
        { edit : ChunkEdit
        , lineRange : Maybe ( Int, Int )
        , baselineNote : Maybe String
        }
    | ProposalAmbiguous Int
    | ProposalOutdated


normalizeChange : ProposalChange -> ProposalChange
normalizeChange change =
    case change of
        PatchChange patch ->
            PatchChange
                { oldText = Diff.normalizeNewlines patch.oldText
                , newText = Diff.normalizeNewlines patch.newText
                }

        ReplaceChunkChange rep ->
            ReplaceChunkChange
                { baseline =
                    case rep.baseline of
                        KeepBaseline ->
                            KeepBaseline

                        SetBaseline maybeB ->
                            SetBaseline (Maybe.map Diff.normalizeNewlines maybeB)
                , current = Diff.normalizeNewlines rep.current
                }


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


stripTrailingNewline : String -> String
stripTrailingNewline str =
    if String.endsWith "\n" str then
        String.dropRight 1 str

    else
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

        endLine =
            startLine + countNewlines (stripTrailingNewline oldText)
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


evaluate :
    { threadId : String, messageId : String, anchor : Anchor }
    -> Chunk
    -> Proposal
    -> ProposalApplicability
evaluate ctx chunk proposal =
    case proposal.change of
        PatchChange patch ->
            let
                oldText =
                    Diff.normalizeNewlines patch.oldText

                newText =
                    Diff.normalizeNewlines patch.newText

                makeApplicable match =
                    ProposalApplicable
                        { edit =
                            { chunkId = chunk.id
                            , baseRev = chunk.rev
                            , nextBase = chunk.base
                            , nextCurrent = match.nextCurrent
                            , origin =
                                FromProposal
                                    { threadId = ctx.threadId
                                    , messageId = ctx.messageId
                                    , followAnchor = True
                                    }
                            }
                        , lineRange = Just ( match.startLine, match.endLine )
                        , baselineNote = Nothing
                        }
            in
            if String.isEmpty oldText then
                ProposalOutdated

            else
                case String.indexes oldText chunk.current of
                    [] ->
                        -- Tolerate an extra trailing newline on oldText at end of file.
                        if String.endsWith "\n" oldText && not (String.endsWith "\n" chunk.current) then
                            let
                                trimmedOld =
                                    String.dropRight 1 oldText
                            in
                            if not (String.isEmpty trimmedOld) && String.endsWith trimmedOld chunk.current then
                                let
                                    idx =
                                        String.length chunk.current - String.length trimmedOld
                                in
                                makeApplicable (buildPatchMatch chunk.current trimmedOld (stripTrailingNewline newText) idx)

                            else
                                ProposalOutdated

                        else
                            ProposalOutdated

                    [ idx ] ->
                        makeApplicable (buildPatchMatch chunk.current oldText newText idx)

                    many ->
                        case ctx.anchor of
                            LineAnchor info ->
                                case info.position of
                                    Attached pos ->
                                        if pos.side == NewSide then
                                            let
                                                scored =
                                                    many
                                                        |> List.map
                                                            (\idx ->
                                                                let
                                                                    match =
                                                                        buildPatchMatch chunk.current oldText newText idx

                                                                    dist =
                                                                        spanDistance match.startLine match.endLine pos.startLine pos.endLine
                                                                in
                                                                ( dist, match )
                                                            )
                                                        |> List.sortBy Tuple.first
                                            in
                                            case scored of
                                                ( bestDist, bestMatch ) :: ( secondDist, _ ) :: _ ->
                                                    if bestDist <= 5 && bestDist < secondDist then
                                                        makeApplicable bestMatch

                                                    else
                                                        ProposalAmbiguous (List.length many)

                                                _ ->
                                                    ProposalAmbiguous (List.length many)

                                        else
                                            ProposalAmbiguous (List.length many)

                                    Detached _ ->
                                        ProposalAmbiguous (List.length many)

                            ChunkAnchor ->
                                ProposalAmbiguous (List.length many)

        ReplaceChunkChange rep ->
            if chunk.rev /= proposal.targetRev then
                ProposalOutdated

            else
                let
                    nextBase =
                        case rep.baseline of
                            KeepBaseline ->
                                case chunk.base of
                                    Just b ->
                                        Just b

                                    Nothing ->
                                        Just chunk.current

                            SetBaseline maybeB ->
                                Maybe.map Diff.normalizeNewlines maybeB

                    baselineNote =
                        case ( chunk.base, nextBase ) of
                            ( Nothing, Just _ ) ->
                                Just "Switches chunk from new to diff"

                            ( Just _, Nothing ) ->
                                Just "Switches chunk from diff to new"

                            ( Just oldB, Just newB ) ->
                                if oldB /= newB then
                                    Just "Updates diff baseline"

                                else
                                    Nothing

                            ( Nothing, Nothing ) ->
                                Nothing
                in
                ProposalApplicable
                    { edit =
                        { chunkId = chunk.id
                        , baseRev = chunk.rev
                        , nextBase = nextBase
                        , nextCurrent = Diff.normalizeNewlines rep.current
                        , origin =
                            FromProposal
                                { threadId = ctx.threadId
                                , messageId = ctx.messageId
                                , followAnchor = False
                                }
                        }
                    , lineRange = Nothing
                    , baselineNote = baselineNote
                    }
