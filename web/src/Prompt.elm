module Prompt exposing (formatFinishPrompt, formatTurnPrompt)

import Anchor exposing (Anchor(..), AnchorPosition(..))
import Chunk exposing (Chunk)
import Dict exposing (Dict)
import Diff exposing (DiffHunk(..), DiffLine(..), Side(..))
import Proposal
    exposing
        ( Proposal
        , ProposalApplicability(..)
        , ProposalChange(..)
        , ProposalDecision(..)
        , ReplaceBaseline(..)
        )
import Session.Model exposing (Message(..), PreparedTurn, SessionModel, Thread)
import Set


codeFenceFor : String -> String
codeFenceFor content =
    let
        step ch ( currentRun, maxRun ) =
            if ch == '`' then
                let
                    next =
                        currentRun + 1
                in
                ( next, max next maxRun )

            else
                ( 0, maxRun )

        ( _, longest ) =
            String.foldl step ( 0, 0 ) content
    in
    String.repeat (max 3 (longest + 1)) "`"


formatHunksSinceLastTurn : Chunk -> String
formatHunksSinceLastTurn chunk =
    if chunk.current == chunk.agentSeen.current then
        ""

    else
        let
            hunks =
                Diff.diffLines chunk.agentSeen.current chunk.current
                    |> Diff.groupHunks

            formatHunk hunk =
                case hunk of
                    ContextHunk ctx ->
                        let
                            len =
                                List.length ctx
                        in
                        if len <= 4 then
                            List.map (\c -> "  " ++ c.text) ctx

                        else
                            (List.take 2 ctx |> List.map (\c -> "  " ++ c.text))
                                ++ [ "..." ]
                                ++ (List.drop (len - 2) ctx |> List.map (\c -> "  " ++ c.text))

                    EditHunk edit ->
                        List.map (\r -> "- " ++ r.text) edit.removed
                            ++ List.map (\a -> "+ " ++ a.text) edit.added

            diffText =
                hunks
                    |> List.concatMap formatHunk
                    |> String.join "\n"

            fence =
                codeFenceFor diffText
        in
        "\nChanged since your last turn (rev "
            ++ String.fromInt chunk.agentSeen.rev
            ++ " → rev "
            ++ String.fromInt chunk.rev
            ++ "):\n"
            ++ fence
            ++ "diff\n"
            ++ diffText
            ++ "\n"
            ++ fence
            ++ "\n"


formatChunkSnapshot : Bool -> Chunk -> String
formatChunkSnapshot includeDelta chunk =
    let
        kindLabel =
            if Chunk.isDiff chunk then
                "diff"

            else
                "new"

        revSuffix =
            if chunk.rev > 0 then
                ", rev " ++ String.fromInt chunk.rev

            else
                ""

        langHint =
            Maybe.withDefault "" chunk.language

        fence =
            codeFenceFor chunk.current

        deltaBlock =
            if includeDelta then
                formatHunksSinceLastTurn chunk

            else
                ""
    in
    "### Chunk `"
        ++ chunk.id
        ++ "` — "
        ++ chunk.title
        ++ " ("
        ++ kindLabel
        ++ revSuffix
        ++ ")"
        ++ deltaBlock
        ++ "\n"
        ++ fence
        ++ langHint
        ++ "\n"
        ++ chunk.current
        ++ "\n"
        ++ fence


formatTurnPrompt : SessionModel -> PreparedTurn -> String
formatTurnPrompt session prepared =
    let
        chunkMap =
            session.chunks
                |> List.map (\c -> ( c.id, c ))
                |> Dict.fromList

        pendingIdSet =
            Set.fromList prepared.threadIds

        pendingThreads =
            List.filter (\t -> Set.member t.id pendingIdSet) session.threads

        relevantChunkIds =
            Dict.keys prepared.sentSnapshots |> Set.fromList

        relevantChunks =
            List.filter (\c -> Set.member c.id relevantChunkIds) session.chunks

        chunksSection =
            if List.isEmpty relevantChunks then
                ""

            else
                "\n## Current chunk contents\n\n"
                    ++ (relevantChunks |> List.map (formatChunkSnapshot True) |> String.join "\n\n")
                    ++ "\n\n"

        headerText =
            "The user sent comments from the proof review session \""
                ++ session.title
                ++ "\" ("
                ++ session.sessionId
                ++ ").\n"
                ++ "Proof is a scratchpad for discussion — do not edit or reconcile workspace files yet. Keep iteration inside this session until the user clicks Finish.\n"
                ++ "Reply to every pending thread below by calling `proof_respond` with matching `threadId` values.\n"
                ++ "To start a new proactive thread on a chunk or line range, call `proof_comment`.\n"
                ++ "To propose a code edit the user can accept inline, attach a `proposal` (`kind: \"patch\"` with exact `oldText`/`newText` from the current chunk content, or `kind: \"replace_chunk\"` to replace the entire chunk).\n"
    in
    headerText
        ++ chunksSection
        ++ "## Pending threads\n\n"
        ++ (pendingThreads |> List.map (formatThreadBlock chunkMap) |> String.join "\n\n")


formatFinishPrompt : SessionModel -> String
formatFinishPrompt session =
    let
        chunkMap =
            session.chunks
                |> List.map (\c -> ( c.id, c ))
                |> Dict.fromList

        chunksSummary =
            session.chunks
                |> List.map
                    (\c ->
                        let
                            kindLabel =
                                if Chunk.isDiff c then
                                    "diff"

                                else
                                    "new"

                            revLabel =
                                if c.rev > 0 then
                                    ", edited · rev " ++ String.fromInt c.rev

                                else
                                    ""
                        in
                        "- `" ++ c.id ++ "`: " ++ c.title ++ " (" ++ kindLabel ++ revLabel ++ ")"
                    )
                |> String.join "\n"

        editedChunks =
            List.filter (\c -> c.rev > 0) session.chunks

        updatedChunksSection =
            if List.isEmpty editedChunks then
                ""

            else
                "\n\n## Updated chunk contents\n\n"
                    ++ (editedChunks |> List.map (formatChunkSnapshot False) |> String.join "\n\n")

        ( resolvedThreads, openThreads ) =
            List.partition .resolved session.threads

        formatSection heading threads =
            if List.isEmpty threads then
                ""

            else
                "\n\n## "
                    ++ heading
                    ++ "\n\n"
                    ++ (threads |> List.map (formatThreadBlock chunkMap) |> String.join "\n\n")

        notesBody =
            if List.isEmpty session.threads then
                if List.isEmpty editedChunks then
                    "\n\nNo comments were left — the user closed the review as-is."

                else
                    ""

            else
                formatSection "Open threads" openThreads
                    ++ formatSection "Resolved threads" resolvedThreads
    in
    "Proof review finalized: \""
        ++ session.title
        ++ "\" ("
        ++ session.sessionId
        ++ ").\nReview the final notes and updated chunks below and continue based on our conversation and the threads."
        ++ "\n\n## Reviewed chunks\n\n"
        ++ chunksSummary
        ++ updatedChunksSection
        ++ notesBody


formatThreadBlock : Dict String Chunk -> Thread -> String
formatThreadBlock chunkMap thread =
    let
        maybeChunk =
            Dict.get thread.chunkId chunkMap

        chunkHeader =
            case maybeChunk of
                Just chunk ->
                    chunk.title ++ " (" ++ chunk.id ++ ")"

                Nothing ->
                    thread.chunkId

        anchorDesc =
            Anchor.formatLabel thread.anchor

        snippetBlock =
            case maybeChunk of
                Just chunk ->
                    let
                        excerpt =
                            extractAnchorSnippet chunk thread.anchor
                    in
                    if String.isEmpty excerpt then
                        ""

                    else
                        let
                            fence =
                                codeFenceFor excerpt
                        in
                        "\n" ++ fence ++ "diff\n" ++ excerpt ++ "\n" ++ fence ++ "\n"

                Nothing ->
                    ""

        messagesText =
            thread.messages
                |> List.map (formatMessageLine maybeChunk thread)
                |> String.join "\n"
    in
    "### Thread `"
        ++ thread.id
        ++ "` — "
        ++ chunkHeader
        ++ " ("
        ++ anchorDesc
        ++ ")"
        ++ snippetBlock
        ++ "\n"
        ++ messagesText


formatProposalSummary : Maybe Chunk -> Thread -> String -> Proposal -> String
formatProposalSummary maybeChunk thread msgId prop =
    let
        kindDesc =
            case prop.change of
                PatchChange _ ->
                    "patch"

                ReplaceChunkChange rep ->
                    case rep.baseline of
                        SetBaseline Nothing ->
                            "chunk replacement (new)"

                        _ ->
                            "chunk replacement (diff)"

        statusDesc =
            case prop.decision of
                ProposalPending ->
                    case maybeChunk of
                        Just chunk ->
                            case Proposal.evaluate { threadId = thread.id, messageId = msgId, anchor = thread.anchor } chunk prop of
                                ProposalApplicable _ ->
                                    "pending"

                                ProposalOutdated ->
                                    "pending — outdated"

                                ProposalAmbiguous count ->
                                    "pending — ambiguous (" ++ String.fromInt count ++ " matches)"

                        Nothing ->
                            "pending"

                ProposalAccepted info ->
                    "ACCEPTED by user at rev " ++ String.fromInt info.appliedAtRev

                ProposalRejected ->
                    "REJECTED by user"

                ProposalDismissed ->
                    "DISMISSED by user"

                ProposalFixRequested ->
                    "FIX REQUESTED by user"
    in
    "\n  - *Proposed " ++ kindDesc ++ " (" ++ statusDesc ++ ")*"


formatMessageLine : Maybe Chunk -> Thread -> Message -> String
formatMessageLine maybeChunk thread msg =
    case msg of
        UserMessage rec ->
            let
                who =
                    if rec.sent then
                        "User (earlier)"

                    else
                        "User (NEW)"
            in
            "- **" ++ who ++ "**: " ++ rec.body

        AgentMessage rec ->
            let
                proposalSuffix =
                    rec.proposal
                        |> Maybe.map (formatProposalSummary maybeChunk thread rec.id)
                        |> Maybe.withDefault ""
            in
            "- **Agent**: " ++ rec.body ++ proposalSuffix


extractAnchorSnippet : Chunk -> Anchor -> String
extractAnchorSnippet chunk anchor =
    case anchor of
        ChunkAnchor ->
            ""

        LineAnchor info ->
            case info.position of
                Detached _ ->
                    info.origin.quotedLines
                        |> List.indexedMap (\i txt -> String.fromInt (info.origin.startLine + i) ++ " - " ++ txt)
                        |> String.join "\n"

                Attached pos ->
                    let
                        contextRadius =
                            2

                        matchesLine line =
                            let
                                maybeNum =
                                    case pos.side of
                                        OldSide ->
                                            Diff.oldLineNum line

                                        NewSide ->
                                            Diff.newLineNum line
                            in
                            case maybeNum of
                                Just n ->
                                    n >= pos.startLine - contextRadius && n <= pos.endLine + contextRadius

                                Nothing ->
                                    False

                        formatLine line =
                            let
                                marker =
                                    case line of
                                        Context _ _ _ ->
                                            " "

                                        Removed _ _ ->
                                            "-"

                                        Added _ _ ->
                                            "+"

                                numStr =
                                    (case pos.side of
                                        OldSide ->
                                            Diff.oldLineNum line

                                        NewSide ->
                                            Diff.newLineNum line
                                    )
                                        |> Maybe.map String.fromInt
                                        |> Maybe.withDefault " "
                            in
                            numStr ++ " " ++ marker ++ " " ++ Diff.lineText line
                    in
                    chunk.lines
                        |> List.filter matchesLine
                        |> List.map formatLine
                        |> String.join "\n"
