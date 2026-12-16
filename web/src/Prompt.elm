module Prompt exposing (TurnPayload, buildFinishPrompt, buildTurnPayload, formatAnchorLabel)

import Dict
import Diff exposing (DiffLine(..), Side(..))
import Session
    exposing
        ( Anchor(..)
        , Chunk
        , Message(..)
        , Proposal
        , ProposalChange(..)
        , ProposalDecision(..)
        , SessionModel
        , Thread
        )
import Set


type alias TurnPayload =
    { prompt : String
    , threadIds : List String
    , pendingByThread : Dict.Dict String (List String)
    }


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


formatChunkSnapshot : Chunk -> String
formatChunkSnapshot chunk =
    let
        kindLabel =
            if Session.isChunkDiff chunk then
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
    in
    "### Chunk `"
        ++ chunk.id
        ++ "` — "
        ++ chunk.title
        ++ " ("
        ++ kindLabel
        ++ revSuffix
        ++ ")\n"
        ++ fence
        ++ langHint
        ++ "\n"
        ++ chunk.current
        ++ "\n"
        ++ fence


buildFinishPrompt : SessionModel -> String
buildFinishPrompt session =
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
                                if Session.isChunkDiff c then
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
                    ++ (editedChunks |> List.map formatChunkSnapshot |> String.join "\n\n")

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


formatThreadBlock : Dict.Dict String Chunk -> Thread -> String
formatThreadBlock chunkMap thread =
    let
        chunkHeader =
            case Dict.get thread.chunkId chunkMap of
                Just chunk ->
                    chunk.title ++ " (" ++ chunk.id ++ ")"

                Nothing ->
                    thread.chunkId

        anchorDesc =
            formatAnchorLabel thread.anchor

        snippetBlock =
            case Dict.get thread.chunkId chunkMap of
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
                |> List.map formatMessageLine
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


buildTurnPayload : SessionModel -> TurnPayload
buildTurnPayload session =
    let
        pendingThreads =
            List.filter (\t -> not t.resolved && Session.hasUnsentUserMessage t) session.threads

        threadIds =
            List.map .id pendingThreads

        pendingChunkIds =
            pendingThreads
                |> List.map .chunkId
                |> Set.fromList

        relevantChunks =
            List.filter (\c -> Set.member c.id pendingChunkIds || c.rev > 0) session.chunks

        chunksSection =
            if List.isEmpty relevantChunks then
                ""

            else
                "\n## Current chunk contents\n\n"
                    ++ (relevantChunks |> List.map formatChunkSnapshot |> String.join "\n\n")
                    ++ "\n\n"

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

        headerText =
            "The user sent comments from the proof review session \""
                ++ session.title
                ++ "\" ("
                ++ session.sessionId
                ++ ").\n"
                ++ "Reply to every pending thread below by calling `proof_respond` with matching `threadId` values.\n"
                ++ "To propose a code edit the user can accept inline, attach a `proposal` (`kind: \"patch\"` with exact `oldText`/`newText` from the current chunk content, or `kind: \"replace_chunk\"` to replace the entire chunk).\n"

        chunkMap =
            session.chunks
                |> List.map (\c -> ( c.id, c ))
                |> Dict.fromList
    in
    { prompt =
        headerText
            ++ chunksSection
            ++ "## Pending threads\n\n"
            ++ (pendingThreads |> List.map (formatThreadBlock chunkMap) |> String.join "\n\n")
    , threadIds = threadIds
    , pendingByThread = pendingByThread
    }


formatProposalSummary : Proposal -> String
formatProposalSummary prop =
    let
        kindDesc =
            case prop.change of
                PatchChange _ ->
                    "patch"

                ReplaceChunkChange rep ->
                    case rep.base of
                        Just _ ->
                            "chunk replacement (diff)"

                        Nothing ->
                            "chunk replacement (new)"

        statusDesc =
            case prop.decision of
                ProposalPending ->
                    "pending"

                ProposalAccepted info ->
                    "ACCEPTED by user at rev " ++ String.fromInt info.appliedAtRev

                ProposalRejected info ->
                    "REJECTED by user: " ++ info.reason
    in
    "\n  - *Proposed " ++ kindDesc ++ " (" ++ statusDesc ++ ")*"


formatMessageLine : Message -> String
formatMessageLine msg =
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
                        |> Maybe.map formatProposalSummary
                        |> Maybe.withDefault ""
            in
            "- **Agent**: " ++ rec.body ++ proposalSuffix


extractAnchorSnippet : Chunk -> Anchor -> String
extractAnchorSnippet chunk anchor =
    case anchor of
        ChunkAnchor ->
            ""

        DetachedAnchor info ->
            info.quotedLines
                |> List.indexedMap (\i txt -> String.fromInt (info.originalStartLine + i) ++ " - " ++ txt)
                |> String.join "\n"

        LineAnchor info ->
            let
                contextRadius =
                    2

                matchesLine line =
                    let
                        maybeNum =
                            case info.side of
                                OldSide ->
                                    Diff.oldLineNum line

                                NewSide ->
                                    Diff.newLineNum line
                    in
                    case maybeNum of
                        Just n ->
                            n >= info.startLine - contextRadius && n <= info.endLine + contextRadius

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
                            (case info.side of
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


formatAnchorLabel : Anchor -> String
formatAnchorLabel anchor =
    case anchor of
        ChunkAnchor ->
            "chunk"

        LineAnchor info ->
            let
                sidePrefix =
                    case info.side of
                        OldSide ->
                            "old "

                        NewSide ->
                            ""
            in
            if info.startLine == info.endLine then
                sidePrefix ++ "L" ++ String.fromInt info.startLine

            else
                sidePrefix ++ "L" ++ String.fromInt info.startLine ++ "-L" ++ String.fromInt info.endLine

        DetachedAnchor info ->
            let
                sidePrefix =
                    case info.originalSide of
                        OldSide ->
                            "old "

                        NewSide ->
                            ""

                range =
                    if info.originalStartLine == info.originalEndLine then
                        sidePrefix ++ "L" ++ String.fromInt info.originalStartLine

                    else
                        sidePrefix ++ "L" ++ String.fromInt info.originalStartLine ++ "-L" ++ String.fromInt info.originalEndLine
            in
            range ++ " · removed"
