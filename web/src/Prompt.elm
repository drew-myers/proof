module Prompt exposing (TurnPayload, buildFinishPrompt, buildTurnPayload, formatAnchorLabel)

import Dict
import Diff exposing (DiffLine(..), Side(..))
import Session exposing (Anchor(..), Chunk, Message(..), SessionModel, Thread)


type alias TurnPayload =
    { prompt : String
    , threadIds : List String
    , messageIds : List String
    }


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
                        in
                        "- `" ++ c.id ++ "`: " ++ c.title ++ " (" ++ kindLabel ++ ")"
                    )
                |> String.join "\n"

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
                "\n\nNo comments were left — the user closed the review as-is."

            else
                formatSection "Open threads" openThreads
                    ++ formatSection "Resolved threads" resolvedThreads
    in
    "Proof review finalized: \""
        ++ session.title
        ++ "\" ("
        ++ session.sessionId
        ++ ").\nReview the final notes below and continue based on our conversation and the threads."
        ++ "\n\n## Reviewed chunks\n\n"
        ++ chunksSummary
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
                        "\n```diff\n" ++ excerpt ++ "\n```\n"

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
            List.filter Session.hasUnsentUserMessage session.threads

        threadIds =
            List.map .id pendingThreads

        messageIds =
            pendingThreads
                |> List.concatMap .messages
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

        headerText =
            "The user sent comments from the proof review session \""
                ++ session.title
                ++ "\" ("
                ++ session.sessionId
                ++ ").\n"
                ++ "Reply to every pending thread below by calling `proof_respond` with matching `threadId` values.\n"

        chunkMap =
            session.chunks
                |> List.map (\c -> ( c.id, c ))
                |> Dict.fromList

        formatThread thread =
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
                                "\n```diff\n" ++ excerpt ++ "\n```\n"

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
    in
    { prompt =
        headerText
            ++ "\n"
            ++ (pendingThreads |> List.map formatThread |> String.join "\n\n")
    , threadIds = threadIds
    , messageIds = messageIds
    }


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
            "- **Agent**: " ++ rec.body


extractAnchorSnippet : Chunk -> Anchor -> String
extractAnchorSnippet chunk anchor =
    case anchor of
        ChunkAnchor ->
            ""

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
