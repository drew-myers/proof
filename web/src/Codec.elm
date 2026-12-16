module Codec exposing
    ( decodeHighlights
    , decodePersistedState
    , encodeHighlightJobs
    , encodePersistedState
    , initPayloadDecoder
    , statusPayloadDecoder
    )

import Array
import Dict
import Diff exposing (Side(..))
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Session
    exposing
        ( AgentResponsePayload
        , AgentStatus(..)
        , Anchor(..)
        , Chunk
        , ChunkHighlights
        , InitPayload
        , Message(..)
        , PersistedState
        , SessionEvent(..)
        , SessionModel
        , StatusPayload
        , SyntaxToken
        , Thread
        , ThreadReply
        )
import Set


initPayloadDecoder : Decoder InitPayload
initPayloadDecoder =
    Decode.map5 InitPayload
        (Decode.field "sessionId" Decode.string)
        (Decode.field "title" Decode.string)
        (Decode.field "chunks" (Decode.list rawChunkDecoder))
        (Decode.field "agentStatus" agentStatusDecoder)
        (Decode.field "events" (Decode.list sessionEventDecoder))


statusPayloadDecoder : Decoder StatusPayload
statusPayloadDecoder =
    Decode.map2 StatusPayload
        (Decode.field "agentStatus" agentStatusDecoder)
        (Decode.field "events" (Decode.list sessionEventDecoder))


agentStatusDecoder : Decoder AgentStatus
agentStatusDecoder =
    Decode.field "state" Decode.string
        |> Decode.andThen
            (\state ->
                case state of
                    "idle" ->
                        Decode.succeed AgentIdle

                    "thinking" ->
                        Decode.succeed AgentThinking

                    other ->
                        Decode.fail ("Unknown agentStatus.state: " ++ other)
            )


rawChunkDecoder : Decoder { id : String, title : String, language : Maybe String, base : Maybe String, current : String }
rawChunkDecoder =
    Decode.field "mode" Decode.string
        |> Decode.andThen
            (\modeStr ->
                case modeStr of
                    "diff" ->
                        Decode.map5
                            (\id title language before after ->
                                { id = id
                                , title = title
                                , language = language
                                , base = Just before
                                , current = after
                                }
                            )
                            (Decode.field "id" Decode.string)
                            (Decode.field "title" Decode.string)
                            (Decode.maybe (Decode.field "language" Decode.string))
                            (Decode.field "before" Decode.string)
                            (Decode.field "after" Decode.string)

                    "new" ->
                        Decode.map4
                            (\id title language content ->
                                { id = id
                                , title = title
                                , language = language
                                , base = Nothing
                                , current = content
                                }
                            )
                            (Decode.field "id" Decode.string)
                            (Decode.field "title" Decode.string)
                            (Decode.maybe (Decode.field "language" Decode.string))
                            (Decode.field "content" Decode.string)

                    other ->
                        Decode.fail ("Unknown chunk mode: " ++ other)
            )


encodeHighlightJobs : List Chunk -> Encode.Value
encodeHighlightJobs chunks =
    Encode.list
        (\chunk ->
            Encode.object
                [ ( "chunkId", Encode.string chunk.id )
                , ( "rev", Encode.int chunk.rev )
                , ( "language", Maybe.map Encode.string chunk.language |> Maybe.withDefault Encode.null )
                , ( "title", Encode.string chunk.title )
                , ( "base", Maybe.map Encode.string chunk.base |> Maybe.withDefault Encode.null )
                , ( "current", Encode.string chunk.current )
                ]
        )
        chunks


decodeHighlights : Encode.Value -> Result Decode.Error (List ChunkHighlights)
decodeHighlights raw =
    Decode.decodeValue (Decode.list chunkHighlightsDecoder) raw


chunkHighlightsDecoder : Decoder ChunkHighlights
chunkHighlightsDecoder =
    Decode.map5 ChunkHighlights
        (Decode.field "chunkId" Decode.string)
        (Decode.field "rev" Decode.int)
        (Decode.field "language" (Decode.nullable Decode.string))
        (Decode.field "oldLines" (Decode.array (Decode.list syntaxTokenDecoder)))
        (Decode.field "newLines" (Decode.array (Decode.list syntaxTokenDecoder)))


syntaxTokenDecoder : Decoder SyntaxToken
syntaxTokenDecoder =
    Decode.map2 SyntaxToken
        (Decode.field "c" Decode.string)
        (Decode.field "t" Decode.string)


sessionEventDecoder : Decoder SessionEvent
sessionEventDecoder =
    Decode.field "type" Decode.string
        |> Decode.andThen
            (\evType ->
                case evType of
                    "agent_response" ->
                        Decode.map2 AgentResponseEvent
                            (Decode.field "seq" Decode.int)
                            (Decode.field "payload" agentResponsePayloadDecoder)

                    other ->
                        Decode.fail ("Unknown event type: " ++ other)
            )


agentResponsePayloadDecoder : Decoder AgentResponsePayload
agentResponsePayloadDecoder =
    Decode.map AgentResponsePayload
        (Decode.field "responses" (Decode.list threadReplyDecoder))


threadReplyDecoder : Decoder ThreadReply
threadReplyDecoder =
    Decode.map2 ThreadReply
        (Decode.field "threadId" Decode.string)
        (Decode.field "body" Decode.string)


encodePersistedState : SessionModel -> Encode.Value
encodePersistedState session =
    Encode.object
        [ ( "threads", Encode.list encodeThread session.threads )
        , ( "nextThreadNum", Encode.int session.nextThreadNum )
        , ( "nextMsgNum", Encode.int session.nextMsgNum )
        , ( "lastAppliedSeq", Encode.int session.lastAppliedSeq )
        , ( "replyDrafts", Encode.dict identity Encode.string session.replyDrafts )
        , ( "collapsedChunks", Encode.list Encode.string (Set.toList session.collapsedChunks) )
        , ( "collapsedThreads", Encode.list Encode.string (Set.toList session.collapsedThreads) )
        , ( "pendingByThread", Encode.dict identity (Encode.list Encode.string) session.pendingByThread )
        ]


decodePersistedState : Encode.Value -> Result Decode.Error (Maybe PersistedState)
decodePersistedState raw =
    Decode.decodeValue (Decode.nullable persistedStateDecoder) raw


persistedStateDecoder : Decoder PersistedState
persistedStateDecoder =
    Decode.map8 PersistedState
        (Decode.field "threads" (Decode.list threadDecoder))
        (Decode.field "nextThreadNum" Decode.int)
        (Decode.field "nextMsgNum" Decode.int)
        (Decode.field "lastAppliedSeq" Decode.int)
        (Decode.field "replyDrafts" (Decode.dict Decode.string))
        (Decode.maybe (Decode.field "collapsedChunks" (Decode.list Decode.string))
            |> Decode.map (Maybe.withDefault [] >> Set.fromList)
        )
        (Decode.maybe (Decode.field "collapsedThreads" (Decode.list Decode.string))
            |> Decode.map (Maybe.withDefault [] >> Set.fromList)
        )
        (Decode.maybe (Decode.field "pendingByThread" (Decode.dict (Decode.list Decode.string)))
            |> Decode.map (Maybe.withDefault Dict.empty)
        )


encodeThread : Thread -> Encode.Value
encodeThread thread =
    Encode.object
        [ ( "id", Encode.string thread.id )
        , ( "chunkId", Encode.string thread.chunkId )
        , ( "anchor", encodeAnchor thread.anchor )
        , ( "resolved", Encode.bool thread.resolved )
        , ( "messages", Encode.list encodeMessage thread.messages )
        ]


threadDecoder : Decoder Thread
threadDecoder =
    Decode.map5 Thread
        (Decode.field "id" Decode.string)
        (Decode.field "chunkId" Decode.string)
        (Decode.field "anchor" anchorDecoder)
        (Decode.maybe (Decode.field "resolved" Decode.bool)
            |> Decode.map (Maybe.withDefault False)
        )
        (Decode.field "messages" (Decode.list messageDecoder))


encodeAnchor : Anchor -> Encode.Value
encodeAnchor anchor =
    case anchor of
        ChunkAnchor ->
            Encode.object [ ( "kind", Encode.string "chunk" ) ]

        LineAnchor info ->
            Encode.object
                [ ( "kind", Encode.string "lines" )
                , ( "side"
                  , Encode.string
                        (case info.side of
                            OldSide ->
                                "old"

                            NewSide ->
                                "new"
                        )
                  )
                , ( "startLine", Encode.int info.startLine )
                , ( "endLine", Encode.int info.endLine )
                , ( "quotedLines", Encode.list Encode.string info.quotedLines )
                , ( "chunkRev", Encode.int info.chunkRev )
                ]


anchorDecoder : Decoder Anchor
anchorDecoder =
    Decode.field "kind" Decode.string
        |> Decode.andThen
            (\kind ->
                case kind of
                    "chunk" ->
                        Decode.succeed ChunkAnchor

                    "lines" ->
                        Decode.map5
                            (\side startLine endLine quotedLines chunkRev ->
                                LineAnchor
                                    { side = side
                                    , startLine = startLine
                                    , endLine = endLine
                                    , quotedLines = quotedLines
                                    , chunkRev = chunkRev
                                    }
                            )
                            (Decode.field "side" sideDecoder)
                            (Decode.field "startLine" Decode.int)
                            (Decode.field "endLine" Decode.int)
                            (Decode.maybe (Decode.field "quotedLines" (Decode.list Decode.string))
                                |> Decode.map (Maybe.withDefault [])
                            )
                            (Decode.maybe (Decode.field "chunkRev" Decode.int)
                                |> Decode.map (Maybe.withDefault 0)
                            )

                    other ->
                        Decode.fail ("Unknown anchor kind: " ++ other)
            )


sideDecoder : Decoder Side
sideDecoder =
    Decode.string
        |> Decode.andThen
            (\s ->
                case s of
                    "old" ->
                        Decode.succeed OldSide

                    "new" ->
                        Decode.succeed NewSide

                    other ->
                        Decode.fail ("Unknown side: " ++ other)
            )


encodeMessage : Message -> Encode.Value
encodeMessage msg =
    case msg of
        UserMessage rec ->
            Encode.object
                [ ( "id", Encode.string rec.id )
                , ( "author", Encode.string "user" )
                , ( "body", Encode.string rec.body )
                , ( "sentToAgent", Encode.bool rec.sent )
                ]

        AgentMessage rec ->
            Encode.object
                [ ( "id", Encode.string rec.id )
                , ( "author", Encode.string "agent" )
                , ( "body", Encode.string rec.body )
                ]


messageDecoder : Decoder Message
messageDecoder =
    Decode.field "author" Decode.string
        |> Decode.andThen
            (\author ->
                case author of
                    "user" ->
                        Decode.map3 (\id body sent -> UserMessage { id = id, body = body, sent = sent })
                            (Decode.field "id" Decode.string)
                            (Decode.field "body" Decode.string)
                            (Decode.field "sentToAgent" Decode.bool)

                    "agent" ->
                        Decode.map2 (\id body -> AgentMessage { id = id, body = body })
                            (Decode.field "id" Decode.string)
                            (Decode.field "body" Decode.string)

                    other ->
                        Decode.fail ("Unknown message author: " ++ other)
            )
