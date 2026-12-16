module Codec exposing
    ( decodeHighlights
    , decodePersistedState
    , encodeHighlightJobs
    , encodePersistedState
    , initPayloadDecoder
    , statusPayloadDecoder
    )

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
        , PersistedChunk
        , PersistedState
        , Proposal
        , ProposalChange(..)
        , ProposalDecision(..)
        , ProposalInput(..)
        , SessionEvent(..)
        , SessionModel
        , StatusPayload
        , SyntaxToken
        , Thread
        , ThreadReply
        )
import Set


andMap : Decoder a -> Decoder (a -> b) -> Decoder b
andMap =
    Decode.map2 (|>)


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
    Decode.map3 ThreadReply
        (Decode.field "threadId" Decode.string)
        (Decode.field "body" Decode.string)
        (Decode.maybe (Decode.field "proposal" proposalInputDecoder))


proposalInputDecoder : Decoder ProposalInput
proposalInputDecoder =
    Decode.field "kind" Decode.string
        |> Decode.andThen
            (\kind ->
                case kind of
                    "patch" ->
                        Decode.map2
                            (\oldText newText -> PatchProposalInput { oldText = oldText, newText = newText })
                            (Decode.field "oldText" Decode.string)
                            (Decode.field "newText" Decode.string)

                    "replace_chunk" ->
                        Decode.field "mode" Decode.string
                            |> Decode.andThen
                                (\modeStr ->
                                    case modeStr of
                                        "diff" ->
                                            Decode.map2
                                                (\before after ->
                                                    ReplaceChunkProposalInput { base = Just before, current = after }
                                                )
                                                (Decode.field "before" Decode.string)
                                                (Decode.field "after" Decode.string)

                                        "new" ->
                                            Decode.map
                                                (\content ->
                                                    ReplaceChunkProposalInput { base = Nothing, current = content }
                                                )
                                                (Decode.field "content" Decode.string)

                                        other ->
                                            Decode.fail ("Unknown replace_chunk mode: " ++ other)
                                )

                    other ->
                        Decode.fail ("Unknown proposal kind: " ++ other)
            )


encodePersistedChunk : PersistedChunk -> Encode.Value
encodePersistedChunk pc =
    Encode.object
        [ ( "base", Maybe.map Encode.string pc.base |> Maybe.withDefault Encode.null )
        , ( "current", Encode.string pc.current )
        , ( "rev", Encode.int pc.rev )
        ]


persistedChunkDecoder : Decoder PersistedChunk
persistedChunkDecoder =
    Decode.map3 PersistedChunk
        (Decode.field "base" (Decode.nullable Decode.string))
        (Decode.field "current" Decode.string)
        (Decode.field "rev" Decode.int)


encodePersistedState : SessionModel -> Encode.Value
encodePersistedState session =
    let
        chunkEdits =
            session.chunks
                |> List.filter (\c -> c.rev > 0)
                |> List.map (\c -> ( c.id, { base = c.base, current = c.current, rev = c.rev } ))
                |> Dict.fromList
    in
    Encode.object
        [ ( "chunkEdits", Encode.dict identity encodePersistedChunk chunkEdits )
        , ( "threads", Encode.list encodeThread session.threads )
        , ( "nextThreadNum", Encode.int session.nextThreadNum )
        , ( "nextMsgNum", Encode.int session.nextMsgNum )
        , ( "nextProposalNum", Encode.int session.nextProposalNum )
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
    Decode.succeed PersistedState
        |> andMap
            (Decode.maybe (Decode.field "chunkEdits" (Decode.dict persistedChunkDecoder))
                |> Decode.map (Maybe.withDefault Dict.empty)
            )
        |> andMap (Decode.field "threads" (Decode.list threadDecoder))
        |> andMap (Decode.field "nextThreadNum" Decode.int)
        |> andMap (Decode.field "nextMsgNum" Decode.int)
        |> andMap
            (Decode.maybe (Decode.field "nextProposalNum" Decode.int)
                |> Decode.map (Maybe.withDefault 1)
            )
        |> andMap (Decode.field "lastAppliedSeq" Decode.int)
        |> andMap (Decode.field "replyDrafts" (Decode.dict Decode.string))
        |> andMap
            (Decode.maybe (Decode.field "collapsedChunks" (Decode.list Decode.string))
                |> Decode.map (Maybe.withDefault [] >> Set.fromList)
            )
        |> andMap
            (Decode.maybe (Decode.field "collapsedThreads" (Decode.list Decode.string))
                |> Decode.map (Maybe.withDefault [] >> Set.fromList)
            )
        |> andMap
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


encodeSide : Side -> Encode.Value
encodeSide side =
    Encode.string
        (case side of
            OldSide ->
                "old"

            NewSide ->
                "new"
        )


encodeAnchor : Anchor -> Encode.Value
encodeAnchor anchor =
    case anchor of
        ChunkAnchor ->
            Encode.object [ ( "kind", Encode.string "chunk" ) ]

        LineAnchor info ->
            Encode.object
                [ ( "kind", Encode.string "lines" )
                , ( "side", encodeSide info.side )
                , ( "startLine", Encode.int info.startLine )
                , ( "endLine", Encode.int info.endLine )
                , ( "quotedLines", Encode.list Encode.string info.quotedLines )
                , ( "chunkRev", Encode.int info.chunkRev )
                ]

        DetachedAnchor info ->
            Encode.object
                [ ( "kind", Encode.string "detached" )
                , ( "originalSide", encodeSide info.originalSide )
                , ( "originalStartLine", Encode.int info.originalStartLine )
                , ( "originalEndLine", Encode.int info.originalEndLine )
                , ( "quotedLines", Encode.list Encode.string info.quotedLines )
                , ( "originalRev", Encode.int info.originalRev )
                , ( "detachedAtRev", Encode.int info.detachedAtRev )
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

                    "detached" ->
                        Decode.map6
                            (\originalSide originalStartLine originalEndLine quotedLines originalRev detachedAtRev ->
                                DetachedAnchor
                                    { originalSide = originalSide
                                    , originalStartLine = originalStartLine
                                    , originalEndLine = originalEndLine
                                    , quotedLines = quotedLines
                                    , originalRev = originalRev
                                    , detachedAtRev = detachedAtRev
                                    }
                            )
                            (Decode.field "originalSide" sideDecoder)
                            (Decode.field "originalStartLine" Decode.int)
                            (Decode.field "originalEndLine" Decode.int)
                            (Decode.maybe (Decode.field "quotedLines" (Decode.list Decode.string))
                                |> Decode.map (Maybe.withDefault [])
                            )
                            (Decode.maybe (Decode.field "originalRev" Decode.int)
                                |> Decode.map (Maybe.withDefault 0)
                            )
                            (Decode.maybe (Decode.field "detachedAtRev" Decode.int)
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


encodeProposal : Proposal -> Encode.Value
encodeProposal prop =
    Encode.object
        [ ( "id", Encode.string prop.id )
        , ( "change", encodeProposalChange prop.change )
        , ( "decision", encodeProposalDecision prop.decision )
        ]


proposalDecoder : Decoder Proposal
proposalDecoder =
    Decode.map3 Proposal
        (Decode.field "id" Decode.string)
        (Decode.field "change" proposalChangeDecoder)
        (Decode.field "decision" proposalDecisionDecoder)


encodeProposalChange : ProposalChange -> Encode.Value
encodeProposalChange change =
    case change of
        PatchChange patch ->
            Encode.object
                [ ( "kind", Encode.string "patch" )
                , ( "oldText", Encode.string patch.oldText )
                , ( "newText", Encode.string patch.newText )
                ]

        ReplaceChunkChange rep ->
            Encode.object
                [ ( "kind", Encode.string "replace_chunk" )
                , ( "base", Maybe.map Encode.string rep.base |> Maybe.withDefault Encode.null )
                , ( "current", Encode.string rep.current )
                , ( "targetRev", Encode.int rep.targetRev )
                ]


proposalChangeDecoder : Decoder ProposalChange
proposalChangeDecoder =
    Decode.field "kind" Decode.string
        |> Decode.andThen
            (\kind ->
                case kind of
                    "patch" ->
                        Decode.map2
                            (\oldText newText -> PatchChange { oldText = oldText, newText = newText })
                            (Decode.field "oldText" Decode.string)
                            (Decode.field "newText" Decode.string)

                    "replace_chunk" ->
                        Decode.map3
                            (\base current targetRev ->
                                ReplaceChunkChange
                                    { base = base
                                    , current = current
                                    , targetRev = targetRev
                                    }
                            )
                            (Decode.field "base" (Decode.nullable Decode.string))
                            (Decode.field "current" Decode.string)
                            (Decode.field "targetRev" Decode.int)

                    other ->
                        Decode.fail ("Unknown persisted proposal kind: " ++ other)
            )


encodeProposalDecision : ProposalDecision -> Encode.Value
encodeProposalDecision decision =
    case decision of
        ProposalPending ->
            Encode.object [ ( "state", Encode.string "pending" ) ]

        ProposalAccepted info ->
            Encode.object
                [ ( "state", Encode.string "accepted" )
                , ( "appliedAtRev", Encode.int info.appliedAtRev )
                ]

        ProposalRejected info ->
            Encode.object
                [ ( "state", Encode.string "rejected" )
                , ( "reason", Encode.string info.reason )
                ]


proposalDecisionDecoder : Decoder ProposalDecision
proposalDecisionDecoder =
    Decode.field "state" Decode.string
        |> Decode.andThen
            (\state ->
                case state of
                    "pending" ->
                        Decode.succeed ProposalPending

                    "accepted" ->
                        Decode.map (\rev -> ProposalAccepted { appliedAtRev = rev })
                            (Decode.field "appliedAtRev" Decode.int)

                    "rejected" ->
                        Decode.map (\reason -> ProposalRejected { reason = reason })
                            (Decode.field "reason" Decode.string)

                    other ->
                        Decode.fail ("Unknown proposal decision state: " ++ other)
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
                ([ ( "id", Encode.string rec.id )
                 , ( "author", Encode.string "agent" )
                 , ( "body", Encode.string rec.body )
                 ]
                    ++ (case rec.proposal of
                            Just prop ->
                                [ ( "proposal", encodeProposal prop ) ]

                            Nothing ->
                                []
                       )
                )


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
                        Decode.map3
                            (\id body proposal ->
                                AgentMessage { id = id, body = body, proposal = proposal }
                            )
                            (Decode.field "id" Decode.string)
                            (Decode.field "body" Decode.string)
                            (Decode.maybe (Decode.field "proposal" proposalDecoder))

                    other ->
                        Decode.fail ("Unknown message author: " ++ other)
            )
