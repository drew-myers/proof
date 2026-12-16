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
        , AnchorOrigin
        , AnchorPosition(..)
        , Chunk
        , ChunkHighlights
        , InitPayload
        , Message(..)
        , PendingTurnEntry
        , PersistedChunk
        , PersistedState
        , Proposal
        , ProposalChange(..)
        , ProposalDecision(..)
        , ReplaceBaseline(..)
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


{-| Decode an optional field strictly: missing or null succeeds with Nothing,
while a present field with invalid shape fails decoding instead of silently
falling back.
-}
optionalField : String -> Decoder a -> Decoder (Maybe a)
optionalField name decoder =
    Decode.dict Decode.value
        |> Decode.andThen
            (\obj ->
                case Dict.get name obj of
                    Nothing ->
                        Decode.succeed Nothing

                    Just _ ->
                        Decode.field name (Decode.nullable decoder)
            )


optionalFieldWithDefault : String -> a -> Decoder a -> Decoder a
optionalFieldWithDefault name defaultValue decoder =
    optionalField name decoder
        |> Decode.map (Maybe.withDefault defaultValue)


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
                            (optionalField "language" Decode.string)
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
                            (optionalField "language" Decode.string)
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
        (optionalField "proposal" wireProposalChangeDecoder)


wireProposalChangeDecoder : Decoder ProposalChange
wireProposalChangeDecoder =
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
                        Decode.field "mode" Decode.string
                            |> Decode.andThen
                                (\modeStr ->
                                    case modeStr of
                                        "diff" ->
                                            Decode.map2
                                                (\maybeBefore after ->
                                                    ReplaceChunkChange
                                                        { baseline =
                                                            case maybeBefore of
                                                                Just b ->
                                                                    SetBaseline (Just b)

                                                                Nothing ->
                                                                    KeepBaseline
                                                        , current = after
                                                        }
                                                )
                                                (optionalField "before" Decode.string)
                                                (Decode.field "after" Decode.string)

                                        "new" ->
                                            Decode.map
                                                (\content ->
                                                    ReplaceChunkChange
                                                        { baseline = SetBaseline Nothing
                                                        , current = content
                                                        }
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


encodePendingTurnEntry : PendingTurnEntry -> Encode.Value
encodePendingTurnEntry entry =
    Encode.object
        [ ( "msgIds", Encode.list Encode.string entry.msgIds )
        , ( "chunkRev", Encode.int entry.chunkRev )
        ]


pendingTurnEntryDecoder : Decoder PendingTurnEntry
pendingTurnEntryDecoder =
    Decode.oneOf
        [ Decode.map2 PendingTurnEntry
            (Decode.field "msgIds" (Decode.list Decode.string))
            (Decode.field "chunkRev" Decode.int)
        , Decode.list Decode.string
            |> Decode.map (\ids -> { msgIds = ids, chunkRev = -1 })
        ]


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
        , ( "lastAppliedSeq", Encode.int session.lastAppliedSeq )
        , ( "replyDrafts", Encode.dict identity Encode.string session.replyDrafts )
        , ( "collapsedChunks", Encode.list Encode.string (Set.toList session.collapsedChunks) )
        , ( "collapsedThreads", Encode.list Encode.string (Set.toList session.collapsedThreads) )
        , ( "pendingByThread", Encode.dict identity encodePendingTurnEntry session.pendingByThread )
        ]


decodePersistedState : Encode.Value -> Result Decode.Error (Maybe PersistedState)
decodePersistedState raw =
    Decode.decodeValue (Decode.nullable persistedStateDecoder) raw


persistedStateDecoder : Decoder PersistedState
persistedStateDecoder =
    Decode.succeed PersistedState
        |> andMap (optionalFieldWithDefault "chunkEdits" Dict.empty (Decode.dict persistedChunkDecoder))
        |> andMap (Decode.field "threads" (Decode.list threadDecoder))
        |> andMap (Decode.field "nextThreadNum" Decode.int)
        |> andMap (Decode.field "nextMsgNum" Decode.int)
        |> andMap (Decode.field "lastAppliedSeq" Decode.int)
        |> andMap (Decode.field "replyDrafts" (Decode.dict Decode.string))
        |> andMap (optionalFieldWithDefault "collapsedChunks" [] (Decode.list Decode.string) |> Decode.map Set.fromList)
        |> andMap (optionalFieldWithDefault "collapsedThreads" [] (Decode.list Decode.string) |> Decode.map Set.fromList)
        |> andMap (optionalFieldWithDefault "pendingByThread" Dict.empty (Decode.dict pendingTurnEntryDecoder))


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
        (optionalFieldWithDefault "resolved" False Decode.bool)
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


encodeAnchorOrigin : AnchorOrigin -> Encode.Value
encodeAnchorOrigin origin =
    Encode.object
        [ ( "rev", Encode.int origin.rev )
        , ( "startLine", Encode.int origin.startLine )
        , ( "endLine", Encode.int origin.endLine )
        , ( "quotedLines", Encode.list Encode.string origin.quotedLines )
        ]


anchorOriginDecoder : Decoder AnchorOrigin
anchorOriginDecoder =
    Decode.map4 AnchorOrigin
        (Decode.field "rev" Decode.int)
        (Decode.field "startLine" Decode.int)
        (Decode.field "endLine" Decode.int)
        (Decode.field "quotedLines" (Decode.list Decode.string))


encodeAnchorPosition : AnchorPosition -> Encode.Value
encodeAnchorPosition pos =
    case pos of
        Attached span ->
            Encode.object
                [ ( "state", Encode.string "attached" )
                , ( "startLine", Encode.int span.startLine )
                , ( "endLine", Encode.int span.endLine )
                ]

        Detached info ->
            Encode.object
                [ ( "state", Encode.string "detached" )
                , ( "atRev", Encode.int info.atRev )
                ]


anchorPositionDecoder : Decoder AnchorPosition
anchorPositionDecoder =
    Decode.field "state" Decode.string
        |> Decode.andThen
            (\state ->
                case state of
                    "attached" ->
                        Decode.map2 (\s e -> Attached { startLine = s, endLine = e })
                            (Decode.field "startLine" Decode.int)
                            (Decode.field "endLine" Decode.int)

                    "detached" ->
                        Decode.map (\r -> Detached { atRev = r })
                            (Decode.field "atRev" Decode.int)

                    other ->
                        Decode.fail ("Unknown anchor position state: " ++ other)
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
                , ( "origin", encodeAnchorOrigin info.origin )
                , ( "position", encodeAnchorPosition info.position )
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
                        Decode.oneOf
                            [ Decode.map3
                                (\side origin position ->
                                    LineAnchor { side = side, origin = origin, position = position }
                                )
                                (Decode.field "side" sideDecoder)
                                (Decode.field "origin" anchorOriginDecoder)
                                (Decode.field "position" anchorPositionDecoder)
                            , Decode.map5
                                (\side startLine endLine quotedLines chunkRev ->
                                    LineAnchor
                                        { side = side
                                        , origin =
                                            { rev = chunkRev
                                            , startLine = startLine
                                            , endLine = endLine
                                            , quotedLines = quotedLines
                                            }
                                        , position = Attached { startLine = startLine, endLine = endLine }
                                        }
                                )
                                (Decode.field "side" sideDecoder)
                                (Decode.field "startLine" Decode.int)
                                (Decode.field "endLine" Decode.int)
                                (optionalFieldWithDefault "quotedLines" [] (Decode.list Decode.string))
                                (optionalFieldWithDefault "chunkRev" 0 Decode.int)
                            ]

                    "detached" ->
                        Decode.map6
                            (\originalSide originalStartLine originalEndLine quotedLines originalRev detachedAtRev ->
                                LineAnchor
                                    { side = originalSide
                                    , origin =
                                        { rev = originalRev
                                        , startLine = originalStartLine
                                        , endLine = originalEndLine
                                        , quotedLines = quotedLines
                                        }
                                    , position = Detached { atRev = detachedAtRev }
                                    }
                            )
                            (Decode.field "originalSide" sideDecoder)
                            (Decode.field "originalStartLine" Decode.int)
                            (Decode.field "originalEndLine" Decode.int)
                            (optionalFieldWithDefault "quotedLines" [] (Decode.list Decode.string))
                            (optionalFieldWithDefault "originalRev" 0 Decode.int)
                            (optionalFieldWithDefault "detachedAtRev" 0 Decode.int)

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
        [ ( "change", encodeProposalChange prop.change )
        , ( "targetRev", Encode.int prop.targetRev )
        , ( "decision", encodeProposalDecision prop.decision )
        ]


proposalDecoder : Decoder Proposal
proposalDecoder =
    Decode.map3 Proposal
        (Decode.field "change" persistedProposalChangeDecoder)
        (optionalFieldWithDefault "targetRev" -1 Decode.int)
        (Decode.field "decision" proposalDecisionDecoder)


encodeReplaceBaseline : ReplaceBaseline -> Encode.Value
encodeReplaceBaseline baseline =
    case baseline of
        KeepBaseline ->
            Encode.object [ ( "mode", Encode.string "keep" ) ]

        SetBaseline maybeBase ->
            Encode.object
                [ ( "mode", Encode.string "set" )
                , ( "value", Maybe.map Encode.string maybeBase |> Maybe.withDefault Encode.null )
                ]


replaceBaselineDecoder : Decoder ReplaceBaseline
replaceBaselineDecoder =
    Decode.field "mode" Decode.string
        |> Decode.andThen
            (\mode ->
                case mode of
                    "keep" ->
                        Decode.succeed KeepBaseline

                    "set" ->
                        Decode.map SetBaseline (Decode.field "value" (Decode.nullable Decode.string))

                    other ->
                        Decode.fail ("Unknown replace baseline mode: " ++ other)
            )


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
                , ( "baseline", encodeReplaceBaseline rep.baseline )
                , ( "current", Encode.string rep.current )
                ]


persistedProposalChangeDecoder : Decoder ProposalChange
persistedProposalChangeDecoder =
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
                        Decode.map2
                            (\baseline current ->
                                ReplaceChunkChange
                                    { baseline = baseline
                                    , current = current
                                    }
                            )
                            (Decode.field "baseline" replaceBaselineDecoder)
                            (Decode.field "current" Decode.string)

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

        ProposalRejected ->
            Encode.object [ ( "state", Encode.string "rejected" ) ]

        ProposalDismissed ->
            Encode.object [ ( "state", Encode.string "dismissed" ) ]

        ProposalFixRequested ->
            Encode.object [ ( "state", Encode.string "fix_requested" ) ]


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
                        Decode.succeed ProposalRejected

                    "dismissed" ->
                        Decode.succeed ProposalDismissed

                    "fix_requested" ->
                        Decode.succeed ProposalFixRequested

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
                            (optionalField "proposal" proposalDecoder)

                    other ->
                        Decode.fail ("Unknown message author: " ++ other)
            )
