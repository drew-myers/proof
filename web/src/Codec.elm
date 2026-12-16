module Codec exposing
    ( decodeHighlights
    , decodePersistedState
    , encodeHighlightJobs
    , encodePersistedState
    , initPayloadDecoder
    , statusPayloadDecoder
    )

import Anchor exposing (Anchor(..), AnchorOrigin, AnchorPosition(..))
import Chunk exposing (AgentSnapshot, Chunk, ChunkHighlights, SyntaxToken)
import Dict
import Diff exposing (Side(..))
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Proposal
    exposing
        ( Proposal
        , ProposalChange(..)
        , ProposalDecision(..)
        , ReplaceBaseline(..)
        )
import Session
    exposing
        ( AgentResponsePayload
        , AgentStatus(..)
        , InitPayload
        , Message(..)
        , PersistedChunk
        , PersistedState
        , SessionEvent(..)
        , StatusPayload
        , Thread
        , ThreadReply
        )
import Set


schemaVersion : Int
schemaVersion =
    2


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



-- PERSISTED STATE (versioned)


encodeAgentSnapshot : AgentSnapshot -> Encode.Value
encodeAgentSnapshot snap =
    Encode.object
        [ ( "rev", Encode.int snap.rev )
        , ( "current", Encode.string snap.current )
        ]


agentSnapshotDecoder : Decoder AgentSnapshot
agentSnapshotDecoder =
    Decode.map2 AgentSnapshot
        (Decode.field "rev" Decode.int)
        (Decode.field "current" Decode.string)


encodePersistedChunk : PersistedChunk -> Encode.Value
encodePersistedChunk pc =
    Encode.object
        [ ( "base", Maybe.map Encode.string pc.base |> Maybe.withDefault Encode.null )
        , ( "current", Encode.string pc.current )
        , ( "rev", Encode.int pc.rev )
        , ( "agentSeen", encodeAgentSnapshot pc.agentSeen )
        ]


persistedChunkDecoder : Decoder PersistedChunk
persistedChunkDecoder =
    Decode.map4 PersistedChunk
        (Decode.field "base" (Decode.nullable Decode.string))
        (Decode.field "current" Decode.string)
        (Decode.field "rev" Decode.int)
        (Decode.field "agentSeen" agentSnapshotDecoder)


encodePersistedState : PersistedState -> Encode.Value
encodePersistedState persisted =
    Encode.object
        [ ( "version", Encode.int schemaVersion )
        , ( "chunkEdits", Encode.dict identity encodePersistedChunk persisted.chunkEdits )
        , ( "threads", Encode.list encodeThread persisted.threads )
        , ( "nextThreadNum", Encode.int persisted.nextThreadNum )
        , ( "nextMsgNum", Encode.int persisted.nextMsgNum )
        , ( "lastAppliedSeq", Encode.int persisted.lastAppliedSeq )
        , ( "replyDrafts", Encode.dict identity Encode.string persisted.replyDrafts )
        , ( "collapsedChunks", Encode.list Encode.string (Set.toList persisted.collapsedChunks) )
        , ( "collapsedThreads", Encode.list Encode.string (Set.toList persisted.collapsedThreads) )
        , ( "pendingByThread", Encode.dict identity (Encode.list Encode.string) persisted.pendingByThread )
        ]


{-| Decode a persisted snapshot. Unversioned or older-version snapshots are
discarded cleanly (Ok Nothing); current-version snapshots are decoded strictly.
-}
decodePersistedState : Encode.Value -> Result Decode.Error (Maybe PersistedState)
decodePersistedState raw =
    Decode.decodeValue
        (Decode.nullable
            (optionalField "version" Decode.int
                |> Decode.andThen
                    (\maybeVersion ->
                        if maybeVersion == Just schemaVersion then
                            Decode.map Just persistedStateDecoder

                        else
                            Decode.succeed Nothing
                    )
            )
            |> Decode.map (Maybe.andThen identity)
        )
        raw


persistedStateDecoder : Decoder PersistedState
persistedStateDecoder =
    Decode.succeed PersistedState
        |> andMap (Decode.field "chunkEdits" (Decode.dict persistedChunkDecoder))
        |> andMap (Decode.field "threads" (Decode.list threadDecoder))
        |> andMap (Decode.field "nextThreadNum" Decode.int)
        |> andMap (Decode.field "nextMsgNum" Decode.int)
        |> andMap (Decode.field "lastAppliedSeq" Decode.int)
        |> andMap (Decode.field "replyDrafts" (Decode.dict Decode.string))
        |> andMap (Decode.field "collapsedChunks" (Decode.list Decode.string) |> Decode.map Set.fromList)
        |> andMap (Decode.field "collapsedThreads" (Decode.list Decode.string) |> Decode.map Set.fromList)
        |> andMap (Decode.field "pendingByThread" (Decode.dict (Decode.list Decode.string)))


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
        (Decode.field "resolved" Decode.bool)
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


encodeAnchorOrigin : AnchorOrigin -> Encode.Value
encodeAnchorOrigin origin =
    Encode.object
        [ ( "side", encodeSide origin.side )
        , ( "rev", Encode.int origin.rev )
        , ( "startLine", Encode.int origin.startLine )
        , ( "endLine", Encode.int origin.endLine )
        , ( "quotedLines", Encode.list Encode.string origin.quotedLines )
        ]


anchorOriginDecoder : Decoder AnchorOrigin
anchorOriginDecoder =
    Decode.map5 AnchorOrigin
        (Decode.field "side" sideDecoder)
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
                , ( "side", encodeSide span.side )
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
                        Decode.map3 (\side s e -> Attached { side = side, startLine = s, endLine = e })
                            (Decode.field "side" sideDecoder)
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
                        Decode.map2 (\origin position -> LineAnchor { origin = origin, position = position })
                            (Decode.field "origin" anchorOriginDecoder)
                            (Decode.field "position" anchorPositionDecoder)

                    other ->
                        Decode.fail ("Unknown anchor kind: " ++ other)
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
        (Decode.field "targetRev" Decode.int)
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
                            (\baseline current -> ReplaceChunkChange { baseline = baseline, current = current })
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
