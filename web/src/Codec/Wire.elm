module Codec.Wire exposing
    ( decodeHighlights
    , encodeHighlightJobs
    , initPayloadDecoder
    , optionalField
    , statusPayloadDecoder
    )

import Chunk exposing (Chunk, ChunkHighlights, SyntaxToken)
import Dict
import Diff exposing (Side(..))
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Proposal exposing (ProposalChange(..), ReplaceBaseline(..))
import Session.Model
    exposing
        ( AgentResponsePayload
        , AgentStatus(..)
        , AgentThreadsPayload
        , InitPayload
        , NewThreadAnchor
        , NewThreadInput
        , SessionEvent(..)
        , StatusPayload
        , ThreadReply
        )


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

                    "agent_threads" ->
                        Decode.map2 AgentThreadsEvent
                            (Decode.field "seq" Decode.int)
                            (Decode.field "payload" agentThreadsPayloadDecoder)

                    other ->
                        Decode.fail ("Unknown event type: " ++ other)
            )


agentThreadsPayloadDecoder : Decoder AgentThreadsPayload
agentThreadsPayloadDecoder =
    Decode.map AgentThreadsPayload
        (Decode.field "threads" (Decode.list newThreadInputDecoder))


newThreadInputDecoder : Decoder NewThreadInput
newThreadInputDecoder =
    Decode.map4 NewThreadInput
        (Decode.field "chunkId" Decode.string)
        (Decode.field "body" Decode.string)
        newThreadAnchorDecoder
        (optionalField "proposal" wireProposalChangeDecoder)


wireSideDecoder : Decoder Side
wireSideDecoder =
    Decode.string
        |> Decode.andThen
            (\s ->
                case s of
                    "old" ->
                        Decode.succeed OldSide

                    "new" ->
                        Decode.succeed NewSide

                    other ->
                        Decode.fail ("Unknown anchor side: " ++ other)
            )


newThreadAnchorDecoder : Decoder (Maybe NewThreadAnchor)
newThreadAnchorDecoder =
    Decode.map3
        (\maybeStart maybeEnd maybeSide -> ( maybeStart, maybeEnd, maybeSide ))
        (optionalField "startLine" Decode.int)
        (optionalField "endLine" Decode.int)
        (optionalField "side" wireSideDecoder)
        |> Decode.andThen
            (\( maybeStart, maybeEnd, maybeSide ) ->
                case maybeStart of
                    Nothing ->
                        if maybeEnd /= Nothing || maybeSide /= Nothing then
                            Decode.fail "endLine and side require startLine"

                        else
                            Decode.succeed Nothing

                    Just startLine ->
                        let
                            endLine =
                                Maybe.withDefault startLine maybeEnd

                            side =
                                Maybe.withDefault NewSide maybeSide
                        in
                        if startLine < 1 then
                            Decode.fail "startLine must be >= 1"

                        else if endLine < startLine then
                            Decode.fail "endLine must be >= startLine"

                        else
                            Decode.succeed
                                (Just
                                    { side = side
                                    , startLine = startLine
                                    , endLine = endLine
                                    }
                                )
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
