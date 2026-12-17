module CodecTest exposing (suite)

import Codec.Storage as StorageCodec
import Codec.Wire as WireCodec
import Diff exposing (Side(..))
import Expect
import Json.Decode as Decode
import Proposal exposing (ProposalChange(..))
import Session
import Session.Model exposing (AgentStatus(..), SessionEvent(..))
import Session.Proposals as Proposals
import Test exposing (Test, describe, test)
import TestHelpers exposing (addLineNote, sampleSession, sendAndDeliver)


suite : Test
suite =
    describe "Codec.Storage"
        [ test "round-trips Session.toPersisted exactly and discards unversioned snapshots while rejecting corrupt v2" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Change b to 5"

                    s2 =
                        sendAndDeliver
                            [ { threadId = "th-1"
                              , body = "Updating b to 5"
                              , proposal = Just (PatchChange { oldText = "const b = 3;", newText = "const b = 5;" })
                              }
                            ]
                            s1
                in
                case Proposals.acceptProposal "th-1" "msg-2" s2 of
                    Ok ( s3, _ ) ->
                        let
                            persisted =
                                Session.toPersisted s3

                            roundTrip =
                                StorageCodec.encodePersistedState persisted |> StorageCodec.decodePersistedState

                            unversioned =
                                """{ "threads": [], "nextThreadNum": 1 }"""
                                    |> Decode.decodeString Decode.value
                                    |> Result.andThen StorageCodec.decodePersistedState

                            corruptV2 =
                                """{ "version": 2, "chunkEdits": "bad" }"""
                                    |> Decode.decodeString Decode.value
                                    |> Result.andThen StorageCodec.decodePersistedState
                        in
                        Expect.all
                            [ \_ -> Expect.equal (Ok (Just persisted)) roundTrip
                            , \_ -> Expect.equal (Ok Nothing) unversioned
                            , \_ ->
                                case corruptV2 of
                                    Err _ ->
                                        Expect.pass

                                    Ok _ ->
                                        Expect.fail "Expected corrupt v2 snapshot to fail decoding"
                            ]
                            ()

                    Err err ->
                        Expect.fail ("Expected acceptProposal to succeed: " ++ err)
        , test "Codec.Wire decodes agent_threads events and rejects invalid line anchors" <|
            \_ ->
                let
                    validJson =
                        """
                        {
                          "agentStatus": { "state": "idle" },
                          "events": [
                            {
                              "seq": 3,
                              "type": "agent_threads",
                              "payload": {
                                "threads": [
                                  {
                                    "chunkId": "c1",
                                    "body": "Chunk note"
                                  },
                                  {
                                    "chunkId": "c1",
                                    "body": "Line note",
                                    "startLine": 2,
                                    "endLine": 4,
                                    "side": "old",
                                    "proposal": {
                                      "kind": "patch",
                                      "oldText": "a",
                                      "newText": "b"
                                    }
                                  }
                                ]
                              }
                            }
                          ]
                        }
                        """

                    missingStartJson =
                        """
                        {
                          "agentStatus": { "state": "idle" },
                          "events": [
                            {
                              "seq": 4,
                              "type": "agent_threads",
                              "payload": {
                                "threads": [
                                  { "chunkId": "c1", "body": "Bad", "endLine": 3 }
                                ]
                              }
                            }
                          ]
                        }
                        """

                    invertedRangeJson =
                        """
                        {
                          "agentStatus": { "state": "idle" },
                          "events": [
                            {
                              "seq": 5,
                              "type": "agent_threads",
                              "payload": {
                                "threads": [
                                  { "chunkId": "c1", "body": "Bad", "startLine": 5, "endLine": 2 }
                                ]
                              }
                            }
                          ]
                        }
                        """
                in
                Expect.all
                    [ \_ ->
                        Expect.equal
                            (Ok
                                { agentStatus = AgentIdle
                                , events =
                                    [ AgentThreadsEvent 3
                                        { threads =
                                            [ { chunkId = "c1"
                                              , body = "Chunk note"
                                              , lineRange = Nothing
                                              , proposal = Nothing
                                              }
                                            , { chunkId = "c1"
                                              , body = "Line note"
                                              , lineRange = Just { side = OldSide, startLine = 2, endLine = 4 }
                                              , proposal = Just (PatchChange { oldText = "a", newText = "b" })
                                              }
                                            ]
                                        }
                                    ]
                                }
                            )
                            (Decode.decodeString WireCodec.statusPayloadDecoder validJson)
                    , \_ ->
                        case Decode.decodeString WireCodec.statusPayloadDecoder missingStartJson of
                            Err _ ->
                                Expect.pass

                            Ok _ ->
                                Expect.fail "Expected endLine without startLine to fail decoding"
                    , \_ ->
                        case Decode.decodeString WireCodec.statusPayloadDecoder invertedRangeJson of
                            Err _ ->
                                Expect.pass

                            Ok _ ->
                                Expect.fail "Expected endLine < startLine to fail decoding"
                    ]
                    ()
        ]
