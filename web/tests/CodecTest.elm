module CodecTest exposing (suite)

import Codec.Storage as StorageCodec
import Expect
import Json.Decode as Decode
import Proposal exposing (ProposalChange(..))
import Session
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
        ]
