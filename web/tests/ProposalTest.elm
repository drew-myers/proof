module ProposalTest exposing (suite)

import Anchor exposing (Anchor(..), AnchorPosition(..))
import Diff exposing (Side(..))
import Expect
import Prompt
import Proposal
    exposing
        ( ProposalApplicability(..)
        , ProposalChange(..)
        , ProposalDecision(..)
        )
import Session
import Session.Composer as Composer
import Session.Model exposing (AgentStatus(..), Message(..))
import Session.Proposals as Proposals
import Session.Turn as Turn
import Test exposing (Test, describe, test)
import TestHelpers exposing (addLineNote, sampleSession, sendAndDeliver)


suite : Test
suite =
    describe "Proposal & Session.Proposals"
        [ test "accepting one patch keeps disjoint patch applicable and marks overlapping patch outdated" <|
            \_ ->
                let
                    initSess =
                        Session.fromInit
                            { sessionId = "prf_props"
                            , title = "Proposals"
                            , chunks =
                                [ { id = "c1"
                                  , title = "src/app.ts"
                                  , language = Just "typescript"
                                  , base = Just "a\nb\nc\nd\ne"
                                  , current = "a\nb\nc\nd\ne"
                                  }
                                ]
                            , agentStatus = AgentIdle
                            , events = []
                            }
                            Nothing

                    addNewNote lineNum body sess =
                        let
                            ( a, _ ) =
                                Composer.startDrag "c1" NewSide lineNum False sess

                            ( b, _ ) =
                                Composer.endDrag a
                        in
                        Composer.submitComposer (Composer.setComposerDraft body b)

                    s1 =
                        initSess
                            |> addNewNote 1 "Change a"
                            |> addNewNote 1 "Also change a"
                            |> addNewNote 5 "Change e"

                    s2 =
                        sendAndDeliver
                            [ { threadId = "th-1"
                              , body = "Patch a"
                              , proposal = Just (PatchChange { oldText = "a\nb", newText = "a1\na2\nb" })
                              }
                            , { threadId = "th-2"
                              , body = "Conflicting patch a"
                              , proposal = Just (PatchChange { oldText = "a\nb", newText = "a_alt\nb" })
                              }
                            , { threadId = "th-3"
                              , body = "Patch e"
                              , proposal = Just (PatchChange { oldText = "d\ne", newText = "d\ne_fixed" })
                              }
                            ]
                            s1

                    getProp threadId sess =
                        sess.threads
                            |> List.filter (\t -> t.id == threadId)
                            |> List.head
                            |> Maybe.andThen
                                (\t ->
                                    t.messages
                                        |> List.filterMap
                                            (\m ->
                                                case m of
                                                    AgentMessage rec ->
                                                        rec.proposal |> Maybe.map (\p -> ( t, rec.id, p ))

                                                    UserMessage _ ->
                                                        Nothing
                                            )
                                        |> List.head
                                )
                in
                case Proposals.acceptProposal "th-1" "msg-4" s2 of
                    Ok ( s3, chunkAfterFirst ) ->
                        let
                            conflictApp =
                                getProp "th-2" s3
                                    |> Maybe.map (\( th, mid, p ) -> Proposal.evaluate { threadId = th.id, messageId = mid, anchor = th.anchor } chunkAfterFirst p)

                            disjointApp =
                                getProp "th-3" s3
                                    |> Maybe.map (\( th, mid, p ) -> Proposal.evaluate { threadId = th.id, messageId = mid, anchor = th.anchor } chunkAfterFirst p)
                        in
                        case Proposals.acceptProposal "th-3" "msg-6" s3 of
                            Ok ( s4, chunkAfterSecond ) ->
                                Expect.all
                                    [ \_ -> Expect.equal "a1\na2\nb\nc\nd\ne" chunkAfterFirst.current
                                    , \_ -> Expect.equal (Just ProposalOutdated) conflictApp
                                    , \_ ->
                                        case disjointApp of
                                            Just (ProposalApplicable info) ->
                                                Expect.equal (Just ( 5, 6 )) info.lineRange

                                            other ->
                                                Expect.fail ("Expected ProposalApplicable, got " ++ Debug.toString other)
                                    , \_ -> Expect.equal "a1\na2\nb\nc\nd\ne_fixed" chunkAfterSecond.current
                                    , \_ -> Expect.equal 2 chunkAfterSecond.rev
                                    , \_ ->
                                        Expect.equal
                                            (Just (ProposalAccepted { appliedAtRev = 1 }))
                                            (getProp "th-1" s4 |> Maybe.map (\( _, _, p ) -> p.decision))
                                    ]
                                    ()

                            Err err ->
                                Expect.fail ("Expected second disjoint accept to succeed: " ++ err)

                    Err err ->
                        Expect.fail ("Expected first accept to succeed: " ++ err)
        , test "ambiguous patch uses proximity tie-breaker only within radius of 5 lines" <|
            \_ ->
                let
                    lines =
                        [ "top", "l2", "l3", "l4", "l5", "l6", "l7", "return null;", "l9", "l10", "l11", "return null;" ]

                    initSess =
                        Session.fromInit
                            { sessionId = "prf_ambig"
                            , title = "Ambiguity"
                            , chunks =
                                [ { id = "c1"
                                  , title = "src/dup.ts"
                                  , language = Nothing
                                  , base = Nothing
                                  , current = String.join "\n" lines
                                  }
                                ]
                            , agentStatus = AgentIdle
                            , events = []
                            }
                            Nothing

                    prop =
                        { change = PatchChange { oldText = "return null;", newText = "return undefined;" }
                        , targetRev = 0
                        , decision = ProposalPending
                        }

                    farAnchor =
                        LineAnchor
                            { origin = { side = NewSide, rev = 0, startLine = 1, endLine = 1, quotedLines = [ "top" ] }
                            , position = Attached { side = NewSide, startLine = 1, endLine = 1 }
                            }

                    nearAnchor =
                        LineAnchor
                            { origin = { side = NewSide, rev = 0, startLine = 12, endLine = 12, quotedLines = [ "return null;" ] }
                            , position = Attached { side = NewSide, startLine = 12, endLine = 12 }
                            }
                in
                case List.head initSess.chunks of
                    Just c ->
                        Expect.all
                            [ \_ -> Expect.equal (ProposalAmbiguous 2) (Proposal.evaluate { threadId = "th-1", messageId = "m1", anchor = ChunkAnchor } c prop)
                            , \_ -> Expect.equal (ProposalAmbiguous 2) (Proposal.evaluate { threadId = "th-1", messageId = "m1", anchor = farAnchor } c prop)
                            , \_ ->
                                case Proposal.evaluate { threadId = "th-1", messageId = "m1", anchor = nearAnchor } c prop of
                                    ProposalApplicable info ->
                                        Expect.equal (Just ( 12, 12 )) info.lineRange

                                    other ->
                                        Expect.fail ("Expected ProposalApplicable, got " ++ Debug.toString other)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Missing chunk"
        , test "patch tolerates trailing newline mismatch at end of file" <|
            \_ ->
                let
                    initSess =
                        Session.fromInit
                            { sessionId = "prf_eof"
                            , title = "EOF newline"
                            , chunks =
                                [ { id = "c1"
                                  , title = "src/eof.ts"
                                  , language = Nothing
                                  , base = Nothing
                                  , current = "const a = 1;\nconst b = 2;"
                                  }
                                ]
                            , agentStatus = AgentIdle
                            , events = []
                            }
                            Nothing

                    prop =
                        { change = PatchChange { oldText = "const b = 2;\n", newText = "const b = 3;\n" }
                        , targetRev = 0
                        , decision = ProposalPending
                        }
                in
                case List.head initSess.chunks of
                    Just c ->
                        case Proposal.evaluate { threadId = "th-1", messageId = "m1", anchor = ChunkAnchor } c prop of
                            ProposalApplicable info ->
                                Expect.equal "const a = 1;\nconst b = 3;" info.edit.nextCurrent

                            other ->
                                Expect.fail ("Expected ProposalApplicable at EOF, got " ++ Debug.toString other)

                    Nothing ->
                        Expect.fail "Missing chunk"
        , test "rejecting, dismissing, and requesting fix update proposal decision and prompts cleanly" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Check b"

                    s2 =
                        sendAndDeliver
                            [ { threadId = "th-1"
                              , body = "Valid patch"
                              , proposal = Just (PatchChange { oldText = "const b = 3;", newText = "const b = 4;" })
                              }
                            , { threadId = "th-1"
                              , body = "Bad patch 1"
                              , proposal = Just (PatchChange { oldText = "nonexistent 1", newText = "x" })
                              }
                            , { threadId = "th-1"
                              , body = "Bad patch 2"
                              , proposal = Just (PatchChange { oldText = "nonexistent 2", newText = "y" })
                              }
                            ]
                            s1

                    ( s3, opened ) =
                        Proposals.startRejectProposal "th-1" "msg-2" s2

                    s4 =
                        s3
                            |> Proposals.setRejectReason "Keep b = 3 for backwards compatibility"
                            |> Proposals.submitRejectProposal
                            |> Proposals.dismissProposal "th-1" "msg-3"
                            |> Proposals.requestProposalFix "th-1" "msg-4"
                in
                case Turn.prepareTurn s4 of
                    Just prepared ->
                        let
                            prompt =
                                Prompt.formatTurnPrompt s4 prepared

                            reasonOccurrences =
                                String.indexes "Keep b = 3 for backwards compatibility" prompt |> List.length
                        in
                        Expect.all
                            [ \_ -> Expect.equal True opened
                            , \_ -> Expect.equal 1 reasonOccurrences
                            , \_ -> Expect.equal True (String.contains "REJECTED by user" prompt)
                            , \_ -> Expect.equal True (String.contains "DISMISSED by user" prompt)
                            , \_ -> Expect.equal True (String.contains "FIX REQUESTED by user" prompt)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Expected prepareTurn to succeed"
        ]
