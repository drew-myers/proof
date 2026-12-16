module EditorTest exposing (suite)

import Diff exposing (Side(..))
import Expect
import Prompt
import Proposal exposing (ProposalChange(..))
import Session.Composer as Composer
import Session.Editor as Editor
import Session.Model as SessionModel exposing (Interaction(..))
import Session.Proposals as Proposals
import Session.Turn as Turn
import Set
import Test exposing (Test, describe, test)
import TestHelpers exposing (addLineNote, sampleSession, sendAndDeliver)


suite : Test
suite =
    describe "Session.Editor"
        [ test "committing a human edit updates chunk rev, preserves net-new/diff baseline, and shows delta on next turn" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Initial comment"
                            |> sendAndDeliver [ { threadId = "th-1", body = "Noted", proposal = Nothing } ]

                    ( s2, didOpen ) =
                        Editor.startEditChunk "c1" s1
                in
                case Editor.commitEditChunk "c1" "const a = 1;\nconst b = 42;\n" s2 of
                    Ok ( s3, Just updatedChunk ) ->
                        let
                            s4 =
                                s3
                                    |> Composer.updateReplyDraft "th-1" "Hand-edited b to 42"
                                    |> Composer.addReply "th-1"
                        in
                        case Turn.prepareTurn s4 of
                            Just prepared ->
                                let
                                    prompt =
                                        Prompt.formatTurnPrompt s4 prepared
                                in
                                Expect.all
                                    [ \_ -> Expect.equal True didOpen
                                    , \_ -> Expect.equal NoInteraction s3.interaction
                                    , \_ -> Expect.equal 1 updatedChunk.rev
                                    , \_ -> Expect.equal (Just "const a = 1;\nconst b = 2;\n") updatedChunk.base
                                    , \_ -> Expect.equal "const a = 1;\nconst b = 42;\n" updatedChunk.current
                                    , \_ -> Expect.equal True (String.contains "Changed since your last turn (rev 0 → rev 1)" prompt)
                                    , \_ -> Expect.equal True (String.contains "+ const b = 42;" prompt)
                                    ]
                                    ()

                            Nothing ->
                                Expect.fail "Expected prepareTurn to succeed after closing editor"

                    other ->
                        Expect.fail ("Expected Ok (session, Just chunk), got " ++ Debug.toString other)
        , test "committing identical text closes editor without incrementing rev" <|
            \_ ->
                let
                    ( s1, _ ) =
                        Editor.startEditChunk "c1" sampleSession
                in
                case Editor.commitEditChunk "c1" "const a = 1;\nconst b = 3;\n" s1 of
                    Ok ( s2, Nothing ) ->
                        Expect.all
                            [ \_ -> Expect.equal NoInteraction s2.interaction
                            , \_ -> Expect.equal False (SessionModel.hasEditedChunks s2)
                            ]
                            ()

                    other ->
                        Expect.fail ("Expected no-op commit, got " ++ Debug.toString other)
        , test "open editor blocks Agent Turn and proposal actions, and dirty editor guards other interactions" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Open thread"
                            |> sendAndDeliver
                                [ { threadId = "th-1"
                                  , body = "Try this"
                                  , proposal = Just (PatchChange { oldText = "const b = 3;", newText = "const b = 4;" })
                                  }
                                ]
                            |> Composer.updateReplyDraft "th-1" "Queued reply"
                            |> Composer.addReply "th-1"

                    ( sEditing, _ ) =
                        Editor.startEditChunk "c1" s1

                    sDirty =
                        Editor.setEditDirty "c1" True sEditing

                    ( sAfterNoteAttempt, _ ) =
                        Composer.openChunkNote "c1" sDirty

                    sCollapsedThenGuarded =
                        sDirty
                            |> Composer.toggleChunk "c1"
                            |> Composer.revealActiveDraftGuard
                in
                Expect.all
                    [ \_ -> Expect.equal Nothing (Turn.prepareTurn sEditing)
                    , \_ ->
                        case Proposals.acceptProposal "th-1" "msg-2" sEditing of
                            Err _ ->
                                Expect.pass

                            Ok _ ->
                                Expect.fail "Expected proposal accept to be blocked while editing"
                    , \_ ->
                        case sAfterNoteAttempt.interaction of
                            EditingChunk ed ->
                                Expect.equal True ed.draftGuardNotice

                            _ ->
                                Expect.fail "Expected dirty editor to guard openChunkNote"
                    , \_ -> Expect.equal False (Set.member "c1" sCollapsedThenGuarded.collapsedChunks)
                    , \_ -> Expect.notEqual Nothing sCollapsedThenGuarded.error
                    ]
                    ()
        , test "clean editor yields to openChunkNote and cancelEditChunk returns to NoInteraction" <|
            \_ ->
                let
                    ( sEditing, _ ) =
                        Editor.startEditChunk "c1" sampleSession

                    ( sSwitched, _ ) =
                        Composer.openChunkNote "c1" sEditing

                    sCancelled =
                        Editor.cancelEditChunk "c1" sEditing
                in
                Expect.all
                    [ \_ ->
                        case sSwitched.interaction of
                            Composing _ ->
                                Expect.pass

                            _ ->
                                Expect.fail "Expected clean editor to allow switching to Composing"
                    , \_ -> Expect.equal NoInteraction sCancelled.interaction
                    ]
                    ()
        ]
