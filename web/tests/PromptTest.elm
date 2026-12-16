module PromptTest exposing (suite)

import Chunk exposing (EditOrigin(..))
import Dict
import Expect
import Prompt
import Session.Composer as Composer
import Session.Model as SessionModel
import Session.Turn as Turn
import Test exposing (Test, describe, test)
import TestHelpers exposing (addLineNote, sampleSession, sendAndDeliver)


suite : Test
suite =
    describe "Prompt"
        [ test "Turn.prepareTurn and Prompt.formatTurnPrompt capture exact threadIds and messageIds" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Check line 2"
                in
                case Turn.prepareTurn s1 of
                    Just prepared ->
                        let
                            prompt =
                                Prompt.formatTurnPrompt s1 prepared
                        in
                        Expect.all
                            [ \_ -> Expect.equal [ "th-1" ] prepared.threadIds
                            , \_ -> Expect.equal (Dict.singleton "th-1" [ "msg-1" ]) prepared.pendingByThread
                            , \_ -> Expect.equal True (String.contains "const b = 3;" prompt)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Expected prepareTurn to return Just"
        , test "Prompt.formatFinishPrompt includes open and resolved sections" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "Open question"

                    ( s2, _ ) =
                        Composer.openChunkNote "c1" s1

                    s3 =
                        Composer.setComposerDraft "Already agreed" s2

                    s4 =
                        Composer.submitComposer s3

                    s5 =
                        Composer.toggleResolveThread "th-2" s4

                    finishPrompt =
                        Prompt.formatFinishPrompt s5
                in
                Expect.all
                    [ \_ -> Expect.equal True (String.contains "Proof review finalized:" finishPrompt)
                    , \_ -> Expect.equal True (String.contains "## Open threads" finishPrompt)
                    , \_ -> Expect.equal True (String.contains "## Resolved threads" finishPrompt)
                    , \_ -> Expect.equal True (String.contains "Open question" finishPrompt)
                    , \_ -> Expect.equal True (String.contains "Already agreed" finishPrompt)
                    ]
                    ()
        , test "Prompt.formatTurnPrompt reports delta since agent's last seen rev after local edits" <|
            \_ ->
                let
                    s1 =
                        addLineNote sampleSession "First turn"

                    s2 =
                        sendAndDeliver [ { threadId = "th-1", body = "Got it", proposal = Nothing } ] s1
                in
                case
                    SessionModel.applyChunkEdit
                        { chunkId = "c1"
                        , baseRev = 0
                        , nextBase = Just "const a = 1;\nconst b = 2;\n"
                        , nextCurrent = "const a = 1;\nconst b = 999;\n"
                        , origin = FromHuman
                        }
                        s2
                of
                    Ok ( s3, _ ) ->
                        let
                            s4 =
                                s3
                                    |> Composer.updateReplyDraft "th-1" "I tweaked b to 999"
                                    |> Composer.addReply "th-1"
                        in
                        case Turn.prepareTurn s4 of
                            Just prepared ->
                                let
                                    prompt =
                                        Prompt.formatTurnPrompt s4 prepared
                                in
                                Expect.all
                                    [ \_ -> Expect.equal True (String.contains "Changed since your last turn (rev 0 → rev 1)" prompt)
                                    , \_ -> Expect.equal True (String.contains "- const b = 3;" prompt)
                                    , \_ -> Expect.equal True (String.contains "+ const b = 999;" prompt)
                                    ]
                                    ()

                            Nothing ->
                                Expect.fail "Expected prepareTurn to succeed"

                    Err err ->
                        Expect.fail ("Expected applyChunkEdit to succeed: " ++ err)
        ]
