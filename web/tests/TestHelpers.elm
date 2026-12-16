module TestHelpers exposing (addLineNote, sampleSession, sendAndDeliver)

import Diff exposing (Side(..))
import Session
import Session.Composer as Composer
import Session.Model
    exposing
        ( AgentStatus(..)
        , SessionEvent(..)
        , SessionModel
        , ThreadReply
        )
import Session.Turn as Turn


sampleSession : SessionModel
sampleSession =
    Session.fromInit
        { sessionId = "prf_test"
        , title = "Sample Review"
        , chunks =
            [ { id = "c1"
              , title = "src/app.ts"
              , language = Nothing
              , base = Just "const a = 1;\nconst b = 2;\n"
              , current = "const a = 1;\nconst b = 3;\n"
              }
            ]
        , agentStatus = AgentIdle
        , events = []
        }
        Nothing


addLineNote : SessionModel -> String -> SessionModel
addLineNote session body =
    let
        ( s1, _ ) =
            Composer.startDrag "c1" NewSide 2 False session

        ( s2, _ ) =
            Composer.endDrag s1

        s3 =
            Composer.setComposerDraft body s2
    in
    Composer.submitComposer s3


sendAndDeliver : List ThreadReply -> SessionModel -> SessionModel
sendAndDeliver replies session =
    case Turn.prepareTurn session of
        Nothing ->
            session

        Just prepared ->
            let
                sent =
                    session
                        |> Turn.markTurnSending prepared
                        |> Turn.confirmTurnSent

                ( polling, maybeTurnId ) =
                    Turn.beginPoll sent

                turnId =
                    Maybe.withDefault 0 maybeTurnId
            in
            Turn.handleStatusPoll
                turnId
                (Ok
                    { agentStatus = AgentIdle
                    , events = [ AgentResponseEvent (session.lastAppliedSeq + 1) { responses = replies } ]
                    }
                )
                polling
