port module Main exposing (main)

import Browser
import Browser.Dom as Dom
import Browser.Events
import Codec
import Html exposing (button, div, h1, header, main_, span, text)
import Html.Attributes exposing (class, classList, disabled, title, type_)
import Html.Events exposing (onClick)
import Http
import Json.Decode as Decode
import Json.Encode as Encode
import Process
import Prompt
import Session
    exposing
        ( InitPayload
        , Interaction(..)
        , PersistedState
        , SessionModel
        , StatusPayload
        , TurnState(..)
        )
import Task
import Time
import View


main : Program Encode.Value Model Msg
main =
    Browser.document
        { init = init
        , update = update
        , subscriptions = subscriptions
        , view = view
        }



-- PORTS


port saveState : { sessionId : String, payload : Encode.Value } -> Cmd msg


port clearState : String -> Cmd msg


port requestHighlights : Encode.Value -> Cmd msg


port highlightsReady : (Encode.Value -> msg) -> Sub msg


port setTheme : String -> Cmd msg


port systemThemeChanged : (Bool -> msg) -> Sub msg



-- MODEL


type CloseFlow
    = NotClosing
    | ConfirmingDiscard
    | SubmittingFinish
    | SubmittingDiscard


type Phase
    = Loading { saved : Maybe PersistedState, storageCorrupt : Bool }
    | LoadFailed String
    | Ready CloseFlow SessionModel
    | Finished { title : String, discarded : Bool }


type alias Model =
    { isDark : Bool
    , phase : Phase
    }


init : Encode.Value -> ( Model, Cmd Msg )
init flags =
    let
        isDark =
            Decode.decodeValue (Decode.field "isDark" Decode.bool) flags
                |> Result.withDefault False

        savedRaw =
            Decode.decodeValue (Decode.field "savedState" Decode.value) flags
                |> Result.withDefault Encode.null

        ( saved, storageCorrupt ) =
            case Codec.decodePersistedState savedRaw of
                Ok maybePersisted ->
                    ( maybePersisted, False )

                Err _ ->
                    ( Nothing, True )
    in
    ( { isDark = isDark
      , phase = Loading { saved = saved, storageCorrupt = storageCorrupt }
      }
    , fetchInit
    )



-- MSG


type SessionMsg
    = FromView View.Msg
    | DragEnd
    | FinishCloseComposer Int
    | TriggerAgentTurn
    | AgentTurnPosted (Result Http.Error ())
    | PollTick Time.Posix
    | StatusPolled Int (Result Http.Error StatusPayload)
    | DismissError


type Msg
    = InitLoaded (Result Http.Error InitPayload)
    | HighlightsReceived Encode.Value
    | ToggleTheme
    | SystemThemeChanged Bool
    | ClickFinish
    | FinishPosted (Result Http.Error ())
    | ClickDiscard
    | CancelDiscard
    | ConfirmDiscard
    | DiscardPosted (Result Http.Error ())
    | ForSession SessionMsg
    | NoOp



-- UPDATE


isSubmittingClose : CloseFlow -> Bool
isSubmittingClose closeFlow =
    closeFlow == SubmittingFinish || closeFlow == SubmittingDiscard


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case ( msg, model.phase ) of
        ( ToggleTheme, _ ) ->
            let
                nextDark =
                    not model.isDark

                themeName =
                    if nextDark then
                        "dark"

                    else
                        "light"
            in
            ( { model | isDark = nextDark }
            , setTheme themeName
            )

        ( SystemThemeChanged isDark, _ ) ->
            ( { model | isDark = isDark }
            , Cmd.none
            )

        ( InitLoaded (Ok payload), Loading boot ) ->
            let
                session =
                    Session.fromInit payload boot.saved

                persistCmd =
                    if boot.storageCorrupt then
                        Cmd.none

                    else
                        persistSession session
            in
            ( { model | phase = Ready NotClosing session }
            , Cmd.batch
                [ persistCmd
                , requestHighlights (Codec.encodeHighlightJobs session.chunks)
                ]
            )

        ( InitLoaded (Err err), Loading _ ) ->
            ( { model | phase = LoadFailed (httpErrorToString err) }
            , Cmd.none
            )

        ( HighlightsReceived rawValue, Ready closeFlow session ) ->
            case Codec.decodeHighlights rawValue of
                Ok results ->
                    ( { model | phase = Ready closeFlow (Session.applyHighlights results session) }
                    , Cmd.none
                    )

                Err _ ->
                    ( model, Cmd.none )

        ( ClickFinish, Ready closeFlow session ) ->
            if session.turnState /= Idle || isSubmittingClose closeFlow then
                ( model, Cmd.none )

            else if Session.hasUnsavedDrafts session then
                ( { model | phase = Ready NotClosing (Session.revealActiveDraftGuard session) }
                , Cmd.none
                )

            else
                let
                    finishPrompt =
                        Prompt.formatFinishPrompt session
                in
                ( { model | phase = Ready SubmittingFinish { session | error = Nothing } }
                , postFinish finishPrompt
                )

        ( FinishPosted (Ok ()), Ready _ session ) ->
            ( { model | phase = Finished { title = session.title, discarded = False } }
            , clearState session.sessionId
            )

        ( FinishPosted (Err err), Ready _ session ) ->
            ( { model | phase = Ready NotClosing { session | error = Just ("Failed to finalize review: " ++ httpErrorToString err) } }
            , Cmd.none
            )

        ( ClickDiscard, Ready closeFlow session ) ->
            if session.turnState /= Idle || isSubmittingClose closeFlow then
                ( model, Cmd.none )

            else if List.isEmpty session.threads && not (Session.hasUnsavedDrafts session) && not (Session.hasEditedChunks session) then
                ( { model | phase = Ready SubmittingDiscard { session | error = Nothing } }
                , postDiscard
                )

            else
                ( { model | phase = Ready ConfirmingDiscard session }, Cmd.none )

        ( CancelDiscard, Ready ConfirmingDiscard session ) ->
            ( { model | phase = Ready NotClosing session }, Cmd.none )

        ( ConfirmDiscard, Ready ConfirmingDiscard session ) ->
            if session.turnState /= Idle then
                ( { model | phase = Ready NotClosing session }, Cmd.none )

            else
                ( { model | phase = Ready SubmittingDiscard { session | error = Nothing } }
                , postDiscard
                )

        ( DiscardPosted (Ok ()), Ready _ session ) ->
            ( { model | phase = Finished { title = session.title, discarded = True } }
            , clearState session.sessionId
            )

        ( DiscardPosted (Err err), Ready _ session ) ->
            ( { model | phase = Ready NotClosing { session | error = Just ("Failed to discard session: " ++ httpErrorToString err) } }
            , Cmd.none
            )

        ( ForSession sessionMsg, Ready closeFlow session ) ->
            if isSubmittingClose closeFlow then
                ( model, Cmd.none )

            else
                let
                    ( nextSession, effectCmd ) =
                        updateSession sessionMsg session

                    persistCmd =
                        if Session.toPersisted nextSession /= Session.toPersisted session then
                            persistSession nextSession

                        else
                            Cmd.none

                    nextCloseFlow =
                        if nextSession.turnState /= Idle then
                            NotClosing

                        else
                            closeFlow
                in
                ( { model | phase = Ready nextCloseFlow nextSession }
                , Cmd.batch [ persistCmd, effectCmd ]
                )

        _ ->
            ( model, Cmd.none )


updateSession : SessionMsg -> SessionModel -> ( SessionModel, Cmd Msg )
updateSession msg session =
    case msg of
        FromView viewMsg ->
            updateViewMsg viewMsg session

        DragEnd ->
            let
                ( nextSession, shouldFocus ) =
                    Session.endDrag session
            in
            ( nextSession
            , if shouldFocus then
                focusComposer

              else
                Cmd.none
            )

        FinishCloseComposer token ->
            ( Session.finishCloseComposer token session, Cmd.none )

        TriggerAgentTurn ->
            startAgentTurn session

        AgentTurnPosted (Ok ()) ->
            ( Session.confirmTurnSent session, Cmd.none )

        AgentTurnPosted (Err err) ->
            ( Session.failTurnPost (httpErrorToString err) session, Cmd.none )

        PollTick _ ->
            let
                ( nextSession, maybeTurnId ) =
                    Session.beginPoll session
            in
            case maybeTurnId of
                Just turnId ->
                    ( nextSession, fetchStatus turnId nextSession.lastAppliedSeq )

                Nothing ->
                    ( nextSession, Cmd.none )

        StatusPolled turnId result ->
            let
                mapped =
                    Result.mapError httpErrorToString result
            in
            ( Session.handleStatusPoll turnId mapped session, Cmd.none )

        DismissError ->
            ( { session | error = Nothing }, Cmd.none )


updateViewMsg : View.Msg -> SessionModel -> ( SessionModel, Cmd Msg )
updateViewMsg viewMsg session =
    case viewMsg of
        View.DragStart chunkId side lineNum shiftKey ->
            let
                ( nextSession, shouldFocus ) =
                    Session.startDrag chunkId side lineNum shiftKey session
            in
            ( nextSession
            , if shouldFocus then
                focusActiveInput nextSession

              else
                Cmd.none
            )

        View.DragEnter chunkId side lineNum ->
            ( Session.updateDrag chunkId side lineNum session, Cmd.none )

        View.ToggleChunk chunkId ->
            ( Session.toggleChunk chunkId session, Cmd.none )

        View.OpenChunkComment chunkId ->
            let
                ( nextSession, shouldFocus ) =
                    Session.openChunkNote chunkId session
            in
            ( nextSession
            , if shouldFocus then
                focusActiveInput nextSession

              else
                Cmd.none
            )

        View.UpdateComposerDraft textValue ->
            ( Session.setComposerDraft textValue session, Cmd.none )

        View.SubmitComposer ->
            ( Session.submitComposer session, Cmd.none )

        View.SubmitComposerAndSend ->
            session |> Session.submitComposer |> startAgentTurn

        View.CancelComposer ->
            let
                ( nextSession, maybeToken ) =
                    Session.cancelComposer session
            in
            ( nextSession
            , case maybeToken of
                Just token ->
                    Process.sleep 320 |> Task.perform (\_ -> ForSession (FinishCloseComposer token))

                Nothing ->
                    Cmd.none
            )

        View.ToggleThread threadId ->
            ( Session.toggleThread threadId session, Cmd.none )

        View.ToggleResolveThread threadId ->
            ( Session.toggleResolveThread threadId session, Cmd.none )

        View.UpdateReplyDraft threadId textValue ->
            ( Session.updateReplyDraft threadId textValue session, Cmd.none )

        View.SubmitReply threadId ->
            ( Session.addReply threadId session, Cmd.none )

        View.SubmitReplyAndSend threadId ->
            session |> Session.addReply threadId |> startAgentTurn

        View.AcceptProposal threadId msgId ->
            case Session.acceptProposal threadId msgId session of
                Ok ( nextSession, updatedChunk ) ->
                    ( nextSession
                    , requestHighlights (Codec.encodeHighlightJobs [ updatedChunk ])
                    )

                Err errMsg ->
                    ( { session | error = Just errMsg }, Cmd.none )

        View.StartRejectProposal threadId msgId ->
            let
                ( nextSession, shouldFocus ) =
                    Session.startRejectProposal threadId msgId session
            in
            ( nextSession
            , if shouldFocus then
                focusActiveInput nextSession

              else
                Cmd.none
            )

        View.UpdateRejectReason textValue ->
            ( Session.setRejectReason textValue session, Cmd.none )

        View.SubmitRejectProposal ->
            ( Session.submitRejectProposal session, Cmd.none )

        View.SubmitRejectProposalAndSend ->
            session |> Session.submitRejectProposal |> startAgentTurn

        View.CancelRejectProposal ->
            ( Session.cancelRejectProposal session, Cmd.none )

        View.DismissProposal threadId msgId ->
            ( Session.dismissProposal threadId msgId session, Cmd.none )

        View.RequestProposalFix threadId msgId ->
            ( Session.requestProposalFix threadId msgId session, Cmd.none )


startAgentTurn : SessionModel -> ( SessionModel, Cmd Msg )
startAgentTurn session =
    case Session.prepareTurn session of
        Nothing ->
            ( session, Cmd.none )

        Just prepared ->
            let
                prompt =
                    Prompt.formatTurnPrompt session prepared
            in
            ( Session.markTurnSending prepared session
            , postAgentTurn prompt prepared.threadIds
            )


persistSession : SessionModel -> Cmd Msg
persistSession session =
    saveState
        { sessionId = session.sessionId
        , payload = Codec.encodePersistedState (Session.toPersisted session)
        }


focusComposer : Cmd Msg
focusComposer =
    Task.attempt (\_ -> NoOp) (Dom.focus "composer-input")


focusActiveInput : SessionModel -> Cmd Msg
focusActiveInput session =
    case session.interaction of
        RejectingProposal _ ->
            Task.attempt (\_ -> NoOp) (Dom.focus "reject-reason-input")

        _ ->
            focusComposer



-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions model =
    let
        themeSub =
            systemThemeChanged SystemThemeChanged
    in
    case model.phase of
        Ready closeFlow session ->
            let
                pollSub =
                    case session.turnState of
                        Polling _ ->
                            Time.every 600 (ForSession << PollTick)

                        _ ->
                            Sub.none

                dragSub =
                    case session.interaction of
                        Dragging _ ->
                            Browser.Events.onMouseUp (Decode.succeed (ForSession DragEnd))

                        _ ->
                            Sub.none

                shortcutSub =
                    if isSubmittingClose closeFlow || session.turnState /= Idle then
                        Sub.none

                    else
                        Browser.Events.onKeyDown
                            (Decode.map6
                                (\key meta ctrl shift repeat composing ->
                                    if not repeat && not composing && key == "Enter" && shift && (meta || ctrl) then
                                        Decode.succeed (ForSession TriggerAgentTurn)

                                    else
                                        Decode.fail "not shortcut"
                                )
                                (Decode.field "key" Decode.string)
                                (Decode.field "metaKey" Decode.bool)
                                (Decode.field "ctrlKey" Decode.bool)
                                (Decode.field "shiftKey" Decode.bool)
                                (Decode.field "repeat" Decode.bool)
                                (Decode.maybe (Decode.field "isComposing" Decode.bool) |> Decode.map (Maybe.withDefault False))
                                |> Decode.andThen identity
                            )
            in
            Sub.batch [ themeSub, pollSub, dragSub, shortcutSub, highlightsReady HighlightsReceived ]

        _ ->
            themeSub



-- HTTP


fetchInit : Cmd Msg
fetchInit =
    Http.get
        { url = "/api/init"
        , expect = Http.expectJson InitLoaded Codec.initPayloadDecoder
        }


postAgentTurn : String -> List String -> Cmd Msg
postAgentTurn prompt threadIds =
    Http.post
        { url = "/api/agent-turn"
        , body =
            Http.jsonBody
                (Encode.object
                    [ ( "prompt", Encode.string prompt )
                    , ( "threadIds", Encode.list Encode.string threadIds )
                    ]
                )
        , expect = Http.expectWhatever (ForSession << AgentTurnPosted)
        }


fetchStatus : Int -> Int -> Cmd Msg
fetchStatus turnId afterSeq =
    Http.get
        { url = "/api/status?after=" ++ String.fromInt afterSeq
        , expect = Http.expectJson (ForSession << StatusPolled turnId) Codec.statusPayloadDecoder
        }


postFinish : String -> Cmd Msg
postFinish prompt =
    Http.post
        { url = "/api/finish"
        , body = Http.jsonBody (Encode.object [ ( "prompt", Encode.string prompt ) ])
        , expect = Http.expectWhatever FinishPosted
        }


postDiscard : Cmd Msg
postDiscard =
    Http.post
        { url = "/api/discard"
        , body = Http.emptyBody
        , expect = Http.expectWhatever DiscardPosted
        }


httpErrorToString : Http.Error -> String
httpErrorToString err =
    case err of
        Http.BadUrl url ->
            "Bad URL: " ++ url

        Http.Timeout ->
            "Request timed out"

        Http.NetworkError ->
            "Network error (is the proof server still running?)"

        Http.BadStatus code ->
            "HTTP error " ++ String.fromInt code

        Http.BadBody detail ->
            "Invalid response: " ++ detail



-- VIEW


view : Model -> Browser.Document Msg
view model =
    case model.phase of
        Loading _ ->
            { title = "proof"
            , body =
                [ div [ class "shell" ]
                    [ div [ class "state-message" ] [ text "Loading proof session..." ] ]
                ]
            }

        LoadFailed err ->
            { title = "proof"
            , body =
                [ div [ class "shell" ]
                    [ div [ class "state-message state-error" ] [ text ("Could not load session: " ++ err) ] ]
                ]
            }

        Finished info ->
            { title = info.title
            , body = [ View.viewColophon info ]
            }

        Ready closeFlow session ->
            let
                pendingCount =
                    Session.countPendingMessages session.threads

                isClosing =
                    isSubmittingClose closeFlow

                isBusy =
                    session.turnState /= Idle || isClosing

                buttonLabel =
                    case session.turnState of
                        Idle ->
                            if pendingCount > 0 then
                                "Agent Turn (" ++ String.fromInt pendingCount ++ ")"

                            else
                                "Agent Turn"

                        Sending _ ->
                            "Agent Turn"

                        Polling _ ->
                            "Agent Turn"

                isDragging =
                    case session.interaction of
                        Dragging _ ->
                            True

                        _ ->
                            False

                discardControl =
                    case closeFlow of
                        ConfirmingDiscard ->
                            div [ class "discard-confirm" ]
                                [ button
                                    [ type_ "button"
                                    , class "btn btn-subtle"
                                    , onClick CancelDiscard
                                    ]
                                    [ text "Cancel" ]
                                , button
                                    [ type_ "button"
                                    , class "btn btn-danger"
                                    , onClick ConfirmDiscard
                                    ]
                                    [ text "Confirm Discard" ]
                                ]

                        _ ->
                            button
                                [ type_ "button"
                                , class "btn btn-subtle btn-discard"
                                , disabled isBusy
                                , onClick ClickDiscard
                                ]
                                [ text
                                    (if closeFlow == SubmittingDiscard then
                                        "Discarding..."

                                     else
                                        "Discard"
                                    )
                                ]
            in
            { title = session.title
            , body =
                [ div [ class "shell", classList [ ( "dragging-lines", isDragging ) ] ]
                    [ header [ class "topbar" ]
                        [ div [ class "topbar-inner" ]
                            [ div [ class "topbar-left" ]
                                [ div [ class "masthead-kicker" ]
                                    [ span [ class "brand" ] [ text "proof" ]
                                    , span [ class "masthead-sep" ] [ text "/" ]
                                    , span [ class "masthead-sub" ] [ text "review" ]
                                    ]
                                , h1 [ class "session-title" ] [ text session.title ]
                                ]
                            , div [ class "topbar-right" ]
                                [ View.viewThemeToggle model.isDark ToggleTheme
                                , discardControl
                                , button
                                    [ type_ "button"
                                    , class "btn btn-finish"
                                    , disabled isBusy
                                    , title "Finalize review and send back to pi"
                                    , onClick ClickFinish
                                    ]
                                    [ text
                                        (if closeFlow == SubmittingFinish then
                                            "Finishing..."

                                         else
                                            "Finish"
                                        )
                                    ]
                                , button
                                    [ type_ "button"
                                    , class "btn btn-primary"
                                    , classList [ ( "btn-busy", session.turnState /= Idle ), ( "btn-ready", not isBusy && pendingCount > 0 ) ]
                                    , disabled (isBusy || pendingCount == 0)
                                    , title "Send to agent (Cmd/Ctrl+Shift+Enter)"
                                    , onClick (ForSession TriggerAgentTurn)
                                    ]
                                    (if session.turnState /= Idle then
                                        [ span [] [ text buttonLabel ]
                                        , span [ class "shuttle-track" ]
                                            [ span [ class "shuttle-block" ] [] ]
                                        ]

                                     else
                                        [ text buttonLabel ]
                                    )
                                ]
                            ]
                        ]
                    , View.viewBanners (ForSession DismissError) session
                    , main_ [ class "content" ]
                        (List.indexedMap
                            (\idx chunk -> Html.map (ForSession << FromView) (View.viewChunk session idx chunk))
                            session.chunks
                        )
                    ]
                ]
            }
