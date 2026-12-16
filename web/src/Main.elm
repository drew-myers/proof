port module Main exposing (main)

import Browser
import Browser.Dom as Dom
import Browser.Events
import Codec
import Diff exposing (Side)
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
    = DragStart String Side Int Bool
    | DragEnter String Side Int
    | DragEnd
    | ToggleChunk String
    | ToggleThread String
    | ToggleResolveThread String
    | OpenChunkComment String
    | UpdateComposerDraft String
    | SubmitComposer
    | CancelComposer
    | FinishCloseComposer Int
    | UpdateReplyDraft String String
    | SubmitReply String
    | SubmitComposerAndSend
    | SubmitReplyAndSend String
    | AcceptProposal String String
    | StartRejectProposal String String
    | UpdateRejectReason String
    | CancelRejectProposal
    | SubmitRejectProposal
    | SubmitRejectProposalAndSend
    | RequestProposalFix String String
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
                    Session.fromInit payload boot.saved boot.storageCorrupt

                persistCmd =
                    if session.storageCorrupt then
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
                let
                    revealed =
                        case session.interaction of
                            Composing comp ->
                                { session
                                    | interaction = Composing { comp | draftGuardNotice = True }
                                    , error = Just "Add or cancel your unsaved draft before finishing."
                                }

                            RejectingProposal rej ->
                                { session
                                    | interaction = RejectingProposal { rej | draftGuardNotice = True }
                                    , error = Just "Submit or cancel your rejection note before finishing."
                                }

                            _ ->
                                { session | error = Just "Add or clear your unsaved reply draft before finishing." }
                in
                ( { model | phase = Ready NotClosing revealed }
                , Cmd.none
                )

            else
                let
                    finishPrompt =
                        Prompt.buildFinishPrompt session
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
                    ( nextSession, cmd ) =
                        updateSession sessionMsg session

                    nextCloseFlow =
                        if nextSession.turnState /= Idle then
                            NotClosing

                        else
                            closeFlow
                in
                ( { model | phase = Ready nextCloseFlow nextSession }, cmd )

        _ ->
            ( model, Cmd.none )


updateSession : SessionMsg -> SessionModel -> ( SessionModel, Cmd Msg )
updateSession msg session =
    case msg of
        DragStart chunkId side lineNum shiftKey ->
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

        DragEnter chunkId side lineNum ->
            ( Session.updateDrag chunkId side lineNum session
            , Cmd.none
            )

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

        OpenChunkComment chunkId ->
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

        ToggleChunk chunkId ->
            let
                updated =
                    Session.toggleChunk chunkId session
                        |> clearStorageCorrupt
            in
            ( updated, persistSession updated )

        ToggleThread threadId ->
            let
                updated =
                    Session.toggleThread threadId session
                        |> clearStorageCorrupt
            in
            ( updated, persistSession updated )

        ToggleResolveThread threadId ->
            let
                updated =
                    Session.toggleResolveThread threadId session
                        |> clearStorageCorrupt
            in
            ( updated, persistSession updated )

        UpdateComposerDraft textValue ->
            ( Session.setComposerDraft textValue session
            , Cmd.none
            )

        CancelComposer ->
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

        FinishCloseComposer token ->
            ( Session.finishCloseComposer token session
            , Cmd.none
            )

        SubmitComposer ->
            let
                ( nextSession, didSubmit ) =
                    Session.submitComposer session
            in
            if didSubmit then
                let
                    cleaned =
                        clearStorageCorrupt nextSession
                in
                ( cleaned, persistSession cleaned )

            else
                ( nextSession, Cmd.none )

        UpdateReplyDraft threadId textValue ->
            let
                updated =
                    Session.updateReplyDraft threadId textValue session
                        |> clearStorageCorrupt
            in
            ( updated, persistSession updated )

        SubmitReply threadId ->
            let
                ( nextSession, didAdd ) =
                    Session.addReply threadId session
            in
            if didAdd then
                let
                    cleaned =
                        clearStorageCorrupt nextSession
                in
                ( cleaned, persistSession cleaned )

            else
                ( nextSession, Cmd.none )

        SubmitComposerAndSend ->
            let
                ( afterSubmit, didSubmit ) =
                    Session.submitComposer session

                nextBase =
                    if didSubmit then
                        clearStorageCorrupt afterSubmit

                    else
                        afterSubmit

                ( finalSession, turnCmd ) =
                    startAgentTurn nextBase
            in
            ( finalSession
            , if didSubmit then
                Cmd.batch [ persistSession nextBase, turnCmd ]

              else
                turnCmd
            )

        SubmitReplyAndSend threadId ->
            let
                ( afterReply, didAdd ) =
                    Session.addReply threadId session

                nextBase =
                    if didAdd then
                        clearStorageCorrupt afterReply

                    else
                        afterReply

                ( finalSession, turnCmd ) =
                    startAgentTurn nextBase
            in
            ( finalSession
            , if didAdd then
                Cmd.batch [ persistSession nextBase, turnCmd ]

              else
                turnCmd
            )

        AcceptProposal threadId msgId ->
            case Session.acceptProposal threadId msgId session of
                Ok ( nextSession, updatedChunk ) ->
                    let
                        cleaned =
                            clearStorageCorrupt nextSession
                    in
                    ( cleaned
                    , Cmd.batch
                        [ persistSession cleaned
                        , requestHighlights (Codec.encodeHighlightJobs [ updatedChunk ])
                        ]
                    )

                Err errMsg ->
                    ( { session | error = Just errMsg }, Cmd.none )

        StartRejectProposal threadId msgId ->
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

        UpdateRejectReason textValue ->
            ( Session.setRejectReason textValue session
            , Cmd.none
            )

        CancelRejectProposal ->
            ( Session.cancelRejectProposal session
            , Cmd.none
            )

        SubmitRejectProposal ->
            let
                ( nextSession, didSubmit ) =
                    Session.submitRejectProposal session
            in
            if didSubmit then
                let
                    cleaned =
                        clearStorageCorrupt nextSession
                in
                ( cleaned, persistSession cleaned )

            else
                ( nextSession, Cmd.none )

        SubmitRejectProposalAndSend ->
            let
                ( afterReject, didSubmit ) =
                    Session.submitRejectProposal session

                nextBase =
                    if didSubmit then
                        clearStorageCorrupt afterReject

                    else
                        afterReject

                ( finalSession, turnCmd ) =
                    startAgentTurn nextBase
            in
            ( finalSession
            , if didSubmit then
                Cmd.batch [ persistSession nextBase, turnCmd ]

              else
                turnCmd
            )

        RequestProposalFix threadId msgId ->
            let
                ( nextSession, didAdd ) =
                    Session.requestProposalFix threadId msgId session
            in
            if didAdd then
                let
                    cleaned =
                        clearStorageCorrupt nextSession
                in
                ( cleaned, persistSession cleaned )

            else
                ( nextSession, Cmd.none )

        TriggerAgentTurn ->
            startAgentTurn session

        AgentTurnPosted (Ok ()) ->
            let
                confirmed =
                    Session.confirmTurnSent session
                        |> clearStorageCorrupt
            in
            ( confirmed, persistSession confirmed )

        AgentTurnPosted (Err err) ->
            ( Session.failTurnPost (httpErrorToString err) session
            , Cmd.none
            )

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

                ( nextSession, shouldPersist ) =
                    Session.handleStatusPoll turnId mapped session
            in
            ( nextSession
            , if shouldPersist then
                persistSession (clearStorageCorrupt nextSession)

              else
                Cmd.none
            )

        DismissError ->
            ( { session | error = Nothing }, Cmd.none )


startAgentTurn : SessionModel -> ( SessionModel, Cmd Msg )
startAgentTurn session =
    let
        turnPayload =
            Prompt.buildTurnPayload session
    in
    if List.isEmpty turnPayload.threadIds || session.turnState /= Idle then
        ( session, Cmd.none )

    else
        ( Session.markTurnSending turnPayload.pendingByThread session
        , postAgentTurn turnPayload
        )


clearStorageCorrupt : SessionModel -> SessionModel
clearStorageCorrupt session =
    { session | storageCorrupt = False }


persistSession : SessionModel -> Cmd Msg
persistSession session =
    saveState
        { sessionId = session.sessionId
        , payload = Codec.encodePersistedState session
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


postAgentTurn : Prompt.TurnPayload -> Cmd Msg
postAgentTurn turnPayload =
    Http.post
        { url = "/api/agent-turn"
        , body =
            Http.jsonBody
                (Encode.object
                    [ ( "prompt", Encode.string turnPayload.prompt )
                    , ( "threadIds", Encode.list Encode.string turnPayload.threadIds )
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


viewHandlers : View.Handlers Msg
viewHandlers =
    { onDragStart = \cid side line shift -> ForSession (DragStart cid side line shift)
    , onDragEnter = \cid side line -> ForSession (DragEnter cid side line)
    , onToggleChunk = ForSession << ToggleChunk
    , onOpenChunkComment = ForSession << OpenChunkComment
    , onUpdateComposerDraft = ForSession << UpdateComposerDraft
    , onSubmitComposer = ForSession SubmitComposer
    , onSubmitComposerAndSend = ForSession SubmitComposerAndSend
    , onCancelComposer = ForSession CancelComposer
    , onToggleThread = ForSession << ToggleThread
    , onToggleResolveThread = ForSession << ToggleResolveThread
    , onUpdateReplyDraft = \tid val -> ForSession (UpdateReplyDraft tid val)
    , onSubmitReply = ForSession << SubmitReply
    , onSubmitReplyAndSend = ForSession << SubmitReplyAndSend
    , onAcceptProposal = \tid mid -> ForSession (AcceptProposal tid mid)
    , onStartRejectProposal = \tid mid -> ForSession (StartRejectProposal tid mid)
    , onUpdateRejectReason = ForSession << UpdateRejectReason
    , onSubmitRejectProposal = ForSession SubmitRejectProposal
    , onSubmitRejectProposalAndSend = ForSession SubmitRejectProposalAndSend
    , onCancelRejectProposal = ForSession CancelRejectProposal
    , onRequestProposalFix = \tid mid -> ForSession (RequestProposalFix tid mid)
    , onToggleTheme = ToggleTheme
    , onDismissError = ForSession DismissError
    }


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
                        (List.indexedMap (View.viewChunk viewHandlers session) session.chunks)
                    ]
                ]
            }
