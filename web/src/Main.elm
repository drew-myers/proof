port module Main exposing (main)

import Browser
import Browser.Dom as Dom
import Browser.Events
import Codec.Storage as StorageCodec
import Codec.Wire as WireCodec
import Html exposing (div, main_, text)
import Html.Attributes exposing (class, classList)
import Http
import Json.Decode as Decode
import Json.Encode as Encode
import Process
import Prompt
import Session
import Session.Composer as Composer
import Session.Editor as Editor
import Session.Model
    exposing
        ( InitPayload
        , Interaction(..)
        , PersistedState
        , SessionModel
        , StatusPayload
        , TurnState(..)
        , countPendingMessages
        , hasEditedChunks
        , hasUnsavedDrafts
        , hasUserActivity
        , isEditingChunk
        )
import Session.Proposals as Proposals
import Session.Turn as Turn
import Task
import Time
import View
import View.Msg as ViewMsg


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


port loadHelixEditor : () -> Cmd msg


port systemThemeChanged : (Bool -> msg) -> Sub msg



-- MODEL


type CloseFlow
    = NotClosing
    | ConfirmingDiscard
    | SubmittingFinish
    | SubmittingDiscard


type alias ReadyState =
    { closeFlow : CloseFlow
    , idlePollInFlight : Bool
    }


type Phase
    = Loading { saved : Maybe PersistedState, storageCorrupt : Bool }
    | LoadFailed String
    | Ready ReadyState SessionModel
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
            case StorageCodec.decodePersistedState savedRaw of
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
    = FromView ViewMsg.Msg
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
    | IdlePollTick Time.Posix
    | IdleStatusPolled (Result Http.Error StatusPayload)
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
            ( { model | phase = Ready { closeFlow = NotClosing, idlePollInFlight = False } session }
            , Cmd.batch
                [ persistCmd
                , requestHighlights (WireCodec.encodeHighlightJobs session.chunks)
                ]
            )

        ( InitLoaded (Err err), Loading _ ) ->
            ( { model | phase = LoadFailed (httpErrorToString err) }
            , Cmd.none
            )

        ( HighlightsReceived rawValue, Ready ready session ) ->
            case WireCodec.decodeHighlights rawValue of
                Ok results ->
                    ( { model | phase = Ready ready (Session.applyHighlights results session) }
                    , Cmd.none
                    )

                Err _ ->
                    ( model, Cmd.none )

        ( ClickFinish, Ready ready session ) ->
            if session.turnState /= Idle || isSubmittingClose ready.closeFlow then
                ( model, Cmd.none )

            else if isEditingChunk session.interaction || hasUnsavedDrafts session then
                ( { model | phase = Ready { ready | closeFlow = NotClosing } (Composer.revealActiveDraftGuard session) }
                , Cmd.none
                )

            else
                let
                    finishPrompt =
                        Prompt.formatFinishPrompt session
                in
                ( { model | phase = Ready { ready | closeFlow = SubmittingFinish } { session | error = Nothing } }
                , postFinish finishPrompt
                )

        ( FinishPosted (Ok ()), Ready _ session ) ->
            ( { model | phase = Finished { title = session.title, discarded = False } }
            , clearState session.sessionId
            )

        ( FinishPosted (Err err), Ready ready session ) ->
            ( { model | phase = Ready { ready | closeFlow = NotClosing } { session | error = Just ("Failed to finalize review: " ++ httpErrorToString err) } }
            , Cmd.none
            )

        ( ClickDiscard, Ready ready session ) ->
            if session.turnState /= Idle || isSubmittingClose ready.closeFlow then
                ( model, Cmd.none )

            else if not (hasUserActivity session) && not (hasUnsavedDrafts session) && not (hasEditedChunks session) && not (isEditingChunk session.interaction) then
                ( { model | phase = Ready { ready | closeFlow = SubmittingDiscard } { session | error = Nothing } }
                , postDiscard
                )

            else
                ( { model | phase = Ready { ready | closeFlow = ConfirmingDiscard } session }, Cmd.none )

        ( CancelDiscard, Ready ready session ) ->
            if ready.closeFlow == ConfirmingDiscard then
                ( { model | phase = Ready { ready | closeFlow = NotClosing } session }, Cmd.none )

            else
                ( model, Cmd.none )

        ( ConfirmDiscard, Ready ready session ) ->
            if ready.closeFlow /= ConfirmingDiscard then
                ( model, Cmd.none )

            else if session.turnState /= Idle then
                ( { model | phase = Ready { ready | closeFlow = NotClosing } session }, Cmd.none )

            else
                ( { model | phase = Ready { ready | closeFlow = SubmittingDiscard } { session | error = Nothing } }
                , postDiscard
                )

        ( DiscardPosted (Ok ()), Ready _ session ) ->
            ( { model | phase = Finished { title = session.title, discarded = True } }
            , clearState session.sessionId
            )

        ( DiscardPosted (Err err), Ready ready session ) ->
            ( { model | phase = Ready { ready | closeFlow = NotClosing } { session | error = Just ("Failed to discard session: " ++ httpErrorToString err) } }
            , Cmd.none
            )

        ( IdlePollTick _, Ready ready session ) ->
            if session.turnState == Idle && not (isSubmittingClose ready.closeFlow) && not ready.idlePollInFlight then
                ( { model | phase = Ready { ready | idlePollInFlight = True } session }
                , fetchIdleStatus session.lastAppliedSeq
                )

            else
                ( model, Cmd.none )

        ( IdleStatusPolled result, Ready ready session ) ->
            let
                nextReady =
                    { ready | idlePollInFlight = False }
            in
            case result of
                Ok payload ->
                    if session.turnState == Idle && not (isSubmittingClose ready.closeFlow) then
                        let
                            nextSession =
                                Turn.applyEvents payload.events session

                            persistCmd =
                                if Session.toPersisted nextSession /= Session.toPersisted session then
                                    persistSession nextSession

                                else
                                    Cmd.none
                        in
                        ( { model | phase = Ready nextReady nextSession }
                        , persistCmd
                        )

                    else
                        ( { model | phase = Ready nextReady session }
                        , Cmd.none
                        )

                Err _ ->
                    ( { model | phase = Ready nextReady session }
                    , Cmd.none
                    )

        ( ForSession sessionMsg, Ready ready session ) ->
            if isSubmittingClose ready.closeFlow then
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
                            ready.closeFlow
                in
                ( { model | phase = Ready { ready | closeFlow = nextCloseFlow } nextSession }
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
                    Composer.endDrag session
            in
            ( nextSession
            , if shouldFocus then
                focusComposer

              else
                Cmd.none
            )

        FinishCloseComposer token ->
            ( Composer.finishCloseComposer token session, Cmd.none )

        TriggerAgentTurn ->
            startAgentTurn session

        AgentTurnPosted (Ok ()) ->
            ( Turn.confirmTurnSent session, Cmd.none )

        AgentTurnPosted (Err err) ->
            ( Turn.failTurnPost (httpErrorToString err) session, Cmd.none )

        PollTick _ ->
            let
                ( nextSession, maybeTurnId ) =
                    Turn.beginPoll session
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
            ( Turn.handleStatusPoll turnId mapped session, Cmd.none )

        DismissError ->
            ( { session | error = Nothing }, Cmd.none )


updateViewMsg : ViewMsg.Msg -> SessionModel -> ( SessionModel, Cmd Msg )
updateViewMsg viewMsg session =
    case viewMsg of
        ViewMsg.DragStart chunkId side lineNum shiftKey ->
            let
                ( nextSession, shouldFocus ) =
                    Composer.startDrag chunkId side lineNum shiftKey session
            in
            ( nextSession
            , if shouldFocus then
                focusActiveInput nextSession

              else
                Cmd.none
            )

        ViewMsg.DragEnter chunkId side lineNum ->
            ( Composer.updateDrag chunkId side lineNum session, Cmd.none )

        ViewMsg.ToggleChunk chunkId ->
            ( Composer.toggleChunk chunkId session, Cmd.none )

        ViewMsg.OpenChunkComment chunkId ->
            let
                ( nextSession, shouldFocus ) =
                    Composer.openChunkNote chunkId session
            in
            ( nextSession
            , if shouldFocus then
                focusActiveInput nextSession

              else
                Cmd.none
            )

        ViewMsg.UpdateComposerDraft textValue ->
            ( Composer.setComposerDraft textValue session, Cmd.none )

        ViewMsg.SubmitComposer ->
            ( Composer.submitComposer session, Cmd.none )

        ViewMsg.SubmitComposerAndSend ->
            session |> Composer.submitComposer |> startAgentTurn

        ViewMsg.CancelComposer ->
            let
                ( nextSession, maybeToken ) =
                    Composer.cancelComposer session
            in
            ( nextSession
            , case maybeToken of
                Just token ->
                    Process.sleep 320 |> Task.perform (\_ -> ForSession (FinishCloseComposer token))

                Nothing ->
                    Cmd.none
            )

        ViewMsg.ToggleThread threadId ->
            ( Composer.toggleThread threadId session, Cmd.none )

        ViewMsg.ToggleResolveThread threadId ->
            ( Composer.toggleResolveThread threadId session, Cmd.none )

        ViewMsg.UpdateReplyDraft threadId textValue ->
            ( Composer.updateReplyDraft threadId textValue session, Cmd.none )

        ViewMsg.SubmitReply threadId ->
            ( Composer.addReply threadId session, Cmd.none )

        ViewMsg.SubmitReplyAndSend threadId ->
            session |> Composer.addReply threadId |> startAgentTurn

        ViewMsg.AcceptProposal threadId msgId ->
            case Proposals.acceptProposal threadId msgId session of
                Ok ( nextSession, updatedChunk ) ->
                    ( nextSession
                    , requestHighlights (WireCodec.encodeHighlightJobs [ updatedChunk ])
                    )

                Err errMsg ->
                    ( { session | error = Just errMsg }, Cmd.none )

        ViewMsg.StartRejectProposal threadId msgId ->
            let
                ( nextSession, shouldFocus ) =
                    Proposals.startRejectProposal threadId msgId session
            in
            ( nextSession
            , if shouldFocus then
                focusActiveInput nextSession

              else
                Cmd.none
            )

        ViewMsg.UpdateRejectReason textValue ->
            ( Proposals.setRejectReason textValue session, Cmd.none )

        ViewMsg.SubmitRejectProposal ->
            ( Proposals.submitRejectProposal session, Cmd.none )

        ViewMsg.SubmitRejectProposalAndSend ->
            session |> Proposals.submitRejectProposal |> startAgentTurn

        ViewMsg.CancelRejectProposal ->
            ( Proposals.cancelRejectProposal session, Cmd.none )

        ViewMsg.DismissProposal threadId msgId ->
            ( Proposals.dismissProposal threadId msgId session, Cmd.none )

        ViewMsg.RequestProposalFix threadId msgId ->
            ( Proposals.requestProposalFix threadId msgId session, Cmd.none )

        ViewMsg.StartEditChunk chunkId ->
            let
                ( nextSession, didOpen ) =
                    Editor.startEditChunk chunkId session
            in
            ( nextSession
            , if didOpen then
                loadHelixEditor ()

              else
                Cmd.none
            )

        ViewMsg.SetEditDirty chunkId dirty ->
            ( Editor.setEditDirty chunkId dirty session, Cmd.none )

        ViewMsg.CancelEditChunk chunkId ->
            ( Editor.cancelEditChunk chunkId session, Cmd.none )

        ViewMsg.CommitEditChunk chunkId rawText ->
            case Editor.commitEditChunk chunkId rawText session of
                Ok ( nextSession, Just updatedChunk ) ->
                    ( nextSession
                    , requestHighlights (WireCodec.encodeHighlightJobs [ updatedChunk ])
                    )

                Ok ( nextSession, Nothing ) ->
                    ( nextSession, Cmd.none )

                Err errMsg ->
                    ( { session | error = Just errMsg }, Cmd.none )


startAgentTurn : SessionModel -> ( SessionModel, Cmd Msg )
startAgentTurn session =
    case Turn.prepareTurn session of
        Nothing ->
            ( session, Cmd.none )

        Just prepared ->
            let
                prompt =
                    Prompt.formatTurnPrompt session prepared
            in
            ( Turn.markTurnSending prepared session
            , postAgentTurn prompt prepared.threadIds
            )


persistSession : SessionModel -> Cmd Msg
persistSession session =
    saveState
        { sessionId = session.sessionId
        , payload = StorageCodec.encodePersistedState (Session.toPersisted session)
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
        Ready ready session ->
            let
                pollSub =
                    case session.turnState of
                        Polling _ ->
                            Time.every 600 (ForSession << PollTick)

                        Idle ->
                            if isSubmittingClose ready.closeFlow || ready.idlePollInFlight then
                                Sub.none

                            else
                                Time.every 2500 IdlePollTick

                        Sending _ ->
                            Sub.none

                dragSub =
                    case session.interaction of
                        Dragging _ ->
                            Browser.Events.onMouseUp (Decode.succeed (ForSession DragEnd))

                        _ ->
                            Sub.none

                shortcutSub =
                    if isSubmittingClose ready.closeFlow || session.turnState /= Idle || isEditingChunk session.interaction then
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
        , expect = Http.expectJson InitLoaded WireCodec.initPayloadDecoder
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
        , expect = Http.expectJson (ForSession << StatusPolled turnId) WireCodec.statusPayloadDecoder
        }


fetchIdleStatus : Int -> Cmd Msg
fetchIdleStatus afterSeq =
    Http.get
        { url = "/api/status?after=" ++ String.fromInt afterSeq
        , expect = Http.expectJson IdleStatusPolled WireCodec.statusPayloadDecoder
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

        Ready ready session ->
            let
                isDragging =
                    case session.interaction of
                        Dragging _ ->
                            True

                        _ ->
                            False
            in
            { title = session.title
            , body =
                [ div [ class "shell", classList [ ( "dragging-lines", isDragging ) ] ]
                    [ View.viewTopbar
                        { title = session.title
                        , isDark = model.isDark
                        , pendingCount = countPendingMessages session.threads
                        , turnBusy = session.turnState /= Idle
                        , isEditing = isEditingChunk session.interaction
                        , isClosing = isSubmittingClose ready.closeFlow
                        , confirmingDiscard = ready.closeFlow == ConfirmingDiscard
                        , submittingFinish = ready.closeFlow == SubmittingFinish
                        , submittingDiscard = ready.closeFlow == SubmittingDiscard
                        , onToggleTheme = ToggleTheme
                        , onClickDiscard = ClickDiscard
                        , onCancelDiscard = CancelDiscard
                        , onConfirmDiscard = ConfirmDiscard
                        , onClickFinish = ClickFinish
                        , onTriggerAgentTurn = ForSession TriggerAgentTurn
                        }
                    , View.viewBanners (ForSession DismissError) session
                    , main_ [ class "content" ]
                        (List.indexedMap
                            (\idx chunk -> Html.map (ForSession << FromView) (View.viewChunk session idx chunk))
                            session.chunks
                        )
                    ]
                ]
            }
