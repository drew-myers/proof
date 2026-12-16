port module Main exposing (main)

import Array
import Browser
import Browser.Dom as Dom
import Browser.Events
import Codec
import Dict
import Diff exposing (DiffLine(..), Side(..))
import Html exposing (Html, a, button, code, col, colgroup, div, h1, header, main_, pre, section, span, table, td, text, textarea, tr)
import Html.Attributes exposing (class, classList, colspan, disabled, href, id, placeholder, rel, rows, tabindex, target, title, type_, value)
import Html.Events exposing (custom, onClick, onInput, onMouseEnter, preventDefaultOn)
import Html.Keyed as Keyed
import Html.Lazy as Lazy
import Http
import Json.Decode as Decode
import Json.Encode as Encode
import Markdown.Parser
import Markdown.Renderer
import Process
import Prompt
import Session
    exposing
        ( Anchor(..)
        , Chunk
        , ChunkHighlights
        , InitPayload
        , Interaction(..)
        , Message(..)
        , PersistedState
        , SessionModel
        , StatusPayload
        , SyntaxToken
        , Thread
        , TurnState(..)
        )
import Set
import Svg
import Svg.Attributes as SvgAttr
import Task
import Time


main : Program Encode.Value Model Msg
main =
    Browser.document
        { init = init
        , update = update
        , subscriptions = subscriptions
        , view = view
        }



-- PORT (single outbound localStorage write port)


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


type Msg
    = InitLoaded (Result Http.Error InitPayload)
    | HighlightsReceived Encode.Value
    | DragStart String Side Int Bool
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
    | TriggerAgentTurn
    | AgentTurnPosted (Result Http.Error ())
    | PollTick Time.Posix
    | StatusPolled (Result Http.Error StatusPayload)
    | ClickFinish
    | FinishPosted (Result Http.Error ())
    | ClickDiscard
    | CancelDiscard
    | ConfirmDiscard
    | DiscardPosted (Result Http.Error ())
    | ToggleTheme
    | SystemThemeChanged Bool
    | DismissError
    | NoOp



-- UPDATE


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

        ( _, Loading _ ) ->
            ( model, Cmd.none )

        ( _, LoadFailed _ ) ->
            ( model, Cmd.none )

        ( _, Finished _ ) ->
            ( model, Cmd.none )

        ( ClickFinish, Ready closeFlow session ) ->
            if session.turnState /= Idle || closeFlow == SubmittingFinish || closeFlow == SubmittingDiscard then
                ( model, Cmd.none )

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
            if session.turnState /= Idle || closeFlow == SubmittingFinish || closeFlow == SubmittingDiscard then
                ( model, Cmd.none )

            else if List.isEmpty session.threads then
                ( { model | phase = Ready SubmittingDiscard { session | error = Nothing } }
                , postDiscard
                )

            else
                ( { model | phase = Ready ConfirmingDiscard session }, Cmd.none )

        ( CancelDiscard, Ready _ session ) ->
            ( { model | phase = Ready NotClosing session }, Cmd.none )

        ( ConfirmDiscard, Ready _ session ) ->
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

        ( _, Ready closeFlow session ) ->
            let
                ( nextSession, cmd ) =
                    updateSession msg session
            in
            ( { model | phase = Ready closeFlow nextSession }, cmd )


updateSession : Msg -> SessionModel -> ( SessionModel, Cmd Msg )
updateSession msg session =
    case msg of
        DragStart chunkId side lineNum shiftKey ->
            let
                ( nextSession, shouldFocus ) =
                    Session.startDrag chunkId side lineNum shiftKey session
            in
            ( nextSession
            , if shouldFocus then
                focusComposer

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
                focusComposer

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
                    Process.sleep 320 |> Task.perform (\_ -> FinishCloseComposer token)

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

        UpdateReplyDraft threadId textValue ->
            let
                updated =
                    Session.updateReplyDraft threadId textValue session
            in
            ( updated, Cmd.none )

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
            case session.turnState of
                Polling _ ->
                    ( session, fetchStatus session.lastAppliedSeq )

                _ ->
                    ( session, Cmd.none )

        StatusPolled result ->
            let
                mapped =
                    Result.mapError httpErrorToString result

                ( nextSession, shouldPersist ) =
                    Session.handleStatusPoll mapped session
            in
            ( nextSession
            , if shouldPersist then
                persistSession (clearStorageCorrupt nextSession)

              else
                Cmd.none
            )

        DismissError ->
            ( { session | error = Nothing }, Cmd.none )

        NoOp ->
            ( session, Cmd.none )

        InitLoaded _ ->
            ( session, Cmd.none )

        ClickFinish ->
            ( session, Cmd.none )

        FinishPosted _ ->
            ( session, Cmd.none )

        ClickDiscard ->
            ( session, Cmd.none )

        CancelDiscard ->
            ( session, Cmd.none )

        ConfirmDiscard ->
            ( session, Cmd.none )

        HighlightsReceived rawValue ->
            case Codec.decodeHighlights rawValue of
                Ok results ->
                    ( Session.applyHighlights results session, Cmd.none )

                Err _ ->
                    ( session, Cmd.none )

        DiscardPosted _ ->
            ( session, Cmd.none )

        ToggleTheme ->
            ( session, Cmd.none )

        SystemThemeChanged _ ->
            ( session, Cmd.none )


startAgentTurn : SessionModel -> ( SessionModel, Cmd Msg )
startAgentTurn session =
    let
        turnPayload =
            Prompt.buildTurnPayload session
    in
    if List.isEmpty turnPayload.threadIds || session.turnState /= Idle then
        ( session, Cmd.none )

    else
        ( Session.markTurnSending turnPayload.messageIds session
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



-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions model =
    let
        themeSub =
            systemThemeChanged SystemThemeChanged
    in
    case model.phase of
        Ready _ session ->
            let
                pollSub =
                    case session.turnState of
                        Polling _ ->
                            Time.every 600 PollTick

                        _ ->
                            Sub.none

                dragSub =
                    case session.interaction of
                        Dragging _ ->
                            Browser.Events.onMouseUp (Decode.succeed DragEnd)

                        _ ->
                            Sub.none

                shortcutSub =
                    Browser.Events.onKeyDown
                        (Decode.map4
                            (\key meta ctrl shift ->
                                if key == "Enter" && shift && (meta || ctrl) then
                                    Decode.succeed TriggerAgentTurn

                                else
                                    Decode.fail "not shortcut"
                            )
                            (Decode.field "key" Decode.string)
                            (Decode.field "metaKey" Decode.bool)
                            (Decode.field "ctrlKey" Decode.bool)
                            (Decode.field "shiftKey" Decode.bool)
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
        , expect = Http.expectWhatever AgentTurnPosted
        }


fetchStatus : Int -> Cmd Msg
fetchStatus afterSeq =
    Http.get
        { url = "/api/status?after=" ++ String.fromInt afterSeq
        , expect = Http.expectJson StatusPolled Codec.statusPayloadDecoder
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
            , body =
                [ div [ class "shell" ]
                    [ div [ class "colophon" ]
                        [ div [ class "masthead-kicker" ]
                            [ span [ class "brand" ] [ text "proof" ]
                            , span [ class "masthead-sep" ] [ text "/" ]
                            , span [ class "masthead-sub" ]
                                [ text
                                    (if info.discarded then
                                        "discarded"

                                     else
                                        "finalized"
                                    )
                                ]
                            ]
                        , h1 [ class "session-title colophon-title" ] [ text info.title ]
                        , div [ class "colophon-note" ]
                            [ text
                                (if info.discarded then
                                    "Session discarded. You may close this tab."

                                 else
                                    "Final review sent back to pi. You may close this tab."
                                )
                            ]
                        ]
                    ]
                ]
            }

        Ready closeFlow session ->
            let
                pendingCount =
                    Session.countPendingMessages session.threads

                isClosing =
                    closeFlow == SubmittingFinish || closeFlow == SubmittingDiscard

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
                                [ viewThemeToggle model.isDark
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
                                    , onClick TriggerAgentTurn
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
                    , viewBanners session
                    , main_ [ class "content" ]
                        (List.indexedMap (viewChunk session) session.chunks)
                    ]
                ]
            }


viewThemeToggle : Bool -> Html Msg
viewThemeToggle isDark =
    let
        label =
            if isDark then
                "Switch to light mode"

            else
                "Switch to dark mode"

        icon =
            if isDark then
                Svg.svg
                    [ SvgAttr.width "15"
                    , SvgAttr.height "15"
                    , SvgAttr.viewBox "0 0 24 24"
                    , SvgAttr.fill "none"
                    , SvgAttr.stroke "currentColor"
                    , SvgAttr.strokeWidth "1.75"
                    , SvgAttr.strokeLinecap "round"
                    , SvgAttr.strokeLinejoin "round"
                    ]
                    [ Svg.circle [ SvgAttr.cx "12", SvgAttr.cy "12", SvgAttr.r "4.2" ] []
                    , Svg.line [ SvgAttr.x1 "12", SvgAttr.y1 "2.5", SvgAttr.x2 "12", SvgAttr.y2 "5" ] []
                    , Svg.line [ SvgAttr.x1 "12", SvgAttr.y1 "19", SvgAttr.x2 "12", SvgAttr.y2 "21.5" ] []
                    , Svg.line [ SvgAttr.x1 "4.93", SvgAttr.y1 "4.93", SvgAttr.x2 "6.7", SvgAttr.y2 "6.7" ] []
                    , Svg.line [ SvgAttr.x1 "17.3", SvgAttr.y1 "17.3", SvgAttr.x2 "19.07", SvgAttr.y2 "19.07" ] []
                    , Svg.line [ SvgAttr.x1 "2.5", SvgAttr.y1 "12", SvgAttr.x2 "5", SvgAttr.y2 "12" ] []
                    , Svg.line [ SvgAttr.x1 "19", SvgAttr.y1 "12", SvgAttr.x2 "21.5", SvgAttr.y2 "12" ] []
                    , Svg.line [ SvgAttr.x1 "4.93", SvgAttr.y1 "19.07", SvgAttr.x2 "6.7", SvgAttr.y2 "17.3" ] []
                    , Svg.line [ SvgAttr.x1 "17.3", SvgAttr.y1 "6.7", SvgAttr.x2 "19.07", SvgAttr.y2 "4.93" ] []
                    ]

            else
                Svg.svg
                    [ SvgAttr.width "15"
                    , SvgAttr.height "15"
                    , SvgAttr.viewBox "0 0 24 24"
                    , SvgAttr.fill "none"
                    , SvgAttr.stroke "currentColor"
                    , SvgAttr.strokeWidth "1.75"
                    , SvgAttr.strokeLinecap "round"
                    , SvgAttr.strokeLinejoin "round"
                    ]
                    [ Svg.path [ SvgAttr.d "M20.5 14.5A8.5 8.5 0 1 1 9.5 3.5a6.8 6.8 0 0 0 11 11z" ] [] ]
    in
    button
        [ type_ "button"
        , class "btn btn-theme"
        , title label
        , Html.Attributes.attribute "aria-label" label
        , onClick ToggleTheme
        ]
        [ icon ]


viewBanners : SessionModel -> Html Msg
viewBanners session =
    case session.error of
        Just err ->
            div [ class "banners" ]
                [ div [ class "banner banner-error" ]
                    [ span [] [ text err ]
                    , button [ type_ "button", class "banner-close", onClick DismissError ] [ text "x" ]
                    ]
                ]

        Nothing ->
            text ""


type alias ActiveComposerView =
    { chunkId : String
    , anchor : Anchor
    , draft : String
    , closing : Bool
    , draftGuardNotice : Bool
    }


activeComposer : Interaction -> Maybe ActiveComposerView
activeComposer interaction =
    case interaction of
        Composing comp ->
            Just
                { chunkId = comp.chunkId
                , anchor = comp.anchor
                , draft = comp.draft
                , closing = False
                , draftGuardNotice = comp.draftGuardNotice
                }

        ClosingComposer closing ->
            Just
                { chunkId = closing.chunkId
                , anchor = closing.anchor
                , draft = closing.draft
                , closing = True
                , draftGuardNotice = False
                }

        _ ->
            Nothing


viewChunk : SessionModel -> Int -> Chunk -> Html Msg
viewChunk session index chunk =
    let
        isCollapsed =
            Set.member chunk.id session.collapsedChunks

        isDiff =
            Session.isChunkDiff chunk

        modeLabel =
            if isDiff then
                "diff"

            else
                "new"

        folioNum =
            String.fromInt (index + 1)

        indexed =
            Session.indexThreadsForChunk chunk.id session.threads

        allChunkThreads =
            List.filter (\t -> t.chunkId == chunk.id) session.threads

        queuedCount =
            Session.countPendingMessages allChunkThreads

        maybeComposer =
            activeComposer session.interaction

        maybeChunkComposer =
            case maybeComposer of
                Just comp ->
                    if comp.chunkId == chunk.id && comp.anchor == ChunkAnchor then
                        Just comp

                    else
                        Nothing

                Nothing ->
                    Nothing

        chunkMeta =
            let
                lineCount =
                    List.length chunk.lines

                lineCountText =
                    String.fromInt lineCount
                        ++ (if lineCount == 1 then
                                " line"

                            else
                                " lines"
                           )

                threadCount =
                    List.length allChunkThreads

                notesPart =
                    if threadCount == 0 then
                        []

                    else
                        [ span [ class "thread-dot" ] [ text "·" ]
                        , span []
                            [ text
                                (String.fromInt threadCount
                                    ++ (if threadCount == 1 then
                                            " note"

                                        else
                                            " notes"
                                       )
                                )
                            ]
                        ]

                queuedPart =
                    if queuedCount == 0 then
                        []

                    else
                        [ span [ class "thread-dot" ] [ text "·" ]
                        , span [ class "pending-badge" ] [ text (String.fromInt queuedCount ++ " queued") ]
                        ]
            in
            div [ class "chunk-meta" ]
                ([ span [] [ text lineCountText ] ] ++ notesPart ++ queuedPart)

        topDrawer =
            if List.isEmpty indexed.chunkThreads && maybeChunkComposer == Nothing then
                text ""

            else
                let
                    topClosing =
                        List.isEmpty indexed.chunkThreads
                            && (maybeChunkComposer |> Maybe.map .closing |> Maybe.withDefault False)
                in
                div
                    [ class "thread-drawer thread-drawer-top"
                    , classList [ ( "thread-drawer-closing", topClosing ) ]
                    ]
                    [ div [ class "thread-drawer-inner" ]
                        [ div [ class "chunk-top-threads" ]
                            (List.map (viewThread session) indexed.chunkThreads
                                ++ (case maybeChunkComposer of
                                        Just comp ->
                                            [ viewComposer (not (List.isEmpty indexed.chunkThreads)) comp ]

                                        Nothing ->
                                            []
                                   )
                            )
                        ]
                    ]
    in
    section [ class ("chunk-card chunk-" ++ modeLabel), classList [ ( "chunk-collapsed", isCollapsed ) ] ]
        [ div [ class "chunk-header" ]
            [ button
                [ type_ "button"
                , class "chunk-toggle"
                , onClick (ToggleChunk chunk.id)
                , title
                    (if isCollapsed then
                        "Expand section"

                     else
                        "Collapse section"
                    )
                ]
                [ span [ class "chunk-chevron" ] []
                , span [ class "chunk-folio" ] [ text folioNum ]
                , span [ class "chunk-title" ] [ text chunk.title ]
                , span [ class ("mode-badge mode-" ++ modeLabel) ] [ text modeLabel ]
                ]
            , div [ class "chunk-header-right" ]
                [ chunkMeta
                , div [ class "chunk-action-slot" ]
                    [ div [ class "chunk-action-slot-inner" ]
                        [ button
                            [ type_ "button"
                            , class "btn btn-subtle chunk-action-btn"
                            , tabindex
                                (if isCollapsed then
                                    -1

                                 else
                                    0
                                )
                            , onClick (OpenChunkComment chunk.id)
                            ]
                            [ text "+ Note on chunk" ]
                        ]
                    ]
                ]
            ]
        , div [ class "chunk-drawer" ]
            [ div [ class "chunk-drawer-inner" ]
                [ topDrawer
                , div [ class "diff-scroll" ]
                    [ table [ class ("diff-table diff-table-" ++ modeLabel) ]
                        [ colgroup []
                            (if isDiff then
                                [ col [ class "col-num" ] []
                                , col [ class "col-num" ] []
                                , col [ class "col-marker" ] []
                                , col [ class "col-code" ] []
                                ]

                             else
                                [ col [ class "col-num" ] []
                                , col [ class "col-marker" ] []
                                , col [ class "col-code" ] []
                                ]
                            )
                        , Keyed.node "tbody"
                            []
                            (List.concatMap
                                (viewDiffRow session chunk isDiff indexed.byRow (Dict.get chunk.id session.highlights) maybeComposer)
                                chunk.lines
                            )
                        ]
                    ]
                ]
            ]
        ]


sideKey : Side -> String
sideKey side =
    case side of
        OldSide ->
            "old"

        NewSide ->
            "new"


composerEndingAt : Maybe ActiveComposerView -> String -> ( Side, Int ) -> Maybe ActiveComposerView
composerEndingAt maybeComposer chunkId ( side, lineNum ) =
    case maybeComposer of
        Just comp ->
            if comp.chunkId == chunkId then
                case comp.anchor of
                    LineAnchor info ->
                        if info.side == side && info.endLine == lineNum then
                            Just comp

                        else
                            Nothing

                    ChunkAnchor ->
                        Nothing

            else
                Nothing

        Nothing ->
            Nothing


viewDiffRow :
    SessionModel
    -> Chunk
    -> Bool
    -> Dict.Dict ( String, Int ) (List Thread)
    -> Maybe ChunkHighlights
    -> Maybe ActiveComposerView
    -> DiffLine
    -> List ( String, Html Msg )
viewDiffRow session chunk isDiff threadsByRow maybeHighlights maybeComposer line =
    let
        ( side, lineNum ) =
            Diff.lineAnchor line

        rowKey =
            sideKey side ++ "-" ++ String.fromInt lineNum

        selected =
            Session.isRowSelected session.interaction chunk.id ( side, lineNum )

        rowInfo =
            case line of
                Context oldN newN txt ->
                    { rowClass = "diff-row diff-context"
                    , marker = " "
                    , oldNumText = String.fromInt oldN
                    , newNumText = String.fromInt newN
                    , codeText = txt
                    }

                Removed oldN txt ->
                    { rowClass = "diff-row diff-removed"
                    , marker = "-"
                    , oldNumText = String.fromInt oldN
                    , newNumText = ""
                    , codeText = txt
                    }

                Added newN txt ->
                    { rowClass = "diff-row diff-added"
                    , marker = "+"
                    , oldNumText = ""
                    , newNumText = String.fromInt newN
                    , codeText = txt
                    }

        gutterAttrs =
            [ onMouseDownLine (DragStart chunk.id side lineNum)
            , title "Click or drag to comment"
            ]

        oldNumCell =
            if isDiff then
                td ([ class "line-num line-num-old" ] ++ gutterAttrs) [ text rowInfo.oldNumText ]

            else
                text ""

        newNumCell =
            td ([ class "line-num line-num-new" ] ++ gutterAttrs) [ text rowInfo.newNumText ]

        colSpanCount =
            if isDiff then
                4

            else
                3

        maybeTokens =
            case maybeHighlights of
                Just hl ->
                    case line of
                        Removed oldN _ ->
                            Array.get (oldN - 1) hl.oldLines

                        Context _ newN _ ->
                            Array.get (newN - 1) hl.newLines

                        Added newN _ ->
                            Array.get (newN - 1) hl.newLines

                Nothing ->
                    Nothing

        codeRow =
            ( "code-" ++ rowKey
            , tr
                [ class rowInfo.rowClass
                , classList [ ( "diff-selected", selected ) ]
                , onMouseEnter (DragEnter chunk.id side lineNum)
                ]
                [ oldNumCell
                , newNumCell
                , td [ class "line-marker" ] [ text rowInfo.marker ]
                , td [ class "line-code" ]
                    [ Lazy.lazy2 viewCodeCell maybeTokens rowInfo.codeText ]
                ]
            )

        anchoredThreads =
            Dict.get ( sideKey side, lineNum ) threadsByRow |> Maybe.withDefault []

        maybeInlineComposer =
            composerEndingAt maybeComposer chunk.id ( side, lineNum )

        inlineWidgets =
            List.map (viewThread session) anchoredThreads
                ++ (case maybeInlineComposer of
                        Just comp ->
                            [ viewComposer (not (List.isEmpty anchoredThreads)) comp ]

                        Nothing ->
                            []
                   )

        drawerClosing =
            List.isEmpty anchoredThreads
                && (maybeInlineComposer |> Maybe.map .closing |> Maybe.withDefault False)
    in
    if List.isEmpty inlineWidgets then
        [ codeRow ]

    else
        [ codeRow
        , ( "widgets-" ++ rowKey
          , tr [ class "inline-widget-row" ]
                [ td [ colspan colSpanCount, class "inline-widget-cell" ]
                    [ div
                        [ class "thread-drawer"
                        , classList [ ( "thread-drawer-closing", drawerClosing ) ]
                        ]
                        [ div [ class "thread-drawer-inner" ]
                            [ div [ class "inline-drawer-body" ] inlineWidgets ]
                        ]
                    ]
                ]
          )
        ]


viewCodeCell : Maybe (List SyntaxToken) -> String -> Html msg
viewCodeCell maybeTokens fallbackText =
    let
        content =
            case maybeTokens of
                Just tokens ->
                    if List.isEmpty tokens then
                        [ text "" ]

                    else
                        List.map
                            (\tok ->
                                if String.isEmpty tok.cls then
                                    text tok.text

                                else
                                    span [ class tok.cls ] [ text tok.text ]
                            )
                            tokens

                Nothing ->
                    [ text fallbackText ]
    in
    pre [ class "code-pre" ] [ code [] content ]


viewComposer : Bool -> ActiveComposerView -> Html Msg
viewComposer hasSiblings comp =
    let
        card =
            div [ class "thread-card composer-card" ]
                [ div [ class "thread-header" ]
                    [ div [ class "thread-header-left" ]
                        [ span [ class "pilcrow" ] [ text "¶" ]
                        , span [ class "thread-anchor-badge" ] [ text ("New note on " ++ Prompt.formatAnchorLabel comp.anchor) ]
                        ]
                    , if comp.draftGuardNotice then
                        span [ class "pending-badge" ] [ text "finish or cancel this note first" ]

                      else
                        text ""
                    ]
                , textarea
                    [ id "composer-input"
                    , class "comment-input"
                    , rows 3
                    , placeholder "Write a note... (Cmd/Ctrl+Enter to add, Esc to cancel)"
                    , value comp.draft
                    , onInput UpdateComposerDraft
                    , onComposerKey SubmitComposer SubmitComposerAndSend CancelComposer
                    ]
                    []
                , div [ class "composer-actions" ]
                    [ button [ type_ "button", class "btn btn-subtle", onClick CancelComposer ] [ text "Cancel" ]
                    , button
                        [ type_ "button"
                        , class "btn btn-secondary"
                        , disabled (comp.closing || String.isEmpty (String.trim comp.draft))
                        , onClick SubmitComposer
                        ]
                        [ text "Add Note" ]
                    ]
                ]
    in
    if hasSiblings then
        div
            [ class "composer-subdrawer"
            , classList [ ( "thread-drawer-closing", comp.closing ) ]
            ]
            [ div [ class "thread-drawer-inner" ] [ card ] ]

    else
        card


viewThread : SessionModel -> Thread -> Html Msg
viewThread session thread =
    let
        isCollapsed =
            Set.member thread.id session.collapsedThreads

        replyDraft =
            Dict.get thread.id session.replyDrafts |> Maybe.withDefault ""

        hasPending =
            Session.hasUnsentUserMessage thread

        msgCount =
            List.length thread.messages

        msgCountText =
            String.fromInt msgCount
                ++ (if msgCount == 1 then
                        " note"

                    else
                        " notes"
                   )

        resolveLabel =
            if thread.resolved then
                "Reopen"

            else
                "Resolve"
    in
    div
        [ class "thread-card"
        , classList
            [ ( "thread-collapsed", isCollapsed )
            , ( "thread-resolved", thread.resolved )
            ]
        ]
        [ div [ class "thread-header" ]
            [ button
                [ type_ "button"
                , class "thread-toggle"
                , onClick (ToggleThread thread.id)
                , title
                    (if isCollapsed then
                        "Expand thread"

                     else
                        "Collapse thread"
                    )
                ]
                [ span [ class "thread-chevron" ] []
                , span [ class "pilcrow" ] [ text "¶" ]
                , span [ class "thread-id" ] [ text thread.id ]
                , span [ class "thread-dot" ] [ text "·" ]
                , span [ class "thread-anchor-badge" ] [ text (Prompt.formatAnchorLabel thread.anchor) ]
                , if thread.resolved then
                    span [ class "resolved-badge" ] [ text "resolved" ]

                  else
                    text ""
                ]
            , div [ class "thread-header-right" ]
                [ span [ class "thread-meta" ]
                    ([ span [] [ text msgCountText ] ]
                        ++ (if hasPending then
                                [ span [ class "thread-dot" ] [ text "·" ]
                                , span [ class "pending-badge" ] [ text "queued" ]
                                ]

                            else
                                []
                           )
                    )
                , button
                    [ type_ "button"
                    , class "btn btn-subtle thread-resolve-btn"
                    , onClick (ToggleResolveThread thread.id)
                    ]
                    [ text resolveLabel ]
                ]
            ]
        , div [ class "thread-body-drawer" ]
            [ div [ class "thread-body-drawer-inner" ]
                [ div [ class "thread-body-content" ]
                    [ Keyed.node "div"
                        [ class "thread-messages" ]
                        (List.map (\m -> ( Session.messageId m, viewMessage m )) thread.messages)
                    , div [ class "reply-box" ]
                        [ textarea
                            [ class "comment-input"
                            , rows 2
                            , placeholder "Reply... (Cmd/Ctrl+Enter to add)"
                            , value replyDraft
                            , onInput (UpdateReplyDraft thread.id)
                            , onReplyKey (SubmitReply thread.id) (SubmitReplyAndSend thread.id)
                            ]
                            []
                        , div [ class "composer-actions" ]
                            [ button
                                [ type_ "button"
                                , class "btn btn-secondary"
                                , disabled (String.isEmpty (String.trim replyDraft))
                                , onClick (SubmitReply thread.id)
                                ]
                                [ text "Reply" ]
                            ]
                        ]
                    ]
                ]
            ]
        ]


viewMessage : Message -> Html Msg
viewMessage message =
    let
        msgInfo =
            case message of
                UserMessage rec ->
                    { authorClass = "author-user", authorLabel = "You", body = rec.body, showQueued = not rec.sent }

                AgentMessage rec ->
                    { authorClass = "author-agent", authorLabel = "Agent", body = rec.body, showQueued = False }
    in
    div [ class "message-entry" ]
        [ div [ class "message-entry-inner" ]
            [ div [ class ("thread-message " ++ msgInfo.authorClass) ]
                [ div [ class "message-meta" ]
                    [ span [ class "message-author" ] [ text msgInfo.authorLabel ]
                    , if msgInfo.showQueued then
                        span [ class "unsent-dot" ] [ text "queued for agent turn" ]

                      else
                        text ""
                    ]
                , Lazy.lazy viewMarkdownBody msgInfo.body
                ]
            ]
        ]


viewMarkdownBody : String -> Html Msg
viewMarkdownBody body =
    let
        defaultRenderer =
            Markdown.Renderer.defaultHtmlRenderer

        renderer =
            { defaultRenderer
                | link =
                    \{ title, destination } children ->
                        let
                            titleAttr =
                                case title of
                                    Just t ->
                                        [ Html.Attributes.title t ]

                                    Nothing ->
                                        []
                        in
                        a ([ href destination, target "_blank", rel "noopener noreferrer" ] ++ titleAttr) children
            }

        rendered =
            case
                body
                    |> Markdown.Parser.parse
                    |> Result.mapError (\_ -> "parse error")
                    |> Result.andThen (Markdown.Renderer.render renderer)
            of
                Ok nodes ->
                    nodes

                Err _ ->
                    [ text body ]
    in
    div [ class "message-body markdown-body" ] rendered


focusComposer : Cmd Msg
focusComposer =
    Task.attempt (\_ -> NoOp) (Dom.focus "composer-input")



-- DOM EVENT HELPERS


onMouseDownLine : (Bool -> msg) -> Html.Attribute msg
onMouseDownLine toMsg =
    preventDefaultOn "mousedown"
        (Decode.map2
            (\btn shiftKey ->
                if btn == 0 then
                    Decode.succeed ( toMsg shiftKey, True )

                else
                    Decode.fail "non-primary button"
            )
            (Decode.field "button" Decode.int)
            (Decode.field "shiftKey" Decode.bool)
            |> Decode.andThen identity
        )


onComposerKey : msg -> msg -> msg -> Html.Attribute msg
onComposerKey submitMsg sendMsg cancelMsg =
    custom "keydown"
        (Decode.map4
            (\key meta ctrl shift ->
                if key == "Enter" && shift && (meta || ctrl) then
                    Decode.succeed { message = sendMsg, stopPropagation = True, preventDefault = True }

                else if key == "Enter" && not shift && (meta || ctrl) then
                    Decode.succeed { message = submitMsg, stopPropagation = False, preventDefault = True }

                else if key == "Escape" then
                    Decode.succeed { message = cancelMsg, stopPropagation = False, preventDefault = True }

                else
                    Decode.fail "unhandled key"
            )
            (Decode.field "key" Decode.string)
            (Decode.field "metaKey" Decode.bool)
            (Decode.field "ctrlKey" Decode.bool)
            (Decode.field "shiftKey" Decode.bool)
            |> Decode.andThen identity
        )


onReplyKey : msg -> msg -> Html.Attribute msg
onReplyKey submitMsg sendMsg =
    custom "keydown"
        (Decode.map4
            (\key meta ctrl shift ->
                if key == "Enter" && shift && (meta || ctrl) then
                    Decode.succeed { message = sendMsg, stopPropagation = True, preventDefault = True }

                else if key == "Enter" && not shift && (meta || ctrl) then
                    Decode.succeed { message = submitMsg, stopPropagation = False, preventDefault = True }

                else
                    Decode.fail "not submit shortcut"
            )
            (Decode.field "key" Decode.string)
            (Decode.field "metaKey" Decode.bool)
            (Decode.field "ctrlKey" Decode.bool)
            (Decode.field "shiftKey" Decode.bool)
            |> Decode.andThen identity
        )
