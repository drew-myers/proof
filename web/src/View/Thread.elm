module View.Thread exposing
    ( viewComposer
    , viewThread
    )

import Anchor exposing (Anchor(..), AnchorPosition(..))
import Chunk exposing (Chunk)
import Dict
import Html exposing (Html, a, button, code, div, pre, span, text, textarea)
import Html.Attributes exposing (attribute, class, classList, disabled, href, id, placeholder, rel, rows, target, title, type_, value)
import Html.Events exposing (onClick, onInput)
import Html.Keyed as Keyed
import Html.Lazy as Lazy
import Markdown.Parser
import Markdown.Renderer
import Session.Model
    exposing
        ( ActiveComposer
        , Message(..)
        , SessionModel
        , Thread
        , hasUnsentUserMessage
        , messageId
        )
import Set
import View.Events exposing (onComposerKey, onReplyKey)
import View.Msg exposing (Msg(..))
import View.Proposal exposing (viewProposal)


inertAttr : Bool -> List (Html.Attribute msg)
inertAttr isInert =
    if isInert then
        [ attribute "inert" "" ]

    else
        []


viewComposer : Bool -> ActiveComposer -> Html Msg
viewComposer hasSiblings comp =
    let
        card =
            div [ class "thread-card composer-card" ]
                [ div [ class "thread-header" ]
                    [ div [ class "thread-header-left" ]
                        [ span [ class "pilcrow" ] [ text "¶" ]
                        , span [ class "thread-anchor-badge" ] [ text ("New note on " ++ Anchor.formatLabel comp.anchor) ]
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


viewThread : SessionModel -> Chunk -> Thread -> Html Msg
viewThread session chunk thread =
    let
        isCollapsed =
            Set.member thread.id session.collapsedThreads

        replyDraft =
            Dict.get thread.id session.replyDrafts |> Maybe.withDefault ""

        hasPending =
            not thread.resolved && hasUnsentUserMessage thread

        anchorEdited =
            Anchor.isEdited chunk thread.anchor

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

        detachedQuote =
            case thread.anchor of
                LineAnchor info ->
                    case info.position of
                        Detached det ->
                            if List.isEmpty info.origin.quotedLines then
                                text ""

                            else
                                div [ class "detached-quote" ]
                                    [ div [ class "detached-quote-label" ]
                                        [ text
                                            ("Original lines (rev "
                                                ++ String.fromInt info.origin.rev
                                                ++ " · detached at rev "
                                                ++ String.fromInt det.atRev
                                                ++ ")"
                                            )
                                        ]
                                    , pre [ class "detached-quote-code" ]
                                        [ code [] [ text (String.join "\n" info.origin.quotedLines) ] ]
                                    ]

                        Attached _ ->
                            text ""

                ChunkAnchor ->
                    text ""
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
                , span [ class "thread-anchor-badge" ] [ text (Anchor.formatLabel thread.anchor) ]
                , if anchorEdited then
                    span
                        [ class "anchor-edited-badge"
                        , title "Anchored lines changed after this thread opened"
                        ]
                        [ text "edited" ]

                  else
                    text ""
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
        , div ([ class "thread-body-drawer" ] ++ inertAttr isCollapsed)
            [ div [ class "thread-body-drawer-inner" ]
                [ div [ class "thread-body-content" ]
                    [ detachedQuote
                    , Keyed.node "div"
                        [ class "thread-messages" ]
                        (List.map (\m -> ( messageId m, viewMessage session chunk thread m )) thread.messages)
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


viewMessage : SessionModel -> Chunk -> Thread -> Message -> Html Msg
viewMessage session chunk thread message =
    let
        msgInfo =
            case message of
                UserMessage rec ->
                    { id = rec.id
                    , authorClass = "author-user"
                    , authorLabel = "You"
                    , body = rec.body
                    , showQueued = not rec.sent
                    , proposal = Nothing
                    }

                AgentMessage rec ->
                    { id = rec.id
                    , authorClass = "author-agent"
                    , authorLabel = "Agent"
                    , body = rec.body
                    , showQueued = False
                    , proposal = rec.proposal
                    }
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
                , case msgInfo.proposal of
                    Just prop ->
                        viewProposal session chunk thread msgInfo.id prop

                    Nothing ->
                        text ""
                ]
            ]
        ]


viewMarkdownBody : String -> Html msg
viewMarkdownBody body =
    let
        defaultRenderer =
            Markdown.Renderer.defaultHtmlRenderer

        renderer =
            { defaultRenderer
                | link =
                    \linkInfo children ->
                        let
                            titleAttr =
                                case linkInfo.title of
                                    Just t ->
                                        [ title t ]

                                    Nothing ->
                                        []
                        in
                        a ([ href linkInfo.destination, target "_blank", rel "noopener noreferrer" ] ++ titleAttr) children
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
