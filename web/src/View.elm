module View exposing
    ( Handlers
    , viewBanners
    , viewChunk
    , viewColophon
    , viewThemeToggle
    )

import Array exposing (Array)
import Dict exposing (Dict)
import Diff exposing (DiffLine(..), Side(..))
import Html exposing (Html, a, button, code, col, colgroup, div, h1, pre, section, span, table, td, text, textarea, tr)
import Html.Attributes exposing (attribute, class, classList, colspan, disabled, href, id, placeholder, rel, rows, tabindex, target, title, type_, value)
import Html.Events exposing (custom, onClick, onInput, onMouseEnter, preventDefaultOn)
import Html.Keyed as Keyed
import Html.Lazy as Lazy
import Json.Decode as Decode
import Markdown.Parser
import Markdown.Renderer
import Prompt
import Session
    exposing
        ( Anchor(..)
        , AnchorPosition(..)
        , Chunk
        , ChunkHighlights
        , Interaction(..)
        , Message(..)
        , Proposal
        , ProposalApplicability(..)
        , ProposalChange(..)
        , ProposalDecision(..)
        , ReplaceBaseline(..)
        , SessionModel
        , SyntaxToken
        , Thread
        , TurnState(..)
        )
import Set
import Svg
import Svg.Attributes as SvgAttr


type alias Handlers msg =
    { onDragStart : String -> Side -> Int -> Bool -> msg
    , onDragEnter : String -> Side -> Int -> msg
    , onToggleChunk : String -> msg
    , onOpenChunkComment : String -> msg
    , onUpdateComposerDraft : String -> msg
    , onSubmitComposer : msg
    , onSubmitComposerAndSend : msg
    , onCancelComposer : msg
    , onToggleThread : String -> msg
    , onToggleResolveThread : String -> msg
    , onUpdateReplyDraft : String -> String -> msg
    , onSubmitReply : String -> msg
    , onSubmitReplyAndSend : String -> msg
    , onAcceptProposal : String -> String -> msg
    , onStartRejectProposal : String -> String -> msg
    , onUpdateRejectReason : String -> msg
    , onSubmitRejectProposal : msg
    , onSubmitRejectProposalAndSend : msg
    , onCancelRejectProposal : msg
    , onDismissProposal : String -> String -> msg
    , onRequestProposalFix : String -> String -> msg
    , onToggleTheme : msg
    , onDismissError : msg
    }


emptyTokenArray : Array (List SyntaxToken)
emptyTokenArray =
    Array.empty


inertAttr : Bool -> List (Html.Attribute msg)
inertAttr isInert =
    if isInert then
        [ attribute "inert" "" ]

    else
        []


viewColophon : { title : String, discarded : Bool } -> Html msg
viewColophon info =
    div [ class "shell" ]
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


viewThemeToggle : Bool -> msg -> Html msg
viewThemeToggle isDark toggleMsg =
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
        , attribute "aria-label" label
        , onClick toggleMsg
        ]
        [ icon ]


viewBanners : msg -> SessionModel -> Html msg
viewBanners dismissMsg session =
    case session.error of
        Just err ->
            div [ class "banners" ]
                [ div [ class "banner banner-error" ]
                    [ span [] [ text err ]
                    , button [ type_ "button", class "banner-close", onClick dismissMsg ] [ text "x" ]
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


viewChunk : Handlers msg -> SessionModel -> Int -> Chunk -> Html msg
viewChunk handlers session index chunk =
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
            Session.indexThreadsForChunk chunk session.threads

        allChunkThreads =
            List.filter (\t -> t.chunkId == chunk.id) session.threads

        queuedCount =
            Session.countPendingMessages allChunkThreads

        maybeComposer =
            activeComposer session.interaction

        maybeChunkComposer =
            case maybeComposer of
                Just comp ->
                    if comp.chunkId == chunk.id && not (Session.isAnchorAttachedToRow chunk comp.anchor) then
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

                revPart =
                    if chunk.rev == 0 then
                        []

                    else
                        [ span [ class "thread-dot" ] [ text "·" ]
                        , span [ class "chunk-rev-badge" ] [ text ("rev " ++ String.fromInt chunk.rev) ]
                        ]
            in
            div [ class "chunk-meta" ]
                ([ span [] [ text lineCountText ] ] ++ revPart ++ notesPart ++ queuedPart)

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
                            (List.map (viewThread handlers session chunk) indexed.chunkThreads
                                ++ (case maybeChunkComposer of
                                        Just comp ->
                                            [ viewComposer handlers (not (List.isEmpty indexed.chunkThreads)) comp ]

                                        Nothing ->
                                            []
                                   )
                            )
                        ]
                    ]

        maybeHighlights =
            Dict.get chunk.id session.highlights
                |> Maybe.andThen
                    (\hl ->
                        if hl.rev == chunk.rev then
                            Just hl

                        else
                            Nothing
                    )
    in
    section [ class ("chunk-card chunk-" ++ modeLabel), classList [ ( "chunk-collapsed", isCollapsed ) ] ]
        [ div [ class "chunk-header" ]
            [ button
                [ type_ "button"
                , class "chunk-toggle"
                , onClick (handlers.onToggleChunk chunk.id)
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
                            , onClick (handlers.onOpenChunkComment chunk.id)
                            ]
                            [ text "+ Note on chunk" ]
                        ]
                    ]
                ]
            ]
        , div ([ class "chunk-drawer" ] ++ inertAttr isCollapsed)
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
                                (viewDiffRow handlers session chunk isDiff indexed.byRow maybeHighlights maybeComposer)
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
                        case info.position of
                            Attached pos ->
                                if info.side == side && pos.endLine == lineNum then
                                    Just comp

                                else
                                    Nothing

                            Detached _ ->
                                Nothing

                    ChunkAnchor ->
                        Nothing

            else
                Nothing

        Nothing ->
            Nothing


viewDiffRow :
    Handlers msg
    -> SessionModel
    -> Chunk
    -> Bool
    -> Dict ( String, Int ) (List Thread)
    -> Maybe ChunkHighlights
    -> Maybe ActiveComposerView
    -> DiffLine
    -> List ( String, Html msg )
viewDiffRow handlers session chunk isDiff threadsByRow maybeHighlights maybeComposer line =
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
                    , tokenArray = maybeHighlights |> Maybe.map .newLines |> Maybe.withDefault emptyTokenArray
                    , tokenIndex = newN - 1
                    }

                Removed oldN txt ->
                    { rowClass = "diff-row diff-removed"
                    , marker = "-"
                    , oldNumText = String.fromInt oldN
                    , newNumText = ""
                    , codeText = txt
                    , tokenArray = maybeHighlights |> Maybe.map .oldLines |> Maybe.withDefault emptyTokenArray
                    , tokenIndex = oldN - 1
                    }

                Added newN txt ->
                    { rowClass = "diff-row diff-added"
                    , marker = "+"
                    , oldNumText = ""
                    , newNumText = String.fromInt newN
                    , codeText = txt
                    , tokenArray = maybeHighlights |> Maybe.map .newLines |> Maybe.withDefault emptyTokenArray
                    , tokenIndex = newN - 1
                    }

        gutterAttrs =
            [ onMouseDownLine (handlers.onDragStart chunk.id side lineNum)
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

        codeRow =
            ( "code-" ++ rowKey
            , tr
                [ class rowInfo.rowClass
                , classList [ ( "diff-selected", selected ) ]
                , onMouseEnter (handlers.onDragEnter chunk.id side lineNum)
                ]
                [ oldNumCell
                , newNumCell
                , td [ class "line-marker" ] [ text rowInfo.marker ]
                , td [ class "line-code" ]
                    [ Lazy.lazy3 viewCodeCell rowInfo.tokenArray rowInfo.tokenIndex rowInfo.codeText ]
                ]
            )

        anchoredThreads =
            Dict.get ( sideKey side, lineNum ) threadsByRow |> Maybe.withDefault []

        maybeInlineComposer =
            composerEndingAt maybeComposer chunk.id ( side, lineNum )

        inlineWidgets =
            List.map (viewThread handlers session chunk) anchoredThreads
                ++ (case maybeInlineComposer of
                        Just comp ->
                            [ viewComposer handlers (not (List.isEmpty anchoredThreads)) comp ]

                        Nothing ->
                            []
                   )

        drawerClosing =
            List.isEmpty anchoredThreads
                && (maybeInlineComposer |> Maybe.map .closing |> Maybe.withDefault False)

        widgetKey =
            if List.isEmpty anchoredThreads then
                "widgets-composer-" ++ rowKey

            else
                "widgets-" ++ String.join "," (List.map .id anchoredThreads)
    in
    if List.isEmpty inlineWidgets then
        [ codeRow ]

    else
        [ codeRow
        , ( widgetKey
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


viewCodeCell : Array (List SyntaxToken) -> Int -> String -> Html msg
viewCodeCell tokenArray idx fallbackText =
    let
        content =
            case Array.get idx tokenArray of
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


viewComposer : Handlers msg -> Bool -> ActiveComposerView -> Html msg
viewComposer handlers hasSiblings comp =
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
                    , onInput handlers.onUpdateComposerDraft
                    , onComposerKey handlers.onSubmitComposer handlers.onSubmitComposerAndSend handlers.onCancelComposer
                    ]
                    []
                , div [ class "composer-actions" ]
                    [ button [ type_ "button", class "btn btn-subtle", onClick handlers.onCancelComposer ] [ text "Cancel" ]
                    , button
                        [ type_ "button"
                        , class "btn btn-secondary"
                        , disabled (comp.closing || String.isEmpty (String.trim comp.draft))
                        , onClick handlers.onSubmitComposer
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


viewThread : Handlers msg -> SessionModel -> Chunk -> Thread -> Html msg
viewThread handlers session chunk thread =
    let
        isCollapsed =
            Set.member thread.id session.collapsedThreads

        replyDraft =
            Dict.get thread.id session.replyDrafts |> Maybe.withDefault ""

        hasPending =
            not thread.resolved && Session.hasUnsentUserMessage thread

        anchorEdited =
            Session.isAnchorEdited chunk thread.anchor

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
                        Detached _ ->
                            if List.isEmpty info.origin.quotedLines then
                                text ""

                            else
                                div [ class "detached-quote" ]
                                    [ div [ class "detached-quote-label" ]
                                        [ text ("Original lines (rev " ++ String.fromInt info.origin.rev ++ " · detached)") ]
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
                , onClick (handlers.onToggleThread thread.id)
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
                    , onClick (handlers.onToggleResolveThread thread.id)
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
                        (List.map (\m -> ( Session.messageId m, viewMessage handlers session chunk thread m )) thread.messages)
                    , div [ class "reply-box" ]
                        [ textarea
                            [ class "comment-input"
                            , rows 2
                            , placeholder "Reply... (Cmd/Ctrl+Enter to add)"
                            , value replyDraft
                            , onInput (handlers.onUpdateReplyDraft thread.id)
                            , onReplyKey (handlers.onSubmitReply thread.id) (handlers.onSubmitReplyAndSend thread.id)
                            ]
                            []
                        , div [ class "composer-actions" ]
                            [ button
                                [ type_ "button"
                                , class "btn btn-secondary"
                                , disabled (String.isEmpty (String.trim replyDraft))
                                , onClick (handlers.onSubmitReply thread.id)
                                ]
                                [ text "Reply" ]
                            ]
                        ]
                    ]
                ]
            ]
        ]


viewMessage : Handlers msg -> SessionModel -> Chunk -> Thread -> Message -> Html msg
viewMessage handlers session chunk thread message =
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
                        viewProposal handlers session chunk thread msgInfo.id prop

                    Nothing ->
                        text ""
                ]
            ]
        ]


viewProposal : Handlers msg -> SessionModel -> Chunk -> Thread -> String -> Proposal -> Html msg
viewProposal handlers session chunk thread msgId proposal =
    let
        isBusy =
            session.turnState /= Idle

        applicability =
            Session.evaluateProposal chunk thread proposal

        headerLabel =
            case ( proposal.change, proposal.decision, applicability ) of
                ( PatchChange _, ProposalPending, ProposalApplicable info ) ->
                    case info.lineRange of
                        Just ( startLine, endLine ) ->
                            if startLine == endLine then
                                "Proposed edit · L" ++ String.fromInt startLine

                            else
                                "Proposed edit · L"
                                    ++ String.fromInt startLine
                                    ++ "–L"
                                    ++ String.fromInt endLine

                        Nothing ->
                            "Proposed edit"

                ( PatchChange _, _, _ ) ->
                    "Proposed edit"

                ( ReplaceChunkChange rep, _, _ ) ->
                    case rep.baseline of
                        SetBaseline Nothing ->
                            "Proposed chunk rewrite · new"

                        _ ->
                            "Proposed chunk rewrite · diff"

        statusBadge =
            case proposal.decision of
                ProposalAccepted info ->
                    span [ class "proposal-status proposal-status-accepted" ]
                        [ text ("accepted · rev " ++ String.fromInt info.appliedAtRev) ]

                ProposalRejected ->
                    span [ class "proposal-status proposal-status-rejected" ]
                        [ text "rejected" ]

                ProposalDismissed ->
                    span [ class "proposal-status proposal-status-rejected" ]
                        [ text "dismissed" ]

                ProposalFixRequested ->
                    span [ class "proposal-status proposal-status-rejected" ]
                        [ text "fix requested" ]

                ProposalPending ->
                    case applicability of
                        ProposalOutdated ->
                            span [ class "proposal-status proposal-status-outdated" ]
                                [ text "outdated" ]

                        ProposalAmbiguous count ->
                            span [ class "proposal-status proposal-status-outdated" ]
                                [ text ("matched " ++ String.fromInt count ++ " places") ]

                        ProposalApplicable _ ->
                            text ""

        baselineNotice =
            case ( proposal.decision, applicability ) of
                ( ProposalPending, ProposalApplicable info ) ->
                    case info.baselineNote of
                        Just noteText ->
                            div [ class "proposal-baseline-note" ] [ text noteText ]

                        Nothing ->
                            text ""

                _ ->
                    text ""

        previewBody =
            case proposal.change of
                PatchChange patch ->
                    Lazy.lazy2 viewProposalDiff patch.oldText patch.newText

                ReplaceChunkChange rep ->
                    case ( proposal.decision, applicability ) of
                        ( ProposalPending, ProposalApplicable _ ) ->
                            if chunk.current == rep.current then
                                div [ class "proposal-note" ] [ text "Updates chunk diff baseline without changing current text." ]

                            else
                                Lazy.lazy2 viewProposalDiff chunk.current rep.current

                        _ ->
                            let
                                lineCount =
                                    Diff.splitLines rep.current |> Array.length

                                countLabel =
                                    String.fromInt lineCount
                                        ++ (if lineCount == 1 then
                                                " line"

                                            else
                                                " lines"
                                           )
                            in
                            div [ class "proposal-summary" ]
                                [ text ("Full chunk rewrite (" ++ countLabel ++ ")") ]

        activeReject =
            case session.interaction of
                RejectingProposal rej ->
                    if rej.threadId == thread.id && rej.messageId == msgId then
                        Just rej

                    else
                        Nothing

                _ ->
                    Nothing

        footer =
            case proposal.decision of
                ProposalPending ->
                    case activeReject of
                        Just rej ->
                            div [ class "proposal-reject-box" ]
                                [ if rej.draftGuardNotice then
                                    div [ class "proposal-guard-notice" ]
                                        [ span [ class "pending-badge" ] [ text "finish or cancel this rejection note first" ] ]

                                  else
                                    text ""
                                , textarea
                                    [ id "reject-reason-input"
                                    , class "comment-input proposal-reject-input"
                                    , rows 2
                                    , placeholder "Why reject this edit? (Cmd/Ctrl+Enter to reject, Esc to cancel)"
                                    , value rej.reason
                                    , onInput handlers.onUpdateRejectReason
                                    , onComposerKey handlers.onSubmitRejectProposal handlers.onSubmitRejectProposalAndSend handlers.onCancelRejectProposal
                                    ]
                                    []
                                , div [ class "proposal-actions" ]
                                    [ button
                                        [ type_ "button"
                                        , class "btn btn-subtle"
                                        , onClick handlers.onCancelRejectProposal
                                        ]
                                        [ text "Cancel" ]
                                    , button
                                        [ type_ "button"
                                        , class "btn btn-danger"
                                        , disabled (isBusy || String.isEmpty (String.trim rej.reason))
                                        , onClick handlers.onSubmitRejectProposal
                                        ]
                                        [ text "Reject" ]
                                    ]
                                ]

                        Nothing ->
                            case applicability of
                                ProposalApplicable _ ->
                                    div [ class "proposal-actions" ]
                                        [ button
                                            [ type_ "button"
                                            , class "btn btn-subtle"
                                            , disabled isBusy
                                            , onClick (handlers.onStartRejectProposal thread.id msgId)
                                            ]
                                            [ text "Reject" ]
                                        , button
                                            [ type_ "button"
                                            , class "btn btn-accept"
                                            , disabled isBusy
                                            , onClick (handlers.onAcceptProposal thread.id msgId)
                                            ]
                                            [ text "Accept" ]
                                        ]

                                ProposalOutdated ->
                                    div [ class "proposal-mismatch-footer" ]
                                        [ span [ class "proposal-mismatch-note" ]
                                            [ text "No longer matches the current chunk text." ]
                                        , div [ class "proposal-actions" ]
                                            [ button
                                                [ type_ "button"
                                                , class "btn btn-subtle"
                                                , disabled isBusy
                                                , onClick (handlers.onDismissProposal thread.id msgId)
                                                ]
                                                [ text "Dismiss" ]
                                            , button
                                                [ type_ "button"
                                                , class "btn btn-secondary"
                                                , disabled isBusy
                                                , onClick (handlers.onRequestProposalFix thread.id msgId)
                                                ]
                                                [ text "Request fix" ]
                                            ]
                                        ]

                                ProposalAmbiguous count ->
                                    div [ class "proposal-mismatch-footer" ]
                                        [ span [ class "proposal-mismatch-note" ]
                                            [ text ("Target text matches " ++ String.fromInt count ++ " places in this chunk.") ]
                                        , div [ class "proposal-actions" ]
                                            [ button
                                                [ type_ "button"
                                                , class "btn btn-subtle"
                                                , disabled isBusy
                                                , onClick (handlers.onDismissProposal thread.id msgId)
                                                ]
                                                [ text "Dismiss" ]
                                            , button
                                                [ type_ "button"
                                                , class "btn btn-secondary"
                                                , disabled isBusy
                                                , onClick (handlers.onRequestProposalFix thread.id msgId)
                                                ]
                                                [ text "Request fix" ]
                                            ]
                                        ]

                _ ->
                    text ""

        isDecided =
            proposal.decision /= ProposalPending
    in
    div
        [ class "proposal-card"
        , classList
            [ ( "proposal-card-decided", isDecided )
            , ( "proposal-card-accepted"
              , case proposal.decision of
                    ProposalAccepted _ ->
                        True

                    _ ->
                        False
              )
            , ( "proposal-card-rejected"
              , proposal.decision
                    == ProposalRejected
                    || proposal.decision
                    == ProposalDismissed
                    || proposal.decision
                    == ProposalFixRequested
              )
            ]
        ]
        [ div [ class "proposal-header" ]
            [ span [ class "proposal-title" ] [ text headerLabel ]
            , statusBadge
            ]
        , baselineNotice
        , previewBody
        , footer
        ]


viewProposalDiff : String -> String -> Html msg
viewProposalDiff oldText newText =
    div [ class "proposal-diff-scroll" ]
        [ table [ class "proposal-diff-table" ]
            [ Html.tbody []
                (List.map viewProposalDiffRow (Diff.diffLines oldText newText))
            ]
        ]


viewProposalDiffRow : DiffLine -> Html msg
viewProposalDiffRow line =
    let
        ( rowClass, marker, txt ) =
            case line of
                Context _ _ t ->
                    ( "diff-row diff-context", " ", t )

                Removed _ t ->
                    ( "diff-row diff-removed", "-", t )

                Added _ t ->
                    ( "diff-row diff-added", "+", t )
    in
    tr [ class rowClass ]
        [ td [ class "proposal-diff-marker" ] [ text marker ]
        , td [ class "proposal-diff-code" ]
            [ pre [ class "code-pre" ] [ code [] [ text txt ] ] ]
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
        (Decode.map6
            (\key meta ctrl shift repeat composing ->
                if repeat || composing then
                    Decode.fail "ignore repeat or ime"

                else if key == "Enter" && shift && (meta || ctrl) then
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
            (Decode.field "repeat" Decode.bool)
            (Decode.maybe (Decode.field "isComposing" Decode.bool) |> Decode.map (Maybe.withDefault False))
            |> Decode.andThen identity
        )


onReplyKey : msg -> msg -> Html.Attribute msg
onReplyKey submitMsg sendMsg =
    custom "keydown"
        (Decode.map6
            (\key meta ctrl shift repeat composing ->
                if repeat || composing then
                    Decode.fail "ignore repeat or ime"

                else if key == "Enter" && shift && (meta || ctrl) then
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
            (Decode.field "repeat" Decode.bool)
            (Decode.maybe (Decode.field "isComposing" Decode.bool) |> Decode.map (Maybe.withDefault False))
            |> Decode.andThen identity
        )
