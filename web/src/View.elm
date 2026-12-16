module View exposing
    ( TopbarConfig
    , viewBanners
    , viewChunk
    , viewColophon
    , viewTopbar
    )

import Array exposing (Array)
import Chunk exposing (Chunk, ChunkHighlights, SyntaxToken)
import Dict
import Diff exposing (DiffLine(..))
import Html exposing (Html, button, code, col, colgroup, div, h1, header, node, pre, section, span, table, td, text, tr)
import Html.Attributes exposing (attribute, class, classList, colspan, disabled, property, tabindex, title, type_)
import Html.Events exposing (on, onClick, onMouseEnter)
import Html.Keyed as Keyed
import Html.Lazy as Lazy
import Json.Decode as Decode
import Json.Encode as Encode
import Session.Model exposing (Interaction(..), SessionModel, TurnState(..), countPendingMessages)
import Session.Placement as Placement exposing (ChunkPlacement)
import Set
import Svg
import Svg.Attributes as SvgAttr
import View.Events exposing (onMouseDownLine)
import View.Msg exposing (Msg(..))
import View.Thread exposing (viewComposer, viewThread)


type alias TopbarConfig msg =
    { title : String
    , isDark : Bool
    , pendingCount : Int
    , turnBusy : Bool
    , isEditing : Bool
    , isClosing : Bool
    , confirmingDiscard : Bool
    , submittingFinish : Bool
    , submittingDiscard : Bool
    , onToggleTheme : msg
    , onClickDiscard : msg
    , onCancelDiscard : msg
    , onConfirmDiscard : msg
    , onClickFinish : msg
    , onTriggerAgentTurn : msg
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


viewTopbar : TopbarConfig msg -> Html msg
viewTopbar cfg =
    let
        isBusy =
            cfg.turnBusy || cfg.isClosing

        buttonLabel =
            if cfg.turnBusy || cfg.pendingCount == 0 then
                "Agent Turn"

            else
                "Agent Turn (" ++ String.fromInt cfg.pendingCount ++ ")"

        discardControl =
            if cfg.confirmingDiscard then
                div [ class "discard-confirm" ]
                    [ button
                        [ type_ "button"
                        , class "btn btn-subtle"
                        , onClick cfg.onCancelDiscard
                        ]
                        [ text "Cancel" ]
                    , button
                        [ type_ "button"
                        , class "btn btn-danger"
                        , onClick cfg.onConfirmDiscard
                        ]
                        [ text "Confirm Discard" ]
                    ]

            else
                button
                    [ type_ "button"
                    , class "btn btn-subtle btn-discard"
                    , disabled isBusy
                    , onClick cfg.onClickDiscard
                    ]
                    [ text
                        (if cfg.submittingDiscard then
                            "Discarding..."

                         else
                            "Discard"
                        )
                    ]
    in
    header [ class "topbar" ]
        [ div [ class "topbar-inner" ]
            [ div [ class "topbar-left" ]
                [ div [ class "masthead-kicker" ]
                    [ span [ class "brand" ] [ text "proof" ]
                    , span [ class "masthead-sep" ] [ text "/" ]
                    , span [ class "masthead-sub" ] [ text "review" ]
                    ]
                , h1 [ class "session-title" ] [ text cfg.title ]
                ]
            , div [ class "topbar-right" ]
                [ viewThemeToggle cfg.isDark cfg.onToggleTheme
                , discardControl
                , button
                    [ type_ "button"
                    , class "btn btn-finish"
                    , disabled isBusy
                    , title "Finalize review and send back to pi"
                    , onClick cfg.onClickFinish
                    ]
                    [ text
                        (if cfg.submittingFinish then
                            "Finishing..."

                         else
                            "Finish"
                        )
                    ]
                , button
                    [ type_ "button"
                    , class "btn btn-primary"
                    , classList
                        [ ( "btn-busy", cfg.turnBusy )
                        , ( "btn-ready", not isBusy && not cfg.isEditing && cfg.pendingCount > 0 )
                        ]
                    , disabled (isBusy || cfg.isEditing || cfg.pendingCount == 0)
                    , title "Send to agent (Cmd/Ctrl+Shift+Enter)"
                    , onClick cfg.onTriggerAgentTurn
                    ]
                    (if cfg.turnBusy then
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


viewChunk : SessionModel -> Int -> Chunk -> Html Msg
viewChunk session index chunk =
    let
        isCollapsed =
            Set.member chunk.id session.collapsedChunks

        isDiff =
            Chunk.isDiff chunk

        modeLabel =
            if isDiff then
                "diff"

            else
                "new"

        folioNum =
            String.fromInt (index + 1)

        placement =
            Placement.placementForChunk chunk session

        top =
            Placement.topItems placement

        allChunkThreads =
            List.filter (\t -> t.chunkId == chunk.id) session.threads

        queuedCount =
            countPendingMessages allChunkThreads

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
            if List.isEmpty top.threads && top.composer == Nothing then
                text ""

            else
                let
                    topClosing =
                        List.isEmpty top.threads
                            && (top.composer |> Maybe.map .closing |> Maybe.withDefault False)
                in
                div
                    [ class "thread-drawer thread-drawer-top"
                    , classList [ ( "thread-drawer-closing", topClosing ) ]
                    ]
                    [ div [ class "thread-drawer-inner" ]
                        [ div [ class "chunk-top-threads" ]
                            (List.map (viewThread session chunk) top.threads
                                ++ (case top.composer of
                                        Just comp ->
                                            [ viewComposer (not (List.isEmpty top.threads)) comp ]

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

        activeEdit =
            case session.interaction of
                EditingChunk ed ->
                    if ed.chunkId == chunk.id then
                        Just ed

                    else
                        Nothing

                _ ->
                    Nothing

        isTurnBusy =
            session.turnState /= Idle

        tabIdx =
            if isCollapsed then
                -1

            else
                0

        drawerBody =
            case activeEdit of
                Just ed ->
                    [ viewHelixEditor session.sessionId chunk ed ]

                Nothing ->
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
                                    (viewDiffRow session chunk isDiff placement maybeHighlights)
                                    chunk.lines
                                )
                            ]
                        ]
                    ]
    in
    section
        [ class ("chunk-card chunk-" ++ modeLabel)
        , classList
            [ ( "chunk-collapsed", isCollapsed )
            , ( "chunk-editing", activeEdit /= Nothing )
            ]
        ]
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
                            , tabindex tabIdx
                            , disabled (isTurnBusy || activeEdit /= Nothing)
                            , title "Edit chunk inline with Helix keybindings"
                            , onClick (StartEditChunk chunk.id)
                            ]
                            [ text
                                (if activeEdit /= Nothing then
                                    "Editing"

                                 else
                                    "Edit"
                                )
                            ]
                        , button
                            [ type_ "button"
                            , class "btn btn-subtle chunk-action-btn"
                            , tabindex tabIdx
                            , onClick (OpenChunkComment chunk.id)
                            ]
                            [ text "+ Note on chunk" ]
                        ]
                    ]
                ]
            ]
        , div ([ class "chunk-drawer" ] ++ inertAttr isCollapsed)
            [ div [ class "chunk-drawer-inner" ] drawerBody ]
        ]


viewHelixEditor :
    String
    -> Chunk
    -> { chunkId : String, baseRev : Int, dirty : Bool, draftGuardNotice : Bool }
    -> Html Msg
viewHelixEditor sessionId chunk ed =
    div [ class "helix-editor-frame" ]
        [ if ed.draftGuardNotice then
            div [ class "helix-guard-banner" ]
                [ span [ class "pending-badge" ] [ text "Apply (:wq) or cancel (:q!) this edit first" ] ]

          else
            text ""
        , node "helix-editor"
            [ attribute "data-session-id" sessionId
            , attribute "data-chunk-id" chunk.id
            , attribute "data-base-rev" (String.fromInt ed.baseRev)
            , attribute "data-title" chunk.title
            , attribute "data-language" (Maybe.withDefault "" chunk.language)
            , property "initialDoc" (Encode.string chunk.current)
            , on "helix-dirty" (Decode.at [ "detail" ] Decode.bool |> Decode.map (SetEditDirty chunk.id))
            , on "helix-commit" (Decode.at [ "detail" ] Decode.string |> Decode.map (CommitEditChunk chunk.id))
            , on "helix-cancel" (Decode.succeed (CancelEditChunk chunk.id))
            ]
            []
        ]


viewDiffRow :
    SessionModel
    -> Chunk
    -> Bool
    -> ChunkPlacement
    -> Maybe ChunkHighlights
    -> DiffLine
    -> List ( String, Html Msg )
viewDiffRow session chunk isDiff placement maybeHighlights line =
    let
        ( side, lineNum ) =
            Diff.lineAnchor line

        rowKey =
            Chunk.sideKey side ++ "-" ++ String.fromInt lineNum

        selected =
            Placement.isRowSelected session.interaction chunk.id ( side, lineNum )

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
                    [ Lazy.lazy3 viewCodeCell rowInfo.tokenArray rowInfo.tokenIndex rowInfo.codeText ]
                ]
            )

        items =
            Placement.rowItems ( side, lineNum ) placement

        inlineWidgets =
            List.map (viewThread session chunk) items.threads
                ++ (case items.composer of
                        Just comp ->
                            [ viewComposer (not (List.isEmpty items.threads)) comp ]

                        Nothing ->
                            []
                   )

        drawerClosing =
            List.isEmpty items.threads
                && (items.composer |> Maybe.map .closing |> Maybe.withDefault False)

        widgetKey =
            if List.isEmpty items.threads then
                "widgets-composer-" ++ rowKey

            else
                "widgets-" ++ String.join "," (List.map .id items.threads)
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
