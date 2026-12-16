module View.Proposal exposing (viewProposal)

import Array
import Chunk exposing (Chunk)
import Diff exposing (DiffLine(..))
import Html exposing (Html, button, code, div, pre, span, table, td, text, textarea, tr)
import Html.Attributes exposing (class, classList, disabled, id, placeholder, rows, type_, value)
import Html.Events exposing (onClick, onInput)
import Html.Lazy as Lazy
import Proposal
    exposing
        ( Proposal
        , ProposalApplicability(..)
        , ProposalChange(..)
        , ProposalDecision(..)
        , ReplaceBaseline(..)
        )
import Session.Model exposing (Interaction(..), SessionModel, Thread, TurnState(..))
import View.Events exposing (onComposerKey)
import View.Msg exposing (Msg(..))


viewProposal : SessionModel -> Chunk -> Thread -> String -> Proposal -> Html Msg
viewProposal session chunk thread msgId proposal =
    let
        isBusy =
            session.turnState /= Idle

        applicability =
            Proposal.evaluate { threadId = thread.id, messageId = msgId, anchor = thread.anchor } chunk proposal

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
                                    , onInput UpdateRejectReason
                                    , onComposerKey SubmitRejectProposal SubmitRejectProposalAndSend CancelRejectProposal
                                    ]
                                    []
                                , div [ class "proposal-actions" ]
                                    [ button
                                        [ type_ "button"
                                        , class "btn btn-subtle"
                                        , onClick CancelRejectProposal
                                        ]
                                        [ text "Cancel" ]
                                    , button
                                        [ type_ "button"
                                        , class "btn btn-danger"
                                        , disabled (isBusy || String.isEmpty (String.trim rej.reason))
                                        , onClick SubmitRejectProposal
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
                                            , onClick (StartRejectProposal thread.id msgId)
                                            ]
                                            [ text "Reject" ]
                                        , button
                                            [ type_ "button"
                                            , class "btn btn-accept"
                                            , disabled isBusy
                                            , onClick (AcceptProposal thread.id msgId)
                                            ]
                                            [ text "Accept" ]
                                        ]

                                ProposalOutdated ->
                                    viewMismatchFooter isBusy thread.id msgId "No longer matches the current chunk text."

                                ProposalAmbiguous count ->
                                    viewMismatchFooter isBusy thread.id msgId ("Target text matches " ++ String.fromInt count ++ " places in this chunk.")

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


viewMismatchFooter : Bool -> String -> String -> String -> Html Msg
viewMismatchFooter isBusy threadId msgId noteText =
    div [ class "proposal-mismatch-footer" ]
        [ span [ class "proposal-mismatch-note" ] [ text noteText ]
        , div [ class "proposal-actions" ]
            [ button
                [ type_ "button"
                , class "btn btn-subtle"
                , disabled isBusy
                , onClick (DismissProposal threadId msgId)
                ]
                [ text "Dismiss" ]
            , button
                [ type_ "button"
                , class "btn btn-secondary"
                , disabled isBusy
                , onClick (RequestProposalFix threadId msgId)
                ]
                [ text "Request fix" ]
            ]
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
