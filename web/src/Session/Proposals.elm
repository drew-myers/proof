module Session.Proposals exposing
    ( acceptProposal
    , cancelRejectProposal
    , dismissProposal
    , requestProposalFix
    , setRejectReason
    , startRejectProposal
    , submitRejectProposal
    )

import Chunk exposing (Chunk)
import Proposal exposing (Proposal, ProposalApplicability(..), ProposalDecision(..))
import Session.Model
    exposing
        ( Interaction(..)
        , Message(..)
        , SessionModel
        , Thread
        , TurnState(..)
        , appendUserMessageToThread
        , applyChunkEdit
        , findThread
        , guardActiveDraft
        , hasNonEmptyDraft
        , isEditingChunk
        )


withPendingProposal :
    String
    -> String
    -> SessionModel
    -> (Chunk -> Thread -> Proposal -> Result String a)
    -> Result String a
withPendingProposal threadId targetMsgId session fn =
    if session.turnState /= Idle then
        Err "Cannot act on a proposal while an agent turn is in progress."

    else if isEditingChunk session.interaction then
        Err "Apply (:wq) or cancel (:q!) your chunk edit before acting on proposals."

    else
        case findThread threadId session.threads of
            Nothing ->
                Err "Thread not found."

            Just thread ->
                let
                    maybeProposal =
                        thread.messages
                            |> List.filterMap
                                (\msg ->
                                    case msg of
                                        AgentMessage rec ->
                                            if rec.id == targetMsgId then
                                                rec.proposal

                                            else
                                                Nothing

                                        UserMessage _ ->
                                            Nothing
                                )
                            |> List.head
                in
                case maybeProposal of
                    Nothing ->
                        Err "Proposal not found."

                    Just proposal ->
                        if proposal.decision /= ProposalPending then
                            Err "Proposal has already been decided."

                        else
                            case Chunk.find thread.chunkId session.chunks of
                                Nothing ->
                                    Err "Target chunk not found."

                                Just chunk ->
                                    fn chunk thread proposal


setProposalDecision : String -> String -> ProposalDecision -> List Thread -> List Thread
setProposalDecision threadId targetMsgId decision threads =
    List.map
        (\thread ->
            if thread.id == threadId then
                { thread
                    | messages =
                        List.map
                            (\msg ->
                                case msg of
                                    AgentMessage rec ->
                                        if rec.id == targetMsgId then
                                            AgentMessage
                                                { rec
                                                    | proposal =
                                                        Maybe.map (\p -> { p | decision = decision }) rec.proposal
                                                }

                                        else
                                            msg

                                    UserMessage _ ->
                                        msg
                            )
                            thread.messages
                }

            else
                thread
        )
        threads


clearMatchingRejection : String -> String -> Interaction -> Interaction
clearMatchingRejection threadId targetMsgId interaction =
    case interaction of
        RejectingProposal rej ->
            if rej.threadId == threadId && rej.messageId == targetMsgId then
                NoInteraction

            else
                interaction

        _ ->
            interaction


acceptProposal : String -> String -> SessionModel -> Result String ( SessionModel, Chunk )
acceptProposal threadId targetMsgId session =
    withPendingProposal threadId targetMsgId session <|
        \chunk thread proposal ->
            case Proposal.evaluate { threadId = thread.id, messageId = targetMsgId, anchor = thread.anchor } chunk proposal of
                ProposalApplicable info ->
                    applyChunkEdit info.edit session
                        |> Result.map
                            (\( editedSession, updatedChunk ) ->
                                ( { editedSession
                                    | threads =
                                        setProposalDecision
                                            threadId
                                            targetMsgId
                                            (ProposalAccepted { appliedAtRev = updatedChunk.rev })
                                            editedSession.threads
                                    , interaction = clearMatchingRejection threadId targetMsgId editedSession.interaction
                                    , error = Nothing
                                  }
                                , updatedChunk
                                )
                            )

                ProposalAmbiguous count ->
                    Err ("Proposed edit matched " ++ String.fromInt count ++ " places in this chunk.")

                ProposalOutdated ->
                    Err "Proposed edit no longer matches the current chunk."


startRejectProposal : String -> String -> SessionModel -> ( SessionModel, Bool )
startRejectProposal threadId targetMsgId session =
    case withPendingProposal threadId targetMsgId session (\_ _ _ -> Ok ()) of
        Err _ ->
            ( session, False )

        Ok () ->
            case session.interaction of
                RejectingProposal rej ->
                    if rej.threadId == threadId && rej.messageId == targetMsgId then
                        ( session, True )

                    else if hasNonEmptyDraft session.interaction then
                        ( guardActiveDraft session, True )

                    else
                        ( { session
                            | interaction =
                                RejectingProposal
                                    { threadId = threadId
                                    , messageId = targetMsgId
                                    , reason = ""
                                    , draftGuardNotice = False
                                    }
                          }
                        , True
                        )

                _ ->
                    if hasNonEmptyDraft session.interaction then
                        ( guardActiveDraft session, True )

                    else
                        ( { session
                            | interaction =
                                RejectingProposal
                                    { threadId = threadId
                                    , messageId = targetMsgId
                                    , reason = ""
                                    , draftGuardNotice = False
                                    }
                          }
                        , True
                        )


setRejectReason : String -> SessionModel -> SessionModel
setRejectReason textValue session =
    case session.interaction of
        RejectingProposal rej ->
            { session
                | interaction =
                    RejectingProposal
                        { rej
                            | reason = textValue
                            , draftGuardNotice = False
                        }
            }

        _ ->
            session


cancelRejectProposal : SessionModel -> SessionModel
cancelRejectProposal session =
    case session.interaction of
        RejectingProposal _ ->
            { session | interaction = NoInteraction }

        _ ->
            session


submitRejectProposal : SessionModel -> SessionModel
submitRejectProposal session =
    case session.interaction of
        RejectingProposal rej ->
            let
                trimmed =
                    String.trim rej.reason
            in
            if String.isEmpty trimmed then
                session

            else
                case withPendingProposal rej.threadId rej.messageId session (\_ _ _ -> Ok ()) of
                    Ok () ->
                        { session
                            | threads = setProposalDecision rej.threadId rej.messageId ProposalRejected session.threads
                            , interaction = NoInteraction
                        }
                            |> appendUserMessageToThread rej.threadId trimmed

                    Err _ ->
                        { session | interaction = NoInteraction }

        _ ->
            session


dismissProposal : String -> String -> SessionModel -> SessionModel
dismissProposal threadId targetMsgId session =
    case
        withPendingProposal threadId targetMsgId session <|
            \chunk thread proposal ->
                case Proposal.evaluate { threadId = thread.id, messageId = targetMsgId, anchor = thread.anchor } chunk proposal of
                    ProposalApplicable _ ->
                        Err "Applicable proposals cannot be dismissed."

                    _ ->
                        Ok ()
    of
        Ok () ->
            { session
                | threads = setProposalDecision threadId targetMsgId ProposalDismissed session.threads
                , interaction = clearMatchingRejection threadId targetMsgId session.interaction
            }

        Err _ ->
            session


requestProposalFix : String -> String -> SessionModel -> SessionModel
requestProposalFix threadId targetMsgId session =
    case
        withPendingProposal threadId targetMsgId session <|
            \chunk thread proposal ->
                case Proposal.evaluate { threadId = thread.id, messageId = targetMsgId, anchor = thread.anchor } chunk proposal of
                    ProposalOutdated ->
                        Ok "Your proposed edit could not be applied because it no longer matches the current chunk text. Please propose an updated edit against the current code."

                    ProposalAmbiguous count ->
                        Ok
                            ("Your proposed edit matched "
                                ++ String.fromInt count
                                ++ " places in this chunk. Please include a bit more surrounding context in `oldText` so it matches uniquely."
                            )

                    ProposalApplicable _ ->
                        Err "Proposal is already applicable."
    of
        Ok userBody ->
            { session
                | threads = setProposalDecision threadId targetMsgId ProposalFixRequested session.threads
                , interaction = clearMatchingRejection threadId targetMsgId session.interaction
            }
                |> appendUserMessageToThread threadId userBody

        Err _ ->
            session
