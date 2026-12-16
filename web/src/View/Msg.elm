module View.Msg exposing (Msg(..))

import Diff exposing (Side)


type Msg
    = DragStart String Side Int Bool
    | DragEnter String Side Int
    | ToggleChunk String
    | OpenChunkComment String
    | UpdateComposerDraft String
    | SubmitComposer
    | SubmitComposerAndSend
    | CancelComposer
    | ToggleThread String
    | ToggleResolveThread String
    | UpdateReplyDraft String String
    | SubmitReply String
    | SubmitReplyAndSend String
    | AcceptProposal String String
    | StartRejectProposal String String
    | UpdateRejectReason String
    | SubmitRejectProposal
    | SubmitRejectProposalAndSend
    | CancelRejectProposal
    | DismissProposal String String
    | RequestProposalFix String String
    | StartEditChunk String
    | SetEditDirty String Bool
    | CommitEditChunk String String
    | CancelEditChunk String
