module View.Events exposing
    ( onComposerKey
    , onMouseDownLine
    , onReplyKey
    )

import Html
import Html.Events exposing (custom, preventDefaultOn)
import Json.Decode as Decode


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
