port module Invitation exposing (Status(..), copyLink, linkCopied, shareLink, view)

{-| The link that lets another player join a remote game.
-}

import Html exposing (Html, button, div, p, text)
import Html.Attributes as HA
import Html.Events exposing (onClick)


port copyLink : String -> Cmd msg


{-| Open the device's own share menu.
-}
port shareLink : String -> Cmd msg


{-| Whether the link could be copied.
-}
port linkCopied : (Bool -> msg) -> Sub msg


type Status
    = NotCopied
    | Copied
    | CopyFailed


view : { canShare : Bool, onShare : String -> msg, onCopy : String -> msg } -> Status -> String -> Html msg
view { canShare, onShare, onCopy } status link =
    let
        copyLabel =
            if status == Copied then
                "Link copied!"

            else
                "Copy link"

        copyButton =
            button [ HA.class "menu-item", onClick (onCopy link) ]
                [ Html.span [ HA.attribute "aria-live" "polite" ] [ text copyLabel ] ]

        buttons =
            if canShare then
                [ button [ HA.class "menu-item", onClick (onShare link) ] [ text "Share link" ], copyButton ]

            else
                [ copyButton ]
    in
    div [ HA.class "invitation" ]
        [ p [ HA.class "invitation-link" ] [ text link ]
        , div [ HA.class "invitation-buttons" ] buttons
        , p [ HA.class "invitation-problem", HA.attribute "role" "status" ]
            [ text
                (if status == CopyFailed then
                    "Couldn't copy the link. Select it above to copy it yourself."

                 else
                    ""
                )
            ]
        ]
