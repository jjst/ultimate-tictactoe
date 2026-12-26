module Advantage exposing (evaluate, view)

{-| How far ahead each player is, if both play well from here.

Like the bar on chess sites, this comes from looking ahead: a good move leaves the share
about where it was, because it was already expected, and a mistake moves it.

The numbers are a trend rather than real odds.

-}

import Evaluator exposing (Evaluator)
import Html exposing (Html, div, text)
import Html.Attributes as HA
import Player exposing (Player(..))
import UltimateTicTacToe exposing (GameState)


{-| The share of O in this position, from 0 to 1. X has the rest.
-}
evaluate : Evaluator -> GameState -> Float
evaluate evaluator gameState =
    -- The estimate at the end of a search depends on whose turn it is there. With a
    -- single depth that would be the other player after each move, and the share would
    -- go back and forth. Two depths in a row always end once on each player's turn.
    toShare (Evaluator.leadFor evaluator [ 3, 4 ] O gameState)


toShare : Float -> Float
toShare value =
    1 / (1 + e ^ -value)



-- VIEW


{-| A bar shared between the players.
-}
view : Float -> Html msg
view share =
    let
        part class size =
            div [ HA.class class, HA.style "flex-grow" (String.fromFloat size) ] []

        label =
            describe share
    in
    div [ HA.class "advantage", HA.attribute "role" "img", HA.attribute "aria-label" label, HA.title label ]
        [ div [ HA.class "turn-mark cross" ] [ text "X" ]
        , div [ HA.class "advantage-bar" ]
            [ part "advantage-x" (1 - share)
            , part "advantage-o" share
            ]
        , div [ HA.class "turn-mark circle" ] [ text "O" ]
        ]


describe : Float -> String
describe share =
    let
        leader =
            if share > 0.5 then
                "O"

            else
                "X"

        lead =
            abs (share - 0.5)
    in
    if lead < 0.1 then
        "The game is even"

    else if lead < 0.2 then
        leader ++ " is slightly ahead"

    else
        leader ++ " is well ahead"
