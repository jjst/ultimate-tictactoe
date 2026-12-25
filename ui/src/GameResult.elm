module GameResult exposing (Action(..), Mode(..), view)

import Board
import GameServer exposing (Score)
import Html exposing (Html, button, div, h1, p, text)
import Html.Attributes exposing (attribute, class)
import Html.Events exposing (onClick)
import Player exposing (Draw(..), Either(..), Player(..), Winner)
import Svg
import Svg.Attributes as SA
import UltimateTicTacToe exposing (UltimateTicTacToeBoard)


type Mode msg
    = Local msg
    | Solo String Player msg
    | Online Player (Maybe Score) (Action msg)


type Action msg
    = Offer String msg
    | Status String
    | NoAction


view : { onReplay : msg, onClose : msg } -> Winner -> UltimateTicTacToeBoard -> Mode msg -> Html msg
view { onReplay, onClose } winner board mode =
    let
        ( summary, action, perspective ) =
            case mode of
                Local msg ->
                    ( movesLabel "Local", Offer "Play again" msg, Nothing )

                Solo difficulty player msg ->
                    ( movesLabel (difficulty ++ " AI"), Offer "Play again" msg, Just player )

                Online player score rematch ->
                    ( score |> Maybe.map scoreLabel |> Maybe.withDefault (movesLabel "Online"), rematch, Just player )

        ( title, theme, celebrate ) =
            case winner of
                Right Draw ->
                    ( "Draw", "draw", False )

                Left player ->
                    let
                        color =
                            if player == X then
                                "cross"

                            else
                                "circle"
                    in
                    case perspective of
                        Nothing ->
                            ( Player.toString player ++ " wins!", color, True )

                        Just me ->
                            if me == player then
                                ( "You win!", color, True )

                            else
                                ( "You lost", color, False )

        moves =
            board |> Board.flatten |> List.concatMap Board.flatten |> List.filterMap identity |> List.length

        movesLabel label =
            label
                ++ " · "
                ++ String.fromInt moves
                ++ (if moves == 1 then
                        " move"

                    else
                        " moves"
                   )

        scoreLabel score =
            "Round " ++ String.fromInt score.round ++ " · X " ++ String.fromInt score.xWins ++ " – " ++ String.fromInt score.oWins ++ " O"

        primary =
            case action of
                Offer label msg ->
                    [ button [ class "menu-item", onClick msg ] [ text label ] ]

                Status label ->
                    [ div [ class "rematch-status", attribute "role" "status" ] [ text label ] ]

                NoAction ->
                    []

        actions =
            primary
                ++ [ div [ class "result-links" ]
                        [ button [ class "menu-item", onClick onReplay ] [ text "Watch replay" ]
                        , button [ class "menu-item", onClick onClose ] [ text "Main menu" ]
                        ]
                   ]
    in
    div [ class ("result " ++ theme) ]
        [ div [ class "outcome", attribute "role" "status" ]
            [ if celebrate then
                crown

              else
                text ""
            , h1 [] [ text title ]
            , p []
                [ text
                    (if UltimateTicTacToe.winner board == Nothing then
                        summary ++ " · Out of time"

                     else
                        summary
                    )
                ]
            ]
        , div [ class "result-actions" ] actions
        ]


crown : Html msg
crown =
    Svg.svg [ SA.class "crown", SA.viewBox "0 0 96 48", attribute "aria-hidden" "true" ]
        [ Svg.path [ SA.d "M25 14 39 22 48 6 57 22 71 14 65 36H31Z", SA.fill "#ffbf24", SA.stroke "#ffbf24", SA.strokeLinejoin "round", SA.strokeWidth "4" ] []
        , Svg.path [ SA.d "M33 43H63 M7 12l6 5 M4 30l7 -1 M89 12l-6 5 M92 30l-7 -1", SA.fill "none", SA.stroke "#ed9411", SA.strokeWidth "4", SA.strokeLinecap "round" ] []
        ]
