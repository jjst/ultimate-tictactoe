module GameResult exposing (Mode(..), view)

import Board
import Html exposing (Html, button, div, h1, p, text)
import Html.Attributes exposing (attribute, class)
import Html.Events exposing (onClick)
import Player exposing (Draw(..), Either(..), Player(..), Winner)
import Svg
import Svg.Attributes as SA
import UltimateTicTacToe exposing (UltimateTicTacToeBoard)


type Mode msg
    = Local msg
    | Solo String msg
    | Online Player


view : Winner -> UltimateTicTacToeBoard -> Mode msg -> msg -> Html msg
view winner board mode menu =
    let
        ( label, replay, perspective ) =
            case mode of
                Local msg ->
                    ( "Local", Just msg, Nothing )

                Solo difficulty msg ->
                    ( difficulty ++ " AI", Just msg, Just X )

                Online player ->
                    ( "Online", Nothing, Just player )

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

        actions =
            case replay of
                Just msg ->
                    [ button [ class "menu-item", onClick msg ] [ text "Play again" ]
                    , button [ class "menu-item", onClick menu ] [ text "Main menu" ]
                    ]

                Nothing ->
                    [ button [ class "menu-item", onClick menu ] [ text "Main menu" ] ]
    in
    div [ class ("result " ++ theme) ]
        [ div [ class "outcome", attribute "role" "status" ]
            [ if celebrate then
                crown

              else
                text ""
            , h1 [] [ text title ]
            , p [] [ text (label ++ " · " ++ String.fromInt moves ++ " moves") ]
            ]
        , div [ class "result-actions" ] actions
        ]


crown : Html msg
crown =
    Svg.svg [ SA.class "crown", SA.viewBox "0 0 96 48", attribute "aria-hidden" "true" ]
        [ Svg.path [ SA.d "M25 14 39 22 48 6 57 22 71 14 65 36H31Z", SA.fill "#ffbf24", SA.stroke "#ffbf24", SA.strokeLinejoin "round", SA.strokeWidth "4" ] []
        , Svg.path [ SA.d "M33 43H63 M7 12l6 5 M4 30l7 -1 M89 12l-6 5 M92 30l-7 -1", SA.fill "none", SA.stroke "#ed9411", SA.strokeWidth "4", SA.strokeLinecap "round" ] []
        ]
