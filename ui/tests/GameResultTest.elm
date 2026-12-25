module GameResultTest exposing (tests)

import Expect
import GameResult exposing (Mode(..))
import Player exposing (Draw(..), Either(..), Player(..), Winner)
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector exposing (containing, tag, text)
import UltimateTicTacToe


result : Winner -> Mode String -> Query.Single String
result winner mode =
    GameResult.view { onReplay = "replay", onClose = "menu" } winner UltimateTicTacToe.init.board mode
        |> Query.fromHtml


tests : Test
tests =
    describe "Game results"
        [ test "Local victory names the winning mark and shows the crown" <|
            \_ ->
                result (Left O) (Local "replay")
                    |> Query.has [ text "O wins!", tag "svg" ]
        , test "Solo replay sends the selected difficulty's replay message" <|
            \_ ->
                result (Left X) (Solo "Hard" X "replay-hard")
                    |> Query.find [ tag "button", containing [ text "Play again" ] ]
                    |> Event.simulate Event.click
                    |> Event.expect "replay-hard"
        , test "An AI victory is a loss for the human" <|
            \_ ->
                result (Left O) (Solo "Easy" X "replay-easy")
                    |> Expect.all [ Query.has [ text "You lost" ], Query.hasNot [ tag "svg" ] ]
        , test "The human can beat the AI as O" <|
            \_ ->
                result (Left O) (Solo "Easy" O "replay-easy")
                    |> Query.has [ text "You win!", tag "svg" ]
        , test "A draw has no crown" <|
            \_ ->
                result (Right Draw) (Local "replay")
                    |> Expect.all [ Query.has [ text "Draw" ], Query.hasNot [ tag "svg" ] ]
        , test "An online player can win as O" <|
            \_ ->
                result (Left O) (Online O Nothing GameResult.NoAction)
                    |> Query.has [ text "You win!", tag "svg" ]
        , test "Servers without rematch support offer a return to the menu" <|
            \_ ->
                result (Left X) (Online O Nothing GameResult.NoAction)
                    |> Expect.all
                        [ Query.findAll [ tag "button" ] >> Query.count (Expect.equal 2)
                        , Query.find [ tag "button", containing [ text "Main menu" ] ]
                            >> Event.simulate Event.click
                            >> Event.expect "menu"
                        ]
        ]
