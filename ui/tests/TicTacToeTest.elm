module TicTacToeTest exposing (tests)

import Board
import Expect
import Player
import Test exposing (Test, describe, test)
import TicTacToe exposing (..)
import Tuple3 exposing (..)


initialBoard =
    init


tests : Test
tests =
    describe "A tic-tac-toe model"
        [ let
            str =
                """
            _ _ _
            _ _ _
            _ _ _
            """
          in
          test "builds the default board from a string full of _'s" <|
            \_ ->
                fromString str
                    |> Expect.equal
                        (Ok initialBoard)
        , let
            str =
                """
            o o o
            x x x
            _ _ _
            """

            expectedBoard =
                Board.indexedMap
                    (\( i, j ) cell ->
                        case i of
                            I1 ->
                                Just Player.O

                            I2 ->
                                Just Player.X

                            I3 ->
                                Nothing
                    )
                    initialBoard
          in
          test "fills each cell according to their string symbol" <|
            \_ ->
                fromString str
                    |> Expect.equal
                        (Ok expectedBoard)
        , let
            str =
                """
            o o o
            o o o
            x x x
            _ _ _
            """
          in
          test "fails to parse if there are to many rows" <|
            \_ ->
                fromString str
                    |> Expect.equal
                        (Err "Wrong number of rows")
        , let
            str =
                """
            o o o
            o o o _
            x x x
            """
          in
          test "fails to parse if there are to many cols" <|
            \_ ->
                fromString str
                    |> Expect.equal
                        (Err "Wrong number of items in row")
        , let
            str =
                """
            o o o
            o j o
            x x x
            """
          in
          test "fails to parse invalid chars" <|
            \_ ->
                fromString str
                    |> Expect.equal
                        (Err "Invalid character: j")
        ]
