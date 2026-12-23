module UltimateTicTacToeTest exposing (tests)

import Board
import Expect
import Player
import Test exposing (Test, describe, test)
import TicTacToe
import Tuple3 exposing (..)
import UltimateTicTacToe exposing (..)


orCrash : Result String a -> a
orCrash result =
    case result of
        Err s ->
            -- Thanks elm 0.19
            Debug.todo s

        Ok a ->
            a


initialBoard =
    init


tests : Test
tests =
    describe "An updated UltimateTicTacToeBoard Model"
        [ test "toggles the current player" <|
            \_ ->
                (performMove Player.X { boardCoords = ( I1, I1 ), cellCoords = ( I1, I1 ) } initialBoard).currentPlayer
                    |> Expect.equal
                        Player.O
        , let
            str =
                """
             _ _ _ | _ _ _ | _ _ _
             _ _ _ | _ _ _ | _ _ _
             _ _ _ | _ _ _ | _ _ _
            -------+-------+-------
             _ _ _ | _ _ _ | _ _ _
             _ _ _ | _ _ _ | _ _ _
             _ _ _ | _ _ _ | _ _ _
            -------+-------+-------
             _ _ _ | _ _ _ | _ _ _
             _ _ _ | _ _ _ | _ _ _
             _ _ _ | _ _ _ | _ _ _
            """
          in
          test "should construct a default board model" <|
            \_ ->
                fromString Player.X Nothing str
                    |> Expect.equal
                        (Ok initialBoard)
        , let
            str =
                """
             _ _ _ | _ _ _ | _ _ _
             _ _ _ | _ _ _ | _ _ _
             _ _ _ | _ _ _ | _ _ _
            -------+-------+-------
             _ _ _ | _ _ _ | _ _ _
             _ _ _ | _ _ _ | x _ _
             _ _ _ | _ _ _ | _ _ o
            -------+-------+-------
             _ _ _ | _ _ _ | _ _ _
             _ _ _ | _ _ _ | _ _ _
             _ _ _ | _ _ _ | _ _ _
            """

            subBoard =
                TicTacToe.fromString
                    """
             _ _ _
             x _ _
             _ _ o
            """
                    |> orCrash
          in
          test "should contain the expected subboard" <|
            \_ ->
                fromString Player.X Nothing str
                    |> Expect.equal
                        (Ok
                            { initialBoard
                                | board =
                                    Board.indexedMap
                                        (\coords s ->
                                            if coords == ( I2, I3 ) then
                                                subBoard

                                            else
                                                s
                                        )
                                        initialBoard.board
                            }
                        )
        , let
            currentBoard =
                fromString Player.O
                    (Just ( I2, I2 ))
                    """
             _ _ _ | _ _ _ | _ _ _
             _ _ _ | _ _ _ | _ _ _
             _ _ _ | _ _ _ | _ _ _
            -------+-------+-------
             _ _ _ | _ _ _ | _ _ _
             _ _ _ | o _ o | _ _ _
             _ _ _ | _ _ _ | _ _ _
            -------+-------+-------
             _ _ _ | _ _ _ | _ _ _
             _ _ _ | _ _ _ | _ _ _
             _ _ _ | _ _ _ | _ _ _
            """
                    |> orCrash

            move =
                { boardCoords = ( I2, I2 ), cellCoords = ( I2, I2 ) }

            nextBoardCoords =
                (performMove Player.O move currentBoard).currentBoardCoords
          in
          test "should send the opposite player to another board if the current one has been won" <|
            \_ ->
                nextBoardCoords
                    |> Expect.equal
                        Nothing
        ]
