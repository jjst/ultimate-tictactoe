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
        , test "is a draw when all boards are finished without three in a row, even if some are drawn" <|
            \_ ->
                (drawnGame "o").board
                    |> winner
                    |> Expect.equal (Just (Player.Right Player.Draw))
        , test "is not over while a board is still in play" <|
            \_ ->
                (drawnGame "_").board
                    |> winner
                    |> Expect.equal Nothing
        ]


{-| A game nobody can win. The given cell is the last one of the center board,
which ends in a draw if it is taken by O.
-}
drawnGame : String -> GameState
drawnGame lastCell =
    fromString Player.X
        Nothing
        ("""
             x x x | o o o | x x x
             o o _ | x x _ | o o _
             _ _ _ | _ _ _ | _ _ _
            -------+-------+-------
             x x x | x o x | o o o
             o o _ | x """ ++ lastCell ++ """ o | x x _
             _ _ _ | o x x | _ _ _
            -------+-------+-------
             o o o | x x x | o o o
             x x _ | o o _ | x x _
             _ _ _ | _ _ _ | _ _ _
            """)
        |> orCrash
