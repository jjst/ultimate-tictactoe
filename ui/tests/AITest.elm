module AITest exposing (tests)

import AI
import Evaluator exposing (Evaluator)
import Expect
import Player
import Random
import Test exposing (Test, describe, test)
import TicTacToe as T
import Tuple3 exposing (..)
import UltimateTicTacToe exposing (..)


evaluator : Evaluator
evaluator =
    Evaluator.init ()


orCrash : Result String a -> a
orCrash result =
    case result of
        Err s ->
            -- Thanks Elm 0.19 for making this painful.
            Debug.todo s

        Ok a ->
            a


tests : Test
tests =
    describe "validMovesOnBoard"
        [ let
            str =
                """
            o o o
            _ _ _
            _ _ _
            """

            board =
                T.fromString str |> orCrash
          in
          test "returns no valid moves if board is won" <|
            \_ ->
                AI.validMovesOnBoard board
                    |> Expect.equal
                        []
        , let
            str =
                """
            o o x
            x _ _
            _ x x
            """

            board =
                T.fromString str |> orCrash
          in
          test "returns valid moves" <|
            \_ ->
                AI.validMovesOnBoard board
                    |> Expect.equal
                        [ ( I2, I2 ), ( I2, I3 ), ( I3, I1 ) ]
        , let
            currentBoard =
                fromString Player.O
                    (Just ( I2, I2 ))
                    """
             _ _ _ | _ _ _ | _ _ _
             _ _ _ | o o o | _ _ _
             _ _ _ | _ _ _ | _ _ _
            -------+-------+-------
             _ _ _ | _ _ _ | _ _ _
             _ _ _ | o o _ | _ _ _
             _ _ _ | _ _ _ | _ _ _
            -------+-------+-------
             _ _ _ | _ _ _ | _ _ _
             _ _ _ | o o o | _ _ _
             _ _ _ | _ _ _ | _ _ _
            """
                    |> orCrash
          in
          test "has the correct number of valid moves" <|
            \_ ->
                List.length (AI.validMoves currentBoard)
                    |> Expect.equal
                        7
        , let
            moves difficulty player =
                fromString player
                    (Just ( I2, I2 ))
                    (String.replace "p"
                        (String.toLower (Player.toString player))
                        """
                 _ _ _ | _ _ _ | _ _ _
                 _ _ _ | p p p | _ _ _
                 _ _ _ | _ _ _ | _ _ _
                -------+-------+-------
                 _ _ _ | _ _ _ | _ _ _
                 _ _ _ | p p _ | _ _ _
                 _ _ _ | _ _ _ | _ _ _
                -------+-------+-------
                 _ _ _ | _ _ _ | _ _ _
                 _ _ _ | p p p | _ _ _
                 _ _ _ | _ _ _ | _ _ _
                """
                    )
                    |> orCrash
                    |> AI.moveGenerator evaluator difficulty
                    |> Random.list 20
                    |> (\generator -> Random.step generator (Random.initialSeed 1))
                    |> Tuple.first
          in
          describe "always takes a win, on either side"
            (List.map
                (\( name, difficulty ) ->
                    test name <|
                        \_ ->
                            List.concatMap (moves difficulty) [ Player.X, Player.O ]
                                |> Expect.equal (List.repeat 40 (Just { boardCoords = ( I2, I2 ), cellCoords = ( I2, I3 ) }))
                )
                [ ( "Easy", AI.Easy ), ( "Normal", AI.Normal ), ( "Hard", AI.Hard ) ]
            )
        , let
            -- The last cell of the first row sends X to a board that wins the game
            sendsToWin move =
                Maybe.map .cellCoords move == Just ( I1, I3 )

            moves difficulty =
                fromString Player.O
                    (Just ( I3, I3 ))
                    """
                 x x x | x x x | x x _
                 o o _ | _ o _ | _ _ _
                 _ _ _ | _ o _ | o _ _
                -------+-------+-------
                 _ _ _ | _ _ _ | _ _ _
                 _ _ _ | o _ _ | _ _ _
                 _ _ _ | _ _ _ | _ _ _
                -------+-------+-------
                 _ _ _ | _ _ _ | _ _ _
                 _ _ _ | _ _ o | _ _ _
                 _ _ _ | _ _ _ | _ _ o
                """
                    |> orCrash
                    |> AI.moveGenerator evaluator difficulty
                    |> Random.list 50
                    |> (\generator -> Random.step generator (Random.initialSeed 1))
                    |> Tuple.first
          in
          describe "never gives away the game on the next move"
            (List.map
                (\( name, difficulty ) ->
                    test name <|
                        \_ ->
                            List.filter sendsToWin (moves difficulty)
                                |> Expect.equal []
                )
                [ ( "Easy", AI.Easy ), ( "Normal", AI.Normal ), ( "Hard", AI.Hard ) ]
            )
        ]
