module AITest exposing (tests)

import AI
import Expect
import Player
import Test exposing (Test, describe, test)
import TicTacToe as T
import Tuple3 exposing (..)
import UltimateTicTacToe exposing (..)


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
            currentBoard =
                fromString Player.O
                    (Just ( I2, I2 ))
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
                    |> orCrash
          in
          test "evalPosition gives 0 value if nothing played" <|
            \_ ->
                AI.evalPosition currentBoard
                    |> Expect.equal
                        { o = 8, x = 8 }
        , let
            currentBoard =
                fromString Player.O
                    Nothing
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
                    |> orCrash
          in
          test "evalPosition gives 20 bonus if free to play anywhere" <|
            \_ ->
                AI.evalPosition currentBoard
                    |> Expect.equal
                        { o = 28, x = 8 }
        , let
            currentBoard =
                fromString Player.X
                    Nothing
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
                    |> orCrash
          in
          test "evalPosition gives 20 bonus to opponent if free to play anywhere" <|
            \_ ->
                AI.evalPosition currentBoard
                    |> Expect.equal
                        { o = 8, x = 28 }
        , let
            currentBoard =
                fromString Player.X
                    (Just ( I2, I2 ))
                    """
                 _ _ _ | _ _ _ | _ _ _
                 _ _ _ | _ _ _ | _ _ _
                 _ _ _ | _ _ _ | x _ _
                -------+-------+-------
                 _ _ _ | _ _ _ | _ _ _
                 _ _ _ | _ _ _ | _ _ _
                 _ _ _ | _ _ _ | _ _ _
                -------+-------+-------
                 _ _ _ | _ _ _ | _ _ _
                 _ _ _ | _ _ _ | _ _ _
                 _ _ _ | _ _ _ | _ _ _
                """
                    |> orCrash
          in
          test "evalPosition multiplies expected row values to determine score" <|
            \_ ->
                AI.evalPosition currentBoard
                    |> Expect.equal
                        { o = 8, x = 11 }

        -- 5 rows score 1, 3 rows score 2
        , let
            board =
                T.fromString
                    """
                o o _
                _ _ _
                _ _ _
                """
                    |> orCrash

            row =
                [ board, board, board ]
          in
          test "computes the product of the scores of each board to evaluate a row" <|
            \_ ->
                AI.scoreRow Player.O row
                    |> Expect.equal
                        64
        , let
            board1 =
                T.fromString
                    """
                o _ _
                _ _ _
                _ _ _
                """
                    |> orCrash

            board2 =
                T.fromString
                    """
                _ _ _
                _ _ _
                _ _ _
                """
                    |> orCrash

            row =
                [ board1, board2, board2 ]
          in
          test "computes the product of the scores of each board to evaluate a row 2" <|
            \_ ->
                AI.scoreRow Player.O row
                    |> Expect.equal
                        2
        , let
            board =
                T.fromString
                    """
                o o _
                _ _ _
                _ _ _
                """
                    |> orCrash
          in
          test "gives a score of 4 to a tictactoe with 2 in a row" <|
            \_ ->
                AI.score Player.O board
                    |> Expect.equal
                        4
        , let
            board =
                T.fromString
                    """
                o o o
                _ _ _
                _ _ _
                """
                    |> orCrash
          in
          test "gives a score of 6 to a won tictactoe" <|
            \_ ->
                AI.score Player.O board
                    |> Expect.equal
                        6
        , let
            board =
                T.fromString
                    """
                o o o
                _ _ _
                _ _ _
                """
                    |> orCrash
          in
          test "gives a score of 0 to a lost tictactoe" <|
            \_ ->
                AI.score Player.X board
                    |> Expect.equal
                        0
        , let
            board =
                T.fromString
                    """
                o x o
                x o x
                o o x
                """
                    |> orCrash
          in
          test "gives a score of 0 to a draw tictactoe" <|
            \_ ->
                AI.score Player.X board
                    |> Expect.equal
                        0
        , let
            board =
                T.fromString
                    """
                _ x _
                x o o
                x o x
                """
                    |> orCrash
          in
          test "gives a score of 0 to an unwinnable tictactoe" <|
            \_ ->
                AI.score Player.O board
                    |> Expect.equal
                        0
        , let
            board =
                T.fromString
                    """
                _ x _
                _ _ _
                o _ _
                """
                    |> orCrash
          in
          test "gives a score of 2 to one in a row" <|
            \_ ->
                AI.score Player.O board
                    |> Expect.equal
                        2
        , let
            board =
                T.fromString
                    """
                _ x _
                _ _ _
                _ o x
                """
                    |> orCrash
          in
          test "gives a score of 1 to none in a row" <|
            \_ ->
                AI.score Player.O board
                    |> Expect.equal
                        1
        , let
            board =
                T.fromString
                    """
                _ _ _
                _ _ _
                _ _ _
                """
                    |> orCrash
          in
          test "gives a score of 1 to an empty board" <|
            \_ ->
                AI.score Player.O board
                    |> Expect.equal
                        1
        , let
            board =
                T.fromString
                    """
                _ _ _
                _ _ _
                x _ _
                """
                    |> orCrash
          in
          test "gives a score of 2 to this board" <|
            \_ ->
                AI.score Player.X board
                    |> Expect.equal
                        2
        , let
            bestMove player =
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
                    |> AI.scoreMoves
                    |> List.head
                    |> Maybe.map (\{ move, score } -> ( move, score ))
          in
          test "finds the winning move on either side" <|
            \_ ->
                List.map bestMove [ Player.X, Player.O ]
                    |> Expect.equal (List.repeat 2 (Just ( { boardCoords = ( I2, I2 ), cellCoords = ( I2, I3 ) }, AI.maxScore )))
        ]
