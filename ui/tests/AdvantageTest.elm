module AdvantageTest exposing (tests)

import Advantage
import Evaluator exposing (Evaluator)
import Expect exposing (FloatingPointTolerance(..))
import Html.Attributes as HA
import Player exposing (Player(..))
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector exposing (attribute)
import Tuple3 exposing (Index(..))
import UltimateTicTacToe exposing (GameState)


evaluator : Evaluator
evaluator =
    Evaluator.init ()


shareOfO : Result String GameState -> Float
shareOfO state =
    case state of
        Ok game ->
            Advantage.evaluate evaluator game

        Err _ ->
            Debug.todo "Invalid board"


{-| O has to play on the last board, and the last cell of its first row sends X to a winning board.
-}
oToMove : Result String GameState
oToMove =
    UltimateTicTacToe.fromString O (Just ( I3, I3 )) xAboutToWin


play : Index -> Index -> Result String GameState -> Result String GameState
play row column =
    Result.map (\game -> UltimateTicTacToe.performMove game.currentPlayer { boardCoords = ( I3, I3 ), cellCoords = ( row, column ) } game)


{-| Good moves for both players, from an empty board.
-}
goodOpening : List UltimateTicTacToe.Move
goodOpening =
    [ { boardCoords = ( I2, I2 ), cellCoords = ( I2, I2 ) }
    , { boardCoords = ( I2, I2 ), cellCoords = ( I1, I3 ) }
    , { boardCoords = ( I1, I3 ), cellCoords = ( I1, I3 ) }
    , { boardCoords = ( I1, I3 ), cellCoords = ( I3, I3 ) }
    , { boardCoords = ( I3, I3 ), cellCoords = ( I3, I3 ) }
    , { boardCoords = ( I3, I3 ), cellCoords = ( I3, I1 ) }
    , { boardCoords = ( I3, I1 ), cellCoords = ( I3, I1 ) }
    ]


{-| X has won two boards of the top row, and can win the third one.
-}
xAboutToWin : String
xAboutToWin =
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


{-| Only the last board is open, and it cannot give anyone three in a row.
-}
drawn : String
drawn =
    """
     x x x | o o o | x x x
     _ _ _ | _ _ _ | _ _ _
     _ _ _ | _ _ _ | _ _ _
    -------+-------+-------
     x x x | o o o | o o o
     _ _ _ | _ _ _ | _ _ _
     _ _ _ | _ _ _ | _ _ _
    -------+-------+-------
     o o o | x x x | _ _ _
     _ _ _ | _ _ _ | _ _ _
     _ _ _ | _ _ _ | _ _ _
    """


swapMarks : String -> String
swapMarks =
    String.map
        (\char ->
            case char of
                'x' ->
                    'o'

                'o' ->
                    'x'

                _ ->
                    char
        )


tests : Test
tests =
    describe "The advantage"
        [ test "starts almost even" <|
            \_ ->
                shareOfO (Ok UltimateTicTacToe.init)
                    |> Expect.within (Absolute 0.1) 0.5
        , test "hardly changes after good moves" <|
            \_ ->
                goodOpening
                    |> List.foldl
                        (\move ( game, shares ) ->
                            let
                                next =
                                    UltimateTicTacToe.performMove game.currentPlayer move game
                            in
                            ( next, shareOfO (Ok next) :: shares )
                        )
                        ( UltimateTicTacToe.init, [ shareOfO (Ok UltimateTicTacToe.init) ] )
                    |> Tuple.second
                    |> (\shares -> Maybe.map2 (-) (List.maximum shares) (List.minimum shares))
                    |> Maybe.withDefault 1
                    |> Expect.lessThan 0.02
        , test "stays about the same when O avoids the trap" <|
            \_ ->
                shareOfO (play I3 I2 oToMove)
                    |> Expect.within (Absolute 0.02) (shareOfO oToMove)
        , test "goes to X as soon as O makes a losing move" <|
            \_ ->
                shareOfO (play I1 I3 oToMove)
                    |> Expect.within (Absolute 0.001) 0
        , test "goes to the winner once the game is over" <|
            \_ ->
                UltimateTicTacToe.fromString X (Just ( I1, I3 )) xAboutToWin
                    |> Result.map (UltimateTicTacToe.performMove X { boardCoords = ( I1, I3 ), cellCoords = ( I1, I3 ) })
                    |> shareOfO
                    |> Expect.within (Absolute 0.001) 0
        , test "is large for a player about to win" <|
            \_ ->
                shareOfO (UltimateTicTacToe.fromString X (Just ( I1, I3 )) xAboutToWin)
                    |> Expect.lessThan 0.2
        , test "is higher for a player who can win a board now" <|
            \_ ->
                shareOfO (UltimateTicTacToe.fromString X (Just ( I1, I3 )) xAboutToWin)
                    |> Expect.lessThan (shareOfO (UltimateTicTacToe.fromString X (Just ( I3, I3 )) xAboutToWin))
        , test "stays close to even when nobody can win any more" <|
            \_ ->
                shareOfO (UltimateTicTacToe.fromString X (Just ( I3, I3 )) drawn)
                    |> Expect.within (Absolute 0.1) 0.5
        , test "is the opposite when the players are swapped" <|
            \_ ->
                shareOfO (UltimateTicTacToe.fromString O (Just ( I1, I3 )) (swapMarks xAboutToWin))
                    |> Expect.within (Absolute 0.000001) (1 - shareOfO (UltimateTicTacToe.fromString X (Just ( I1, I3 )) xAboutToWin))
        , describe "is described in words"
            (List.map
                (\( share, label ) ->
                    test label <|
                        \_ ->
                            Advantage.view share
                                |> Query.fromHtml
                                |> Query.has [ attribute (HA.attribute "aria-label" label) ]
                )
                [ ( 0.42, "The game is even" )
                , ( 0.35, "X is slightly ahead" )
                , ( 0.65, "O is slightly ahead" )
                , ( 0.1, "X is well ahead" )
                , ( 0.9, "O is well ahead" )
                ]
            )
        ]
