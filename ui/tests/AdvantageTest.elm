module AdvantageTest exposing (tests)

import Advantage
import Expect exposing (FloatingPointTolerance(..))
import Html.Attributes as HA
import Player exposing (Player(..))
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector exposing (attribute)
import Tuple3 exposing (Index(..))
import UltimateTicTacToe exposing (GameState)


shareOfO : Result String GameState -> Float
shareOfO state =
    case Result.map (List.singleton >> Advantage.evaluate) state of
        Ok [ share ] ->
            share

        _ ->
            Debug.todo "Invalid board"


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
                    |> Expect.within (Absolute 0.05) 0.5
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
                [ ( 0.52, "The game is even" )
                , ( 0.4, "X is slightly ahead" )
                , ( 0.6, "O is slightly ahead" )
                , ( 0.1, "X is well ahead" )
                , ( 0.9, "O is well ahead" )
                ]
            )
        ]
