module Advantage exposing (evaluate, view)

{-| How far ahead each player is, estimated from the marks on the board.

The numbers come from games the AI played against itself: positions where a player has a
70% share were won about 70% of the time. A clear lead is often underestimated, so treat
the share as a trend rather than as real odds.

-}

import Array exposing (Array)
import Board exposing (Board, Coords)
import Cell exposing (Cell)
import Html exposing (Html, div, text)
import Html.Attributes as HA
import Player exposing (Player(..))
import TicTacToe exposing (TicTacToeBoard)
import Tuple3
import UltimateTicTacToe exposing (GameState)



-- SMALL BOARDS


{-| How likely each player is to win a small board, if it were filled at random.
-}
type alias Chances =
    { x : Float
    , o : Float
    }


{-| The chances for every possible small board, indexed by `boardIndex`.
-}
type alias ChancesTable =
    Array Chances


noChance : Chances
noChance =
    { x = 0, o = 0 }


{-| Reads the cells as the digits of a number in base 3.
-}
boardIndex : TicTacToeBoard -> Int
boardIndex board =
    let
        digit : Cell -> Int
        digit cell =
            case cell of
                Nothing ->
                    0

                Just X ->
                    1

                Just O ->
                    2
    in
    board |> Board.flatten |> List.foldr (\cell index -> digit cell + 3 * index) 0


{-| What each of the nine digits of an index is worth.
-}
digitValues : List Int
digitValues =
    [ 1, 3, 9, 27, 81, 243, 729, 2187, 6561 ]


digitAt : Int -> Int -> Int
digitAt index value =
    modBy 3 (index // value)


chancesAt : ChancesTable -> Int -> Chances
chancesAt table index =
    Array.get index table |> Maybe.withDefault noChance


{-| This takes a while, so do it once, and only when needed. A top-level constant would
slow down the page every time it loads.
-}
buildTable : () -> ChancesTable
buildTable () =
    let
        size =
            3 ^ 9
    in
    -- Adding a mark always gives a higher index, so start from the end
    List.range 0 (size - 1)
        |> List.foldr (\index table -> Array.set index (computeChances table index) table) (Array.repeat size noChance)


computeChances : ChancesTable -> Int -> Chances
computeChances table index =
    let
        isFull a b c player =
            digitAt index a == player && digitAt index b == player && digitAt index c == player

        hasWon player =
            isFull 1 3 9 player
                || isFull 27 81 243 player
                || isFull 729 2187 6561 player
                || isFull 1 27 729 player
                || isFull 3 81 2187 player
                || isFull 9 243 6561 player
                || isFull 1 81 6561 player
                || isFull 9 81 729 player
    in
    if hasWon 1 then
        { x = 1, o = 0 }

    else if hasWon 2 then
        { x = 0, o = 1 }

    else
        case nextChances table index of
            [] ->
                noChance

            next ->
                { x = average (List.map .x next), o = average (List.map .o next) }


{-| The chances after each possible move of either player.
-}
nextChances : ChancesTable -> Int -> List Chances
nextChances table index =
    digitValues
        |> List.filter (\value -> digitAt index value == 0)
        |> List.concatMap (\value -> [ chancesAt table (index + value), chancesAt table (index + 2 * value) ])


average : List Float -> Float
average values =
    List.sum values / toFloat (List.length values)



-- WHOLE GAME


{-| The share of O in each of these positions, from 0 to 1. X has the rest.
-}
evaluate : List GameState -> List Float
evaluate states =
    let
        table =
            buildTable ()
    in
    List.map (score table >> toShare) states


toShare : Float -> Float
toShare value =
    1 / (1 + e ^ -value)


{-| Positive when O is ahead, negative when X is.

The weights were fitted to the results of 8,000 games the AI played against itself.

-}
score : ChancesTable -> GameState -> Float
score table { board, currentPlayer, currentBoardCoords } =
    let
        chances : Board Chances
        chances =
            Board.indexedMap (\_ -> boardIndex >> chancesAt table) board

        lead coords =
            Board.get coords chances |> (\{ x, o } -> o - x)

        ( centers, others ) =
            List.partition ((==) ( Tuple3.I2, Tuple3.I2 )) allCoords

        ( corners, edges ) =
            List.partition (\( i, j ) -> i /= Tuple3.I2 && j /= Tuple3.I2) others

        sumLeads =
            List.map lead >> List.sum

        sign =
            case currentPlayer of
                X ->
                    -1

                O ->
                    1

        -- How much the current player would gain on the big board by winning a small one now
        gain coords =
            if canWin table currentPlayer (Board.get coords board) then
                sign * (rowsLead (winBoard currentPlayer coords chances) - rowsLead chances)

            else
                0

        turn =
            case currentBoardCoords of
                Just coords ->
                    0.087 + 0.668 * gain coords

                Nothing ->
                    0.194 + 0.668 * (allCoords |> List.map gain |> List.maximum |> Maybe.withDefault 0)
    in
    -- The rows already count every board, so the other weights correct that a little
    (1.981 * rowsLead chances)
        - (0.198 * sumLeads centers)
        - (0.212 * sumLeads corners)
        - (0.163 * sumLeads edges)
        + (sign * turn)


allCoords : List Coords
allCoords =
    let
        range =
            Tuple3.toList Tuple3.range
    in
    List.concatMap (\i -> List.map (Tuple.pair i) range) range


{-| Compares how likely the players are to win the three boards of a row, for all rows.
-}
rowsLead : Board Chances -> Float
rowsLead chances =
    let
        rowLead ( a, b, c ) =
            let
                ( first, second, third ) =
                    ( Board.get a chances, Board.get b chances, Board.get c chances )
            in
            first.o * second.o * third.o - first.x * second.x * third.x
    in
    Board.allRows |> List.map rowLead |> List.sum


winBoard : Player -> Coords -> Board Chances -> Board Chances
winBoard player wonCoords =
    Board.indexedMap
        (\coords chances ->
            if coords /= wonCoords then
                chances

            else
                case player of
                    X ->
                        { x = 1, o = 0 }

                    O ->
                        { x = 0, o = 1 }
        )


{-| Whether the player can win this small board with a single move.
-}
canWin : ChancesTable -> Player -> TicTacToeBoard -> Bool
canWin table player board =
    let
        chanceOf =
            case player of
                X ->
                    .x

                O ->
                    .o
    in
    -- Only a board that is already won is certain to be won
    (TicTacToe.winner board == Nothing)
        && List.any (\chances -> chanceOf chances == 1) (nextChances table (boardIndex board))



-- VIEW


{-| A bar shared between the players.
-}
view : Float -> Html msg
view share =
    let
        part class size =
            div [ HA.class class, HA.style "flex-grow" (String.fromFloat size) ] []

        label =
            describe share
    in
    div [ HA.class "advantage", HA.attribute "role" "img", HA.attribute "aria-label" label, HA.title label ]
        [ div [ HA.class "turn-mark cross" ] [ text "X" ]
        , div [ HA.class "advantage-bar" ]
            [ part "advantage-x" (1 - share)
            , part "advantage-o" share
            ]
        , div [ HA.class "turn-mark circle" ] [ text "O" ]
        ]


describe : Float -> String
describe share =
    let
        leader =
            if share > 0.5 then
                "O"

            else
                "X"

        lead =
            abs (share - 0.5)
    in
    if lead < 0.05 then
        "The game is even"

    else if lead < 0.2 then
        leader ++ " is slightly ahead"

    else
        leader ++ " is well ahead"
