module Advantage exposing (Evaluator, evaluate, evaluator, leadFor, view)

{-| How far ahead each player is, if both play well from here.

Like the bar on chess sites, this comes from looking ahead: a good move leaves the share
about where it was, because it was already expected, and a mistake moves it.

The numbers are a trend rather than real odds.

-}

import Array exposing (Array)
import Board
import Cell exposing (Cell)
import Html exposing (Html, div, text)
import Html.Attributes as HA
import Player exposing (Player(..))
import TicTacToe exposing (TicTacToeBoard)
import UltimateTicTacToe exposing (GameState)



-- SMALL BOARDS


{-| All there is to know about a small board.

The chances are how likely each player is to win it, if it were filled at random.

-}
type alias SmallBoard =
    { index : Int
    , x : Float
    , o : Float
    , isOver : Bool
    , xCanWin : Bool -- With a single move
    , oCanWin : Bool
    , emptyCells : List EmptyCell
    }


type alias EmptyCell =
    { number : Int
    , value : Int -- What its digit is worth in the index of the board
    }


{-| Every possible small board, by index. Looking ahead goes through thousands of
positions, so nothing about a small board is computed twice.
-}
type Evaluator
    = Evaluator (Array SmallBoard)


unknownBoard : SmallBoard
unknownBoard =
    { index = 0, x = 0, o = 0, isOver = True, xCanWin = False, oCanWin = False, emptyCells = [] }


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

                Just player ->
                    playerDigit player
    in
    board |> Board.flatten |> List.foldr (\cell index -> digit cell + 3 * index) 0


playerDigit : Player -> Int
playerDigit player =
    case player of
        X ->
            1

        O ->
            2


cells : List EmptyCell
cells =
    List.range 0 8 |> List.map (\number -> { number = number, value = 3 ^ number })


digitAt : Int -> Int -> Int
digitAt index value =
    modBy 3 (index // value)


boardAt : Array SmallBoard -> Int -> SmallBoard
boardAt table index =
    Array.get index table |> Maybe.withDefault unknownBoard


{-| This takes a while, so do it once, and only when needed. A top-level constant would
slow down the page every time it loads.
-}
evaluator : () -> Evaluator
evaluator () =
    let
        size =
            3 ^ 9
    in
    -- Adding a mark always gives a higher index, so start from the end
    List.range 0 (size - 1)
        |> List.foldr (\index table -> Array.set index (computeBoard table index) table) (Array.repeat size unknownBoard)
        |> Evaluator


computeBoard : Array SmallBoard -> Int -> SmallBoard
computeBoard table index =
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
        { unknownBoard | index = index, x = 1 }

    else if hasWon 2 then
        { unknownBoard | index = index, o = 1 }

    else
        case List.filter (\{ value } -> digitAt index value == 0) cells of
            [] ->
                { unknownBoard | index = index }

            emptyCells ->
                let
                    afterX =
                        List.map (\{ value } -> boardAt table (index + value)) emptyCells

                    afterO =
                        List.map (\{ value } -> boardAt table (index + 2 * value)) emptyCells

                    next =
                        afterX ++ afterO
                in
                { index = index
                , x = average (List.map .x next)
                , o = average (List.map .o next)
                , isOver = False

                -- Only a board that is already won is certain to be won
                , xCanWin = List.any (\{ x } -> x == 1) afterX
                , oCanWin = List.any (\{ o } -> o == 1) afterO
                , emptyCells = emptyCells
                }


average : List Float -> Float
average values =
    List.sum values / toFloat (List.length values)



-- WHOLE GAME


type alias Position =
    { boards : Array SmallBoard
    , player : Player
    , target : Maybe Int -- The board to play on, or nothing for any of them
    }


{-| The share of O in this position, from 0 to 1. X has the rest.
-}
evaluate : Evaluator -> GameState -> Float
evaluate table gameState =
    -- The estimate at the end of a search depends on whose turn it is there. With a
    -- single depth that would be the other player after each move, and the share would
    -- go back and forth. Two depths in a row always end once on each player's turn.
    toShare (leadFor table [ 3, 4 ] O gameState)


{-| How far ahead the given player is, on average over searches of the given depths. It is
negative when they are behind.

Use this to compare positions. The share rounds to 1 when a win is certain, which hides
the difference between a game that is won and one that is about to be.

-}
leadFor : Evaluator -> List Int -> Player -> GameState -> Float
leadFor (Evaluator table) depths player { board, currentPlayer, currentBoardCoords } =
    let
        position =
            { boards = board |> Board.flatten |> List.map (boardIndex >> boardAt table) |> Array.fromList
            , player = currentPlayer
            , target = currentBoardCoords |> Maybe.andThen boardNumber
            }

        lookAhead depth =
            search table depth -infinity infinity position
    in
    if hasThreeInARow player position.boards then
        infinity

    else if hasThreeInARow (Player.opponent player) position.boards then
        -infinity

    else
        sign player * sign currentPlayer * average (List.map lookAhead depths)


boardNumber : Board.Coords -> Maybe Int
boardNumber coords =
    UltimateTicTacToe.init.board
        |> Board.indexedMap (\boardCoords _ -> boardCoords)
        |> Board.flatten
        |> List.indexedMap Tuple.pair
        |> List.filter (\( _, boardCoords ) -> boardCoords == coords)
        |> List.head
        |> Maybe.map Tuple.first


toShare : Float -> Float
toShare value =
    1 / (1 + e ^ -value)


infinity : Float
infinity =
    1 / 0


{-| Far more than any estimate, so that the winner has the whole bar.
-}
winScore : Float
winScore =
    100


sign : Player -> Float
sign player =
    case player of
        X ->
            -1

        O ->
            1



-- LOOKING AHEAD


type alias Move =
    { number : Int
    , played : SmallBoard
    , target : Maybe Int
    , winsBoard : Bool
    }


{-| The score of the current player after the best moves of both, by negamax with
alpha-beta pruning: `alpha` and `beta` are the scores that the current player and the
opponent can already get elsewhere.
-}
search : Array SmallBoard -> Int -> Float -> Float -> Position -> Float
search table depth alpha beta position =
    if depth == 0 then
        sign position.player * estimate position

    else
        case possibleMoves table position of
            [] ->
                0

            moves ->
                bestScore table depth alpha beta position moves -infinity


bestScore : Array SmallBoard -> Int -> Float -> Float -> Position -> List Move -> Float -> Float
bestScore table depth alpha beta position moves best =
    case moves of
        [] ->
            best

        move :: otherMoves ->
            let
                boards =
                    Array.set move.number move.played position.boards

                score =
                    if move.winsBoard && hasThreeInARow position.player boards then
                        winScore

                    else
                        -(search table
                            (depth - 1)
                            -beta
                            -alpha
                            { boards = boards, player = Player.opponent position.player, target = move.target }
                         )

                newAlpha =
                    max alpha score
            in
            if newAlpha >= beta then
                max best score

            else
                bestScore table depth newAlpha beta position otherMoves (max best score)


{-| Most promising moves first, which lets the search skip more of the others.
-}
possibleMoves : Array SmallBoard -> Position -> List Move
possibleMoves table { boards, player, target } =
    let
        movesOn number =
            let
                board =
                    boardAt boards number
            in
            List.map (moveTo number board) board.emptyCells

        moveTo number board cell =
            let
                played =
                    boardAt table (board.index + playerDigit player * cell.value)

                sentTo =
                    if cell.number == number then
                        played

                    else
                        boardAt boards cell.number
            in
            { number = number
            , played = played
            , target =
                if sentTo.isOver then
                    Nothing

                else
                    Just cell.number
            , winsBoard = chanceOf player played == 1
            }

        priority move =
            if move.winsBoard then
                0

            else if move.target /= Nothing then
                1

            else
                2
    in
    (case target of
        Just number ->
            movesOn number

        Nothing ->
            List.concatMap movesOn (List.range 0 8)
    )
        |> List.sortBy priority


chanceOf : Player -> SmallBoard -> Float
chanceOf player =
    case player of
        X ->
            .x

        O ->
            .o


rows : List ( Int, Int, Int )
rows =
    [ ( 0, 1, 2 ), ( 3, 4, 5 ), ( 6, 7, 8 ), ( 0, 3, 6 ), ( 1, 4, 7 ), ( 2, 5, 8 ), ( 0, 4, 8 ), ( 2, 4, 6 ) ]


hasThreeInARow : Player -> Array SmallBoard -> Bool
hasThreeInARow player boards =
    let
        isWon number =
            chanceOf player (boardAt boards number) == 1
    in
    List.any (\( a, b, c ) -> isWon a && isWon b && isWon c) rows



-- ESTIMATE


{-| A guess without looking ahead. Positive when O is ahead, negative when X is.

The weights were fitted to the results of 8,000 games the AI played against itself.

-}
estimate : Position -> Float
estimate { boards, player, target } =
    let
        -- The rows already count every board, so this corrects that a little
        correction =
            boards
                |> Array.foldl (\{ x, o } ( number, total ) -> ( number + 1, total + boardWeight number * (o - x) )) ( 0, 0 )
                |> Tuple.second

        currentRowsLead =
            rowsLead boards

        -- How much the current player would gain on the big board by winning a small one now
        gain number =
            let
                board =
                    boardAt boards number
            in
            case player of
                X ->
                    if board.xCanWin then
                        currentRowsLead - rowsLead (Array.set number { board | x = 1, o = 0 } boards)

                    else
                        0

                O ->
                    if board.oCanWin then
                        rowsLead (Array.set number { board | x = 0, o = 1 } boards) - currentRowsLead

                    else
                        0

        turn =
            case target of
                Just number ->
                    0.087 + 0.668 * gain number

                Nothing ->
                    0.194 + 0.668 * (List.range 0 8 |> List.map gain |> List.maximum |> Maybe.withDefault 0)
    in
    1.981 * currentRowsLead - correction + sign player * turn


boardWeight : Int -> Float
boardWeight number =
    if number == 4 then
        0.198

    else if modBy 2 number == 0 then
        -- Corners
        0.212

    else
        0.163


{-| Compares how likely the players are to win the three boards of a row, for all rows.
-}
rowsLead : Array SmallBoard -> Float
rowsLead boards =
    let
        rowLead ( a, b, c ) total =
            let
                first =
                    boardAt boards a

                second =
                    boardAt boards b

                third =
                    boardAt boards c
            in
            total + first.o * second.o * third.o - first.x * second.x * third.x
    in
    List.foldl rowLead 0 rows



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
    if lead < 0.1 then
        "The game is even"

    else if lead < 0.2 then
        leader ++ " is slightly ahead"

    else
        leader ++ " is well ahead"
