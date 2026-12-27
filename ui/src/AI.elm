module AI exposing (Difficulty(..), Skill, moveGenerator, nextMove, randomMoveGenerator, skilledMoveGenerator, validMoves, validMovesOnBoard)

import Board
import Evaluator exposing (Evaluator)
import Random
import Random.Extra
import TicTacToe
import UltimateTicTacToe exposing (GameState, Move, performMove)


type Difficulty
    = Easy
    | Normal
    | Hard


{-| How well the AI plays.

It looks ahead by each of the depths, counted after its own move, and takes the average.
Then each move loses a random part of the noise, in the units of the evaluator. A win is
worth far more than the noise, so the AI never misses one that it can see.

-}
type alias Skill =
    { depths : List Int
    , noise : Float
    }


{-| To change these, compare the results of `npm run ai-match`.
-}
skill : Difficulty -> Skill
skill difficulty =
    case difficulty of
        Easy ->
            { depths = [ 1 ], noise = 2.5 }

        Normal ->
            { depths = [ 1, 2 ], noise = 1 }

        Hard ->
            { depths = [ 3, 4 ], noise = 0 }


nextMove : (Maybe Move -> msg) -> Evaluator -> Difficulty -> GameState -> Cmd msg
nextMove f evaluator difficulty gameState =
    Random.generate f (moveGenerator evaluator difficulty gameState)


{-| Any valid move, but preferably one that wins a small board. It looks like a real
game, and takes no time to compute.
-}
randomMoveGenerator : GameState -> Random.Generator (Maybe Move)
randomMoveGenerator gameState =
    let
        moves =
            validMoves gameState

        winsBoard move =
            (performMove gameState.currentPlayer move gameState).board
                |> Board.get move.boardCoords
                |> UltimateTicTacToe.boardOwner
                |> (/=) Nothing
    in
    case List.filter winsBoard moves of
        [] ->
            Random.Extra.sample moves

        winningMoves ->
            Random.Extra.sample winningMoves


moveGenerator : Evaluator -> Difficulty -> GameState -> Random.Generator (Maybe Move)
moveGenerator evaluator difficulty =
    skilledMoveGenerator evaluator (skill difficulty)


{-| The move that leaves the player furthest ahead, or any of them if several do.
-}
skilledMoveGenerator : Evaluator -> Skill -> GameState -> Random.Generator (Maybe Move)
skilledMoveGenerator evaluator { depths, noise } gameState =
    let
        lead move =
            performMove gameState.currentPlayer move gameState
                |> Evaluator.leadFor evaluator depths gameState.currentPlayer

        scoredMove move =
            Random.float 0 noise |> Random.map (\penalty -> ( lead move - penalty, move ))

        pickBest scoredMoves =
            let
                best =
                    scoredMoves |> List.map Tuple.first |> List.maximum
            in
            scoredMoves
                |> List.filter (\( score, _ ) -> Just score == best)
                |> List.map Tuple.second
                |> Random.Extra.sample
    in
    validMoves gameState
        |> List.map scoredMove
        |> Random.Extra.sequence
        |> Random.andThen pickBest



-- List all valid moves given current state of the game


validMoves : GameState -> List Move
validMoves { board, currentPlayer, currentBoardCoords } =
    case UltimateTicTacToe.winner board of
        Nothing ->
            case currentBoardCoords of
                Nothing ->
                    let
                        moves : List Move
                        moves =
                            board
                                |> Board.indexedMap
                                    (\coords b ->
                                        b |> validMovesOnBoard |> List.map (\c -> { boardCoords = coords, cellCoords = c })
                                    )
                                |> Board.flatten
                                |> List.concat
                    in
                    moves

                Just coords ->
                    board
                        |> Board.get coords
                        |> validMovesOnBoard
                        |> List.map (\c -> { boardCoords = coords, cellCoords = c })

        _ ->
            []


validMovesOnBoard : TicTacToe.TicTacToeBoard -> List TicTacToe.Move
validMovesOnBoard ticTacToeBoard =
    case TicTacToe.winner ticTacToeBoard of
        Nothing ->
            ticTacToeBoard
                |> Board.indexedMap
                    (\coords cell ->
                        if cell == Nothing then
                            Just coords

                        else
                            Nothing
                    )
                |> Board.flatten
                |> List.filterMap identity

        _ ->
            []
