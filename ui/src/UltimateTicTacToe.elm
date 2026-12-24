module UltimateTicTacToe exposing (GameState, Move, UltimateTicTacToeBoard, boardOwner, fromString, history, init, isValidMove, moveIsInCurrentBoard, performMove, performMoveFor, renderTicTacToeBoard, rewind, svgView, transpose, winner)

import Board exposing (..)
import Cell
import List as L
import Player exposing (..)
import Regex
import Sizes
import Svg exposing (..)
import Svg.Attributes exposing (..)
import SvgUtils
import TicTacToe exposing (TicTacToeBoard)
import TicTacToeBase exposing (grid, strikeThrough)
import Tuple3 as T3


type alias UltimateTicTacToeBoard =
    Board TicTacToeBoard



-- MODEL


type alias GameState =
    { board : UltimateTicTacToeBoard
    , currentPlayer : Player
    , currentBoardCoords : Maybe Board.Coords
    , moves : List Move -- Latest first
    }


type alias Move =
    { boardCoords : Board.Coords
    , cellCoords : Board.Coords
    }


init : GameState
init =
    { board = T3.fill (T3.fill TicTacToe.init)
    , currentPlayer = X
    , currentBoardCoords = Nothing
    , moves = []
    }


transpose : List (List a) -> List (List a)
transpose ll =
    case ll of
        [] ->
            []

        [] :: xss ->
            transpose xss

        (x :: xs) :: xss ->
            let
                heads =
                    List.filterMap List.head xss

                tails =
                    List.filterMap List.tail xss
            in
            (x :: heads) :: transpose (xs :: tails)


fromString : Player -> Maybe Board.Coords -> String -> Result String GameState
fromString player currentBoardCoords str =
    let
        liftResult : List (Result a b) -> Result a (List b)
        liftResult list =
            list |> L.foldr (\result listResult -> listResult |> Result.andThen (\items -> Result.map (\a -> (::) a items) result)) (Ok [])

        horizontalSeparator : Regex.Regex
        horizontalSeparator =
            Maybe.withDefault Regex.never <|
                Regex.fromString "-.+"

        subBoardsAsStrings : List (List String)
        subBoardsAsStrings =
            str
                |> Regex.split horizontalSeparator
                |> List.map (String.trim >> String.lines >> List.map (String.trim >> String.split "|") >> transpose >> List.map (String.join "\n"))

        subBoards =
            subBoardsAsStrings
                |> List.map (List.map TicTacToe.fromString >> liftResult)
                |> liftResult

        boardResult =
            Result.map
                (L.map
                    (T3.fromList >> Result.fromMaybe "Wrong number of items in row")
                )
                subBoards
                |> Result.andThen liftResult
                |> Result.andThen (T3.fromList >> Result.fromMaybe "Wrong number of rows")
    in
    boardResult
        |> Result.map
            (\b ->
                { board = b
                , currentBoardCoords = currentBoardCoords
                , currentPlayer = player
                , moves = []
                }
            )


boardOwner : TicTacToeBoard -> Maybe Player
boardOwner board =
    case TicTacToe.winner board of
        Nothing ->
            Nothing

        Just theWinner ->
            case theWinner of
                Left player ->
                    Just player

                Right Draw ->
                    Nothing


winner : UltimateTicTacToeBoard -> Maybe Winner
winner board =
    case Board.winner boardOwner board of
        Just theWinner ->
            Just theWinner

        Nothing ->
            -- Drawn boards have no owner, but they are finished all the same
            if board |> flatten |> L.all (\b -> TicTacToe.winner b /= Nothing) then
                Just (Right Draw)

            else
                Nothing



-- UPDATE


isValidMove : Move -> GameState -> Bool
isValidMove move ({ board, currentBoardCoords } as model) =
    let
        ticTacToeBoard =
            get move.boardCoords board

        ticTacToeCell =
            get move.cellCoords ticTacToeBoard
    in
    moveIsInCurrentBoard move model && TicTacToe.winner ticTacToeBoard == Nothing && ticTacToeCell == Nothing


moveIsInCurrentBoard : Move -> GameState -> Bool
moveIsInCurrentBoard move model =
    case model.currentBoardCoords of
        Nothing ->
            True

        Just c ->
            c == move.boardCoords


performMoveFor : Player -> Move -> UltimateTicTacToeBoard -> UltimateTicTacToeBoard
performMoveFor player { boardCoords, cellCoords } board =
    board
        |> indexedMap
            (\( i, j ) subBoard ->
                if boardCoords == ( i, j ) then
                    TicTacToe.performMoveFor player cellCoords subBoard

                else
                    subBoard
            )


performMove : Player -> Move -> GameState -> GameState
performMove player ({ boardCoords, cellCoords } as move) ({ board, currentPlayer, currentBoardCoords } as model) =
    if player == currentPlayer && isValidMove move model && (winner board == Nothing) then
        let
            nextPlayer =
                opponent currentPlayer

            updatedBoard =
                performMoveFor currentPlayer move board

            updatedBoardWinner =
                TicTacToe.winner (get cellCoords updatedBoard)
        in
        { board = updatedBoard
        , currentPlayer = nextPlayer
        , currentBoardCoords =
            if updatedBoardWinner == Nothing then
                Just cellCoords

            else
                Nothing
        , moves = move :: model.moves
        }

    else
        model


{-| The game as it was after the given number of moves.
-}
rewind : Int -> GameState -> GameState
rewind count game =
    game.moves
        |> List.reverse
        |> List.take count
        |> List.foldl playNext (start game)


{-| The game before its first move, then after each move.
-}
history : GameState -> List GameState
history game =
    game.moves
        |> List.foldr (\move ( state, earlier ) -> ( playNext move state, state :: earlier )) ( start game, [] )
        |> (\( state, earlier ) -> List.reverse (state :: earlier))


playNext : Move -> GameState -> GameState
playNext move state =
    performMove state.currentPlayer move state


{-| An empty board, with the player who started this game.
-}
start : GameState -> GameState
start { currentPlayer, moves } =
    let
        starter =
            if modBy 2 (List.length moves) == 0 then
                currentPlayer

            else
                opponent currentPlayer
    in
    { init | currentPlayer = starter }



-- VIEW


{-| The board, as seen by the given player. Without one, nobody can play on it and it
does not show whose turn it is.
-}
svgView : (Move -> msg) -> Maybe Player -> GameState -> Svg msg
svgView f playingAs ({ board, currentPlayer } as model) =
    let
        ghost =
            case playingAs of
                Nothing ->
                    Nothing

                Just p ->
                    if currentPlayer == p then
                        Just p

                    else
                        Nothing

        cells =
            g [] (flatten <| indexedMap (renderTicTacToeBoard f ghost playingAs model) board)

        st =
            case ( winningRow boardOwner board, winner board ) of
                ( Just ( first, _, last ), Just theWinner ) ->
                    case theWinner of
                        Left Player.O ->
                            [ strikeThrough "red" Sizes.cellSize first last ]

                        Left Player.X ->
                            [ strikeThrough "blue" Sizes.cellSize first last ]

                        _ ->
                            []

                _ ->
                    []
    in
    g [] ([ cells, grid 15 Sizes.cellSize ] ++ st)


renderTicTacToeBoard : (Move -> msg) -> Maybe Player -> Maybe Player -> GameState -> Coords -> TicTacToeBoard -> Svg msg
renderTicTacToeBoard f maybeGhost playingAs model (( i, j ) as coords) ticTacToeBoard =
    let
        boardIsOutOfPlay =
            isOutOfPlay model coords ticTacToeBoard

        ghost =
            if boardIsOutOfPlay then
                Nothing

            else
                maybeGhost

        target =
            if boardIsOutOfPlay || playingAs == Nothing then
                Nothing

            else
                Just model.currentPlayer

        renderedBoard =
            TicTacToe.render (\cellCoords -> f { boardCoords = coords, cellCoords = cellCoords }) ghost ticTacToeBoard

        boardWinner =
            TicTacToe.winner ticTacToeBoard

        winningMark =
            case boardWinner of
                Just (Left Player.X) ->
                    [ g [ class "animated-meta-cross" ] [ Cell.drawCross |> SvgUtils.scale (toFloat Sizes.boardSize / 100.0) ] ]

                Just (Left Player.O) ->
                    [ g [ class "animated-meta-circle" ] [ Cell.drawCircle |> SvgUtils.scale (toFloat Sizes.boardSize / 100.0) ] ]

                _ ->
                    []

        boardClass =
            if boardIsOutOfPlay then
                "inactive-board"

            else
                "active-board"

        group =
            g [] ([ viewTarget target, g [ class boardClass ] [ renderedBoard ] ] ++ winningMark)
    in
    group
        |> SvgUtils.scale (1.0 / 3.0)
        |> SvgUtils.translate (toFloat (T3.toInt i * Sizes.cellSize)) (toFloat (T3.toInt j * Sizes.cellSize))


{-| Tints a small board where the given player may play. It stops where
the lines of the small board do.

It is there even without a player. Adding or removing it would make Elm draw the
small board again, and replay the animations of all its marks.

-}
viewTarget : Maybe Player -> Svg msg
viewTarget maybePlayer =
    let
        color =
            maybePlayer |> Maybe.map (Player.toString >> String.toLower) |> Maybe.withDefault ""

        margin =
            String.fromInt Sizes.smallBoardMargin

        size =
            String.fromInt (Sizes.boardSize - 2 * Sizes.smallBoardMargin)
    in
    rect
        [ class ("target " ++ color)
        , x margin
        , y margin
        , width size
        , height size
        ]
        []


isOutOfPlay : GameState -> Coords -> TicTacToeBoard -> Bool
isOutOfPlay model boardCoords ticTacToeBoard =
    case winner model.board of
        Just _ ->
            True

        _ ->
            case model.currentBoardCoords of
                Just cds ->
                    boardCoords /= cds

                Nothing ->
                    TicTacToe.winner ticTacToeBoard /= Nothing
