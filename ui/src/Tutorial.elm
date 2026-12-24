module Tutorial exposing (Model, Msg, init, update, view)

{-| A few pages explaining the rules, illustrated by the moves of an example game.
-}

import Board
import Effect exposing (Effect)
import Html exposing (Html, button, div, p, text)
import Html.Attributes as HA
import Html.Events exposing (onClick)
import Sizes
import Svg
import Svg.Attributes as SA
import Tuple3 as T3
import UltimateTicTacToe exposing (GameState, Move)
import Window



-- MODEL


{-| Each page opens just before the last move of its picture, then plays it.
-}
type alias Model =
    { page : Page
    , lastMovePlayed : Bool
    }


type Page
    = Goal
    | NextBoard
    | FreeChoice


type Msg
    = GoTo Page
    | PlayLastMove Page


init : (Msg -> msg) -> ( Model, Effect msg )
init toMsg =
    open toMsg Goal


{-| The pause lets the player see the position first. It must be longer than the
animations of the marks: the style sheet skips them until the last move is played.
-}
open : (Msg -> msg) -> Page -> ( Model, Effect msg )
open toMsg page =
    ( { page = page, lastMovePlayed = False }
    , Effect.Sleep 1300 (toMsg (PlayLastMove page))
    )



-- UPDATE


update : (Msg -> msg) -> Msg -> Model -> ( Model, Effect msg )
update toMsg msg model =
    case msg of
        GoTo page ->
            open toMsg page

        PlayLastMove page ->
            -- The player may have changed page meanwhile
            ( { model | lastMovePlayed = model.lastMovePlayed || page == model.page }
            , Effect.None
            )



-- EXAMPLE GAME


{-| X wins the middle column of small boards.
-}
exampleGame : List Move
exampleGame =
    [ move 5 3
    , move 3 5
    , move 5 6
    , move 6 5
    , move 5 9 -- X wins the center board
    , move 9 5 -- so X can now play anywhere
    , move 2 8
    , move 8 2
    , move 2 9
    , move 9 2
    , move 2 7 -- X wins the top board
    , move 7 8
    , move 8 1
    , move 1 8
    , move 8 4
    , move 4 8
    , move 8 7 -- X wins the bottom board, and the game
    ]


{-| Boards and cells are numbered from 1 to 9, in reading order.
-}
move : Int -> Int -> Move
move board cell =
    { boardCoords = coords board, cellCoords = coords cell }


coords : Int -> Board.Coords
coords number =
    let
        index n =
            case n of
                0 ->
                    T3.I1

                1 ->
                    T3.I2

                _ ->
                    T3.I3
    in
    ( index (modBy 3 (number - 1)), index ((number - 1) // 3) )


play : List Move -> GameState
play =
    List.foldl (\m state -> UltimateTicTacToe.performMove state.currentPlayer m state) UltimateTicTacToe.init



-- VIEW


type alias Contents =
    { title : String
    , moveCount : Int
    , highlightLastMove : Bool
    , illustration : String
    , paragraphs : List String
    , back : ( String, Maybe Page )
    , next : ( String, Maybe Page )
    }


{-| A button without a page to go to closes the tutorial.
-}
pageContents : Page -> Contents
pageContents page =
    case page of
        Goal ->
            { title = "The goal"
            , moveCount = List.length exampleGame
            , highlightLastMove = False
            , illustration = "X has won the three small boards of the middle column, and the game."
            , paragraphs =
                [ "Get three in a row on a small board to win it."
                , "Win three small boards in a row to win the game."
                ]
            , back = ( "Main menu", Nothing )
            , next = ( "Next", Just NextBoard )
            }

        NextBoard ->
            { title = "Choose wisely"
            , moveCount = 1
            , highlightLastMove = True
            , illustration = "X has played the top right cell of the center board. Only the top right board is in play."
            , paragraphs =
                [ "The cell you pick decides which board your opponent plays on next."
                , "X played a top right cell, so O must play on the top right board."
                ]
            , back = ( "Back", Just Goal )
            , next = ( "Next", Just FreeChoice )
            }

        FreeChoice ->
            { title = "Free choice"
            , moveCount = 6
            , highlightLastMove = True
            , illustration = "O has played the center cell of the bottom right board. The center board is already won, and all the others are in play."
            , paragraphs =
                [ "If that board is already won or full, your opponent can play on any other open board."
                , "O played a center cell, but the center board is won. X can choose!"
                ]
            , back = ( "Back", Just NextBoard )
            , next = ( "Got it!", Nothing )
            }


view : { toMsg : Msg -> msg, onClose : msg } -> Model -> Html msg
view { toMsg, onClose } model =
    let
        page =
            pageContents model.page

        viewButton ( label, destination ) =
            button
                [ HA.class "menu-item"
                , onClick (destination |> Maybe.map (GoTo >> toMsg) |> Maybe.withDefault onClose)
                ]
                [ text label ]
    in
    Window.show page.title
        [ HA.class "tutorial" ]
        [ div
            [ HA.class "tutorial-board"
            , HA.classList [ ( "before-last-move", not model.lastMovePlayed ) ]
            ]
            [ viewIllustration model.lastMovePlayed page |> Html.map toMsg ]
        , div [ HA.class "tutorial-text", HA.attribute "aria-live" "polite" ]
            (List.map (\paragraph -> p [] [ text paragraph ]) page.paragraphs)
        , div [ HA.class "tutorial-buttons" ]
            [ viewButton page.next
            , viewButton page.back
            ]
        ]


viewIllustration : Bool -> Contents -> Html Msg
viewIllustration lastMovePlayed page =
    let
        moves =
            if lastMovePlayed then
                List.take page.moveCount exampleGame

            else
                List.take (page.moveCount - 1) exampleGame

        state =
            play moves

        size =
            String.fromInt Sizes.boardSize

        highlight =
            if page.highlightLastMove && lastMovePlayed then
                moves |> List.reverse |> List.take 1 |> List.map viewHighlight

            else
                []
    in
    Svg.svg
        [ SA.viewBox ("0 0 " ++ size ++ " " ++ size)
        , HA.attribute "role" "img"
        , HA.attribute "aria-label" page.illustration
        ]
        -- Clicks never get here: the style sheet turns them off
        (UltimateTicTacToe.svgView (always (GoTo Goal)) (Just state.currentPlayer) state :: highlight)


viewHighlight : Move -> Svg.Svg msg
viewHighlight { boardCoords, cellCoords } =
    let
        cellSize =
            Sizes.cellSize // 3

        position toIndex =
            String.fromInt (T3.toInt (toIndex boardCoords) * Sizes.cellSize + T3.toInt (toIndex cellCoords) * cellSize)
    in
    Svg.rect
        [ SA.class "tutorial-highlight"
        , SA.x (position Tuple.first)
        , SA.y (position Tuple.second)
        , SA.width (String.fromInt cellSize)
        , SA.height (String.fromInt cellSize)
        , SA.rx "12"
        ]
        []
