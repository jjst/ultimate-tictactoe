module TicTacToeBase exposing (SvgViewCell, grid, gridStyle, init, strikeThrough, svgView)

import Board exposing (..)
import Player exposing (..)
import Sizes
import Svg exposing (..)
import Svg.Attributes as SA exposing (..)
import Tuple3 as T3



-- MODEL


init : a -> Board a
init initialCell =
    T3.fill (T3.fill initialCell)



-- VIEW


{-| The lines stop at the given distance from the edges of the board.
-}
grid : Int -> Int -> Svg a
grid offset cellSize =
    g [ gridStyle ]
        [ line [ x1 (String.fromInt cellSize), y1 (String.fromInt offset), x2 (String.fromInt cellSize), y2 (String.fromInt (3 * cellSize - offset)) ] []
        , line [ x1 (String.fromInt (2 * cellSize)), y1 (String.fromInt offset), x2 (String.fromInt (2 * cellSize)), y2 (String.fromInt (3 * cellSize - offset)) ] []
        , line [ x1 (String.fromInt offset), y1 (String.fromInt cellSize), x2 (String.fromInt (3 * cellSize - offset)), y2 (String.fromInt cellSize) ] []
        , line [ x1 (String.fromInt offset), y1 (String.fromInt (2 * cellSize)), x2 (String.fromInt (3 * cellSize - offset)), y2 (String.fromInt (2 * cellSize)) ] []
        ]


strikeThrough : String -> Int -> Coords -> Coords -> Svg a
strikeThrough color cellSize ( i1, j1 ) ( i2, j2 ) =
    let
        -- Extend both ends along the winning row, including reverse diagonals.
        endpoint start finish =
            let
                offset =
                    (T3.toFloat start - T3.toFloat finish) * 0.025
            in
            (T3.toFloat start + 0.5 + offset) * toFloat cellSize |> String.fromFloat
    in
    line
        [ SA.strokeWidth "10"
        , SA.stroke color
        , class "animated-stroke"
        , x1 (endpoint i1 i2)
        , y1 (endpoint j1 j2)
        , x2 (endpoint i2 i1)
        , y2 (endpoint j2 j1)
        ]
        []


gridStyle : Attribute msg
gridStyle =
    SA.style "stroke:black;stroke-width:4"


type alias SvgViewCell a b =
    Coords -> a -> Svg b


svgView : OwnerFunction a -> SvgViewCell a b -> Board a -> Svg b
svgView owner svgViewCell board =
    let
        cells =
            g [] (flatten <| indexedMap svgViewCell board)

        st =
            case ( winningRow owner board, winner owner board ) of
                ( Just ( first, _, last ), Just winner ) ->
                    case winner of
                        Left Player.O ->
                            [ strikeThrough "red" Sizes.cellSize first last ]

                        Left Player.X ->
                            [ strikeThrough "blue" Sizes.cellSize first last ]

                        _ ->
                            []

                _ ->
                    []
    in
    g [] ([ cells, grid Sizes.smallBoardMargin Sizes.cellSize ] ++ st)
