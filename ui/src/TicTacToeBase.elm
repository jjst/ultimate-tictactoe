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


{-| Crosses out three marks in a row, from the outer edge of the first to that of the last.
The outline keeps it apart from the marks, which have the same color.
-}
strikeThrough : Player -> Int -> Coords -> Coords -> Svg a
strikeThrough player cellSize ( i1, j1 ) ( i2, j2 ) =
    let
        -- The ends are two cells apart, or none. Marks reach 0.4 cells from their center.
        endpoint start finish =
            let
                offset =
                    (T3.toFloat start - T3.toFloat finish) * 0.2
            in
            (T3.toFloat start + 0.5 + offset) * toFloat cellSize |> String.fromFloat

        stroke name =
            line
                [ class name
                , SA.pathLength "1"
                , x1 (endpoint i1 i2)
                , y1 (endpoint j1 j2)
                , x2 (endpoint i2 i1)
                , y2 (endpoint j2 j1)
                ]
                []
    in
    g [ class ("animated-stroke " ++ String.toLower (Player.toString player)) ]
        [ stroke "outline", stroke "ink" ]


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
                ( Just ( first, _, last ), Just (Left player) ) ->
                    [ strikeThrough player Sizes.cellSize first last ]

                _ ->
                    []
    in
    g [] ([ cells, grid Sizes.smallBoardMargin Sizes.cellSize ] ++ st)
