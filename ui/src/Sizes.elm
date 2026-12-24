module Sizes exposing (..)

-- Deprecated, to refactor out


cellSize : Int
cellSize =
    300


boardSize : Int
boardSize =
    cellSize * 3


{-| The space left around a small board, between its lines and the thick ones.
-}
smallBoardMargin : Int
smallBoardMargin =
    24
