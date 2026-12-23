module CellTest exposing (tests)

import Cell
import Expect
import Player
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "A Cell"
        [ test "builds a X from a string" <|
            \_ ->
                Cell.fromString "X"
                    |> Expect.equal
                        (Ok (Just Player.X))
        , test "builds a O from a string" <|
            \_ ->
                Cell.fromString "O"
                    |> Expect.equal
                        (Ok (Just Player.O))
        , test "builds an empty cell from a string" <|
            \_ ->
                Cell.fromString "_"
                    |> Expect.equal
                        (Ok Nothing)
        , test "errors out when passed an invalid string" <|
            \_ ->
                Cell.fromString "%"
                    |> Expect.equal
                        (Err "Invalid character: %")
        ]
