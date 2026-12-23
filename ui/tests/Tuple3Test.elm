module Tuple3Test exposing (tests)

import Expect
import Test exposing (Test, describe, test)
import Tuple3 exposing (..)


fruits =
    ( "apple", "banana", "strawberry" )


tests : Test
tests =
    describe "A Tuple3"
        [ test "enumerates indices with range" <|
            \_ ->
                range
                    |> Expect.equal
                        ( I1, I2, I3 )
        , test "returns the first item when calling get with I1" <|
            \_ ->
                get I1 fruits
                    |> Expect.equal
                        "apple"
        , test "returns the second item when calling get with I2" <|
            \_ ->
                get I2 fruits
                    |> Expect.equal
                        "banana"
        , test "returns the third item when calling get with I3" <|
            \_ ->
                get I3 fruits
                    |> Expect.equal
                        "strawberry"
        , test "converts indices to integers" <|
            \_ ->
                map toInt range
                    |> Expect.equal
                        ( 0, 1, 2 )
        , test "converts indices to floats" <|
            \_ ->
                map Tuple3.toFloat range
                    |> Expect.equal
                        ( 0.0, 1.0, 2.0 )
        , test "returns the first item" <|
            \_ ->
                first fruits
                    |> Expect.equal
                        "apple"
        , test "returns the second item" <|
            \_ ->
                second fruits
                    |> Expect.equal
                        "banana"
        , test "returns the third item" <|
            \_ ->
                third fruits
                    |> Expect.equal
                        "strawberry"
        , test "returns the last item" <|
            \_ ->
                last fruits
                    |> Expect.equal
                        "strawberry"
        , test "maps a function over each element of the tuple" <|
            \_ ->
                map (\x -> x * 2) ( 1, 2, 3 )
                    |> Expect.equal
                        ( 2, 4, 6 )
        , test "maps a function taking an index  over each element of the tuple" <|
            \_ ->
                indexedMap (\i x -> ( i, x * 2 )) ( 1, 2, 3 )
                    |> Expect.equal
                        ( ( I1, 2 ), ( I2, 4 ), ( I3, 6 ) )
        , test "fills a tuple with the given value" <|
            \_ ->
                fill 0
                    |> Expect.equal
                        ( 0, 0, 0 )
        , test "converts tuples to lists" <|
            \_ ->
                toList ( 1, 2, 3 )
                    |> Expect.equal
                        [ 1, 2, 3 ]
        , test "converts lists of the right size to tuples" <|
            \_ ->
                fromList [ 1, 2, 3 ]
                    |> Expect.equal
                        (Just ( 1, 2, 3 ))
        , test "fails to convert lists too short" <|
            \_ ->
                fromList [ 1, 2 ]
                    |> Expect.equal
                        Nothing
        , test "fails to convert lists too long" <|
            \_ ->
                fromList [ 1, 2, 3, 4 ]
                    |> Expect.equal
                        Nothing
        ]
