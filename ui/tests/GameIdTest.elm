module GameIdTest exposing (suite)

import Expect
import Fuzz
import GameId
import Random
import Test exposing (Test, describe, fuzz)


suite : Test
suite =
    describe "The GameId module"
        [ fuzz (Fuzz.intRange 0 Random.maxInt) "makes ids of three lowercase words" <|
            \seed ->
                let
                    id =
                        Random.step GameId.random (Random.initialSeed seed) |> Tuple.first

                    words =
                        String.split "-" id
                in
                Expect.all
                    [ \_ -> List.length words |> Expect.equal 3
                    , \_ -> words |> List.any String.isEmpty |> Expect.equal False
                    , \_ -> words |> List.all (String.all Char.isLower) |> Expect.equal True

                    -- The server refuses ids over 64 characters
                    , \_ -> String.length id |> Expect.atMost 64
                    ]
                    ()
        ]
