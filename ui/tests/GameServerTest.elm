module GameServerTest exposing (tests)

import Expect
import GameServer
import Http
import Player
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "Server protocol"
        [ test "identifies the departing player" <|
            \_ ->
                case GameServer.decodeGameMessage "L O" of
                    GameServer.PlayerLeft player ->
                        Expect.equal Player.O player

                    _ ->
                        Expect.fail "Expected a departure"
        , test "preserves the full server error" <|
            \_ ->
                case GameServer.decodeGameMessage "E game closed" of
                    GameServer.Error message ->
                        Expect.equal "game closed" message

                    _ ->
                        Expect.fail "Expected a server error"
        , test "distinguishes an HTTP failure from a game ID conflict" <|
            \_ ->
                case GameServer.parseResponse "ABCD" (Err (Http.BadStatus 503)) of
                    GameServer.UnexpectedError reason ->
                        Expect.equal (Http.BadStatus 503) reason

                    _ ->
                        Expect.fail "Expected the original HTTP failure"
        ]
