module UrlUtilsTest exposing (tests)

import Expect
import Player exposing (Player(..))
import Test exposing (Test, describe, test)
import Url
import UrlUtils


tests : Test
tests =
    let
        url =
            { protocol = Url.Https, host = "example.org", port_ = Nothing, path = "/", query = Just "x", fragment = Just "y" }

        check path side query =
            test ("home and invitation for " ++ Player.toString side ++ " at " ++ path) <|
                \_ ->
                    let
                        home =
                            UrlUtils.baseUrl path { url | path = path ++ "ABCD" }

                        invitation =
                            UrlUtils.gameUrl home { gameId = "WXYZ", side = side }
                    in
                    Expect.equal
                        ( Nothing, Just { gameId = "WXYZ", side = side }, "https://example.org" ++ path ++ query )
                        ( UrlUtils.invitation path home, UrlUtils.invitation path invitation, Url.toString invitation )
    in
    describe "Hosting path"
        [ check "/" O "?game=WXYZ"
        , check "/ultimate-tictactoe/" O "?game=WXYZ"
        , check "/apps/games/" X "?game=WXYZ&as=x"
        , test "accepts older links, with the game in the path" <|
            \_ ->
                UrlUtils.invitation "/game/" { url | path = "/game/ABCD", query = Nothing }
                    |> Expect.equal (Just { gameId = "ABCD", side = O })
        , test "ignores an empty game" <|
            \_ ->
                UrlUtils.invitation "/game/" { url | path = "/game/", query = Just "game=" }
                    |> Expect.equal Nothing
        , test "ignore invitations outside the app" <|
            \_ ->
                Expect.equal Nothing (UrlUtils.invitation "/game/" { url | path = "/games/ABCD" })
        ]
