module UrlUtilsTest exposing (tests)

import Expect
import Test exposing (Test, describe, test)
import Url
import UrlUtils


tests : Test
tests =
    let
        url =
            { protocol = Url.Https, host = "example.org", port_ = Nothing, path = "/", query = Just "x", fragment = Just "y" }

        check path =
            test ("home and invitation at " ++ path) <|
                \_ ->
                    let
                        home =
                            UrlUtils.baseUrl path { url | path = path ++ "ABCD" }

                        invitation =
                            UrlUtils.gameUrl home "WXYZ"
                    in
                    Expect.equal
                        ( Nothing, Just "WXYZ", "https://example.org" ++ path ++ "?game=WXYZ" )
                        ( UrlUtils.gameId path home, UrlUtils.gameId path invitation, Url.toString invitation )
    in
    describe "Hosting path"
        [ check "/"
        , check "/ultimate-tictactoe/"
        , check "/apps/games/"
        , test "accepts older links, with the game in the path" <|
            \_ ->
                UrlUtils.gameId "/game/" { url | path = "/game/ABCD", query = Nothing }
                    |> Expect.equal (Just "ABCD")
        , test "ignores an empty game" <|
            \_ ->
                UrlUtils.gameId "/game/" { url | path = "/game/", query = Just "game=" }
                    |> Expect.equal Nothing
        , test "ignore invitations outside the app" <|
            \_ ->
                Expect.equal Nothing (UrlUtils.gameId "/game/" { url | path = "/games/ABCD" })
        ]
