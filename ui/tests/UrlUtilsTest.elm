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
                        ( Nothing, Just "WXYZ", "https://example.org" ++ path ++ "WXYZ" )
                        ( UrlUtils.gameId path home, UrlUtils.gameId path invitation, Url.toString invitation )
    in
    describe "Hosting path"
        [ check "/"
        , check "/ultimate-tictactoe/"
        , check "/apps/games/"
        , test "ignore invitations outside the app" <|
            \_ ->
                Expect.equal Nothing (UrlUtils.gameId "/game/" { url | path = "/games/ABCD" })
        ]
