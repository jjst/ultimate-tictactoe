module UrlUtils exposing (baseUrl, gameId, gameUrl)

import Url
import Url.Parser as Parser exposing ((<?>))
import Url.Parser.Query as Query


{-| The directory containing bootstrap.js always ends in a slash.
-}
baseUrl : String -> Url.Url -> Url.Url
baseUrl basePath url =
    { url | path = basePath, query = Nothing, fragment = Nothing }


{-| The game an invitation link points to, such as `/?game=ABCD`.

Older links have the game in the path instead, such as `/ABCD`.

-}
gameId : String -> Url.Url -> Maybe String
gameId basePath url =
    if String.startsWith basePath url.path then
        { url | path = String.dropLeft (String.length basePath - 1) url.path }
            |> Parser.parse
                (Parser.oneOf
                    [ Parser.map (Maybe.andThen nonEmpty) (Parser.top <?> Query.string "game")
                    , Parser.map Just Parser.string
                    ]
                )
            |> Maybe.andThen identity

    else
        Nothing


nonEmpty : String -> Maybe String
nonEmpty string =
    if String.isEmpty string then
        Nothing

    else
        Just string


{-| The game goes in the query, not the path: static hosts answer unknown paths
with a 404 status, and many apps show no preview for those links.
-}
gameUrl : Url.Url -> String -> Url.Url
gameUrl base id =
    { base | query = Just ("game=" ++ Url.percentEncode id) }
