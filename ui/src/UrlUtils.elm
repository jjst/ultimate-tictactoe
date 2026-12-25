module UrlUtils exposing (Invitation, baseUrl, gameUrl, invitation)

import Dict
import GameId exposing (GameId)
import Player exposing (Player(..))
import Url
import Url.Parser as Parser exposing ((<?>))
import Url.Parser.Query as Query


{-| The directory containing bootstrap.js always ends in a slash.
-}
baseUrl : String -> Url.Url -> Url.Url
baseUrl basePath url =
    { url | path = basePath, query = Nothing, fragment = Nothing }


{-| The side is the one left for the invited player.
-}
type alias Invitation =
    { gameId : GameId, side : Player }


{-| The game an invitation link points to, such as `/?game=ABCD&as=x`.

Without `as`, the invited player is O. Older links have the game in the path instead,
such as `/ABCD`.

-}
invitation : String -> Url.Url -> Maybe Invitation
invitation basePath url =
    if String.startsWith basePath url.path then
        { url | path = String.dropLeft (String.length basePath - 1) url.path }
            |> Parser.parse
                (Parser.oneOf
                    [ Parser.map
                        (\game side ->
                            game
                                |> Maybe.andThen nonEmpty
                                |> Maybe.map (\id -> Invitation id (Maybe.withDefault O side))
                        )
                        (Parser.top <?> Query.string "game" <?> Query.enum "as" (Dict.singleton "x" X))
                    , Parser.map (\id -> Just (Invitation id O)) Parser.string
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
gameUrl : Url.Url -> Invitation -> Url.Url
gameUrl base { gameId, side } =
    let
        sideParam =
            case side of
                X ->
                    "&as=x"

                O ->
                    ""
    in
    { base | query = Just ("game=" ++ Url.percentEncode gameId ++ sideParam) }
