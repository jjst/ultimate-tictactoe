module UrlUtils exposing (baseUrl, gameId, gameUrl)

import Url
import Url.Parser as Parser


{-| The directory containing bootstrap.js always ends in a slash.
-}
baseUrl : String -> Url.Url -> Url.Url
baseUrl basePath url =
    { url | path = basePath, query = Nothing, fragment = Nothing }


gameId : String -> Url.Url -> Maybe String
gameId basePath url =
    if String.startsWith basePath url.path then
        Parser.parse Parser.string
            { url | path = String.dropLeft (String.length basePath - 1) url.path }

    else
        Nothing


gameUrl : Url.Url -> String -> Url.Url
gameUrl base id =
    { base | path = base.path ++ Url.percentEncode id }
