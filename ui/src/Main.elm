module Main exposing (main)

import App
import Browser
import Browser.Navigation as Nav
import Effect
import Url


type alias Model =
    { navigationKey : Nav.Key
    , app : App.Model
    }


main : Program App.Config Model App.Msg
main =
    Browser.application
        { init = init
        , view = .app >> App.view
        , update = update
        , subscriptions = .app >> App.subscriptions
        , onUrlChange = always App.Ignored
        , onUrlRequest = always App.Ignored
        }


init : App.Config -> Url.Url -> Nav.Key -> ( Model, Cmd App.Msg )
init config url key =
    App.init config url
        |> Tuple.mapBoth (Model key) (Effect.perform key)


update : App.Msg -> Model -> ( Model, Cmd App.Msg )
update msg model =
    App.update msg model.app
        |> Tuple.mapBoth (Model model.navigationKey) (Effect.perform model.navigationKey)
