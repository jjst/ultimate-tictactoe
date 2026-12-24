module Demo exposing (Model, Msg, init, start, update)

{-| A random game that plays itself behind the menus, over and over.
-}

import Effect exposing (Effect)
import UltimateTicTacToe exposing (GameState)



-- MODEL


{-| Demos are numbered so that a late message from an earlier one can be ignored.
-}
type alias Model =
    { number : Int
    , game : GameState
    }


type Msg
    = Waited Int
    | ChoseMove Int (Maybe UltimateTicTacToe.Move)


init : Model
init =
    { number = 0, game = UltimateTicTacToe.init }


{-| Start a new game, in place of the previous one.
-}
start : (Msg -> msg) -> Model -> ( Model, Effect msg )
start toMsg { number } =
    waitThenPlay toMsg { number = number + 1, game = UltimateTicTacToe.init }


waitThenPlay : (Msg -> msg) -> Model -> ( Model, Effect msg )
waitThenPlay toMsg model =
    let
        delay =
            if isOver model then
                -- Leave some time to see who won
                4000

            else
                1000
    in
    ( model, Effect.Sleep delay (toMsg (Waited model.number)) )


isOver : Model -> Bool
isOver { game } =
    UltimateTicTacToe.winner game.board /= Nothing



-- UPDATE


update : (Msg -> msg) -> Msg -> Model -> ( Model, Effect msg )
update toMsg msg ({ number, game } as model) =
    case msg of
        Waited waitedNumber ->
            if waitedNumber /= number then
                ( model, Effect.None )

            else if isOver model then
                start toMsg model

            else
                ( model, Effect.GetRandomMove game (ChoseMove number >> toMsg) )

        ChoseMove moveNumber (Just move) ->
            if moveNumber /= number then
                ( model, Effect.None )

            else
                waitThenPlay toMsg { model | game = UltimateTicTacToe.performMove game.currentPlayer move game }

        ChoseMove _ Nothing ->
            ( model, Effect.None )
