module Replay exposing (Model, Msg, init, update, view, viewAdvantage, viewControls)

{-| Watch a finished game again, move by move.

A replay ends as soon as it reaches the last move, so that the result screen comes back
the same way it did at the end of the game.

-}

import Advantage
import Effect exposing (Effect)
import Html exposing (Html, button, div, text)
import Html.Attributes as HA
import Html.Events exposing (onClick)
import Icon
import Svg exposing (Svg)
import UltimateTicTacToe exposing (GameState)



-- MODEL


type alias Model =
    { position : Int -- How many moves are on the board
    , isPlaying : Bool
    , evaluator : Advantage.Evaluator
    , advantage : Float -- The share of O at this position
    }


type Msg
    = WaitedAt Int
    | PressedPlay
    | PressedPause
    | PressedPrevious
    | PressedNext
    | PressedClose


init : (Msg -> msg) -> GameState -> ( Model, Effect msg )
init toMsg game =
    let
        evaluator =
            Advantage.evaluator ()
    in
    playFrom toMsg
        game
        0
        { position = 0
        , isPlaying = True
        , evaluator = evaluator
        , advantage = Advantage.evaluate evaluator (UltimateTicTacToe.rewind 0 game)
        }


{-| Evaluating a position takes a moment, so only do it when the replay gets there.
-}
moveTo : GameState -> Int -> Model -> Model
moveTo game position model =
    if position == model.position then
        model

    else
        { model
            | position = position
            , advantage = Advantage.evaluate model.evaluator (UltimateTicTacToe.rewind position game)
        }


playFrom : (Msg -> msg) -> GameState -> Int -> Model -> ( Model, Effect msg )
playFrom toMsg game position model =
    let
        newModel =
            moveTo game position model
    in
    ( { newModel | isPlaying = True }
    , Effect.Sleep 1000 (toMsg (WaitedAt position))
    )



-- UPDATE


{-| Nothing once the replay is over.
-}
update : (Msg -> msg) -> GameState -> Msg -> Model -> ( Maybe Model, Effect msg )
update toMsg game msg model =
    let
        unlessOver ( newModel, effect ) =
            if newModel.position >= List.length game.moves then
                ( Nothing, Effect.None )

            else
                ( Just newModel, effect )

        pauseAt position =
            let
                newModel =
                    moveTo game position model
            in
            ( { newModel | isPlaying = False }, Effect.None )
    in
    unlessOver <|
        case msg of
            WaitedAt position ->
                if model.isPlaying && position == model.position then
                    playFrom toMsg game (position + 1) model

                else
                    -- The player has paused or changed position meanwhile
                    ( model, Effect.None )

            PressedPlay ->
                playFrom toMsg game model.position model

            PressedPause ->
                pauseAt model.position

            PressedPrevious ->
                pauseAt (max 0 (model.position - 1))

            PressedNext ->
                pauseAt (model.position + 1)

            PressedClose ->
                pauseAt (List.length game.moves)



-- VIEW


{-| The board at this point of the replay.

It takes `toMsg` because `Svg.map` would make Elm draw the whole board again, and replay
the animations of all its marks, when the result comes back.

-}
view : (Msg -> msg) -> GameState -> Model -> Svg msg
view toMsg game model =
    let
        state =
            UltimateTicTacToe.rewind model.position game
    in
    -- Clicks never get here: the style sheet turns them off
    UltimateTicTacToe.svgView (always (toMsg PressedPause)) (Just state.currentPlayer) state


viewControls : GameState -> Model -> Html Msg
viewControls game model =
    let
        control label icon attributes =
            button (HA.class "menu-item" :: HA.attribute "aria-label" label :: attributes) [ icon ]
    in
    div [ HA.class "seats replay", HA.attribute "role" "group", HA.attribute "aria-label" "Replay" ]
        [ control "Previous move" Icon.previous [ onClick PressedPrevious, HA.disabled (model.position == 0) ]
        , if model.isPlaying then
            control "Pause" Icon.pause [ HA.class "primary", onClick PressedPause ]

          else
            control "Play" Icon.play [ HA.class "primary", onClick PressedPlay ]
        , control "Next move" Icon.next [ onClick PressedNext ]
        , div [ HA.class "replay-position" ]
            [ text (String.fromInt model.position ++ " / " ++ String.fromInt (List.length game.moves)) ]
        , button [ HA.class "menu-item", onClick PressedClose ] [ text "Result" ]
        ]


{-| Shows who is ahead at this point of the replay.
-}
viewAdvantage : Model -> Html msg
viewAdvantage model =
    Advantage.view model.advantage
