module Replay exposing (Model, Msg, init, update, view, viewControls)

{-| Watch a finished game again, move by move.

A replay ends as soon as it reaches the last move, so that the result screen comes back
the same way it did at the end of the game.

-}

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
    }


type Msg
    = WaitedAt Int
    | PressedPlay
    | PressedPause
    | PressedPrevious
    | PressedNext
    | PressedClose


init : (Msg -> msg) -> ( Model, Effect msg )
init toMsg =
    playFrom toMsg 0


playFrom : (Msg -> msg) -> Int -> ( Model, Effect msg )
playFrom toMsg position =
    ( { position = position, isPlaying = True }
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
            ( { position = position, isPlaying = False }, Effect.None )
    in
    unlessOver <|
        case msg of
            WaitedAt position ->
                if model.isPlaying && position == model.position then
                    playFrom toMsg (position + 1)

                else
                    -- The player has paused or changed position meanwhile
                    ( model, Effect.None )

            PressedPlay ->
                playFrom toMsg model.position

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
            button (HA.class "replay-button" :: HA.attribute "aria-label" label :: attributes) [ icon ]
    in
    div [ HA.class "seats replay", HA.attribute "role" "group", HA.attribute "aria-label" "Replay" ]
        [ div [ HA.class "replay-buttons" ]
            [ control "Previous move" Icon.previous [ onClick PressedPrevious, HA.disabled (model.position == 0) ]
            , if model.isPlaying then
                control "Pause" Icon.pause [ onClick PressedPause ]

              else
                control "Play" Icon.play [ onClick PressedPlay ]
            , control "Next move" Icon.next [ onClick PressedNext ]
            ]
        , div [ HA.class "replay-position" ]
            [ text (String.fromInt model.position ++ " / " ++ String.fromInt (List.length game.moves)) ]
        , button [ HA.class "replay-button replay-close", onClick PressedClose ] [ text "Result" ]
        ]
