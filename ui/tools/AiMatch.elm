port module AiMatch exposing (main)

{-| Plays games between AIs, one move at a time. See ai-match.mjs, which runs it.
-}

import AI
import Advantage
import Player exposing (Either(..))
import Random
import Random.Extra
import UltimateTicTacToe exposing (GameState, Move)


{-| Either "new:<seed>" for a new game, or the name of the AI that plays the next move.
-}
port command : (String -> msg) -> Sub msg


{-| Sent after each move. The result is "X", "O", "draw", "error", or empty if the game goes on.
-}
port played : { result : String } -> Cmd msg


type alias Model =
    { evaluator : Advantage.Evaluator
    , game : GameState
    , seed : Random.Seed
    }


main : Program () Model String
main =
    Platform.worker
        { init =
            \_ ->
                ( { evaluator = Advantage.evaluator ()
                  , game = UltimateTicTacToe.init
                  , seed = Random.initialSeed 0
                  }
                , Cmd.none
                )
        , update = update
        , subscriptions = \_ -> command identity
        }


update : String -> Model -> ( Model, Cmd String )
update text model =
    case String.split ":" text of
        [ "new", seed ] ->
            ( { model
                | game = UltimateTicTacToe.init
                , seed = Random.initialSeed (String.toInt seed |> Maybe.withDefault 0)
              }
            , Cmd.none
            )

        name ->
            case player model.evaluator name of
                Just ai ->
                    playMove ai model

                Nothing ->
                    ( model, played { result = "error" } )


type alias Ai =
    GameState -> Random.Generator (Maybe Move)


{-| Add new AIs here.
-}
player : Advantage.Evaluator -> List String -> Maybe Ai
player evaluator name =
    case name of
        [ "random" ] ->
            Just (AI.validMoves >> Random.Extra.sample)

        [ "easy" ] ->
            Just (AI.moveGenerator AI.Easy)

        [ "normal" ] ->
            Just (AI.moveGenerator AI.Normal)

        [ "hard" ] ->
            Just (AI.moveGenerator AI.Hard)

        [ "advantage", depths ] ->
            case depths |> String.split "," |> List.map String.toInt |> allOrNothing of
                Just validDepths ->
                    Just (advantageMove evaluator validDepths)

                Nothing ->
                    Nothing

        _ ->
            Nothing


allOrNothing : List (Maybe a) -> Maybe (List a)
allOrNothing =
    List.foldr (Maybe.map2 (::)) (Just [])


{-| The move that leaves the player furthest ahead, or any of them if several do.
-}
advantageMove : Advantage.Evaluator -> List Int -> Ai
advantageMove evaluator depths game =
    let
        lead move =
            UltimateTicTacToe.performMove game.currentPlayer move game
                |> Advantage.leadFor evaluator depths game.currentPlayer

        scoredMoves =
            AI.validMoves game |> List.map (\move -> ( lead move, move ))

        best =
            scoredMoves |> List.map Tuple.first |> List.maximum
    in
    scoredMoves
        |> List.filter (\( value, _ ) -> Just value == best)
        |> List.map Tuple.second
        |> Random.Extra.sample


playMove : Ai -> Model -> ( Model, Cmd String )
playMove ai model =
    let
        ( maybeMove, seed ) =
            Random.step (ai model.game) model.seed

        game =
            case maybeMove of
                Just move ->
                    UltimateTicTacToe.performMove model.game.currentPlayer move model.game

                Nothing ->
                    model.game

        result =
            if List.length game.moves == List.length model.game.moves then
                "error"

            else
                case UltimateTicTacToe.winner game.board of
                    Just (Left winner) ->
                        Player.toString winner

                    Just (Right _) ->
                        "draw"

                    Nothing ->
                        ""
    in
    ( { model | game = game, seed = seed }, played { result = result } )
