module Effect exposing (Effect(..), perform)

{-| Everything the app can ask the outside world to do.

Tests can inspect these values, which is not possible with a `Cmd`.

-}

import AI
import Browser.Navigation as Nav
import Clock
import Evaluator exposing (Evaluator)
import GameId exposing (GameId)
import GameServer
import Invitation
import Player exposing (Player(..))
import Process
import Random
import Task
import Time
import UltimateTicTacToe


type Effect msg
    = None
    | Batch (List (Effect msg))
    | ReplaceUrl String
    | Sleep Float msg
    | Tick Float (Time.Posix -> msg)
    | GetAIMove Evaluator AI.Difficulty UltimateTicTacToe.GameState (Maybe UltimateTicTacToe.Move -> msg)
    | GetRandomMove UltimateTicTacToe.GameState (Maybe UltimateTicTacToe.Move -> msg)
    | PickSide (Player -> msg)
    | GenerateGameId (GameId -> msg)
    | CheckServer GameServer.ServerUrl (Bool -> msg)
    | CreateGame GameServer.ServerUrl GameId Clock.Pace (GameServer.CreateGameResult -> msg)
    | JoinGame GameServer.ServerUrl GameId Player
    | RequestRematch Int
    | LeaveGame
    | PlayMove Player UltimateTicTacToe.Move
    | CopyLink String
    | ShareLink String


perform : Nav.Key -> Effect msg -> Cmd msg
perform key effect =
    case effect of
        None ->
            Cmd.none

        Batch effects ->
            Cmd.batch (List.map (perform key) effects)

        ReplaceUrl url ->
            Nav.replaceUrl key url

        Sleep milliseconds msg ->
            Process.sleep milliseconds |> Task.perform (\_ -> msg)

        Tick milliseconds toMsg ->
            Process.sleep milliseconds |> Task.andThen (\_ -> Time.now) |> Task.perform toMsg

        GetAIMove evaluator difficulty gameState toMsg ->
            AI.nextMove toMsg evaluator difficulty gameState

        GetRandomMove gameState toMsg ->
            Random.generate toMsg (AI.randomMoveGenerator gameState)

        PickSide toMsg ->
            Random.generate toMsg (Random.uniform X [ O ])

        GenerateGameId toMsg ->
            GameServer.generateGameId toMsg

        CheckServer serverUrl toMsg ->
            GameServer.checkHealth toMsg serverUrl

        CreateGame serverUrl gameId pace toMsg ->
            GameServer.createGame toMsg serverUrl gameId pace

        JoinGame serverUrl gameId player ->
            GameServer.joinGame serverUrl gameId player

        RequestRematch round ->
            GameServer.requestRematch round

        LeaveGame ->
            GameServer.leaveGame

        PlayMove player move ->
            GameServer.playMove player move

        CopyLink link ->
            Invitation.copyLink link

        ShareLink link ->
            Invitation.shareLink link
