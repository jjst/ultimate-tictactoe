module AppTest exposing (tests)

import AI
import App
import Effect exposing (Effect)
import Expect
import GameServer
import Html.Attributes as HA
import Json.Decode as Decode
import Json.Encode as Encode
import Player
import ProgramTest exposing (ProgramTest)
import Random
import SimulatedEffect.Cmd
import SimulatedEffect.Http
import SimulatedEffect.Navigation
import SimulatedEffect.Ports
import SimulatedEffect.Process
import SimulatedEffect.Sub
import SimulatedEffect.Task
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector exposing (attribute, class, tag, text)
import Test.Http


type alias Game =
    ProgramTest App.Model App.Msg (Effect App.Msg)


serverUrl : String
serverUrl =
    "https://server.example"


start : String -> Game
start path =
    ProgramTest.createApplication
        { init = \config url _ -> App.init config url
        , view = App.view
        , update = App.update
        , onUrlRequest = always App.Ignored
        , onUrlChange = always App.Ignored
        }
        |> ProgramTest.withBaseUrl ("https://game.example/project/" ++ path)
        |> ProgramTest.withSimulatedEffects simulateEffect
        |> ProgramTest.withSimulatedSubscriptions simulateSubscriptions
        |> ProgramTest.start { basePath = "/project/", remotePlayServerUrl = serverUrl }


simulateEffect : Effect App.Msg -> ProgramTest.SimulatedEffect App.Msg
simulateEffect effect =
    case effect of
        Effect.None ->
            SimulatedEffect.Cmd.none

        Effect.ReplaceUrl url ->
            SimulatedEffect.Navigation.replaceUrl url

        Effect.Sleep milliseconds msg ->
            SimulatedEffect.Process.sleep milliseconds
                |> SimulatedEffect.Task.perform (\_ -> msg)

        Effect.GetAIMove difficulty gameState toMsg ->
            Random.step (AI.moveGenerator difficulty gameState) (Random.initialSeed 1)
                |> Tuple.first
                |> SimulatedEffect.Task.succeed
                |> SimulatedEffect.Task.perform toMsg

        Effect.GenerateGameId toMsg ->
            SimulatedEffect.Task.succeed "ABCD"
                |> SimulatedEffect.Task.perform toMsg

        Effect.CreateGame url gameId toMsg ->
            SimulatedEffect.Http.request
                { method = "PUT"
                , headers = []
                , url = url ++ "/games/" ++ gameId
                , body = SimulatedEffect.Http.emptyBody
                , expect = SimulatedEffect.Http.expectWhatever (GameServer.parseResponse gameId >> toMsg)
                , timeout = Nothing
                , tracker = Nothing
                }

        Effect.JoinGame _ gameId player ->
            SimulatedEffect.Ports.send "joinRemoteGame"
                (Encode.string (gameId ++ " " ++ Player.toString player))

        Effect.PlayMove player _ ->
            SimulatedEffect.Ports.send "sendGameMessage"
                (Encode.string (Player.toString player))


simulateSubscriptions : App.Model -> ProgramTest.SimulatedSub App.Msg
simulateSubscriptions model =
    case App.onServerMessage model of
        Just toMsg ->
            SimulatedEffect.Ports.subscribe "gameMessageReceiver" Decode.string toMsg

        Nothing ->
            SimulatedEffect.Sub.none



-- HELPERS


startGameVsAI : Game
startGameVsAI =
    start ""
        |> ProgramTest.clickButton "1 Player vs AI"
        |> ProgramTest.clickButton "Easy"


{-| Click the nth empty cell of the first board with the given class.
-}
clickEmptyCell : String -> Int -> Game -> Game
clickEmptyCell boardClass index =
    ProgramTest.simulateDomEvent
        (Query.findAll [ class boardClass ]
            >> Query.first
            >> Query.findAll [ tag "rect" ]
            >> Query.index index
        )
        Event.click


emptyCells : Int -> Game -> Expect.Expectation
emptyCells count =
    ProgramTest.expectView
        (Query.findAll [ class "ghost" ] >> Query.count (Expect.equal count))


ensureTurn : String -> Game -> Game
ensureTurn player =
    ProgramTest.ensureView
        (Query.find [ attribute (HA.attribute "role" "status") ]
            >> Query.has [ text player ]
        )


fromServer : String -> Game -> Game
fromServer message =
    ProgramTest.simulateIncomingPort "gameMessageReceiver" (Encode.string message)


tests : Test
tests =
    describe "The app"
        [ describe "Against the AI"
            [ test "the AI answers after a pause" <|
                \_ ->
                    startGameVsAI
                        |> clickEmptyCell "active-board" 0
                        |> ensureTurn "O"
                        |> ProgramTest.advanceTime 1000
                        |> ensureTurn "X"
                        |> emptyCells 79
            , test "clicking during the AI's turn does not make it skip" <|
                \_ ->
                    startGameVsAI
                        |> clickEmptyCell "active-board" 0
                        |> ProgramTest.advanceTime 500
                        |> clickEmptyCell "active-board" 1
                        |> ensureTurn "O"
                        |> ProgramTest.advanceTime 500
                        |> ensureTurn "X"
                        |> emptyCells 79
            , test "clicking a cell that is out of play does not use up a turn" <|
                \_ ->
                    startGameVsAI
                        |> clickEmptyCell "active-board" 0
                        |> ProgramTest.advanceTime 1000
                        |> clickEmptyCell "inactive-board" 1
                        |> clickEmptyCell "active-board" 1
                        |> ProgramTest.advanceTime 1000
                        |> ensureTurn "X"
                        |> emptyCells 77
            ]
        , describe "Two local players"
            [ test "take turns" <|
                \_ ->
                    start ""
                        |> ProgramTest.clickButton "2 Players (local)"
                        |> ensureTurn "X"
                        |> clickEmptyCell "active-board" 0
                        |> ensureTurn "O"
                        |> clickEmptyCell "active-board" 1
                        |> ensureTurn "X"
                        |> emptyCells 79
            , test "can play until the game ends, then start again" <|
                \_ ->
                    start ""
                        |> ProgramTest.clickButton "2 Players (local)"
                        |> takeFirstCell 50
                        |> ProgramTest.ensureViewHas [ text "wins! Replay:" ]
                        |> ProgramTest.clickButton "2 Players (local)"
                        |> emptyCells 81
            ]
        , describe "Two remote players"
            [ test "reports a server failure and returns to the menu" <|
                \_ ->
                    start ""
                        |> ProgramTest.clickButton "2 Players (remote)"
                        |> ProgramTest.simulateHttpResponse "PUT" (serverUrl ++ "/games/ABCD") Test.Http.networkError
                        |> ProgramTest.ensureViewHas [ text "cannot play remotely" ]
                        |> ProgramTest.clickButton "Back to main menu"
                        |> ProgramTest.expectViewHas [ text "1 Player vs AI" ]
            , test "creates a game, shares its link and starts it" <|
                \_ ->
                    start ""
                        |> ProgramTest.clickButton "2 Players (remote)"
                        |> ProgramTest.simulateHttpOk "PUT" (serverUrl ++ "/games/ABCD") ""
                        |> ProgramTest.ensureOutgoingPortValues "joinRemoteGame" Decode.string (Expect.equal [ "ABCD X" ])
                        |> fromServer "J X"
                        |> ProgramTest.ensureBrowserUrl (Expect.equal "https://game.example/project/ABCD")
                        |> ProgramTest.ensureViewHas [ attribute (HA.value "https://game.example/project/ABCD") ]
                        |> fromServer "J O"
                        |> fromServer "S"
                        |> ensureTurn "X"
                        |> clickEmptyCell "active-board" 0
                        |> ProgramTest.expectOutgoingPortValues "sendGameMessage" Decode.string (Expect.equal [ "X" ])
            , test "an invitation link joins as O, then as X if O is taken" <|
                \_ ->
                    start "ABCD"
                        |> ProgramTest.ensureOutgoingPortValues "joinRemoteGame" Decode.string (Expect.equal [ "ABCD O" ])
                        |> fromServer "E closed"
                        |> ProgramTest.expectOutgoingPortValues "joinRemoteGame" Decode.string (Expect.equal [ "ABCD X" ])
            , test "only the active player can move" <|
                \_ ->
                    start "ABCD"
                        |> fromServer "J O"
                        |> fromServer "S"
                        |> clickEmptyCell "active-board" 0
                        |> ProgramTest.expectOutgoingPortValues "sendGameMessage" Decode.string (Expect.equal [])
            ]
        ]


{-| Play a whole local game, always taking the first free cell in play.
-}
takeFirstCell : Int -> Game -> Game
takeFirstCell times game =
    if times == 0 then
        game

    else
        takeFirstCell (times - 1) (clickEmptyCell "active-board" 0 game)
