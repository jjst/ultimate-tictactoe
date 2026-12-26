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
import SimulatedEffect.Time
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector exposing (attribute, class, containing, tag, text)
import Test.Http
import UltimateTicTacToe


type alias Game =
    ProgramTest App.Model App.Msg (Effect App.Msg)


serverUrl : String
serverUrl =
    "https://server.example"


start : String -> Game
start =
    startWith (Just serverUrl)


startWith : Maybe String -> String -> Game
startWith remotePlayServerUrl =
    startWithConfig { basePath = "/project/", remotePlayServerUrl = remotePlayServerUrl, canShare = False, reducedMotion = False }


startWithConfig : App.Config -> String -> Game
startWithConfig config path =
    ProgramTest.createApplication
        { init = \flags url _ -> App.init flags url
        , view = App.view
        , update = App.update
        , onUrlRequest = always App.Ignored
        , onUrlChange = always App.Ignored
        }
        |> ProgramTest.withBaseUrl ("https://game.example/project/" ++ path)
        |> ProgramTest.withSimulatedEffects simulateEffect
        |> ProgramTest.withSimulatedSubscriptions simulateSubscriptions
        |> ProgramTest.start config


simulateEffect : Effect App.Msg -> ProgramTest.SimulatedEffect App.Msg
simulateEffect effect =
    case effect of
        Effect.None ->
            SimulatedEffect.Cmd.none

        Effect.Batch effects ->
            SimulatedEffect.Cmd.batch (List.map simulateEffect effects)

        Effect.ReplaceUrl url ->
            SimulatedEffect.Navigation.replaceUrl url

        Effect.Sleep milliseconds msg ->
            SimulatedEffect.Process.sleep milliseconds
                |> SimulatedEffect.Task.perform (\_ -> msg)

        Effect.Tick milliseconds toMsg ->
            SimulatedEffect.Process.sleep milliseconds
                |> SimulatedEffect.Task.andThen (\_ -> SimulatedEffect.Time.now)
                |> SimulatedEffect.Task.perform toMsg

        Effect.GetAIMove evaluator difficulty gameState toMsg ->
            Random.step (AI.moveGenerator evaluator difficulty gameState) (Random.initialSeed 1)
                |> Tuple.first
                |> SimulatedEffect.Task.succeed
                |> SimulatedEffect.Task.perform toMsg

        Effect.GetRandomMove gameState toMsg ->
            randomMove gameState
                |> SimulatedEffect.Task.succeed
                |> SimulatedEffect.Task.perform toMsg

        Effect.PickSide toMsg ->
            SimulatedEffect.Task.succeed Player.X
                |> SimulatedEffect.Task.perform toMsg

        Effect.GenerateGameId toMsg ->
            SimulatedEffect.Task.succeed "ABCD"
                |> SimulatedEffect.Task.perform toMsg

        Effect.CheckServer url toMsg ->
            SimulatedEffect.Http.get
                { url = url ++ "/health"
                , expect = SimulatedEffect.Http.expectWhatever (GameServer.isHealthy >> toMsg)
                }

        Effect.CreateGame url gameId pace toMsg ->
            SimulatedEffect.Http.request
                { method = "PUT"
                , headers = []
                , url = GameServer.createGameUrl url gameId pace
                , body = SimulatedEffect.Http.emptyBody
                , expect = SimulatedEffect.Http.expectWhatever (GameServer.parseResponse gameId >> toMsg)
                , timeout = Nothing
                , tracker = Nothing
                }

        Effect.JoinGame _ gameId player ->
            SimulatedEffect.Ports.send "joinRemoteGame"
                (Encode.string (gameId ++ " " ++ Player.toString player))

        Effect.RequestRematch round ->
            SimulatedEffect.Ports.send "sendGameMessage" (Encode.string ("V " ++ String.fromInt round))

        Effect.LeaveGame ->
            SimulatedEffect.Ports.send "leaveRemoteGame" Encode.null

        Effect.PlayMove player _ ->
            SimulatedEffect.Ports.send "sendGameMessage"
                (Encode.string (Player.toString player))

        Effect.CopyLink link ->
            SimulatedEffect.Ports.send "copyLink" (Encode.string link)

        Effect.ShareLink link ->
            SimulatedEffect.Ports.send "shareLink" (Encode.string link)


simulateSubscriptions : App.Model -> ProgramTest.SimulatedSub App.Msg
simulateSubscriptions model =
    SimulatedEffect.Sub.batch
        [ SimulatedEffect.Ports.subscribe "linkCopied" Decode.bool App.onLinkCopied
        , case App.onServerMessage model of
            Just toMsg ->
                SimulatedEffect.Ports.subscribe "gameMessageReceiver" Decode.string toMsg

            Nothing ->
                SimulatedEffect.Sub.none
        ]



-- HELPERS


startGameVsAI : Game
startGameVsAI =
    start ""
        |> ProgramTest.clickButton "1 Player vs AI"
        |> clickControl "Easy"
        |> ProgramTest.clickButton "Play"


startSoloGameAsO : Game
startSoloGameAsO =
    start ""
        |> ProgramTest.clickButton "1 Player vs AI"
        |> clickControl "O"
        |> clickControl "Easy"
        |> ProgramTest.clickButton "Play"


ensureSide : String -> Game -> Game
ensureSide name =
    ProgramTest.ensureView
        (Query.find [ class "options", attribute (HA.attribute "aria-label" "Play as") ]
            >> Query.find [ attribute (HA.attribute "aria-pressed" "true") ]
            >> Query.has [ attribute (HA.attribute "aria-label" name) ]
        )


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


ensureDemoMoves : Int -> Game -> Game
ensureDemoMoves count =
    ProgramTest.ensureView
        (Query.find [ class "demo" ]
            >> Query.findAll [ class "ghost" ]
            >> Query.count (Expect.equal (81 - count))
        )


randomMove : UltimateTicTacToe.GameState -> Maybe UltimateTicTacToe.Move
randomMove gameState =
    Random.step (AI.randomMoveGenerator gameState) (Random.initialSeed 1)
        |> Tuple.first


{-| How many moves the demo plays in the tests before its game is over.
-}
countRandomMoves : UltimateTicTacToe.GameState -> Int
countRandomMoves gameState =
    case randomMove gameState of
        Just move ->
            countRandomMoves (UltimateTicTacToe.performMove gameState.currentPlayer move gameState)

        Nothing ->
            List.length gameState.moves


ensureTurn : String -> Game -> Game
ensureTurn player =
    ProgramTest.ensureView
        (Query.find [ class "seat", attribute (HA.attribute "aria-current" "true") ]
            >> Query.has [ text player ]
        )


setClock : String -> List ( String, String ) -> Game -> Game
setClock pace settings game =
    settings
        |> List.foldl (\( label, value ) -> changeSetting label value)
            (game
                |> ProgramTest.clickButton pace
            )


changeSetting : String -> String -> Game -> Game
changeSetting label value =
    ProgramTest.simulateDomEvent
        (Query.find [ tag "label", containing [ text label ] ] >> Query.find [ tag "select" ])
        (Event.input value)


ensureClocks : { x : String, o : String } -> Game -> Game
ensureClocks { x, o } =
    ProgramTest.ensureView
        (Query.findAll [ class "clock" ]
            >> Expect.all
                [ Query.index 0 >> Query.has [ text x ]
                , Query.index 1 >> Query.has [ text o ]
                ]
        )


serverIsUp : Game -> Game
serverIsUp =
    ProgramTest.simulateHttpOk "GET" (serverUrl ++ "/health") ""


serverIsDown : Game -> Game
serverIsDown =
    ProgramTest.simulateHttpResponse "GET" (serverUrl ++ "/health") Test.Http.networkError


invitationLink : String
invitationLink =
    "https://game.example/project/?game=ABCD"


invitationLinkAsX : String
invitationLinkAsX =
    invitationLink ++ "&as=x"


remoteOption : List Test.Html.Selector.Selector
remoteOption =
    [ text "2 Players (remote)" ]


{-| The same moves as `takeFirstCell 50`, as sent by the server.
-}
finishedRemoteGame : Game
finishedRemoteGame =
    remoteMoves
        |> List.foldl fromServer startedRemoteGame
        |> ProgramTest.ensureViewHas [ text "You win!" ]


startedRemoteGame : Game
startedRemoteGame =
    start "?game=ABCD"
        |> ProgramTest.ensureOutgoingPortValues "joinRemoteGame" Decode.string (Expect.equal [ "ABCD O" ])
        |> fromServer "J O"
        |> fromServer "S"


finishedLocalGame : Game
finishedLocalGame =
    start ""
        |> ProgramTest.clickButton "2 Players (local)"
        |> ProgramTest.clickButton "Play"
        |> takeFirstCell 50


ensureReplay : { position : String, empty : Int } -> Game -> Game
ensureReplay { position, empty } game =
    game
        |> ProgramTest.ensureViewHas [ text position ]
        |> ProgramTest.ensureView (Query.findAll [ class "ghost" ] >> Query.count (Expect.equal empty))


ensureAdvantage : String -> Game -> Game
ensureAdvantage label =
    ProgramTest.ensureView
        (Query.find [ class "advantage" ] >> Query.has [ attribute (HA.attribute "aria-label" label) ])


{-| Click a button that has an icon instead of a text.
-}
clickControl : String -> Game -> Game
clickControl label =
    ProgramTest.simulateDomEvent
        (Query.find [ tag "button", attribute (HA.attribute "aria-label" label) ])
        Event.click


{-| The same move, played by the other player.
-}
swapPlayers : String -> String
swapPlayers message =
    if String.startsWith "M X" message then
        "M O" ++ String.dropLeft 3 message

    else
        "M X" ++ String.dropLeft 3 message


expectDisconnected : Game -> Expect.Expectation
expectDisconnected =
    ProgramTest.expectOutgoingPortValues "leaveRemoteGame" (Decode.null ()) (Expect.equal [ () ])


fromServer : String -> Game -> Game
fromServer message =
    ProgramTest.simulateIncomingPort "gameMessageReceiver" (Encode.string message)


{-| Check how many small boards are in play, and won by X, in the tutorial's picture.
Those in play have the color of the player whose turn it is.
-}
ensurePicture : { inPlay : Int, turn : String, wonByX : Int } -> Game -> Game
ensurePicture { inPlay, turn, wonByX } =
    ProgramTest.ensureView
        (Query.find [ class "tutorial-board" ]
            >> Expect.all
                [ Query.findAll [ class "active-board" ] >> Query.count (Expect.equal inPlay)
                , Query.findAll [ class "target", class turn ] >> Query.count (Expect.equal inPlay)
                , Query.findAll [ class "animated-meta-cross" ] >> Query.count (Expect.equal wonByX)
                ]
        )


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
            , test "says when to play and when to wait" <|
                \_ ->
                    startGameVsAI
                        |> ensureSeats { solid = [ "Your turn" ], tinted = [] }
                        |> ensureTargets { x = 9, o = 0 }
                        |> clickEmptyCell "active-board" 0
                        |> ensureSeats { solid = [], tinted = [ "Thinking…" ] }
                        |> ensureTargets { x = 0, o = 1 }
                        |> ProgramTest.advanceTime 1000
                        |> ensureSeats { solid = [ "Your turn" ], tinted = [] }
                        |> ensureTargets { x = 1, o = 0 }
                        |> ProgramTest.done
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
        , describe "The choice of a side"
            [ test "lets the AI start when playing as O" <|
                \_ ->
                    startSoloGameAsO
                        |> ensureSeats { solid = [], tinted = [ "Thinking…" ] }
                        |> clickEmptyCell "active-board" 0
                        |> ensureTurn "X"
                        |> ProgramTest.advanceTime 1000
                        |> ensureSeats { solid = [ "Your turn" ], tinted = [] }
                        |> ensureTurn "O"
                        |> clickEmptyCell "active-board" 0
                        |> ensureTurn "X"
                        |> ProgramTest.advanceTime 1000
                        |> ensureTurn "O"
                        |> emptyCells 78
            , test "is random unless chosen, and can go back to random" <|
                \_ ->
                    start ""
                        |> ProgramTest.clickButton "1 Player vs AI"
                        |> ensureSide "Random"
                        |> clickControl "O"
                        |> ensureSide "O"
                        |> clickControl "Random"
                        |> ensureSide "Random"
                        -- The tests always draw X
                        |> clickControl "Easy"
                        |> ProgramTest.clickButton "Play"
                        |> ensureSeats { solid = [ "Your turn" ], tinted = [] }
                        |> ProgramTest.done
            , test "is kept when playing the AI again, but the other player starts" <|
                \_ ->
                    start ""
                        |> ProgramTest.clickButton "1 Player vs AI"
                        |> setClock "Bullet" []
                        |> clickControl "O"
                        |> clickControl "Easy"
                        |> ProgramTest.clickButton "Play"
                        |> ProgramTest.advanceTime 1000
                        |> ProgramTest.advanceTime 61000
                        |> ProgramTest.ensureViewHas [ text "You lost" ]
                        |> ProgramTest.clickButton "Play again"
                        |> ensureTurn "O"
                        |> ensureSeats { solid = [ "Your turn" ], tinted = [] }
                        |> clickEmptyCell "active-board" 0
                        |> ProgramTest.advanceTime 1000
                        |> ProgramTest.advanceTime 61000
                        |> ProgramTest.clickButton "Play again"
                        |> ensureTurn "X"
                        |> ensureSeats { solid = [], tinted = [ "Thinking…" ] }
                        |> ProgramTest.done
            , test "applies to the creator of a remote game, and the link holds the other side" <|
                \_ ->
                    start ""
                        |> serverIsUp
                        |> ProgramTest.clickButton "2 Players (remote)"
                        |> clickControl "O"
                        |> ProgramTest.clickButton "Create game"
                        |> ProgramTest.simulateHttpOk "PUT" (serverUrl ++ "/games/ABCD") ""
                        |> ProgramTest.ensureOutgoingPortValues "joinRemoteGame" Decode.string (Expect.equal [ "ABCD O" ])
                        |> fromServer "J O"
                        |> ProgramTest.ensureBrowserUrl (Expect.equal invitationLinkAsX)
                        |> ProgramTest.clickButton "Copy link"
                        |> ProgramTest.ensureOutgoingPortValues "copyLink" Decode.string (Expect.equal [ invitationLinkAsX ])
                        |> fromServer "E connection closed"
                        |> fromServer "J O"
                        |> ProgramTest.expectBrowserUrl (Expect.equal invitationLinkAsX)
            , test "is given to the invited player by the link" <|
                \_ ->
                    start "?game=ABCD&as=x"
                        |> ProgramTest.ensureOutgoingPortValues "joinRemoteGame" Decode.string (Expect.equal [ "ABCD X" ])
                        |> fromServer "J X"
                        |> ProgramTest.ensureBrowserUrl (Expect.equal invitationLinkAsX)
                        |> fromServer "S"
                        |> ensureSeats { solid = [ "Your turn" ], tinted = [] }
                        |> ProgramTest.done
            , test "is the other one when the side in the link is taken, which keeps the link" <|
                \_ ->
                    start "?game=ABCD&as=x"
                        |> ProgramTest.ensureOutgoingPortValues "joinRemoteGame" Decode.string (Expect.equal [ "ABCD X" ])
                        |> fromServer "E closed"
                        |> ProgramTest.ensureOutgoingPortValues "joinRemoteGame" Decode.string (Expect.equal [ "ABCD O" ])
                        |> fromServer "J O"
                        |> ProgramTest.expectBrowserUrl (Expect.equal invitationLinkAsX)
            ]
        , describe "Setting up a game"
            [ test "can go back to the main menu while the demo goes on" <|
                \_ ->
                    start ""
                        |> ProgramTest.advanceTime 2000
                        |> ProgramTest.clickButton "1 Player vs AI"
                        |> ProgramTest.advanceTime 1000
                        |> ProgramTest.clickButton "Back"
                        |> ensureDemoMoves 3
                        |> ProgramTest.advanceTime 1000
                        |> ensureDemoMoves 4
                        |> ProgramTest.expectViewHas [ text "How to play" ]
            , test "keeps the choices for the next games" <|
                \_ ->
                    start ""
                        |> ProgramTest.clickButton "1 Player vs AI"
                        |> clickControl "Hard"
                        |> clickControl "O"
                        |> setClock "Blitz" []
                        |> ProgramTest.clickButton "Back"
                        |> ProgramTest.clickButton "2 Players (local)"
                        |> ProgramTest.ensureViewHas [ text "5 min each" ]
                        |> ProgramTest.ensureViewHasNot [ text "Play as" ]
                        |> ProgramTest.ensureViewHasNot [ text "Difficulty" ]
                        |> ProgramTest.clickButton "Back"
                        |> ProgramTest.clickButton "1 Player vs AI"
                        |> ensureSide "O"
                        |> ProgramTest.expectViewHas [ text "Hard" ]
            , test "keeps looking for the server" <|
                \_ ->
                    start ""
                        |> serverIsDown
                        |> ProgramTest.clickButton "1 Player vs AI"
                        |> ProgramTest.advanceTime 5000
                        |> serverIsUp
                        |> ProgramTest.clickButton "Back"
                        |> ProgramTest.expectViewHas remoteOption
            ]
        , describe "Menu during a game"
            [ test "keeps the game, and the AI still plays" <|
                \_ ->
                    startGameVsAI
                        |> clickEmptyCell "active-board" 0
                        |> ProgramTest.clickButton "Menu"
                        |> ProgramTest.ensureViewHas [ text "Your game is paused." ]
                        |> ProgramTest.advanceTime 1000
                        |> ProgramTest.clickButton "Resume game"
                        |> ProgramTest.ensureViewHasNot [ text "How to play" ]
                        |> ensureTurn "X"
                        |> emptyCells 79
            , test "is not offered again while open, nor without a game" <|
                \_ ->
                    start ""
                        |> ProgramTest.ensureViewHasNot [ class "open-menu" ]
                        |> ProgramTest.ensureViewHasNot [ text "Resume game" ]
                        |> ProgramTest.clickButton "2 Players (local)"
                        |> ProgramTest.ensureViewHasNot [ text "This ends your current game." ]
                        |> ProgramTest.clickButton "Play"
                        |> ProgramTest.clickButton "Menu"
                        |> ProgramTest.expectViewHasNot [ class "open-menu" ]
            , test "keeps the game while looking at the rules or the settings of another" <|
                \_ ->
                    startGameVsAI
                        |> clickEmptyCell "active-board" 0
                        |> ProgramTest.advanceTime 1000
                        |> ProgramTest.clickButton "Menu"
                        |> ProgramTest.clickButton "How to play"
                        |> ProgramTest.clickButton "Main menu"
                        |> ProgramTest.clickButton "2 Players (local)"
                        |> ProgramTest.ensureViewHas [ text "This ends your current game." ]
                        |> ProgramTest.clickButton "Back"
                        |> ProgramTest.clickButton "Resume game"
                        |> emptyCells 79
            , test "can start another game, even while the AI is thinking" <|
                \_ ->
                    startGameVsAI
                        |> clickEmptyCell "active-board" 0
                        |> ProgramTest.clickButton "Menu"
                        |> ProgramTest.clickButton "2 Players (local)"
                        |> ProgramTest.clickButton "Play"
                        |> ProgramTest.advanceTime 1000
                        |> ProgramTest.ensureViewHasNot [ text "How to play" ]
                        |> ensureTurn "X"
                        |> emptyCells 81
            , test "pauses the clocks of a game on one device" <|
                \_ ->
                    start ""
                        |> ProgramTest.clickButton "2 Players (local)"
                        |> setClock "Bullet" []
                        |> ProgramTest.clickButton "Play"
                        |> clickEmptyCell "active-board" 0
                        |> ProgramTest.advanceTime 10100
                        |> ensureClocks { x = "1:00", o = "0:50" }
                        |> ProgramTest.clickButton "Menu"
                        |> ProgramTest.advanceTime 90000
                        |> ProgramTest.clickButton "Resume game"
                        |> ensureClocks { x = "1:00", o = "0:50" }
                        |> ProgramTest.advanceTime 10100
                        |> ensureClocks { x = "1:00", o = "0:40" }
                        |> ProgramTest.done
            , test "stays connected to an online game, whose clock goes on" <|
                \_ ->
                    startedRemoteGame
                        |> ProgramTest.clickButton "Menu"
                        |> ProgramTest.ensureViewHas [ text "It's their turn." ]
                        |> fromServer "M X 1 1 1 1"
                        |> fromServer "T 60000 60000 O"
                        |> ProgramTest.advanceTime 10100
                        |> ProgramTest.ensureViewHas [ text "It's your turn. Time left: " ]
                        |> ensureClocks { x = "1:00", o = "0:50" }
                        |> ProgramTest.ensureOutgoingPortValues "leaveRemoteGame" Decode.value (Expect.equal [])
                        |> ProgramTest.clickButton "Resume game"
                        |> ensureTurn "O"
                        |> emptyCells 80
            , test "stays open when the other player drops the connection for a moment" <|
                \_ ->
                    startedRemoteGame
                        |> ProgramTest.clickButton "Menu"
                        |> fromServer "L X"
                        |> ProgramTest.ensureViewHas [ text "Waiting for X to reconnect" ]
                        |> ProgramTest.ensureViewHas [ text "Resume game" ]
                        |> fromServer "S"
                        |> ProgramTest.expectViewHas [ text "It's their turn." ]
            , test "makes way for the result of an online game" <|
                \_ ->
                    startedRemoteGame
                        |> ProgramTest.clickButton "Menu"
                        |> (\game -> List.foldl fromServer game remoteMoves)
                        |> ProgramTest.ensureViewHasNot [ text "Resume game" ]
                        |> ProgramTest.expectViewHas [ class "result" ]
            , test "leaves an online game when another one starts" <|
                \_ ->
                    startedRemoteGame
                        |> ProgramTest.clickButton "Menu"
                        |> ProgramTest.clickButton "1 Player vs AI"
                        |> ProgramTest.clickButton "Play"
                        |> ProgramTest.ensureBrowserUrl (Expect.equal "https://game.example/project/")
                        |> ensureTurn "X"
                        |> expectDisconnected
            ]
        , describe "Two local players"
            [ test "take turns" <|
                \_ ->
                    start ""
                        |> ProgramTest.clickButton "2 Players (local)"
                        |> ProgramTest.clickButton "Play"
                        |> ensureTurn "X"
                        |> clickEmptyCell "active-board" 0
                        |> ensureTurn "O"
                        |> clickEmptyCell "active-board" 1
                        |> ensureTurn "X"
                        |> emptyCells 79
            , test "can both play on their turn" <|
                \_ ->
                    start ""
                        |> ensureTargets { x = 0, o = 0 }
                        |> ProgramTest.clickButton "2 Players (local)"
                        |> ProgramTest.clickButton "Play"
                        |> ensureSeats { solid = [ "to play" ], tinted = [] }
                        |> clickEmptyCell "active-board" 0
                        |> ensureSeats { solid = [ "to play" ], tinted = [] }
                        |> ensureTargets { x = 0, o = 1 }
                        |> ProgramTest.done
            , test "can play until the game ends, then start again" <|
                \_ ->
                    start ""
                        |> ProgramTest.clickButton "2 Players (local)"
                        |> ProgramTest.clickButton "Play"
                        |> takeFirstCell 50
                        |> ProgramTest.ensureViewHas [ text "O wins!" ]
                        |> ProgramTest.ensureViewHasNot [ text "2 Players (local)" ]
                        |> ProgramTest.clickButton "Play again"
                        |> emptyCells 81
            ]
        , describe "The clock"
            [ test "is only there when asked for" <|
                \_ ->
                    start ""
                        |> ProgramTest.clickButton "2 Players (local)"
                        |> ProgramTest.clickButton "Play"
                        |> clickEmptyCell "active-board" 0
                        |> ProgramTest.advanceTime 600000
                        |> ProgramTest.ensureViewHasNot [ class "clock" ]
                        |> ensureTurn "O"
                        |> ProgramTest.done
            , test "starts after the first move and runs for one player at a time" <|
                \_ ->
                    start ""
                        |> ProgramTest.clickButton "2 Players (local)"
                        |> setClock "Blitz" []
                        |> ProgramTest.clickButton "Play"
                        |> ProgramTest.advanceTime 20000
                        |> ensureClocks { x = "5:00", o = "5:00" }
                        |> clickEmptyCell "active-board" 0
                        |> ProgramTest.advanceTime 10100
                        |> ensureClocks { x = "5:00", o = "4:50" }
                        |> clickEmptyCell "active-board" 0
                        |> ProgramTest.advanceTime 5000
                        |> ensureClocks { x = "4:55", o = "4:50" }
                        |> ProgramTest.done
            , test "ends the game when it runs out, and starts again with the next one" <|
                \_ ->
                    start ""
                        |> ProgramTest.clickButton "2 Players (local)"
                        |> setClock "Bullet" []
                        |> ProgramTest.clickButton "Play"
                        |> clickEmptyCell "active-board" 0
                        |> ProgramTest.advanceTime 55100
                        |> ensureClocks { x = "1:00", o = "5.0" }
                        |> ProgramTest.advanceTime 5000
                        |> ProgramTest.ensureViewHas [ text "X wins!" ]
                        |> ProgramTest.ensureViewHas [ text "Local · 1 move · Out of time" ]
                        |> clickEmptyCell "active-board" 0
                        |> ProgramTest.clickButton "Play again"
                        |> ensureClocks { x = "1:00", o = "1:00" }
                        |> emptyCells 81
            , test "gives time back after each move but the first, as configured" <|
                \_ ->
                    start ""
                        |> ProgramTest.clickButton "2 Players (local)"
                        |> setClock "Bullet" [ ( "Minutes each", "3" ), ( "Seconds per move", "2" ) ]
                        |> ProgramTest.ensureViewHas [ text "3 min + 2 sec" ]
                        |> ProgramTest.clickButton "Play"
                        |> clickEmptyCell "active-board" 0
                        |> ensureClocks { x = "3:00", o = "3:00" }
                        |> ProgramTest.advanceTime 10100
                        |> ensureClocks { x = "3:00", o = "2:50" }
                        |> clickEmptyCell "inactive-board" 1
                        |> ensureClocks { x = "3:00", o = "2:50" }
                        |> clickEmptyCell "active-board" 0
                        |> ensureClocks { x = "3:00", o = "2:52" }
                        |> ProgramTest.done
            , test "sends the settings to the server" <|
                \_ ->
                    start ""
                        |> serverIsUp
                        |> ProgramTest.clickButton "2 Players (remote)"
                        |> setClock "Blitz" [ ( "Seconds per move", "3" ) ]
                        |> ProgramTest.clickButton "Create game"
                        |> ProgramTest.simulateHttpOk "PUT" (serverUrl ++ "/games/ABCD?clock=5-3") ""
                        |> ProgramTest.expectOutgoingPortValues "joinRemoteGame" Decode.string (Expect.equal [ "ABCD X" ])
            , test "runs against the AI" <|
                \_ ->
                    start ""
                        |> ProgramTest.clickButton "1 Player vs AI"
                        |> setClock "Bullet" []
                        |> clickControl "Easy"
                        |> ProgramTest.clickButton "Play"
                        |> clickEmptyCell "active-board" 0
                        |> ProgramTest.advanceTime 1000
                        |> ensureTurn "X"
                        |> ProgramTest.advanceTime 61000
                        |> ProgramTest.ensureViewHas [ text "You lost" ]
                        |> ProgramTest.expectViewHas [ text "Out of time" ]
            , test "is requested from the server for a remote game" <|
                \_ ->
                    start ""
                        |> serverIsUp
                        |> ProgramTest.clickButton "2 Players (remote)"
                        |> setClock "Bullet" []
                        |> ProgramTest.clickButton "Create game"
                        |> ProgramTest.simulateHttpOk "PUT" (serverUrl ++ "/games/ABCD?clock=1-0") ""
                        |> ProgramTest.expectOutgoingPortValues "joinRemoteGame" Decode.string (Expect.equal [ "ABCD X" ])
            , test "follows the server, which alone decides when the time is up" <|
                \_ ->
                    startedRemoteGame
                        |> fromServer "T 60000 60000 -"
                        |> fromServer "M X 1 1 1 1"
                        |> fromServer "T 60000 2000 O"
                        |> ProgramTest.advanceTime 1100
                        |> ensureClocks { x = "1:00", o = "1.0" }
                        |> ProgramTest.advanceTime 5000
                        |> ensureTurn "O"
                        |> fromServer "T 60000 0 -"
                        |> fromServer "F 1 1 0"
                        |> ProgramTest.ensureViewHas [ text "You lost" ]
                        |> ProgramTest.clickButton "Rematch"
                        |> fromServer "R 2 O"
                        |> fromServer "T 60000 60000 -"
                        |> ensureClocks { x = "1:00", o = "1:00" }
                        |> emptyCells 81
            ]
        , describe "The demo"
            [ test "plays behind the menus, until a game starts" <|
                \_ ->
                    start ""
                        |> ensureDemoMoves 0
                        |> ProgramTest.advanceTime 2000
                        |> ensureDemoMoves 2
                        |> ProgramTest.clickButton "1 Player vs AI"
                        |> ProgramTest.advanceTime 1000
                        |> ensureDemoMoves 3
                        |> clickControl "Easy"
                        |> ProgramTest.clickButton "Play"
                        |> ProgramTest.advanceTime 5000
                        |> ProgramTest.ensureViewHasNot [ class "demo" ]
                        |> emptyCells 81
            , test "starts again at the same pace when coming back to the menu" <|
                \_ ->
                    start ""
                        |> serverIsUp
                        |> ProgramTest.advanceTime 2500
                        |> ProgramTest.clickButton "2 Players (remote)"
                        |> ProgramTest.clickButton "Create game"
                        |> ProgramTest.clickButton "Cancel"
                        |> ensureDemoMoves 0
                        |> ProgramTest.advanceTime 900
                        |> ensureDemoMoves 0
                        |> ProgramTest.advanceTime 2100
                        |> ensureDemoMoves 3
                        |> ProgramTest.done
            , test "shows who won for a while, then starts another game" <|
                \_ ->
                    let
                        moves =
                            countRandomMoves UltimateTicTacToe.init
                    in
                    start ""
                        |> ProgramTest.advanceTime (moves * 1000)
                        |> ensureDemoMoves moves
                        |> ProgramTest.advanceTime 3900
                        |> ensureDemoMoves moves
                        |> ProgramTest.advanceTime 100
                        |> ensureDemoMoves 0
                        |> ProgramTest.advanceTime 1000
                        |> ensureDemoMoves 1
                        |> ProgramTest.done
            , test "does not play for people who prefer reduced motion" <|
                \_ ->
                    startWithConfig { basePath = "/project/", remotePlayServerUrl = Nothing, canShare = False, reducedMotion = True } ""
                        |> ProgramTest.advanceTime 5000
                        |> ensureDemoMoves 0
                        |> ProgramTest.done
            ]
        , describe "The replay"
            [ test "plays the whole game again, then returns to the result" <|
                \_ ->
                    finishedLocalGame
                        |> ProgramTest.clickButton "Watch replay"
                        |> ProgramTest.ensureViewHasNot [ text "O wins!" ]
                        |> ensureReplay { position = "0 / 50", empty = 81 }
                        |> ProgramTest.advanceTime 1000
                        |> ensureReplay { position = "1 / 50", empty = 80 }
                        |> ensureTargets { x = 0, o = 1 }
                        |> ProgramTest.advanceTime 48000
                        |> ensureReplay { position = "49 / 50", empty = 32 }
                        |> ProgramTest.advanceTime 1000
                        |> ProgramTest.ensureViewHas [ text "O wins!" ]
                        |> ProgramTest.clickButton "Play again"
                        |> emptyCells 81
            , test "can be paused, stepped through and resumed" <|
                \_ ->
                    finishedLocalGame
                        |> ProgramTest.clickButton "Watch replay"
                        |> ProgramTest.advanceTime 2000
                        |> clickControl "Pause"
                        |> ProgramTest.advanceTime 5000
                        |> ensureReplay { position = "2 / 50", empty = 79 }
                        |> clickControl "Next move"
                        |> ensureReplay { position = "3 / 50", empty = 78 }
                        |> clickControl "Previous move"
                        |> clickControl "Previous move"
                        |> ProgramTest.advanceTime 5000
                        |> ensureReplay { position = "1 / 50", empty = 80 }
                        |> clickControl "Play"
                        |> ProgramTest.advanceTime 1000
                        |> ensureReplay { position = "2 / 50", empty = 79 }
                        |> ProgramTest.done
            , test "can be left at any time, and watched again from the start" <|
                \_ ->
                    finishedLocalGame
                        |> ProgramTest.clickButton "Watch replay"
                        |> ProgramTest.advanceTime 3000
                        |> ProgramTest.clickButton "Result"
                        |> ProgramTest.advanceTime 1000
                        |> ProgramTest.ensureViewHas [ text "O wins!" ]
                        |> ProgramTest.clickButton "Watch replay"
                        |> ensureReplay { position = "0 / 50", empty = 81 }
                        |> ProgramTest.done
            , test "shows who is ahead at each position, but not during the game" <|
                \_ ->
                    finishedLocalGame
                        |> ProgramTest.ensureViewHasNot [ class "advantage" ]
                        |> ProgramTest.clickButton "Watch replay"
                        |> ensureAdvantage "The game is even"
                        |> ProgramTest.advanceTime 49000
                        |> ensureAdvantage "O is well ahead"
                        |> ProgramTest.clickButton "Result"
                        |> ProgramTest.clickButton "Play again"
                        |> ProgramTest.expectViewHasNot [ class "advantage" ]
            , test "shows who is ahead in online games" <|
                \_ ->
                    finishedRemoteGame
                        |> ProgramTest.clickButton "Watch replay"
                        |> ensureAdvantage "The game is even"
                        |> ProgramTest.done
            , test "starts with the player who started the round" <|
                \_ ->
                    startedRemoteGame
                        |> fromServer "F 1 0 1"
                        |> fromServer "R 2 O"
                        |> (\game -> List.foldl (swapPlayers >> fromServer) game remoteMoves)
                        |> ProgramTest.ensureViewHas [ text "You lost" ]
                        |> ProgramTest.clickButton "Watch replay"
                        |> ensureTargets { x = 0, o = 9 }
                        |> ProgramTest.advanceTime 1000
                        |> ensureTargets { x = 1, o = 0 }
                        |> ProgramTest.done
            , test "gives way to the opponent's rematch request" <|
                \_ ->
                    finishedRemoteGame
                        |> fromServer "F 1 0 1"
                        |> ProgramTest.clickButton "Watch replay"
                        |> ProgramTest.ensureViewHasNot [ text "You win!" ]
                        |> fromServer "V 1 X"
                        |> ProgramTest.expectViewHas [ text "Accept rematch" ]
            , test "stops when the next round starts" <|
                \_ ->
                    finishedRemoteGame
                        |> fromServer "F 1 0 1"
                        |> ProgramTest.clickButton "Rematch"
                        |> fromServer "V 1 O"
                        |> ProgramTest.clickButton "Watch replay"
                        |> ProgramTest.advanceTime 3000
                        |> fromServer "R 2 O"
                        |> ensureTurn "O"
                        |> emptyCells 81
            ]
        , describe "The tutorial"
            [ test "explains the rules page by page, then returns to the menu" <|
                \_ ->
                    start ""
                        |> ProgramTest.clickButton "How to play"
                        |> ensurePicture { inPlay = 1, turn = "x", wonByX = 2 }
                        |> ProgramTest.advanceTime 1300
                        |> ensurePicture { inPlay = 0, turn = "o", wonByX = 3 }
                        |> ProgramTest.clickButton "Next"
                        |> ensurePicture { inPlay = 9, turn = "x", wonByX = 0 }
                        |> ProgramTest.advanceTime 1300
                        |> ensurePicture { inPlay = 1, turn = "o", wonByX = 0 }
                        |> ProgramTest.clickButton "Next"
                        |> ensurePicture { inPlay = 1, turn = "o", wonByX = 1 }
                        |> ProgramTest.advanceTime 1300
                        |> ensurePicture { inPlay = 8, turn = "x", wonByX = 1 }
                        |> ProgramTest.clickButton "Got it!"
                        |> ProgramTest.expectViewHas [ text "1 Player vs AI" ]
            , test "can go back to the previous page, and to the menu" <|
                \_ ->
                    start ""
                        |> ProgramTest.clickButton "How to play"
                        |> ProgramTest.clickButton "Next"
                        |> ProgramTest.clickButton "Back"
                        |> ProgramTest.ensureViewHas [ text "The goal" ]
                        |> ProgramTest.clickButton "Main menu"
                        |> ProgramTest.expectViewHas [ text "1 Player vs AI" ]
            , test "stays closed when it is left before the last move is played" <|
                \_ ->
                    start ""
                        |> ProgramTest.clickButton "How to play"
                        |> ProgramTest.clickButton "Main menu"
                        |> ProgramTest.advanceTime 1300
                        |> ProgramTest.expectViewHas [ text "1 Player vs AI" ]
            ]
        , describe "The remote option"
            [ test "is hidden, and nothing is contacted, without a server" <|
                \_ ->
                    startWith Nothing ""
                        |> ProgramTest.advanceTime 30000
                        |> ProgramTest.ensureViewHasNot remoteOption
                        |> ProgramTest.expectHttpRequests "GET" (serverUrl ++ "/health") (List.length >> Expect.equal 0)
            , test "is hidden after opening an invitation without a server" <|
                \_ ->
                    startWith Nothing "?game=ABCD"
                        |> ProgramTest.ensureViewHas [ text "Remote play is not available at the moment." ]
                        |> ProgramTest.clickButton "Back to main menu"
                        |> ProgramTest.ensureViewHasNot remoteOption
                        |> ProgramTest.expectOutgoingPortValues "joinRemoteGame" Decode.string (Expect.equal [])
            , test "is hidden until the server answers" <|
                \_ ->
                    start ""
                        |> ProgramTest.ensureViewHasNot remoteOption
                        |> ProgramTest.ensureViewHas [ text "2 Players (local)" ]
                        |> serverIsUp
                        |> ProgramTest.expectViewHas remoteOption
            , test "appears if the server answers a retry" <|
                \_ ->
                    start ""
                        |> serverIsDown
                        |> ProgramTest.ensureViewHasNot remoteOption
                        |> ProgramTest.advanceTime 5000
                        |> serverIsUp
                        |> ProgramTest.expectViewHas remoteOption
            , test "stays hidden after the last retry" <|
                \_ ->
                    List.repeat 5 (serverIsDown >> ProgramTest.advanceTime 5000)
                        |> List.foldl (<|) (start "")
                        |> ProgramTest.ensureViewHasNot remoteOption
                        |> ProgramTest.expectHttpRequests "GET" (serverUrl ++ "/health") (List.length >> Expect.equal 0)
            , test "is checked again when returning to the menu after a game" <|
                \_ ->
                    start ""
                        |> serverIsUp
                        |> ProgramTest.clickButton "2 Players (local)"
                        |> ProgramTest.clickButton "Play"
                        |> takeFirstCell 50
                        |> ProgramTest.clickButton "Main menu"
                        |> serverIsDown
                        |> ProgramTest.expectViewHasNot remoteOption
            , test "is checked again when leaving an invitation that failed" <|
                \_ ->
                    start "ABCD"
                        |> fromServer "E closed"
                        |> fromServer "E closed"
                        |> ProgramTest.ensureViewHas [ text "cannot play remotely" ]
                        |> ProgramTest.clickButton "Back to main menu"
                        |> ProgramTest.ensureViewHasNot remoteOption
                        |> serverIsUp
                        |> ProgramTest.expectViewHas remoteOption
            , test "ignores a late answer to an earlier check" <|
                \_ ->
                    start ""
                        |> ProgramTest.clickButton "2 Players (local)"
                        |> ProgramTest.clickButton "Play"
                        |> takeFirstCell 50
                        |> ProgramTest.clickButton "Main menu"
                        |> ProgramTest.simulateHttpResponseAdvanced "GET" (serverUrl ++ "/health") 1 (Test.Http.httpResponse { statusCode = 200, headers = [], body = "" })
                        |> serverIsDown
                        |> ProgramTest.expectViewHas remoteOption
            ]
        , describe "Two remote players"
            [ test "reports a server failure and returns to the menu" <|
                \_ ->
                    start ""
                        |> serverIsUp
                        |> ProgramTest.clickButton "2 Players (remote)"
                        |> ProgramTest.clickButton "Create game"
                        |> ProgramTest.simulateHttpResponse "PUT" (serverUrl ++ "/games/ABCD") Test.Http.networkError
                        |> ProgramTest.ensureViewHas [ text "cannot play remotely" ]
                        |> ProgramTest.clickButton "Back to main menu"
                        |> ProgramTest.expectViewHas [ text "1 Player vs AI" ]
            , test "creates a game, shares its link and starts it" <|
                \_ ->
                    start ""
                        |> serverIsUp
                        |> ProgramTest.clickButton "2 Players (remote)"
                        |> ProgramTest.clickButton "Create game"
                        |> ProgramTest.simulateHttpOk "PUT" (serverUrl ++ "/games/ABCD") ""
                        |> ProgramTest.ensureOutgoingPortValues "joinRemoteGame" Decode.string (Expect.equal [ "ABCD X" ])
                        |> ProgramTest.ensureViewHas [ text "Creating game..." ]
                        |> fromServer "J X"
                        |> ProgramTest.ensureBrowserUrl (Expect.equal "https://game.example/project/?game=ABCD")
                        |> ProgramTest.ensureViewHas [ text invitationLink ]
                        |> fromServer "J O"
                        |> fromServer "S"
                        |> ensureTurn "X"
                        |> clickEmptyCell "active-board" 0
                        |> ProgramTest.expectOutgoingPortValues "sendGameMessage" Decode.string (Expect.equal [ "X" ])
            , test "copies the invitation link and says so for a moment" <|
                \_ ->
                    start "?game=ABCD"
                        |> fromServer "J O"
                        |> ProgramTest.ensureViewHasNot [ text "Share link" ]
                        |> ProgramTest.clickButton "Copy link"
                        |> ProgramTest.ensureOutgoingPortValues "copyLink" Decode.string (Expect.equal [ invitationLinkAsX ])
                        |> ProgramTest.simulateIncomingPort "linkCopied" (Encode.bool True)
                        |> ProgramTest.ensureViewHas [ text "Link copied!" ]
                        |> ProgramTest.advanceTime 2000
                        |> ProgramTest.expectViewHas [ text "Copy link" ]
            , test "says when the invitation link cannot be copied" <|
                \_ ->
                    start "?game=ABCD"
                        |> fromServer "J O"
                        |> ProgramTest.clickButton "Copy link"
                        |> ProgramTest.simulateIncomingPort "linkCopied" (Encode.bool False)
                        |> ProgramTest.expectViewHas [ text "Couldn't copy the link" ]
            , test "shares the invitation link if the browser can, also when the opponent leaves" <|
                \_ ->
                    startWithConfig { basePath = "/project/", remotePlayServerUrl = Just serverUrl, canShare = True, reducedMotion = False } "?game=ABCD"
                        |> fromServer "J O"
                        |> ProgramTest.clickButton "Share link"
                        |> fromServer "S"
                        |> fromServer "L X"
                        |> ProgramTest.advanceTime 60000
                        |> ProgramTest.clickButton "Share link"
                        |> ProgramTest.expectOutgoingPortValues "shareLink" Decode.string (Expect.equal [ invitationLinkAsX, invitationLinkAsX ])
            , test "starts on an empty board after another game" <|
                \_ ->
                    start ""
                        |> serverIsUp
                        |> ProgramTest.clickButton "2 Players (local)"
                        |> ProgramTest.clickButton "Play"
                        |> takeFirstCell 50
                        |> ProgramTest.clickButton "Main menu"
                        |> serverIsUp
                        |> ProgramTest.clickButton "2 Players (remote)"
                        |> ProgramTest.clickButton "Create game"
                        |> ProgramTest.simulateHttpOk "PUT" (serverUrl ++ "/games/ABCD") ""
                        |> fromServer "J X"
                        |> fromServer "J O"
                        |> fromServer "S"
                        |> emptyCells 81
            , test "stays on the menu if the game is created after cancelling" <|
                \_ ->
                    start ""
                        |> serverIsUp
                        |> ProgramTest.clickButton "2 Players (remote)"
                        |> ProgramTest.clickButton "Create game"
                        |> ProgramTest.clickButton "Cancel"
                        |> ProgramTest.simulateHttpOk "PUT" (serverUrl ++ "/games/ABCD") ""
                        |> ProgramTest.expectViewHas [ text "1 Player vs AI" ]
            , test "disconnects when cancelling" <|
                \_ ->
                    start "?game=ABCD"
                        |> fromServer "J O"
                        |> ProgramTest.clickButton "Cancel"
                        |> expectDisconnected
            , test "disconnects when leaving the result screen" <|
                \_ ->
                    finishedRemoteGame
                        |> ProgramTest.clickButton "Main menu"
                        |> expectDisconnected
            , test "requests a rematch once and waits for the server to start the next round" <|
                \_ ->
                    finishedRemoteGame
                        |> ProgramTest.ensureViewHasNot [ text "Rematch" ]
                        |> fromServer "F 1 0 1"
                        |> ProgramTest.ensureViewHas [ text "Round 1 · X 0 – 1 O" ]
                        |> ProgramTest.clickButton "Rematch"
                        |> ProgramTest.ensureOutgoingPortValues "sendGameMessage" Decode.string (Expect.equal [ "V 1" ])
                        |> fromServer "V 1 O"
                        |> ProgramTest.ensureViewHas [ text "Waiting for opponent" ]
                        |> ProgramTest.ensureViewHas [ text "You win!" ]
                        |> fromServer "R 2 O"
                        |> ensureTurn "O"
                        |> emptyCells 81
            , test "accepts the other player's request, ignoring a stale vote" <|
                \_ ->
                    finishedRemoteGame
                        |> fromServer "F 3 1 2"
                        |> fromServer "V 1 X"
                        |> ProgramTest.ensureViewHas [ text "Rematch" ]
                        |> fromServer "V 3 X"
                        |> ProgramTest.clickButton "Accept rematch"
                        |> ProgramTest.expectOutgoingPortValues "sendGameMessage" Decode.string (Expect.equal [ "V 3" ])
            , test "clears a pending vote on disconnect and restores rematch when both players return" <|
                \_ ->
                    finishedRemoteGame
                        |> fromServer "F 1 0 1"
                        |> fromServer "V 1 X"
                        |> fromServer "L X"
                        |> ProgramTest.ensureViewHas [ text "Opponent offline" ]
                        |> ProgramTest.ensureViewHasNot [ text "Accept rematch" ]
                        |> ProgramTest.advanceTime 60000
                        |> ProgramTest.ensureViewHas [ text "Opponent left" ]
                        |> ProgramTest.ensureViewHasNot [ text "Accept rematch" ]
                        |> fromServer "J X"
                        |> fromServer "S"
                        |> ProgramTest.expectViewHas [ text "Rematch" ]
            , test "uses the new starter when replaying a round after reconnecting" <|
                \_ ->
                    start "?game=ABCD"
                        |> fromServer "J O"
                        |> fromServer "R 2 O"
                        |> fromServer "M O 1 1 2 2"
                        |> fromServer "S"
                        |> ensureTurn "X"
                        |> emptyCells 80
            , test "keeps showing the result when the opponent leaves" <|
                \_ ->
                    finishedRemoteGame
                        |> fromServer "L X"
                        |> ProgramTest.expectViewHas [ text "You win!" ]
            , test "keeps the board in view when the opponent is only away for a moment" <|
                \_ ->
                    startedRemoteGame
                        |> fromServer "M X 1 1 1 1"
                        |> fromServer "L X"
                        |> ProgramTest.ensureViewHas [ text "Waiting for X to reconnect" ]
                        |> clickEmptyCell "active-board" 0
                        |> ProgramTest.ensureOutgoingPortValues "sendGameMessage" Decode.string (Expect.equal [])
                        |> ProgramTest.advanceTime 59000
                        |> ProgramTest.ensureViewHasNot [ text "Oh no!" ]
                        |> fromServer "J X"
                        |> fromServer "S"
                        |> ProgramTest.advanceTime 60000
                        |> ensureTurn "O"
                        |> emptyCells 80
            , test "can leave while the opponent is away" <|
                \_ ->
                    startedRemoteGame
                        |> fromServer "L X"
                        |> ProgramTest.clickButton "Leave"
                        |> ProgramTest.ensureViewHas [ text "1 Player vs AI" ]
                        |> ProgramTest.advanceTime 60000
                        |> ProgramTest.ensureViewHasNot [ text "Oh no!" ]
                        |> expectDisconnected
            , test "waits as long each time the opponent leaves, then offers the link" <|
                \_ ->
                    startedRemoteGame
                        |> fromServer "L X"
                        |> ProgramTest.advanceTime 15000
                        |> fromServer "J X"
                        |> fromServer "S"
                        |> fromServer "L X"
                        |> ProgramTest.advanceTime 59000
                        |> ProgramTest.ensureViewHasNot [ text "Oh no!" ]
                        |> ProgramTest.advanceTime 1000
                        |> ProgramTest.expectViewHas [ text "Oh no!", text invitationLinkAsX ]
            , test "joins again when the connection is lost, keeping the game" <|
                \_ ->
                    startedRemoteGame
                        |> fromServer "M X 1 1 1 1"
                        |> fromServer "E connection closed"
                        |> ProgramTest.ensureViewHas [ text "Reconnecting..." ]
                        |> ProgramTest.ensureOutgoingPortValues "joinRemoteGame" Decode.string (Expect.equal [ "ABCD O" ])
                        |> fromServer "J O"
                        |> fromServer "M X 1 1 1 1"
                        |> fromServer "M O 1 1 1 2"
                        |> fromServer "S"
                        |> ensureTurn "X"
                        |> emptyCells 79
            , test "keeps trying to join again for a while" <|
                \_ ->
                    startedRemoteGame
                        |> fromServer "E connection closed"
                        |> fromServer "E connection closed"
                        |> ProgramTest.advanceTime 3000
                        |> fromServer "E connection closed"
                        |> ProgramTest.advanceTime 3000
                        |> ProgramTest.ensureOutgoingPortValues "joinRemoteGame" Decode.string (Expect.equal [ "ABCD O", "ABCD O", "ABCD O" ])
                        |> fromServer "J O"
                        |> fromServer "S"
                        |> ensureTurn "X"
                        |> ProgramTest.done
            , test "gives up if it cannot join again" <|
                \_ ->
                    List.repeat 25 (fromServer "E connection closed" >> ProgramTest.advanceTime 3000)
                        |> List.foldl (<|) (startedRemoteGame |> fromServer "E connection closed")
                        |> ProgramTest.ensureViewHas [ text "Reconnecting..." ]
                        |> fromServer "E connection closed"
                        |> ProgramTest.expectViewHas [ text "cannot play remotely" ]
            , test "stops trying to join again when cancelled" <|
                \_ ->
                    startedRemoteGame
                        |> fromServer "E connection closed"
                        |> fromServer "E connection closed"
                        |> ProgramTest.clickButton "Cancel"
                        |> ProgramTest.advanceTime 3000
                        |> ProgramTest.expectOutgoingPortValues "joinRemoteGame" Decode.string (Expect.equal [ "ABCD O" ])
            , test "keeps showing the result when the connection is lost" <|
                \_ ->
                    finishedRemoteGame
                        |> fromServer "E connection closed"
                        |> ProgramTest.expectViewHas [ text "You win!" ]
            , test "an invitation link joins as O, then as X if O is taken" <|
                \_ ->
                    start "?game=ABCD"
                        |> ProgramTest.ensureOutgoingPortValues "joinRemoteGame" Decode.string (Expect.equal [ "ABCD O" ])
                        |> fromServer "E closed"
                        |> ProgramTest.expectOutgoingPortValues "joinRemoteGame" Decode.string (Expect.equal [ "ABCD X" ])
            , test "says when to play and when to wait" <|
                \_ ->
                    start "?game=ABCD"
                        |> fromServer "J O"
                        |> ensureTargets { x = 0, o = 0 }
                        |> fromServer "S"
                        |> ensureSeats { solid = [], tinted = [ "Their turn" ] }
                        |> ensureTargets { x = 9, o = 0 }
                        |> fromServer "M X 1 1 2 2"
                        |> ensureSeats { solid = [ "Your turn" ], tinted = [] }
                        |> ensureTargets { x = 0, o = 1 }
                        |> ProgramTest.done
            , test "only the active player can move" <|
                \_ ->
                    start "?game=ABCD"
                        |> fromServer "J O"
                        |> fromServer "S"
                        |> clickEmptyCell "active-board" 0
                        |> ProgramTest.expectOutgoingPortValues "sendGameMessage" Decode.string (Expect.equal [])
            ]
        ]


{-| Solid seats are for a player who can play here, tinted ones for their opponent.
-}
ensureSeats : { solid : List String, tinted : List String } -> Game -> Game
ensureSeats { solid, tinted } game =
    let
        ensure state labels =
            ProgramTest.ensureView
                (Query.findAll [ class "seat", class state ]
                    >> Expect.all
                        (Query.count (Expect.equal (List.length labels))
                            :: List.map (\label -> Query.each (Query.has [ text label ])) labels
                        )
                )
    in
    game
        |> ensure "can-play" solid
        |> ensure "opponent-plays" tinted


{-| The number of small boards tinted for each player.
-}
ensureTargets : { x : Int, o : Int } -> Game -> Game
ensureTargets { x, o } game =
    let
        ensure player count =
            ProgramTest.ensureView
                (Query.findAll [ class "target", class player ] >> Query.count (Expect.equal count))
    in
    game
        -- Always there: otherwise, all the marks of a small board play their animation again.
        |> ProgramTest.ensureView (Query.findAll [ class "target" ] >> Query.count (Expect.equal 9))
        |> ensure "x" x
        |> ensure "o" o


{-| Play a whole local game, always taking the first free cell in play.
-}
takeFirstCell : Int -> Game -> Game
takeFirstCell times game =
    if times == 0 then
        game

    else
        takeFirstCell (times - 1) (clickEmptyCell "active-board" 0 game)


remoteMoves : List String
remoteMoves =
    [ "M X 1 1 1 1"
    , "M O 1 1 1 2"
    , "M X 1 2 1 1"
    , "M O 1 1 1 3"
    , "M X 1 3 1 1"
    , "M O 1 1 2 1"
    , "M X 2 1 1 1"
    , "M O 1 1 2 2"
    , "M X 2 2 1 1"
    , "M O 1 1 2 3"
    , "M X 2 3 1 1"
    , "M O 1 2 1 2"
    , "M X 1 2 1 3"
    , "M O 1 3 1 2"
    , "M X 1 2 2 1"
    , "M O 2 1 1 2"
    , "M X 1 2 2 2"
    , "M O 2 2 1 2"
    , "M X 1 2 2 3"
    , "M O 2 3 1 2"
    , "M X 1 3 1 3"
    , "M O 1 3 2 1"
    , "M X 2 1 1 3"
    , "M O 1 3 2 2"
    , "M X 2 2 1 3"
    , "M O 1 3 2 3"
    , "M X 2 3 1 3"
    , "M O 2 1 2 1"
    , "M X 2 1 2 2"
    , "M O 2 2 2 1"
    , "M X 2 1 2 3"
    , "M O 2 3 2 1"
    , "M X 2 1 3 1"
    , "M O 3 1 1 1"
    , "M X 2 2 2 2"
    , "M O 2 2 2 3"
    , "M X 2 3 2 2"
    , "M O 2 2 3 1"
    , "M X 3 1 1 2"
    , "M O 2 2 3 2"
    , "M X 3 2 1 1"
    , "M O 2 2 3 3"
    , "M X 3 3 1 1"
    , "M O 2 3 2 3"
    , "M X 2 3 3 1"
    , "M O 3 1 1 3"
    , "M X 3 1 2 1"
    , "M O 3 1 2 2"
    , "M X 3 1 2 3"
    , "M O 3 1 3 1"
    ]
