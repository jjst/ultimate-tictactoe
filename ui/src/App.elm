module App exposing (Config, Model, Msg(..), init, onLinkCopied, onServerMessage, subscriptions, update, view)

{-| The whole application, apart from the parts that need a browser.

`init` and `update` return an `Effect` instead of a `Cmd`, so that the tests can
run the app with elm-program-test. `Main` turns effects into commands.

-}

import AI
import Browser
import Clock exposing (Clock)
import Demo
import Effect exposing (Effect)
import GameId
import GameMode
import GameResult
import GameServer
import Html exposing (Html, button, div, p, text)
import Html.Attributes as HA
import Html.Events exposing (onClick, onInput)
import Icon
import Invitation
import Player exposing (..)
import Replay
import Sizes
import Svg exposing (svg)
import Svg.Attributes as SA
import Time
import Tutorial
import UltimateTicTacToe
import Url
import UrlUtils
import Window



-- MODEL


type GameSettings
    = NotYetSelected
    | ViewingTutorial Tutorial.Model
    | LocalVsAI SinglePlayerState
    | Local2Players
    | Remote2Players GameId.GameId Player.Player RemoteState


type alias Config =
    { basePath : String
    , remotePlayServerUrl : Maybe String -- Nothing turns remote play off
    , canShare : Bool -- Whether the browser can open a share menu
    , reducedMotion : Bool -- Whether the player asked for fewer animations
    }


type alias Model =
    { baseUrl : Url.Url
    , config : Config
    , gameState : UltimateTicTacToe.GameState
    , gameSettings : GameSettings
    , isSettingClock : Bool -- Shown instead of the main menu
    , pace : Clock.Pace -- Chosen in the menu, for the next games
    , side : Maybe Player -- Also chosen in the menu. Nothing picks one at random for each game
    , clock : Maybe Clock
    , isTicking : Bool -- Whether a tick is on its way
    , demo : Demo.Model -- Plays behind the menus
    , serverCheck : ServerCheck
    , invitation : Invitation.Status
    , replay : Maybe Replay.Model
    , result : Maybe GameServer.Score
    , requestedBy : Maybe Player
    , departures : Int -- How many times an opponent has left
    }


{-| Whether remote play is available, according to the latest check.

Checks are numbered so that a late answer to an earlier one can be ignored.

-}
type alias ServerCheck =
    { number : Int
    , isUp : Bool
    }


type SinglePlayerState
    = ChoosingDifficulty
    | WaitingForAI SoloGame
    | Playing SoloGame


type alias SoloGame =
    { difficulty : AI.Difficulty
    , player : Player -- The human. The AI is on the other side
    }


type RemoteState
    = Creating
    | Joining RemoteJoinTry
    | RemoteError RemoteProblem
    | WaitingForPlayers
    | OpponentAway -- Probably back soon, phones often drop the connection
    | PlayerDisconnected
    | Reconnecting { retries : Int }
    | InProgress


type RemoteJoinTry
    = FirstTry
    | SecondTry


type RemoteProblem
    = Expected String
    | UnexpectedHttpError
    | UnexpectedOther


init : Config -> Url.Url -> ( Model, Effect Msg )
init conf url =
    let
        model =
            { baseUrl = UrlUtils.baseUrl conf.basePath url
            , config = conf
            , gameState = UltimateTicTacToe.init
            , gameSettings = NotYetSelected
            , isSettingClock = False
            , pace = Clock.Unlimited
            , side = Nothing
            , clock = Nothing
            , isTicking = False
            , demo = Demo.init
            , serverCheck = { number = 0, isUp = False }
            , invitation = Invitation.NotCopied
            , replay = Nothing
            , result = Nothing
            , requestedBy = Nothing
            , departures = 0
            }
    in
    case UrlUtils.invitation conf.basePath url of
        Nothing ->
            openMainMenu model

        Just { gameId, side } ->
            if conf.remotePlayServerUrl == Nothing then
                ( { model | gameSettings = Remote2Players gameId side (RemoteError (Expected "Remote play is not available at the moment.")) }
                , Effect.None
                )

            else
                joinRemoteGame gameId side model



-- UPDATE


type Msg
    = PerformedMove Player UltimateTicTacToe.Move
    | WaitedForAI
    | RemoteGameMsg GameId.GameId Player RemoteMsg
    | ChoseMainMenuOption MainMenuOption
    | OpenedClockSettings
    | ClosedClockSettings
    | ChosePace Clock.Pace
    | ChoseSide (Maybe Player)
    | Ticked Time.Posix
    | TutorialMsg Tutorial.Msg
    | DemoMsg Demo.Msg
    | ChoseDifficulty AI.Difficulty
    | StartedSoloGame SoloGame { starter : Player }
    | StartedRemoteGame Player
    | RequestedReplay
    | ReplayMsg Replay.Msg
    | RequestedRematch Int
    | RequestedMainMenu
    | CheckedServer { number : Int, retries : Int } Bool
    | RetriedServerCheck { number : Int, retries : Int }
    | RequestedShare String
    | RequestedCopy String
    | CopiedLink Bool
    | ForgotCopiedLink
    | Ignored


type MainMenuOption
    = Play GameMode.Mode
    | WatchTutorial


type RemoteMsg
    = RemoteGameIdCreated
    | RemoteGameCreated GameServer.CreateGameResult
    | RemoteGameJoined GameServer.JoinGameResult
    | RemoteGameReceivedEvent GameServer.RemoteGameEvent
    | RetriedJoin
    | WaitedForOpponent Int


update : Msg -> Model -> ( Model, Effect Msg )
update msg model =
    let
        ( handledModel, effect ) =
            handle msg model |> Tuple.mapFirst (stopOutdatedReplay model)

        ( checkedModel, menuEffect ) =
            if showsMainMenu handledModel && not (showsMainMenu model) then
                openMainMenu handledModel

            else
                ( handledModel, Effect.None )

        ( newModel, tick ) =
            keepTicking checkedModel

        leave =
            if remoteGameId model /= Nothing && remoteGameId model /= remoteGameId newModel then
                Effect.LeaveGame

            else
                Effect.None
    in
    ( newModel, Effect.Batch [ leave, effect, menuEffect, tick ] )


{-| Only one tick at a time is under way, however often the clock starts and stops.
-}
keepTicking : Model -> ( Model, Effect Msg )
keepTicking model =
    if not model.isTicking && Maybe.withDefault False (Maybe.map Clock.isRunning model.clock) then
        ( { model | isTicking = True }, Effect.Tick 100 Ticked )

    else
        ( model, Effect.None )


{-| Go back to the result when the opponent asks for a rematch, and leave the replay when
another round starts or the server sends the moves again.
-}
stopOutdatedReplay : Model -> Model -> Model
stopOutdatedReplay before after =
    if after.gameState /= before.gameState || after.requestedBy /= before.requestedBy then
        { after | replay = Nothing }

    else
        after


handle : Msg -> Model -> ( Model, Effect Msg )
handle msg ({ gameState, gameSettings } as model) =
    case msg of
        WaitedForAI ->
            case gameSettings of
                LocalVsAI (WaitingForAI { difficulty, player }) ->
                    ( model
                    , Effect.GetAIMove difficulty gameState (moveOrIgnore (Player.opponent player))
                    )

                _ ->
                    ( model
                    , Effect.None
                    )

        PerformedMove player move ->
            -- FIXME: this branch is in need of a cleanup!
            case gameSettings of
                Remote2Players _ thisPlayer InProgress ->
                    if thisPlayer == player then
                        ( model
                        , Effect.PlayMove player move
                        )

                    else
                        ( model
                        , Effect.None
                        )

                Remote2Players _ _ OpponentAway ->
                    -- The server ignores moves until both players are there
                    ( model
                    , Effect.None
                    )

                LocalVsAI (Playing solo) ->
                    continueSoloGame solo (performMove player move model)

                LocalVsAI (WaitingForAI solo) ->
                    if player /= solo.player then
                        let
                            played =
                                performMove player move model
                        in
                        ( { played | gameSettings = LocalVsAI (Playing solo) }
                        , Effect.None
                        )

                    else
                        -- The human clicked during the AI's turn
                        ( model
                        , Effect.None
                        )

                _ ->
                    ( performMove player move model
                    , Effect.None
                    )

        RequestedReplay ->
            Replay.init ReplayMsg gameState
                |> Tuple.mapFirst (\replay -> { model | replay = Just replay })

        ReplayMsg message ->
            case model.replay of
                Just replay ->
                    Replay.update ReplayMsg gameState message replay
                        |> Tuple.mapFirst (\newReplay -> { model | replay = newReplay })

                Nothing ->
                    -- Closed while waiting for the next move
                    ( model, Effect.None )

        RequestedRematch round ->
            case ( gameSettings, model.result ) of
                ( Remote2Players _ player InProgress, Just score ) ->
                    if round == score.round && model.requestedBy /= Just player then
                        ( model, Effect.RequestRematch round )

                    else
                        ( model, Effect.None )

                _ ->
                    ( model, Effect.None )

        RequestedMainMenu ->
            ( { model | gameSettings = NotYetSelected, result = Nothing, requestedBy = Nothing, gameState = UltimateTicTacToe.init, clock = Nothing, invitation = Invitation.NotCopied }
            , Effect.ReplaceUrl model.baseUrl.path
            )

        ChoseMainMenuOption (Play gameMode) ->
            chooseGameMode gameMode model

        OpenedClockSettings ->
            ( { model | isSettingClock = True }, Effect.None )

        ClosedClockSettings ->
            ( { model | isSettingClock = False }, Effect.None )

        ChosePace pace ->
            ( { model | pace = pace }, Effect.None )

        ChoseSide side ->
            ( { model | side = side }, Effect.None )

        Ticked now ->
            ( { model | isTicking = False, clock = Maybe.map (Clock.tick now) model.clock }, Effect.None )

        ChoseMainMenuOption WatchTutorial ->
            Tutorial.init TutorialMsg
                |> Tuple.mapFirst (\tutorial -> { model | gameSettings = ViewingTutorial tutorial })

        TutorialMsg message ->
            case model.gameSettings of
                ViewingTutorial tutorial ->
                    Tutorial.update TutorialMsg message tutorial
                        |> Tuple.mapFirst (\newTutorial -> { model | gameSettings = ViewingTutorial newTutorial })

                _ ->
                    -- Closed before the last move was played
                    ( model, Effect.None )

        DemoMsg message ->
            if showsDemo model then
                Demo.update DemoMsg message model.demo
                    |> Tuple.mapFirst (\demo -> { model | demo = demo })

            else
                -- The player has chosen something meanwhile
                ( model, Effect.None )

        ChoseDifficulty difficulty ->
            withSide (\player -> StartedSoloGame { difficulty = difficulty, player = player } { starter = X }) model

        StartedSoloGame solo { starter } ->
            startSoloGame solo starter model

        StartedRemoteGame player ->
            ( model
            , Effect.GenerateGameId (\gameId -> RemoteGameMsg gameId player RemoteGameIdCreated)
            )

        RemoteGameMsg gameId player message ->
            if message == RemoteGameIdCreated || remoteGameId model == Just gameId then
                handleRemoteMessage gameId player message model

            else
                -- The player has left that game since
                ( model
                , Effect.None
                )

        CheckedServer check isUp ->
            if check.number /= model.serverCheck.number then
                ( model
                , Effect.None
                )

            else
                ( { model | serverCheck = { number = check.number, isUp = isUp } }
                , if isUp || check.retries == 0 then
                    Effect.None

                  else
                    Effect.Sleep 5000 (RetriedServerCheck { check | retries = check.retries - 1 })
                )

        RetriedServerCheck check ->
            ( model
            , if check.number == model.serverCheck.number && showsMainMenu model then
                checkServer check model

              else
                Effect.None
            )

        RequestedShare link ->
            ( model
            , Effect.ShareLink link
            )

        RequestedCopy link ->
            ( model
            , Effect.CopyLink link
            )

        CopiedLink True ->
            ( { model | invitation = Invitation.Copied }
            , Effect.Sleep 2000 ForgotCopiedLink
            )

        CopiedLink False ->
            ( { model | invitation = Invitation.CopyFailed }
            , Effect.None
            )

        ForgotCopiedLink ->
            ( { model | invitation = Invitation.NotCopied }
            , Effect.None
            )

        _ ->
            ( model
            , Effect.None
            )


{-| Play a move in a game without a server, which then has to run the clock itself.
-}
performMove : Player -> UltimateTicTacToe.Move -> Model -> Model
performMove player move model =
    if winner model /= Nothing then
        model

    else
        let
            gameState =
                UltimateTicTacToe.performMove player move model.gameState

            turn =
                if List.isEmpty gameState.moves || UltimateTicTacToe.winner gameState.board /= Nothing then
                    Nothing

                else
                    Just gameState.currentPlayer
        in
        { model | gameState = gameState, clock = Maybe.map (Clock.startTurn turn) model.clock }


{-| The winner on the board or, failing that, on time.
-}
winner : Model -> Maybe Player.Winner
winner model =
    case UltimateTicTacToe.winner model.gameState.board of
        Just onTheBoard ->
            Just onTheBoard

        Nothing ->
            model.clock
                |> Maybe.andThen Clock.loser
                |> Maybe.map (Player.opponent >> Left)


remoteGameId : Model -> Maybe GameId.GameId
remoteGameId model =
    case model.gameSettings of
        Remote2Players gameId _ _ ->
            Just gameId

        _ ->
            Nothing


openMainMenu : Model -> ( Model, Effect Msg )
openMainMenu model =
    let
        -- The server may have gone up or down since the last check.
        ( checkedModel, check ) =
            startServerCheck model
    in
    if model.config.reducedMotion then
        ( { checkedModel | demo = Demo.init }, check )

    else
        Demo.start DemoMsg model.demo
            |> Tuple.mapBoth
                (\demo -> { checkedModel | demo = demo })
                (\demoEffect -> Effect.Batch [ check, demoEffect ])


startServerCheck : Model -> ( Model, Effect Msg )
startServerCheck ({ serverCheck } as model) =
    let
        number =
            serverCheck.number + 1
    in
    -- The server may need some time to wake up, hence the retries.
    ( { model | serverCheck = { serverCheck | number = number } }
    , checkServer { number = number, retries = 4 } model
    )


checkServer : { number : Int, retries : Int } -> Model -> Effect Msg
checkServer check model =
    withServer model (\url -> Effect.CheckServer url (CheckedServer check))


withServer : Model -> (GameServer.ServerUrl -> Effect Msg) -> Effect Msg
withServer model toEffect =
    model.config.remotePlayServerUrl
        |> Maybe.map toEffect
        |> Maybe.withDefault Effect.None


handleRemoteMessage : GameId.GameId -> Player -> RemoteMsg -> Model -> ( Model, Effect Msg )
handleRemoteMessage gameId player message ({ gameSettings } as model) =
    case message of
        RemoteGameIdCreated ->
            ( { model | gameSettings = Remote2Players gameId player Creating, gameState = UltimateTicTacToe.init, clock = Nothing }
            , withServer model (\url -> Effect.CreateGame url gameId model.pace (RemoteGameMsg gameId player << RemoteGameCreated))
            )

        RemoteGameCreated GameServer.Success ->
            -- Entering our own game is still part of creating it
            ( { model | gameSettings = Remote2Players gameId player Creating }
            , withServer model (\url -> Effect.JoinGame url gameId player)
            )

        RemoteGameCreated (GameServer.Problem GameServer.AlreadyExistsError) ->
            ( model
            , Effect.GenerateGameId (\newId -> RemoteGameMsg newId player RemoteGameIdCreated)
            )

        RemoteGameCreated (GameServer.UnexpectedError _) ->
            ( { model | gameSettings = Remote2Players gameId player (RemoteError UnexpectedHttpError) }
            , Effect.None
            )

        RemoteGameJoined (GameServer.UnexpectedError _) ->
            case gameSettings of
                Remote2Players _ _ (Joining FirstTry) ->
                    -- Try to join as other player
                    joinRemoteGame gameId (Player.opponent player) model

                _ ->
                    ( { model | gameSettings = Remote2Players gameId player (RemoteError UnexpectedHttpError) }
                    , Effect.None
                    )

        RemoteGameJoined GameServer.Success ->
            ( { model | gameSettings = Remote2Players gameId player WaitingForPlayers }
            , Effect.None
            )

        RemoteGameJoined (GameServer.Problem GameServer.GameFullError) ->
            ( { model | gameSettings = Remote2Players gameId player (RemoteError (Expected "You cannot join this game, it's already full!")) }
            , Effect.None
            )

        RemoteGameJoined (GameServer.Problem GameServer.NotSupportedYet) ->
            ( { model | gameSettings = Remote2Players gameId player (RemoteError (Expected "Remote multiplayer isn't supported yet... come back soon :-)")) }
            , Effect.None
            )

        RemoteGameJoined (GameServer.Problem GameServer.GameDoesNotExist) ->
            ( { model | gameSettings = Remote2Players gameId player (RemoteError (Expected "Sorry, this game does not exist!")) }
            , Effect.None
            )

        RemoteGameReceivedEvent (GameServer.Error _) ->
            case gameSettings of
                Remote2Players _ _ (Joining FirstTry) ->
                    -- Try to join as other player
                    joinRemoteGame gameId (Player.opponent player) model

                Remote2Players _ _ (Reconnecting { retries }) ->
                    if retries > 0 then
                        ( { model | gameSettings = Remote2Players gameId player (Reconnecting { retries = retries - 1 }) }
                        , Effect.Sleep 3000 (RemoteGameMsg gameId player RetriedJoin)
                        )

                    else
                        failToConnect gameId player model

                Remote2Players _ _ (Joining SecondTry) ->
                    failToConnect gameId player model

                Remote2Players _ _ Creating ->
                    failToConnect gameId player model

                Remote2Players _ _ (RemoteError _) ->
                    ( model
                    , Effect.None
                    )

                _ ->
                    -- The server may take a minute to free our place.
                    -- Rejoin even after a win, so we can still agree on a rematch.
                    ( { model | gameSettings = Remote2Players gameId player (Reconnecting { retries = 25 }), requestedBy = Nothing }
                    , withServer model (\url -> Effect.JoinGame url gameId player)
                    )

        RetriedJoin ->
            case gameSettings of
                Remote2Players _ _ (Reconnecting _) ->
                    ( model
                    , withServer model (\url -> Effect.JoinGame url gameId player)
                    )

                _ ->
                    ( model
                    , Effect.None
                    )

        RemoteGameReceivedEvent (GameServer.PlayerJoined p) ->
            if p == player then
                -- We successfully joined the game! The server now sends all its moves.
                ( { model | gameSettings = Remote2Players gameId player WaitingForPlayers, gameState = UltimateTicTacToe.init, clock = Nothing, result = Nothing, requestedBy = Nothing }
                , showInvitationInUrl gameId player model
                )

            else
                -- Our opponent joined the game, there's nothing to do, we wait for a game start message from the server
                ( model
                , Effect.None
                )

        RemoteGameReceivedEvent (GameServer.PlayerLeft _) ->
            let
                departure =
                    model.departures + 1
            in
            ( { model | gameSettings = Remote2Players gameId player OpponentAway, departures = departure, requestedBy = Nothing }
            , Effect.Sleep 60000 (RemoteGameMsg gameId player (WaitedForOpponent departure))
            )

        RemoteGameReceivedEvent (GameServer.RoundFinished score) ->
            ( { model | result = Just score, requestedBy = Nothing }, Effect.None )

        RemoteGameReceivedEvent (GameServer.RematchRequested round p) ->
            if Maybe.map .round model.result == Just round then
                ( { model | requestedBy = Just p }, Effect.None )

            else
                ( model, Effect.None )

        RemoteGameReceivedEvent (GameServer.RoundStarted round starter) ->
            let
                empty =
                    UltimateTicTacToe.init
            in
            -- A rejoining player receives this before the moves and GameStarted.
            if gameSettings == Remote2Players gameId player WaitingForPlayers || Maybe.map .round model.result == Just (round - 1) then
                ( { model | gameState = { empty | currentPlayer = starter }, clock = Nothing, result = Nothing, requestedBy = Nothing }
                , Effect.None
                )

            else
                ( model, Effect.None )

        WaitedForOpponent departure ->
            case gameSettings of
                Remote2Players _ _ OpponentAway ->
                    if departure == model.departures then
                        ( { model | gameSettings = Remote2Players gameId player PlayerDisconnected }
                        , Effect.None
                        )

                    else
                        -- They came back, then left again
                        ( model
                        , Effect.None
                        )

                _ ->
                    ( model
                    , Effect.None
                    )

        RemoteGameReceivedEvent GameServer.GameStarted ->
            ( { model | gameSettings = Remote2Players gameId player InProgress }
            , Effect.None
            )

        RemoteGameReceivedEvent (GameServer.PlayerMove p move) ->
            ( { model | gameState = UltimateTicTacToe.performMove p move model.gameState }
            , Effect.None
            )

        RemoteGameReceivedEvent (GameServer.ClockRead clock) ->
            ( { model | clock = Just (Clock.fromServer clock) }
            , Effect.None
            )

        RemoteGameReceivedEvent _ ->
            ( model
            , Effect.None
            )


{-| The address of the game can be shared too, so it holds the side of the player who was
invited, for both players. It stays the same when they reconnect.
-}
showInvitationInUrl : GameId.GameId -> Player -> Model -> Effect Msg
showInvitationInUrl gameId player model =
    let
        show side =
            Effect.ReplaceUrl (Url.toString (UrlUtils.gameUrl model.baseUrl { gameId = gameId, side = side }))
    in
    case model.gameSettings of
        Remote2Players _ _ Creating ->
            show (Player.opponent player)

        Remote2Players _ _ (Joining FirstTry) ->
            show player

        Remote2Players _ _ (Joining SecondTry) ->
            -- The side in the link was taken
            show (Player.opponent player)

        _ ->
            Effect.None


failToConnect : GameId.GameId -> Player -> Model -> ( Model, Effect Msg )
failToConnect gameId player model =
    ( { model | gameSettings = Remote2Players gameId player (RemoteError UnexpectedOther) }
    , Effect.None
    )


chooseGameMode : GameMode.Mode -> Model -> ( Model, Effect Msg )
chooseGameMode mode model =
    case mode of
        GameMode.OnePlayerVsAI ->
            ( { model | gameSettings = LocalVsAI ChoosingDifficulty, gameState = UltimateTicTacToe.init }
            , Effect.None
            )

        GameMode.TwoPlayersLocal ->
            ( { model | gameSettings = Local2Players, gameState = UltimateTicTacToe.init, clock = Clock.init model.pace }
            , Effect.None
            )

        GameMode.TwoPlayersRemote ->
            withSide StartedRemoteGame model


joinRemoteGame : GameId.GameId -> Player -> Model -> ( Model, Effect Msg )
joinRemoteGame gameId player model =
    let
        try =
            case model.gameSettings of
                Remote2Players _ _ (Joining FirstTry) ->
                    SecondTry

                _ ->
                    FirstTry
    in
    ( { model | gameSettings = Remote2Players gameId player (Joining try) }
    , withServer model (\url -> Effect.JoinGame url gameId player)
    )


{-| Start a game on the side chosen in the menu.
-}
withSide : (Player -> Msg) -> Model -> ( Model, Effect Msg )
withSide toMsg model =
    case model.side of
        Just player ->
            handle (toMsg player) model

        Nothing ->
            ( model, Effect.PickSide toMsg )


startSoloGame : SoloGame -> Player -> Model -> ( Model, Effect Msg )
startSoloGame solo starter model =
    let
        empty =
            UltimateTicTacToe.init
    in
    continueSoloGame solo { model | gameState = { empty | currentPlayer = starter }, clock = Clock.init model.pace }


{-| Let the AI think if it is its turn.
-}
continueSoloGame : SoloGame -> Model -> ( Model, Effect Msg )
continueSoloGame solo model =
    if model.gameState.currentPlayer /= solo.player && winner model == Nothing then
        ( { model | gameSettings = LocalVsAI (WaitingForAI solo) }
        , Effect.Sleep 1000 WaitedForAI
        )

    else
        ( { model | gameSettings = LocalVsAI (Playing solo) }
        , Effect.None
        )


moveOrIgnore : Player -> Maybe UltimateTicTacToe.Move -> Msg
moveOrIgnore player maybeMove =
    case maybeMove of
        Just move ->
            PerformedMove player move

        Nothing ->
            Ignored



-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ Invitation.linkCopied onLinkCopied
        , case onServerMessage model of
            Just toMsg ->
                GameServer.gameMessageReceiver toMsg

            Nothing ->
                Sub.none
        ]


onLinkCopied : Bool -> Msg
onLinkCopied =
    CopiedLink


{-| How to handle messages from the game server, if a remote game is under way.
-}
onServerMessage : Model -> Maybe (String -> Msg)
onServerMessage model =
    case model.gameSettings of
        Remote2Players gameId player _ ->
            Just (GameServer.decodeGameMessage >> RemoteGameReceivedEvent >> RemoteGameMsg gameId player)

        _ ->
            Nothing



-- VIEW


view : Model -> Browser.Document Msg
view model =
    let
        html =
            div [ HA.class "game" ] (viewMainElements model)
    in
    { title = "Ultimate Tic-Tac-Toe"
    , body = [ html ]
    }


viewMainElements : Model -> List (Html Msg)
viewMainElements model =
    case model.replay of
        Just replay ->
            [ Replay.viewControls model.gameState replay |> Html.map ReplayMsg
            , viewBoard [ SA.class "replay-board" ] (Replay.view ReplayMsg model.gameState replay)
            , Replay.viewAdvantage replay
            ]

        Nothing ->
            viewGame model


viewGame : Model -> List (Html Msg)
viewGame ({ gameState, gameSettings } as model) =
    let
        gameBoardView =
            if showsDemo model then
                viewDemo model.demo

            else
                viewGameState model

        maybeMenu =
            case winner model of
                Just theWinner ->
                    Just (GameResult.view { onReplay = RequestedReplay, onClose = RequestedMainMenu } theWinner gameState.board (resultMode model))

                Nothing ->
                    menu

        menu =
            case gameSettings of
                ViewingTutorial tutorial ->
                    Just (Tutorial.view { toMsg = TutorialMsg, onClose = RequestedMainMenu } tutorial)

                LocalVsAI ChoosingDifficulty ->
                    Just viewChooseDifficultyMenu

                Remote2Players _ _ (RemoteError error) ->
                    Just (viewError error)

                Remote2Players _ _ Creating ->
                    Just (viewConnectingMenu "Creating game...")

                Remote2Players _ _ (Joining _) ->
                    Just (viewConnectingMenu "Joining game...")

                Remote2Players _ _ (Reconnecting _) ->
                    Just viewReconnectingMenu

                Remote2Players gameId player WaitingForPlayers ->
                    Just (viewWaitingForPlayerMenu model gameId player)

                Remote2Players gameId player PlayerDisconnected ->
                    Just (viewPlayerDisconnectedMenu model gameId player)

                Remote2Players _ player OpponentAway ->
                    Just (viewOpponentAway (Player.opponent player))

                NotYetSelected ->
                    if model.isSettingClock then
                        Just (viewClockSettings model.pace)

                    else
                        Just (viewMainMenu model)

                _ ->
                    Nothing
    in
    [ viewSeats model
    , gameBoardView
    ]
        ++ (case maybeMenu of
                Just overlay ->
                    [ overlay ]

                Nothing ->
                    []
           )


showsMainMenu : Model -> Bool
showsMainMenu model =
    model.gameSettings == NotYetSelected


{-| Whether a demo plays in the background. It goes on while choosing a difficulty.
-}
showsDemo : Model -> Bool
showsDemo model =
    showsMainMenu model || model.gameSettings == LocalVsAI ChoosingDifficulty


resultMode : Model -> GameResult.Mode Msg
resultMode model =
    case model.gameSettings of
        LocalVsAI (Playing solo) ->
            soloResult solo model.gameState

        LocalVsAI (WaitingForAI solo) ->
            soloResult solo model.gameState

        Remote2Players _ player state ->
            let
                action =
                    case ( state, model.result ) of
                        ( InProgress, Just score ) ->
                            case model.requestedBy of
                                Nothing ->
                                    GameResult.Offer "Rematch" (RequestedRematch score.round)

                                Just p ->
                                    if p == player then
                                        GameResult.Status "Waiting for opponent…"

                                    else
                                        GameResult.Offer "Accept rematch" (RequestedRematch score.round)

                        ( OpponentAway, _ ) ->
                            GameResult.Status "Opponent offline"

                        ( PlayerDisconnected, _ ) ->
                            GameResult.Status "Opponent left"

                        ( Reconnecting _, _ ) ->
                            GameResult.Status "Reconnecting…"

                        ( RemoteError _, _ ) ->
                            GameResult.Status "Connection lost"

                        ( WaitingForPlayers, _ ) ->
                            GameResult.Status "Waiting for opponent…"

                        _ ->
                            GameResult.NoAction
            in
            GameResult.Online player model.result action

        _ ->
            GameResult.Local (ChoseMainMenuOption (Play GameMode.TwoPlayersLocal))


{-| Playing again works like an online rematch: same marks, but the other player starts.
-}
soloResult : SoloGame -> UltimateTicTacToe.GameState -> GameResult.Mode Msg
soloResult solo gameState =
    let
        label =
            case solo.difficulty of
                AI.Easy ->
                    "Easy"

                AI.Normal ->
                    "Normal"

                AI.Hard ->
                    "Hard"
    in
    GameResult.Solo label solo.player (StartedSoloGame solo { starter = Player.opponent (UltimateTicTacToe.starter gameState) })


type Opponent
    = AI
    | Human


{-| Who plays which mark. Nothing when no game is under way.

The seats keep their place on screen, even when empty, so that the board does not
move when a game starts.

-}
viewSeats : Model -> Html Msg
viewSeats model =
    div [ HA.class "seats", HA.attribute "role" "status" ]
        (case seating model of
            Nothing ->
                []

            Just maybeOpponent ->
                List.map (viewSeat model maybeOpponent) [ X, O ]
        )


{-| Against someone else, which player is on this screen, and who the other one is.
-}
seating : Model -> Maybe (Maybe ( Player, Opponent ))
seating { gameSettings } =
    case gameSettings of
        LocalVsAI ChoosingDifficulty ->
            Nothing

        LocalVsAI (Playing { player }) ->
            Just (Just ( player, AI ))

        LocalVsAI (WaitingForAI { player }) ->
            Just (Just ( player, AI ))

        Local2Players ->
            Just Nothing

        Remote2Players _ player InProgress ->
            Just (Just ( player, Human ))

        _ ->
            Nothing


viewSeat : Model -> Maybe ( Player, Opponent ) -> Player -> Html Msg
viewSeat model maybeOpponent player =
    let
        isPlaying =
            player == model.gameState.currentPlayer && winner model == Nothing

        isHere =
            case maybeOpponent of
                Nothing ->
                    True

                Just ( me, _ ) ->
                    player == me

        label =
            case ( maybeOpponent, isHere, isPlaying ) of
                ( Nothing, _, True ) ->
                    "to play"

                ( Nothing, _, False ) ->
                    ""

                ( Just _, True, True ) ->
                    "Your turn"

                ( Just _, True, False ) ->
                    "You"

                ( Just ( _, AI ), False, True ) ->
                    "AI is thinking…"

                ( Just ( _, AI ), False, False ) ->
                    "AI"

                ( Just ( _, Human ), False, True ) ->
                    "Their turn"

                ( Just ( _, Human ), False, False ) ->
                    "Them"
    in
    div
        [ HA.classList
            [ ( "seat", True )
            , ( "o", player == O )
            , ( "can-play", isPlaying && isHere )
            , ( "opponent-plays", isPlaying && not isHere )
            ]
        , HA.attribute "aria-current"
            (if isPlaying then
                "true"

             else
                "false"
            )
        ]
        [ viewMark player
        , Html.span [ HA.class "seat-label" ] [ text label ]
        , model.clock |> Maybe.map (Clock.view player) |> Maybe.withDefault (text "")
        ]


viewOpponentAway : Player -> Html Msg
viewOpponentAway opponent =
    div [ HA.class "notice" ]
        [ viewWaiting ("Waiting for " ++ Player.toString opponent ++ " to reconnect")
        , button [ HA.class "leave", onClick RequestedMainMenu ] [ text "Leave" ]
        ]


viewMark : Player -> Html Msg
viewMark player =
    Html.span [ HA.classList [ ( "turn-mark", True ), ( "circle", player == O ) ] ] [ text (Player.toString player) ]


viewError : RemoteProblem -> Html Msg
viewError error =
    let
        title =
            "Woops..."

        errorMessage =
            case error of
                Expected e ->
                    e

                _ ->
                    "Error communicating with the server, cannot play remotely :-("

        contents =
            [ div [ HA.class "menu-item" ]
                [ p [] [ text errorMessage ]
                ]
            , button [ HA.class "menu-item", onClick RequestedMainMenu ] [ text "Back to main menu" ]
            ]
    in
    Window.show title [] contents


viewConnectingMenu : String -> Html Msg
viewConnectingMenu title =
    Window.show title
        []
        [ viewWaiting "This may take a few seconds"
        , viewCancel
        ]


viewReconnectingMenu : Html Msg
viewReconnectingMenu =
    Window.show "Connection lost"
        []
        [ viewWaiting "Reconnecting..."
        , viewCancel
        ]


viewWaitingForPlayerMenu : Model -> GameId.GameId -> Player.Player -> Html Msg
viewWaitingForPlayerMenu model gameId player =
    Window.show "Invite a friend"
        []
        [ div [ HA.class "menu-item message" ]
            [ p [] [ text "Send them this link. The game starts as soon as they open it." ]
            , p [] [ text "You play as ", viewMark player ]
            ]
        , viewInvitation model gameId player
        , viewWaiting "Waiting for the other player"
        , viewCancel
        ]


viewPlayerDisconnectedMenu : Model -> GameId.GameId -> Player -> Html Msg
viewPlayerDisconnectedMenu model gameId player =
    Window.show "Oh no!"
        []
        [ div [ HA.class "menu-item message" ]
            [ p [] [ text "The other player disconnected. They can use this link to join again." ]
            ]
        , viewInvitation model gameId player
        , viewWaiting "Waiting for them to come back"
        , viewCancel
        ]


{-| The link lets someone play against the given player.
-}
viewInvitation : Model -> GameId.GameId -> Player -> Html Msg
viewInvitation { baseUrl, config, invitation } gameId player =
    Invitation.view
        { canShare = config.canShare, onShare = RequestedShare, onCopy = RequestedCopy }
        invitation
        (Url.toString (UrlUtils.gameUrl baseUrl { gameId = gameId, side = Player.opponent player }))


viewWaiting : String -> Html Msg
viewWaiting message =
    div [ HA.class "waiting", HA.attribute "role" "status" ] [ text message ]


viewCancel : Html Msg
viewCancel =
    button [ HA.class "menu-item secondary", onClick RequestedMainMenu ] [ text "Cancel" ]


viewChooseDifficultyMenu : Html Msg
viewChooseDifficultyMenu =
    let
        options =
            [ button [ HA.class "menu-item", onClick (ChoseDifficulty AI.Easy) ] [ Icon.level 1, text "Easy" ]
            , button [ HA.class "menu-item primary", onClick (ChoseDifficulty AI.Normal) ] [ Icon.level 2, text "Normal" ]
            , button [ HA.class "menu-item", onClick (ChoseDifficulty AI.Hard) ] [ Icon.level 3, text "Hard" ]
            ]
    in
    Window.show "Choose difficulty:" [] options


viewMainMenu : Model -> Html Msg
viewMainMenu { serverCheck, pace, side } =
    let
        contents =
            [ button [ HA.class "menu-item", onClick (ChoseMainMenuOption (Play GameMode.OnePlayerVsAI)) ] [ Icon.robot, text "1 Player vs AI" ]
            , button [ HA.class "menu-item", onClick (ChoseMainMenuOption (Play GameMode.TwoPlayersLocal)) ] [ Icon.people, text "2 Players (local)" ]
            ]
                ++ (if serverCheck.isUp then
                        [ button [ HA.class "menu-item", onClick (ChoseMainMenuOption (Play GameMode.TwoPlayersRemote)) ] [ Icon.globe, text "2 Players (remote)" ] ]

                    else
                        []
                   )
                ++ [ button [ HA.class "menu-item", onClick (ChoseMainMenuOption WatchTutorial) ] [ Icon.help, text "How to play" ]
                   , viewSideChoice side
                   , button [ HA.class "menu-item secondary", onClick OpenedClockSettings ] [ Icon.clock, text ("Clock: " ++ Clock.describe pace) ]
                   ]
    in
    Window.show "Ultimate Tic-Tac-Toe" [ HA.class "window-fade-in" ] contents


{-| For games against the AI and online. Local players can agree on who starts.
-}
viewSideChoice : Maybe Player -> Html Msg
viewSideChoice side =
    let
        meaning =
            case side of
                Just X ->
                    "You go first"

                Just O ->
                    "You go second"

                Nothing ->
                    "Random side"

        option label className icon choice =
            button
                [ HA.class ("side " ++ className)
                , HA.attribute "aria-label" label
                , HA.attribute "aria-pressed"
                    (if side == choice then
                        "true"

                     else
                        "false"
                    )
                , onClick (ChoseSide choice)
                ]
                [ icon ]
    in
    div [ HA.class "side-choice" ]
        [ div []
            [ div [ HA.id "side-label" ] [ text "Play as" ]
            , div [ HA.class "side-meaning", HA.attribute "role" "status" ] [ text meaning ]
            ]
        , div [ HA.class "sides", HA.attribute "role" "group", HA.attribute "aria-labelledby" "side-label" ]
            [ option "X" "x" Icon.cross (Just X)
            , option "Random" "random" Icon.eitherMark Nothing
            , option "O" "o" Icon.nought (Just O)
            ]
        ]


viewClockSettings : Clock.Pace -> Html Msg
viewClockSettings pace =
    let
        isBlitz =
            case pace of
                Clock.Limited { minutes } ->
                    minutes >= 3

                Clock.Unlimited ->
                    False

        option name choice isChosen =
            button
                [ HA.class "pace"
                , HA.attribute "aria-pressed"
                    (if isChosen then
                        "true"

                     else
                        "false"
                    )
                , onClick (ChosePace choice)
                ]
                [ text name ]
    in
    -- The same class as the main menu, which would otherwise fade in again on the way back
    Window.show "Clock"
        [ HA.class "window-fade-in" ]
        [ div [ HA.class "paces", HA.attribute "role" "group", HA.attribute "aria-label" "Time limit" ]
            [ option "Off" Clock.Unlimited (pace == Clock.Unlimited)
            , option "Bullet" Clock.bullet (pace /= Clock.Unlimited && not isBlitz)
            , option "Blitz" Clock.blitz isBlitz
            ]
        , div [ HA.class "pace-details" ]
            (case pace of
                Clock.Unlimited ->
                    [ p [] [ text "Take as long as you like." ] ]

                Clock.Limited limit ->
                    [ p [] [ text "Run out of time and you lose." ]
                    , div [ HA.class "pace-settings" ]
                        [ viewSetting "Minutes each" "" [ 1, 2, 3, 5, 10, 15 ] limit.minutes (\minutes -> { limit | minutes = minutes })
                        , viewSetting "Seconds per move" "+" [ 0, 1, 2, 3, 5, 10 ] limit.increment (\increment -> { limit | increment = increment })
                        ]
                    ]
            )
        , button [ HA.class "menu-item", onClick ClosedClockSettings ] [ text "Done" ]
        ]


viewSetting : String -> String -> List Int -> Int -> (Int -> { minutes : Int, increment : Int }) -> Html Msg
viewSetting label prefix values current toLimit =
    let
        option value =
            Html.option [ HA.value (String.fromInt value), HA.selected (value == current) ] [ text (prefix ++ String.fromInt value) ]
    in
    Html.label []
        [ text label
        , Html.select
            [ onInput (String.toInt >> Maybe.withDefault current >> toLimit >> Clock.Limited >> ChosePace) ]
            (List.map option values)
        ]


viewGameState : Model -> Html Msg
viewGameState ({ gameSettings, gameState } as model) =
    let
        cursorStyle =
            case gameSettings of
                LocalVsAI (WaitingForAI _) ->
                    "wait"

                Remote2Players _ player InProgress ->
                    if player == gameState.currentPlayer then
                        "auto"

                    else
                        "wait"

                Remote2Players _ _ OpponentAway ->
                    "wait"

                _ ->
                    "auto"

        msgType =
            case gameSettings of
                LocalVsAI _ ->
                    -- Not the current player: clicks during the AI's turn must not play for it
                    PerformedMove (Maybe.withDefault X playingAs)

                _ ->
                    PerformedMove gameState.currentPlayer

        playingAs =
            case gameSettings of
                LocalVsAI (Playing { player }) ->
                    Just player

                LocalVsAI (WaitingForAI { player }) ->
                    Just player

                Local2Players ->
                    Just gameState.currentPlayer

                Remote2Players _ player InProgress ->
                    Just player

                _ ->
                    Nothing

        svgView =
            if winner model == Nothing then
                UltimateTicTacToe.svgView msgType playingAs gameState

            else
                -- The board may still have free cells when a player runs out of time
                UltimateTicTacToe.svgView msgType Nothing gameState
    in
    viewBoard [ HA.style "cursor" cursorStyle ] svgView


viewDemo : Demo.Model -> Html Msg
viewDemo { game } =
    viewBoard [ SA.class "demo", HA.attribute "aria-hidden" "true" ]
        (UltimateTicTacToe.svgView (always Ignored) Nothing game)


viewBoard : List (Html.Attribute Msg) -> Html Msg -> Html Msg
viewBoard attributes board =
    let
        size =
            String.fromInt Sizes.boardSize
    in
    svg (SA.viewBox ("0 0 " ++ size ++ " " ++ size) :: attributes) [ board ]
