module Clock exposing (Clock, Pace(..), blitz, bullet, describe, fromServer, init, isRunning, loser, pause, startTurn, tick, view)

{-| Chess clocks: each player has a limited time for all their moves, and loses when it runs out.
They may get some time back after each move.

Clocks start after the first move, so that nobody loses time while discovering the board.

-}

import Html exposing (Html, text)
import Html.Attributes as HA
import Player exposing (Player(..))
import Time


type Pace
    = Unlimited
    | Limited { minutes : Int, increment : Int } -- Seconds added after each move


bullet : Pace
bullet =
    Limited { minutes = 1, increment = 0 }


blitz : Pace
blitz =
    Limited { minutes = 5, increment = 0 }


describe : Pace -> String
describe pace =
    case pace of
        Unlimited ->
            "No time limit"

        Limited { minutes, increment } ->
            String.fromInt minutes
                ++ " min"
                ++ (if increment == 0 then
                        " each"

                    else
                        " + " ++ String.fromInt increment ++ " sec"
                   )


type alias Clock =
    { x : Float -- Milliseconds left
    , o : Float
    , increment : Float
    , running : Maybe Player
    , readAt : Maybe Time.Posix -- Nothing until the first tick after it started
    , isShared : Bool -- Online, only the server decides that a player is out of time
    }


init : Pace -> Maybe Clock
init pace =
    case pace of
        Unlimited ->
            Nothing

        Limited { minutes, increment } ->
            let
                time =
                    toFloat (minutes * 60000)
            in
            Just { x = time, o = time, increment = toFloat (increment * 1000), running = Nothing, readAt = Nothing, isShared = False }


fromServer : { x : Int, o : Int, running : Maybe Player } -> Clock
fromServer { x, o, running } =
    { x = toFloat x, o = toFloat o, increment = 0, running = running, readAt = Nothing, isShared = True }


{-| Run the clock of the given player, once the other one has moved.
-}
startTurn : Maybe Player -> Clock -> Clock
startTurn player clock =
    let
        next =
            { clock | running = player }
    in
    if player == clock.running then
        -- The move was not valid
        next

    else
        case clock.running of
            Just X ->
                { next | x = clock.x + clock.increment }

            Just O ->
                { next | o = clock.o + clock.increment }

            Nothing ->
                -- The first move is free, so it earns nothing
                next


isRunning : Clock -> Bool
isRunning clock =
    clock.running /= Nothing


tick : Time.Posix -> Clock -> Clock
tick now clock =
    let
        elapsed =
            case clock.readAt of
                Just before ->
                    max 0 (toFloat (Time.posixToMillis now - Time.posixToMillis before))

                Nothing ->
                    0

        least =
            if clock.isShared then
                1

            else
                0

        spend left =
            max (min least left) (left - elapsed)

        read =
            { clock | readAt = Just now }
    in
    case clock.running of
        Just X ->
            stopIfOver { read | x = spend clock.x }

        Just O ->
            stopIfOver { read | o = spend clock.o }

        Nothing ->
            { clock | readAt = Nothing }


{-| Do not count the time until the next tick.
-}
pause : Clock -> Clock
pause clock =
    { clock | readAt = Nothing }


stopIfOver : Clock -> Clock
stopIfOver clock =
    if loser clock == Nothing then
        clock

    else
        { clock | running = Nothing }


{-| The player who ran out of time.
-}
loser : Clock -> Maybe Player
loser { x, o } =
    if x <= 0 then
        Just X

    else if o <= 0 then
        Just O

    else
        Nothing


view : Player -> Clock -> Html msg
view player clock =
    let
        left =
            if player == X then
                clock.x

            else
                clock.o
    in
    -- Screen readers do not read out timers each time they change
    Html.span
        [ HA.classList [ ( "clock", True ), ( "low", left < 10000 ) ]
        , HA.attribute "role" "timer"
        , HA.attribute "aria-label" (Player.toString player ++ "'s time left")
        ]
        [ text (format left) ]


format : Float -> String
format left =
    if left <= 9900 then
        let
            tenths =
                ceiling (left / 100)
        in
        String.fromInt (tenths // 10) ++ "." ++ String.fromInt (modBy 10 tenths)

    else
        let
            seconds =
                ceiling (left / 1000)
        in
        String.fromInt (seconds // 60) ++ ":" ++ String.padLeft 2 '0' (String.fromInt (modBy 60 seconds))
