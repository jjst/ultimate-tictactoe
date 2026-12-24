module Icon exposing (clock, globe, help, level, next, pause, people, play, previous, robot)

{-| Line icons for the menus and the replay, on a 24 by 24 grid. They take the color of the text and
are hidden from screen readers, since the text next to them or the label of their button
says it all.
-}

import Html.Attributes as HA
import Svg exposing (Svg, circle, path, rect, svg)
import Svg.Attributes as SA


robot : Svg msg
robot =
    icon
        [ rect [ SA.x "4", SA.y "8", SA.width "16", SA.height "12", SA.rx "3" ] []
        , path [ SA.d "M12 8V4M1.5 13v3M22.5 13v3M9 13v1.5M15 13v1.5" ] []
        , circle [ SA.cx "12", SA.cy "3", SA.r "1" ] []
        ]


people : Svg msg
people =
    icon
        [ circle [ SA.cx "9", SA.cy "8", SA.r "4" ] []
        , path [ SA.d "M2 20.5v-1a5 5 0 0 1 5-5h4a5 5 0 0 1 5 5v1M16 4.3a4 4 0 0 1 0 7.4M18.5 14.8a5 5 0 0 1 3.5 4.7v1" ] []
        ]


globe : Svg msg
globe =
    icon
        [ circle [ SA.cx "12", SA.cy "12", SA.r "9.5" ] []
        , path [ SA.d "M2.5 12h19M12 2.5c5.3 5.7 5.3 13.3 0 19M12 2.5c-5.3 5.7-5.3 13.3 0 19" ] []
        ]


clock : Svg msg
clock =
    icon
        [ circle [ SA.cx "12", SA.cy "12", SA.r "9.5" ] []
        , path [ SA.d "M12 6.5V12l3.5 2.5" ] []
        ]


help : Svg msg
help =
    icon
        [ circle [ SA.cx "12", SA.cy "12", SA.r "9.5" ] []
        , path [ SA.d "M9 9.3a3 3 0 0 1 6 .2c0 2-3 2.4-3 4.2M12 17.2v.1" ] []
        ]


play : Svg msg
play =
    icon [ path [ SA.d "M7 4.5v15l12-7.5z", SA.fill "currentColor" ] [] ]


pause : Svg msg
pause =
    icon [ path [ SA.d "M8 5v14M16 5v14", SA.strokeWidth "4" ] [] ]


previous : Svg msg
previous =
    icon [ path [ SA.d "M15 5l-7 7 7 7" ] [] ]


next : Svg msg
next =
    icon [ path [ SA.d "M9 5l7 7-7 7" ] [] ]


{-| Three bars, of which the given number are filled.
-}
level : Int -> Svg msg
level count =
    let
        bar index =
            rect
                [ SA.x (String.fromInt (3 + 7 * index))
                , SA.y (String.fromInt (14 - 5 * index))
                , SA.width "4"
                , SA.height (String.fromInt (6 + 5 * index))
                , SA.rx "1"
                , SA.fill
                    (if index < count then
                        "currentColor"

                     else
                        "none"
                    )
                ]
                []
    in
    icon (List.map bar [ 0, 1, 2 ])


icon : List (Svg msg) -> Svg msg
icon =
    svg [ SA.class "icon", SA.viewBox "0 0 24 24", HA.attribute "aria-hidden" "true" ]
