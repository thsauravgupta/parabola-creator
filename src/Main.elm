module Main exposing (main)

import Browser
import Html exposing (Html, div)
import Svg exposing (..)
import Svg.Attributes exposing (..)
import Time

-- MODEL

type alias Model =
    { time : Float
    }

initialModel : Int -> ( Model, Cmd Msg )
initialModel _ =
    ( { time = 0 }, Cmd.none )

-- CONSTANTS

v0 : Float  -- initial speed in pixels/sec
v0 = 200

angle : Float  -- launch angle in degrees
angle = 45

g : Float  -- gravity (pixels/sec^2)
g = 150

degToRad : Float -> Float
degToRad d =
    d * pi / 180

canvasWidth : Float
canvasWidth = 600

canvasHeight : Float
canvasHeight = 400

x0 : Float
x0 = 50

y0 : Float
y0 = canvasHeight - 50

-- UPDATE

type Msg
    = Tick Time.Posix

update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Tick t ->
            let
                seconds =
                    (Time.posixToMillis t |> toFloat) / 1000

                vx = v0 * cos (degToRad angle)
                vy = v0 * sin (degToRad angle)

                yPos =
                    y0 - (vy * seconds - 0.5 * g * seconds^2)
            in
            if yPos >= y0 then
                -- projectile landed, reset time
                ( { model | time = 0 }, Cmd.none )
            else
                ( { model | time = seconds }, Cmd.none )


-- SUBSCRIPTIONS

subscriptions : Model -> Sub Msg
subscriptions _ =
    Time.every 16 Tick

-- VIEW

view : Model -> Html Msg
view model =
    let
        t = model.time
        vx = v0 * cos (degToRad angle)
        vy = v0 * sin (degToRad angle)
        x = x0 + vx * t
        y = y0 - (vy * t - 0.5 * g * t^2)
        points =
            List.range 0 (round x)
                |> List.map
                    (\px ->
                        let
                            pxFloat = toFloat px
                            t_prime = (pxFloat - x0) / vx
                            py = y0 - (vy * t_prime - 0.5 * g * t_prime ^ 2)
                        in
                        ( pxFloat, py )
                    )
        pointsString pts =
            pts
                |> List.map (\( px, py ) -> String.fromFloat px ++ "," ++ String.fromFloat py)
                |> String.join " "
    in
    div []
        [ Svg.svg
            [ width (String.fromFloat canvasWidth)
            , height (String.fromFloat canvasHeight)
            , viewBox ("0 0 " ++ String.fromFloat canvasWidth ++ " " ++ String.fromFloat canvasHeight)
            , Svg.Attributes.style "background:#f4f8fe"
            ]
            ([
                -- ground line
                line
                    [ x1 "0"
                    , y1 (String.fromFloat canvasHeight)
                    , x2 (String.fromFloat canvasWidth)
                    , y2 (String.fromFloat canvasHeight)
                    , stroke "#555"
                    , strokeWidth "2"
                    ]
                    []
             ]
                ++
                [ -- trajectory polyline
                    polyline
                        [ fill "none"
                        , stroke "#3f51b5"
                        , strokeWidth "2"
                        , Svg.Attributes.points (pointsString points)
                        ]
                        []
                ]
                ++
                [ -- projectile circle
                    circle
                        [ cx (String.fromFloat x)
                        , cy (String.fromFloat y)
                        , r "10"
                        , fill "#d32f2f"
                        ]
                        []
                ]
            )
        ]

-- MAIN

main : Program Int Model Msg
main =
    Browser.element
        { init = initialModel
        , view = view
        , update = update
        , subscriptions = subscriptions
        }
