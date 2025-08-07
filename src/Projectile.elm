module Projectile exposing (main)

import Browser
import Html exposing (Html, button, div, input, label)
import Html.Attributes as Attr
import Html.Events exposing (onClick, onInput)
import Svg exposing (Svg, circle, g, line, polyline, svg, text, text_)
import Svg.Attributes as SvgAttr


-- MODEL

type alias Model =
    { -- Parabola coefficients for y = ax^2 + bx + c
      a : Float
    , b : Float
    , c : Float
    -- String representations for the input fields
    , aStr : String
    , bStr : String
    , cStr : String
    -- Simulation state
    , time : Float -- Current time (x-position) from the slider
    , timeStr : String
    }


initialModel : () -> ( Model, Cmd Msg )
initialModel _ =
    let
        -- Default coefficients for y = -0.01x^2
        initialA =
            -0.01

        initialB =
            0

        initialC =
            0
    in
    ( { a = initialA
      , b = initialB
      , c = initialC
      , aStr = String.fromFloat initialA
      , bStr = String.fromFloat initialB
      , cStr = String.fromFloat initialC
      , time = 0
      , timeStr = "0"
      }
    , Cmd.none
    )


-- CONSTANTS

canvasWidth : Float
canvasWidth = 800

canvasHeight : Float
canvasHeight = 500

gridSpacing : Float
gridSpacing = 25


-- UPDATE

type Msg
    = Reset
    | UpdateA String
    | UpdateB String
    | UpdateC String
    | UpdateTimeFromSlider String
    | UpdateTimeFromInput String


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Reset ->
            initialModel ()

        UpdateA str ->
            let
                newA =
                    String.toFloat str |> Maybe.withDefault model.a
            in
            ( { model | aStr = str, a = newA }, Cmd.none )

        UpdateB str ->
            let
                newB =
                    String.toFloat str |> Maybe.withDefault model.b
            in
            ( { model | bStr = str, b = newB }, Cmd.none )

        UpdateC str ->
            let
                newC =
                    String.toFloat str |> Maybe.withDefault model.c
            in
            ( { model | cStr = str, c = newC }, Cmd.none )

        UpdateTimeFromSlider str ->
            case String.toFloat str of
                Just newTime ->
                    ( { model | time = newTime, timeStr = String.fromFloat newTime }, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        UpdateTimeFromInput str ->
            let
                newTime =
                    String.toFloat str |> Maybe.withDefault model.time
            in
            ( { model | timeStr = str, time = newTime }, Cmd.none )


-- SUBSCRIPTIONS

subscriptions : Model -> Sub Msg
subscriptions _ =
    Sub.none


-- VIEW

view : Model -> Html Msg
view model =
    let
        ballX =
            model.time

        ballY =
            model.a * ballX ^ 2 + model.b * ballX + model.c

        -- The derivative of ax^2+bx+c is 2ax+b, which gives the slope.
        slope =
            2 * model.a * ballX + model.b

        -- The angle is the arctangent of the slope.
        angle =
            atan slope * (180 / pi)
    in
    div [ Attr.style "font-family" "sans-serif", Attr.style "max-width" (String.fromFloat canvasWidth ++ "px") ]
        [ viewControls model slope angle
        , viewCanvas model ballX ballY slope
        ]


-- View for the input controls
viewControls : Model -> Float -> Float -> Html Msg
viewControls model slope angle =
    div [ Attr.style "padding" "10px", Attr.style "background" "#eee", Attr.style "border-radius" "8px 8px 0 0" ]
        [ -- Coefficient Inputs
          div [ Attr.style "display" "flex", Attr.style "justify-content" "space-between", Attr.style "margin-bottom" "10px" ]
            [ viewCoefficientInput "a" model.aStr UpdateA
            , viewCoefficientInput "b" model.bStr UpdateB
            , viewCoefficientInput "c" model.cStr UpdateC
            ]
        , -- Time Controls
          div [ Attr.style "margin-bottom" "10px" ]
            [ viewTimeControls model ]
        , -- Data Display
          div [ Attr.style "display" "flex", Attr.style "justify-content" "space-around", Attr.style "margin-bottom" "10px", Attr.style "background" "#ddd", Attr.style "padding" "5px", Attr.style "border-radius" "4px" ]
            [ div [] [ Html.text ("Slope (dy/dx): " ++ String.fromFloat (round_ 2 slope)) ]
            , div [] [ Html.text ("Angle: " ++ String.fromFloat (round_ 1 angle) ++ "°") ]
            ]
        , -- Reset Button
          button [ onClick Reset ] [ Html.text "Reset to Defaults" ]
        ]


viewCoefficientInput : String -> String -> (String -> Msg) -> Html Msg
viewCoefficientInput name valueStr msgConstructor =
    let
        isValid =
            String.toFloat valueStr /= Nothing

        inputStyle =
            if isValid then
                [ Attr.style "width" "100%", Attr.style "padding" "5px", Attr.style "border" "1px solid #ccc", Attr.style "border-radius" "4px" ]

            else
                [ Attr.style "width" "100%", Attr.style "padding" "5px", Attr.style "border" "2px solid red", Attr.style "border-radius" "4px" ]
    in
    div [ Attr.style "flex" "1", Attr.style "margin" "0 5px" ]
        [ label [ Attr.style "display" "block", Attr.style "margin-bottom" "3px", Attr.style "font-size" "14px" ] [ Html.text ("Coefficient " ++ name) ]
        , input
            ([ Attr.type_ "text"
             , Attr.value valueStr
             , onInput msgConstructor
             ]
                ++ inputStyle
            )
            []
        ]


viewTimeControls : Model -> Html Msg
viewTimeControls model =
    let
        isTimeValid =
            String.toFloat model.timeStr /= Nothing

        timeInputStyle =
            if isTimeValid then
                [ Attr.style "width" "80px", Attr.style "padding" "5px", Attr.style "border" "1px solid #ccc", Attr.style "border-radius" "4px", Attr.style "margin-left" "10px" ]

            else
                [ Attr.style "width" "80px", Attr.style "padding" "5px", Attr.style "border" "2px solid red", Attr.style "border-radius" "4px", Attr.style "margin-left" "10px" ]
    in
    div []
        [ label [] [ Html.text "Time (Position on X-axis):" ]
        , input
            ([ Attr.type_ "text"
             , Attr.value model.timeStr
             , onInput UpdateTimeFromInput
             ]
                ++ timeInputStyle
            )
            []
        , input
            [ Attr.type_ "range"
            , Attr.min (String.fromFloat (-canvasWidth / 2))
            , Attr.max (String.fromFloat (canvasWidth / 2))
            , Attr.step "any"
            , Attr.value (String.fromFloat model.time)
            , onInput UpdateTimeFromSlider
            , Attr.style "width" "100%", Attr.style "margin-top" "5px"
            ]
            []
        ]


-- View for the SVG canvas
viewCanvas : Model -> Float -> Float -> Float -> Html Msg
viewCanvas model ballX ballY slope =
    let
        pathPoints =
            List.range -400 400
                |> List.map
                    (\x ->
                        let
                            xFloat =
                                toFloat x

                            yFloat =
                                model.a * xFloat ^ 2 + model.b * xFloat + model.c
                        in
                        ( xFloat, yFloat )
                    )

        pointsString =
            pathPoints
                |> List.map (\( px, py ) -> String.fromFloat px ++ "," ++ String.fromFloat py)
                |> String.join " "

        graphTransform =
            "translate(" ++ String.fromFloat (canvasWidth / 2) ++ ", " ++ String.fromFloat (canvasHeight / 2) ++ ") scale(1, -1)"

        textX =
            (canvasWidth / 2) + ballX + 15

        textY =
            (canvasHeight / 2) - ballY - 5

        coordText =
            "(" ++ String.fromFloat (round_ 1 ballX) ++ ", " ++ String.fromFloat (round_ 1 ballY) ++ ")"

        -- Calculate tangent line endpoints
        tangentLength =
            50

        x1 =
            ballX - tangentLength

        y1 =
            ballY - slope * tangentLength

        x2 =
            ballX + tangentLength

        y2 =
            ballY + slope * tangentLength
    in
    svg
        [ SvgAttr.width (String.fromFloat canvasWidth)
        , SvgAttr.height (String.fromFloat canvasHeight)
        , SvgAttr.viewBox ("0 0 " ++ String.fromFloat canvasWidth ++ " " ++ String.fromFloat canvasHeight)
        , SvgAttr.style "background:#f4f8fe; border-radius: 0 0 8px 8px;"
        ]
        [ g [ SvgAttr.transform graphTransform ]
            [ viewGrid
            , -- Trajectory polyline
              polyline
                [ SvgAttr.fill "none"
                , SvgAttr.stroke "#3f51b5"
                , SvgAttr.strokeWidth "3"
                , SvgAttr.strokeLinecap "round"
                , SvgAttr.points pointsString
                ]
                []
            , -- Tangent line
              line
                [ SvgAttr.x1 (String.fromFloat x1)
                , SvgAttr.y1 (String.fromFloat y1)
                , SvgAttr.x2 (String.fromFloat x2)
                , SvgAttr.y2 (String.fromFloat y2)
                , SvgAttr.stroke "rgba(255, 100, 0, 0.8)"
                , SvgAttr.strokeWidth "2"
                ]
                []
            , -- Projectile circle
              circle
                [ SvgAttr.cx (String.fromFloat ballX)
                , SvgAttr.cy (String.fromFloat ballY)
                , SvgAttr.r "10"
                , SvgAttr.fill "#d32f2f"
                , SvgAttr.stroke "#a00000"
                , SvgAttr.strokeWidth "2"
                ]
                []
            ]
        , -- Coordinate text
          text_
            [ SvgAttr.x (String.fromFloat textX)
            , SvgAttr.y (String.fromFloat textY)
            , SvgAttr.fill "#333"
            , SvgAttr.fontSize "14px"
            ]
            [ Svg.text coordText ]
        ]


viewGrid : Svg Msg
viewGrid =
    let
        halfWidth =
            canvasWidth / 2

        halfHeight =
            canvasHeight / 2

        xPositions =
            generateGridPositions halfWidth

        yPositions =
            generateGridPositions halfHeight

        verticalLines =
            List.map
                (\x ->
                    line
                        [ SvgAttr.x1 (String.fromFloat x)
                        , SvgAttr.y1 (String.fromFloat -halfHeight)
                        , SvgAttr.x2 (String.fromFloat x)
                        , SvgAttr.y2 (String.fromFloat halfHeight)
                        , SvgAttr.stroke "#d0d8e8"
                        , SvgAttr.strokeWidth "1"
                        ]
                        []
                )
                xPositions

        horizontalLines =
            List.map
                (\y ->
                    line
                        [ SvgAttr.x1 (String.fromFloat -halfWidth)
                        , SvgAttr.y1 (String.fromFloat y)
                        , SvgAttr.x2 (String.fromFloat halfWidth)
                        , SvgAttr.y2 (String.fromFloat y)
                        , SvgAttr.stroke "#d0d8e8"
                        , SvgAttr.strokeWidth "1"
                        ]
                        []
                )
                yPositions

        axes =
            [ -- Y-axis
              line [ SvgAttr.x1 "0", SvgAttr.y1 (String.fromFloat -halfHeight), SvgAttr.x2 "0", SvgAttr.y2 (String.fromFloat halfHeight), SvgAttr.stroke "#555", SvgAttr.strokeWidth "2" ] []
            , -- X-axis
              line [ SvgAttr.x1 (String.fromFloat -halfWidth), SvgAttr.y1 "0", SvgAttr.x2 (String.fromFloat halfWidth), SvgAttr.y2 "0", SvgAttr.stroke "#555", SvgAttr.strokeWidth "2" ] []
            ]
    in
    g [] (verticalLines ++ horizontalLines ++ axes)


generateGridPositions : Float -> List Float
generateGridPositions max =
    let
        steps =
            floor (max / gridSpacing)

        positive =
            List.range 1 steps |> List.map (\i -> toFloat i * gridSpacing)

        negative =
            List.map (\x -> -x) positive
    in
    negative ++ positive


round_ : Int -> Float -> Float
round_ decimals n =
    let
        p =
            10 ^ toFloat decimals
    in
    toFloat (round (n * p)) / p


-- MAIN

main : Program () Model Msg
main =
    Browser.element
        { init = initialModel
        , view = view
        , update = update
        , subscriptions = subscriptions
        }
