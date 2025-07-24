module Main exposing (main)

import Browser
import Html exposing (Html, div, h1, h2, text, button, input, label, span)
import Html.Attributes as Attributes
import Html.Events exposing (onClick, onInput)
import Random
import Svg exposing (Svg, svg, path, line)
import Svg.Attributes as SA


-- MODEL
-- This record holds the entire state of our application.


type alias Model =
    { goalA : Float
    , goalB : Float
    , goalC : Float
    , currentA : Float
    , currentB : Float
    , currentC : Float
    , seed : Random.Seed
    }


-- The initial state of our application.
-- We receive an Integer 'flag' from JavaScript to seed our random generator.


initialModel : Int -> ( Model, Cmd Msg )
initialModel flags =
    let
        seed =
            Random.initialSeed flags

        initial =
            { goalA = 1
            , goalB = 0
            , goalC = 0
            , currentA = 1
            , currentB = 0
            , currentC = 0
            , seed = seed
            }
    in
    -- Immediately generate the first goal
    ( initial, generateNewGoal seed )



-- MSG
-- These are all the possible actions that can happen in our application.


type Msg
    = UpdateA String
    | UpdateB String
    | UpdateC String
    | NewGoal
    | SetNewGoal ( Float, Float, Float )



-- UPDATE
-- This function processes messages and updates the model accordingly.


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        UpdateA strValue ->
            ( { model | currentA = String.toFloat strValue |> Maybe.withDefault model.currentA }, Cmd.none )

        UpdateB strValue ->
            ( { model | currentB = String.toFloat strValue |> Maybe.withDefault model.currentB }, Cmd.none )

        UpdateC strValue ->
            ( { model | currentC = String.toFloat strValue |> Maybe.withDefault model.currentC }, Cmd.none )

        -- When the user requests a new goal, we generate a new seed and a new command
        NewGoal ->
            let
                ( _, newSeed ) =
                    Random.step (Random.constant 0) model.seed
            in
            ( { model | seed = newSeed }, generateNewGoal newSeed )

        -- When the random generator returns new values, we update the goal parabola
        SetNewGoal ( a, b, c ) ->
            ( { model | goalA = a, goalB = b, goalC = c }, Cmd.none )



-- RANDOMNESS
-- Functions for generating random numbers for our goal parabola.


goalGenerator : Random.Generator ( Float, Float, Float )
goalGenerator =
    Random.map3 (\a b c -> ( a, b, c ))
        (Random.float -2 2)
        (Random.float -5 5)
        (Random.float -5 5)


generateNewGoal : Random.Seed -> Cmd Msg
generateNewGoal seed =
    Random.generate SetNewGoal goalGenerator



-- VIEW
-- This function renders our model into HTML.


view : Model -> Html Msg
view model =
    div [ Attributes.id "app-container" ]
        [ h1 [] [ text "Parabola Creator Quiz" ]
        , h2 [] [ text "Match the Goal Parabola!" ]
        , div [ Attributes.class "controls" ] (viewControls model)
        , div [ Attributes.class "graph-container" ] [ viewGraph model ]
        , div [ Attributes.class "button-container" ]
            [ button [ onClick NewGoal ] [ text "New Goal" ] ]
        , viewFeedback model
        ]


-- Define a record to hold the configuration for a slider.
type alias SliderConfig =
    { name : String
    , min : Float
    , max : Float
    , step : Float
    }


viewControls : Model -> List (Html Msg)
viewControls model =
    let
        -- Helper function now takes a SliderConfig record as its first argument.
        viewSlider : SliderConfig -> Float -> (String -> Msg) -> List (Html Msg)
        viewSlider config currentValue toMsg =
            [ label [] [ text config.name ]
            , input
                [ Attributes.type_ "range"
                , Attributes.min (String.fromFloat config.min)
                , Attributes.max (String.fromFloat config.max)
                , Attributes.step (String.fromFloat config.step)
                , Attributes.value (String.fromFloat currentValue)
                , onInput toMsg
                ]
                []
            , span [ Attributes.class "value-display" ] [ text (String.fromFloat (roundTo 2 currentValue)) ]
            ]
    in
    -- Create the three sliders by passing records instead of tuples.
    viewSlider { name = "a", min = -2, max = 2, step = 0.1 } model.currentA UpdateA
        ++ viewSlider { name = "b", min = -5, max = 5, step = 0.25 } model.currentB UpdateB
        ++ viewSlider { name = "c", min = -5, max = 5, step = 0.25 } model.currentC UpdateC


viewFeedback : Model -> Html Msg
viewFeedback model =
    let
        -- Check if the current parameters match the goal parameters (rounded to 2 decimal places)
        isMatch =
            roundTo 2 model.currentA == roundTo 2 model.goalA
                && roundTo 2 model.currentB == roundTo 2 model.goalB
                && roundTo 2 model.currentC == roundTo 2 model.goalC

        -- Helper to format numbers with a + or - sign
        showSign n =
            if n >= 0 then
                "+ " ++ String.fromFloat (roundTo 2 (abs n))

            else
                "- " ++ String.fromFloat (roundTo 2 (abs n))
    in
    div [ Attributes.class "feedback" ]
        [ div []
            [ text "Your equation: "
            , span [ Attributes.class "equation" ]
                [ text ("y = " ++ String.fromFloat (roundTo 2 model.currentA) ++ "x² " ++ showSign model.currentB ++ "x " ++ showSign model.currentC) ]
            ]
        , if isMatch then
            div [ Attributes.class "feedback success" ] [ text "🎉 Success! You matched the parabola! 🎉" ]

          else
            -- Render an empty div to maintain layout spacing
            div [] []
        ]



-- SVG GRAPH VIEW
-- All the functions related to drawing the graph.


canvasWidth : Float
canvasWidth = 600


canvasHeight : Float
canvasHeight = 400


-- Define the coordinate system range for the graph
xMin : Float
xMin = -10


xMax : Float
xMax = 10


yMin : Float
yMin = -10


yMax : Float
yMax = 10


viewGraph : Model -> Svg Msg
viewGraph model =
    let
        ( originX, originY ) =
            mapCoords 0 0
    in
    svg
        [ SA.viewBox ("0 0 " ++ String.fromFloat canvasWidth ++ " " ++ String.fromFloat canvasHeight)
        , SA.width "100%", SA.preserveAspectRatio "xMidYMid meet"
        ]
        [ -- Draw grid lines and axes
          line [ SA.x1 "0", SA.y1 (String.fromFloat originY), SA.x2 (String.fromFloat canvasWidth), SA.y2 (String.fromFloat originY), SA.stroke "#cccccc", SA.strokeWidth "2" ] []
        , line [ SA.x1 (String.fromFloat originX), SA.y1 "0", SA.x2 (String.fromFloat originX), SA.y2 (String.fromFloat canvasHeight), SA.stroke "#cccccc", SA.strokeWidth "2" ] []
        , -- Draw the goal parabola (dashed gray)
          path
            [ SA.d (parabolaToPathString model.goalA model.goalB model.goalC)
            , SA.fill "none"
            , SA.stroke "grey"
            , SA.strokeWidth "3"
            , SA.strokeDasharray "8 8"
            ]
            []
        , -- Draw the user's parabola (solid blue)
          path
            [ SA.d (parabolaToPathString model.currentA model.currentB model.currentC)
            , SA.fill "none"
            , SA.stroke "#3f51b5"
            , SA.strokeWidth "4"
            , SA.strokeLinecap "round"
            ]
            []
        ]


-- Helper function to convert graph coordinates to SVG canvas coordinates
mapCoords : Float -> Float -> ( Float, Float )
mapCoords x y =
    let
        x_ =
            (x - xMin) / (xMax - xMin) * canvasWidth

        y_ =
            canvasHeight - ((y - yMin) / (yMax - yMin) * canvasHeight)
    in
    ( x_, y_ )


-- Generates the 'd' attribute string for an SVG path representing the parabola
parabolaToPathString : Float -> Float -> Float -> String
parabolaToPathString a b c =
    let
        yFunc x =
            a * x ^ 2 + b * x + c

        points =
            List.range 0 (round canvasWidth)
                |> List.map
                    (\px ->
                        let
                            graphX =
                                (toFloat px / canvasWidth) * (xMax - xMin) + xMin

                            graphY =
                                yFunc graphX
                        in
                        mapCoords graphX graphY
                    )
    in
    case points of
        [] ->
            ""

        ( firstX, firstY ) :: rest ->
            "M "
                ++ String.fromFloat firstX
                ++ " "
                ++ String.fromFloat firstY
                ++ " "
                ++ (rest |> List.map (\( x, y ) -> "L " ++ String.fromFloat x ++ " " ++ String.fromFloat y) |> String.join " ")



-- UTILITY FUNCTIONS


roundTo : Int -> Float -> Float
roundTo places n =
    let
        multiplier =
            10 ^ toFloat places
    in
    toFloat (round (n * multiplier)) / multiplier



-- MAIN
-- This is the entry point of our application. It wires everything together.


main : Program Int Model Msg
main =
    Browser.element
        { init = initialModel
        , view = view
        , update = update
        , subscriptions = \_ -> Sub.none
        }
