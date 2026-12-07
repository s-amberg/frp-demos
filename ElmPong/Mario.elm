module Mario exposing (..)

import Browser
import Browser.Dom as Dom
import Browser.Events as Events
import Array
import Html exposing (Html)
import Html.Attributes as HtmlAttr
import Json.Decode as Decode
import Svg exposing (Svg)
import Svg.Attributes as SvgAttr
import Task


type alias Model =
  { x : Float
  , y : Float
  , vx : Float
  , vy : Float
  , dir : String
  , reflect : Bool
  , width : Float
  , height : Float
  , mouseX : Float
  , mouseY : Float
  , primeCount : Maybe Int
  , primeLimit : Int
  }


type Msg
  = Tick Float
  | Resize Int Int
  | MouseMoved Float Float
  | GotViewport Dom.Viewport
  | PrimesCalculated (List Int)
  | SpacePressed


main : Program () Model Msg
main =
  Browser.element
    { init = init
    , view = view
    , update = update
    , subscriptions = subscriptions
    }


init : () -> ( Model, Cmd Msg )
init () =
  ( { x = 0
    , y = 85
    , vx = -1
    , vy = 1
    , dir = "right"
    , reflect = True
    , width = 800
    , height = 600
    , mouseX = 0
    , mouseY = 0
    , primeCount = Nothing
    , primeLimit = 10^3
    }
  , Cmd.batch
      [ Task.perform GotViewport Dom.getViewport
      , longRunning 10
      ]
  )




mario : Model -> Svg Msg
mario model = 
  let 
    marioCenterX = model.width / 2 + model.x
    marioCenterY = model.height - model.y
  in Svg.image
              [ SvgAttr.x (String.fromFloat (marioCenterX - 35))
              , SvgAttr.y (String.fromFloat (marioCenterY - 35))
              , SvgAttr.width "70"
              , SvgAttr.height "70"
              , SvgAttr.xlinkHref (toGif model)
              ]
              []

view : Model -> Html Msg
view model =
  let
    mouseXCenter = model.width / 2 + model.mouseX
    mouseYCenter = model.height / 2 - model.mouseY
  in
  Html.div
    [ HtmlAttr.style "position" "fixed"
    , HtmlAttr.style "inset" "0"
    , HtmlAttr.style "overflow" "hidden"
    ]
    [ Svg.svg
        [ SvgAttr.width "100%"
        , SvgAttr.height "100%"
        , SvgAttr.viewBox ("0 0 " ++ String.fromFloat model.width ++ " " ++ String.fromFloat model.height)
        , SvgAttr.preserveAspectRatio "none"
        ]
        [ Svg.rect
            [ SvgAttr.x "0"
            , SvgAttr.y "0"
            , SvgAttr.width (String.fromFloat model.width)
            , SvgAttr.height (String.fromFloat model.height)
            , SvgAttr.fill "#aeeeee"
            ]
            []
        , Svg.rect [ SvgAttr.x "0", SvgAttr.y "0", SvgAttr.width (String.fromFloat model.width), SvgAttr.height "50", SvgAttr.fill "#4aa329" ] []
        , Svg.rect [ SvgAttr.x "0", SvgAttr.y (String.fromFloat (model.height - 50)), SvgAttr.width (String.fromFloat model.width), SvgAttr.height "50", SvgAttr.fill "#4aa329" ] []
        , Svg.rect [ SvgAttr.x "0", SvgAttr.y "0", SvgAttr.width "50", SvgAttr.height (String.fromFloat model.height), SvgAttr.fill "#4aa329" ] []
        , Svg.rect [ SvgAttr.x (String.fromFloat (model.width - 50)), SvgAttr.y "0", SvgAttr.width "50", SvgAttr.height (String.fromFloat model.height), SvgAttr.fill "#4aa329" ] []
        , mario model
        , Svg.circle
            [ SvgAttr.cx (String.fromFloat mouseXCenter)
            , SvgAttr.cy (String.fromFloat mouseYCenter)
            , SvgAttr.r "4"
            , SvgAttr.fill "black"]
            []
        ]
      , Html.div
        [ HtmlAttr.style "position" "absolute"
        , HtmlAttr.style "top" "60px"
        , HtmlAttr.style "left" "60px"
        , HtmlAttr.style "font-family" "sans-serif"
        , HtmlAttr.style "font-size" "20px"
        ]
        [ Html.text
          ("Primes through "
            ++ String.fromInt model.primeLimit
            ++ ": "
            ++ (model.primeCount
                |> Maybe.map String.fromInt
                |> Maybe.withDefault "calculating..."
               )
          )
        ]
    ]


toGif : Model -> String
toGif model = "http://localhost:8000/imgs/maelle-55x-" ++ model.dir ++ ".png"


subscriptions : Model -> Sub Msg
subscriptions _ =
  Sub.batch
    [ Events.onAnimationFrameDelta Tick
    , Events.onResize Resize
    , Events.onMouseMove
        (Decode.map2 MouseMoved
            (Decode.field "clientX" Decode.float)
            (Decode.field "clientY" Decode.float)
        )
    , Events.onKeyDown
      (Decode.map2 Tuple.pair
        (Decode.field "code" Decode.string)
        (Decode.field "repeat" Decode.bool)
        |> Decode.andThen
          (\( code, isRepeat ) ->
            if code == "Space" && not isRepeat then
              Decode.succeed SpacePressed

            else
              Decode.fail "not a new Space key press"
          )
      )
    ]


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
  case msg of
    Tick delta ->
      ( advance (min delta 50 / 10) model, Cmd.none )

    Resize width height ->
      ( { model | width = toFloat width, height = toFloat height }, Cmd.none )

    MouseMoved clientX clientY ->
      ( { model | mouseX = clientX - model.width / 2 , mouseY = model.height / 2 - clientY }
      , Cmd.none
      )

    GotViewport viewport ->
      ( { model | width = viewport.viewport.width, height = viewport.viewport.height }, Cmd.none )

    PrimesCalculated primes ->
      ( { model | primeCount = Just (List.length primes) }, Cmd.none )

    SpacePressed ->
      let
        input = round model.y
      in
      ( { model | primeLimit = input * input * input, primeCount = Nothing }
      , longRunning input
      )


longRunning : Int -> Cmd Msg
longRunning x = Task.perform PrimesCalculated (Task.succeed (eratosthenes (x * x * x)))


eratosthenes : Int -> List Int
eratosthenes limit =
  if limit < 2 then []

  else
    let
      initialFlags = Array.initialize (limit + 1) (\number -> number >= 2)

      markMultiples multiple step flags =
        if multiple > limit then flags
        else markMultiples (multiple + step) step (Array.set multiple False flags)

      sieve candidate flags =
        if candidate * candidate > limit then flags
        else if Array.get candidate flags == Just True then
          sieve (candidate + 1) (markMultiples (candidate * candidate) candidate flags)
        else sieve (candidate + 1) flags

      primes = sieve 2 initialFlags
    in
    primes
      |> Array.toList
      |> List.indexedMap Tuple.pair
      |> List.filterMap
          (\( number, isPrime ) ->
            if isPrime then Just number
            else Nothing
          )


advance : Float -> Model -> Model
advance dt model =
  let
    marioY = -model.height / 2 + model.y
    isBounce = intersectsMario ( model.x, marioY ) model.mouseX model.mouseY
    bounceV =
      if not model.reflect && isBounce then
        bounceVelocity ( model.x, marioY ) ( model.vx, model.vy ) 35 ( model.mouseX, model.mouseY )

      else
        ( model.vx, model.vy )

    vx =
      if (model.x <= -model.width / 2 + 70 && model.vx < 0) || (model.x >= model.width / 2 - 70 && model.vx > 0) then
        negate model.vx
      else
        Tuple.first bounceV

    vy =
      if (model.y <= 85 && model.vy < 0)
        || (model.y >= model.height - 85 && model.vy > 0) then
        negate model.vy

      else
        Tuple.second bounceV
  in
  { model
      | x = model.x + dt * vx
      , y = model.y + dt * vy
      , vx = vx
      , vy = vy
      , dir = if vx == 0 then model.dir else if vx < 0 then "left" else "right"
      , reflect = isBounce
  }


intersectsMario : ( Float, Float ) -> Float -> Float -> Bool
intersectsMario ( marioX, marioY ) x y =
  let
    dx = marioX - x
    dy = marioY - y
  in
  dx * dx + dy * dy <= 35 * 35

bounceVelocity : ( Float, Float ) -> ( Float, Float ) -> Float -> ( Float, Float ) -> ( Float, Float )
bounceVelocity ( ballX, ballY ) ( vx, vy ) radius ( mouseX, mouseY ) =
  let
    dx = mouseX - ballX
    dy = mouseY - ballY
    distance = sqrt (dx * dx + dy * dy)
  in
  if distance == 0 then
    ( vx, vy )

  else
    let
      normalX = dx / distance
      normalY = dy / distance
      radiusX = normalX * radius
      radiusY = normalY * radius
      projection = (vx * radiusX + vy * radiusY) / (radiusX * radiusX + radiusY * radiusY)
    in
    ( vx - 2 * projection * radiusX, vy - 2 * projection * radiusY )