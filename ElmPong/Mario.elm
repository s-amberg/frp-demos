-- Walk around with the arrow keys. Press the UP arrow to jump!
--
-- Learn more about the playground here:
--   https://package.elm-lang.org/packages/evancz/elm-playground/latest/
--


import Playground exposing (..)



type Msg = Increment | Decrement

-- MAIN


main =
  game view update
    { x = 0
    , y = 0
    , vx = -1
    , vy = 1
    , dir = "right"
    , reflect = True
    }


-- VIEW


view computer mario =
  let
    w = computer.screen.width
    h = computer.screen.height
    b = computer.screen.bottom
    t = computer.screen.top
  in
  [ 
  rectangle (rgb 174 238 238) w h
  , rectangle (rgb 74 163 41) w 100 |> moveY b
  , rectangle (rgb 74 163 41) w 100 |> moveY t
  , rectangle (rgb 74 163 41) 100 h |> moveX computer.screen.left
  , rectangle (rgb 74 163 41) 100 h |> moveX computer.screen.right
  , image 70 70 (toGif mario)
      |> move mario.x (marioYOffset mario computer)
  -- , words black (String.fromFloat computer.screen.bottom) |> moveY 10
  -- , words black (String.fromFloat computer.screen.top) |> moveY 20
  -- , words black (String.fromFloat mario.x) |> moveY 30
  -- , words black (String.fromFloat mario.y) |> moveY 30 |> moveX 170
  -- , words black (if (intersectsMario (mario.x, marioYOffset mario computer) computer.mouse.x computer.mouse.y) then "True" else "False") |> moveY 40
  -- , words black (String.fromFloat computer.mouse.x) |> moveY 50
  -- , words black (String.fromFloat computer.mouse.y) |> moveY 50 |> moveX 70
  -- , words black (String.fromFloat (marioYOffset mario computer)) |> moveY 60 
  , circle (if (intersectsMario (mario.x, (marioYOffset mario computer)) computer.mouse.x computer.mouse.y) then red else black) 4
      |> moveX computer.mouse.x
      |> moveY computer.mouse.y
  ]


toGif mario =
  if mario.y > 0 then
    "https://elm-lang.org/images/mario/jump/" ++ mario.dir ++ ".gif"
  else if mario.vx /= 0 then
    "https://elm-lang.org/images/mario/walk/" ++ mario.dir ++ ".gif"
  else
    "https://elm-lang.org/images/mario/stand/" ++ mario.dir ++ ".gif"



-- UPDATE

intersectsMario (mx, my) x y = 
  let 
    dx = mx - x
    dy = my - y
    distanceSquared = dx * dx + dy * dy
    radiusSquared = 35 * 35
  in
   distanceSquared <= radiusSquared

vecMult (x, y) n = (x * n, y * n)  

marioYOffset mario computer = computer.screen.bottom + 76 + mario.y

bounceVelocity : (Number, Number) -> (Float, Float) -> Float -> (Number, Number) -> (Float, Float)
bounceVelocity (ballX, ballY) (vx, vy) radius (mouseX, mouseY) =  
  let
    dx = (mouseX - ballX)
    dy = (mouseY - ballY)
    dlen = sqrt (dx * dx + dy * dy)
    (dnormX, dnormY) = vecMult (dx, dy) (1/dlen)
    (drx, dry) = (dnormX * radius, dnormY * radius)
    (projX, projY) = vecMult (drx, dry) ((vx * drx + vy * dry) / (drx^2 + dry^2))
  in (vx - 2*projX, vy - 2*projY)     

update computer mario =
  let
    isBounce = intersectsMario (mario.x, (marioYOffset mario computer)) computer.mouse.x computer.mouse.y
    bounceV = 
      if not mario.reflect && isBounce then 
        bounceVelocity (mario.x, marioYOffset mario computer) (mario.vx, mario.vy) 35 (computer.mouse.x, computer.mouse.y)
      else 
        (mario.vx, mario.vy) 
    dt = 1.666
    vx = 
      if mario.x <= (computer.screen.left + 70) && mario.vx < 0 || mario.x >= (computer.screen.right - 70) && mario.vx > 0 then
        negate mario.vx
      else
        Tuple.first bounceV
    vy =
      if mario.y <= 10 && mario.vy < 0 || mario.y >= (computer.screen.height - 160) && mario.vy > 0 then
        negate mario.vy
      else
        Tuple.second bounceV
    x = mario.x + dt * vx
    y = mario.y + dt * vy
  in
  { x = x
  , y = y
  , vx = vx
  , vy = vy
  , dir = if vx == 0 then mario.dir else if vx < 0 then "left" else "right"
  , reflect = isBounce
  }