{-# LANGUAGE Arrows #-}

module Game (wholeGame, capsule) where

import FRP.Yampa

import Types
import Dimensions
import GHC.Float (double2Float, double2Int, int2Double)


initialGameState :: GameState
initialGameState = GameState {
    ball = Ball (0, 0) (-35, -35),
    mpos = (0, 0),
    score = 0,
    status = InProgress,
    dir = Types.Left
}


type GameSF = (GameInput, Int)
-- | Run the game that still has moves ('gameAlive'), until ('switch')
-- there are no more moves ('outOfMoves'), in which case the game is over
-- and needs to be restarted ('restartGame')
wholeGame :: () -> SF GameSF GameState
wholeGame () = switch
  (gameAlive () >>> (identity &&& failureCond))
  (restartGame)

-- | Detect when there are no more possible moves on the given board
failureCond :: SF GameState (Event GameState)
failureCond = proc s -> do
  lost <- edge -< isGameOver s
  returnA -< (lost `tag` s)

isGameOver :: GameState -> Bool
isGameOver gameState =
    let (x, y) = pos $ ball gameState
    in y < bottom - 30

-- | Start the game using the initial game state (empty board with score 0)
-- and placing two initial tiles randomly onto the board
gameAlive :: () -> SF GameSF GameState
gameAlive _ = runGame (initialGameState)

-- | When the game is lost we want to show the GameOver text for some time
-- and then restart the game
restartGame :: GameState -> SF GameSF GameState
restartGame s = switch
  (gameOver s &&& after 5 ())
  (const $ wholeGame ())

-- | When we have lost the game we want to keep the board in a state that
-- the user reached and show some GameOver message over it
gameOver :: GameState -> SF a GameState
gameOver s = arr $ const $ s { status = GameOver }

-- | Run the game, keeping the internal state using dHold, updating the
-- game state based on user's input (if any)
runGame :: GameState -> SF GameSF GameState
runGame state = proc (input, v) -> do
  rec currentState <- dHold state -< gameUpdated
      physicsUpdated <- physics (vel $ ball state)-< (currentState, v)
      gameUpdated <- arr update -< (physicsUpdated, input)

  returnA -< currentState

intersectsMouse :: (Int, Int) -> Int -> (Int, Int) -> Bool
intersectsMouse (ballPosX, ballPosY) radius (mousePosX, mousePosY) = distanceSquared <= radiusSquared
    where
    dx = fromIntegral (ballPosX - mousePosX)
    dy = fromIntegral (ballPosY - mousePosY)
    distanceSquared = dx * dx + dy * dy
    radiusSquared = radius * radius

defaultSpeed = 15

normalizeSpeed (x, y) vel = result 
  where
    magnitude = sqrt (x*x + y*y)
    targetSpeed = defaultSpeed * vel
    result = if magnitude == 0
        then (targetSpeed, 0)
        else (x * targetSpeed / magnitude, y * targetSpeed / magnitude)

vecMult (x, y) n = (x * n, y * n)  

bounceVelocity :: (Int, Int) -> (Double, Double) -> Double -> (Int, Int) -> (Double, Double)
bounceVelocity (ballX, ballY) (vx, vy) radius (mouseX, mouseY) = (vx - 2*projX, vy - 2*projY) where
    dx = fromIntegral (mouseX - ballX)
    dy = fromIntegral (mouseY - ballY)
    dlen = sqrt (dx * dx + dy * dy)
    (dnormX, dnormY) = vecMult (dx, dy) (1/dlen)
    (drx, dry) = (dnormX * radius, dnormY * radius)
    (projX, projY) = vecMult (drx, dry) ((vx * drx + vy * dry) / (drx^2 + dry^2))
    

physics :: (Double, Double) -> SF (GameState, Int) GameState
physics initVel = proc (gameState, v) -> do
    let (xVel, yVel) = vel $ ball gameState
    let mp = (\(x, y) -> (double2Int x, double2Int y)) (mpos gameState)
    xpos <- integral -< xVel
    ypos <- integral -< yVel
    let ballPos = (round (xpos - 0.5), round (ypos -0.5))
    xbounce <- edge -< ((xpos > rightMax) || (xpos < leftMax))
    ybounce <- edge -< ((ypos < bottom) || (ypos > top))
    mouseIntersect <- edge -< intersectsMouse ballPos ballRadius mp
    let bounceEv = mapMerge (\_-> (negate xVel, yVel)) (\_-> (xVel, negate yVel)) (\_ _ -> (negate xVel, negate yVel)) xbounce ybounce
    let intersectEv = mouseIntersect `tag` (bounceVelocity ballPos (xVel, yVel) 12.5 mp)
    let score' = score gameState + (if isEvent mouseIntersect then 1 else 0)    
    
    (vx', vy') <- hold initVel -< (lMerge bounceEv intersectEv)

    let updatedBall = Ball (xpos, ypos) (normalizeSpeed (vx', vy') (int2Double v))

    returnA -< (gameState {ball = updatedBall, score = score'})
    
update :: (GameState, GameInput) -> Event GameState
update (gameState, NoEvent) = Event gameState -- even if there is no input event, we dont discard state
update (gameState, Event input) =
  case input of
    (KeyPress Enter) -> Event gameState {dir = flipDir (dir $ gameState)}
    (KeyPress Space) -> Event gameState {dir = flipDir (dir $ gameState)}
    (MousePos (Point (x, y))) -> Event gameState {mpos = (x, y)}
    (MousePos None) -> Event gameState

flipDir Types.Left = Types.Right
flipDir Types.Right = Types.Left
        

updateCapsule :: (Event Int, Int) -> Event Int
updateCapsule (inc, state) = 
  case inc of
    Event i -> Event (i + state)
    _ -> Event state

capsule:: SF (Event Int) Int
capsule = proc(input) -> do
  rec 
    state <- dHold 0 -< updated
    updated <- arr updateCapsule -< (input, state)
    
  returnA -< state