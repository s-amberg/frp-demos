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
type GameOutput = GameState

-- | Run the game that still has moves ('gameAlive'), until ('switch')
-- there are no more moves ('outOfMoves'), in which case the game is over
-- and needs to be restarted ('restartGame')
wholeGame :: () -> SF GameSF GameOutput
wholeGame () = switch
  (runGame (initialGameState) >>> (identity &&& failureCond))
  (restartGame)

failureCond :: SF GameOutput (Event GameState)
failureCond = proc s -> do
  lost <- edge -< isGameOver s
  returnA -< (lost `tag` s)

isGameOver :: GameState -> Bool
isGameOver state = y < bottom - 30 || y > top + 30 || x > rightMax + 30 || x < leftMax -30
    where (x, y) = pos $ ball state

-- | When the game is lost we want to show the GameOver text for some time and then restart the game
restartGame :: GameState -> SF GameSF GameOutput
restartGame s = switch
  (gameOver s &&& after 5 ())
  (const $ wholeGame ())

gameOver :: GameState -> SF a GameState
gameOver s = arr $ const $ s { status = GameOver }

-- | Run the game, keeping the internal state using dHold, updating the game state based on user's input (if any)
runGame :: GameState -> SF GameSF GameOutput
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

normalizeSpeed (x, y) vel 
  | magnitude == 0 = (target, 0)
  | otherwise = (x * target / magnitude, y * target / magnitude) 
  where
    magnitude = sqrt (x*x + y*y)
    target = defaultSpeed * vel
    result = if magnitude == 0
        then (target, 0)
        else (x * target / magnitude, y * target / magnitude)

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
    (KeyPress Space) -> Event $ longRunning gameState
    (MousePos (Point (x, y))) -> Event gameState {mpos = (x, y)}
    (MousePos None) -> Event gameState
    
flipDir :: Dir -> Dir
flipDir Types.Left = Types.Right
flipDir Types.Right = Types.Left

primesTo :: (Ord a, Num a, Enum a) => a -> [a]
primesTo m = eratos [2..m]               -- bounded primes, up to m
    where
      eratos []     = []
      eratos (p:xs) = p : eratos (xs `minus` [p, p+p..])
      minus (x:xs) (y:ys) = case (compare x y) of 
            LT -> x : minus  xs  (y:ys)
            EQ ->     minus  xs     ys 
            GT ->     minus (x:xs)  ys
      minus  xs     _     = xs

longRunning :: GameState -> GameState
longRunning s = s {score = length primes} 
  where primes = primesTo $ (fst $ vel $ ball s)^3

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