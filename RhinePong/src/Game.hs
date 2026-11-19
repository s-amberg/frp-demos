{-# LANGUAGE Arrows #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE DataKinds #-}

module Game
  ( initialGameState
  , GameModel(..)
  , rhine
  ) where

import FRP.Rhine.Gloss
import FRP.Rhine
    ( Arrow(arr),
      (>>>),
      unfold,
      arrMCl,
      timeless,
      waitClock,
      (-->),
      (>--),
      (@@),
      fifoBounded,
      keepLast,
      Result(Result),
      BehaviourF,
      ClSF,
      Millisecond,
      SelectClock(..),
      SequentialClock,
      Rhine,
      UTCTime )
import qualified Graphics.Gloss.Interface.IO.Game as G

import Dimensions (top, bottom, rightMax, leftMax, ballRadius)
import Rendering (drawModel)
import Types
import GHC.Float (float2Double)
import Data.Maybe (isJust)
import Control.Monad (guard, when)

initialGameState :: GameState
initialGameState = GameState
  { ball = Ball (0, 0) (-35, -35)
  , mpos = (200, 200)
  , score = 0
  , status = InProgress
  , dir = Types.Left
  }

initialModel :: GameModel
initialModel = GameModel initialGameState 0 0

intersectsMouse :: (Int, Int) -> Int -> (Double, Double) -> Bool
intersectsMouse (ballPosX, ballPosY) radius (mousePosX, mousePosY) =
  dx * dx + dy * dy <= fromIntegral radiusSquared
  where
    dx = fromIntegral ballPosX - mousePosX
    dy = fromIntegral ballPosY - mousePosY
    radiusSquared = radius * radius

vecMult (x, y) n = (x * n, y * n)  

bounceVelocity :: (Double, Double) -> (Double, Double) -> Double -> (Double, Double) -> (Double, Double)
bounceVelocity (ballX, ballY) (vx, vy) radius (mouseX, mouseY)
  | dlen == 0 = (-vx, -vy)
  | otherwise = (vx - 2 * projX, vy - 2 * projY)
  where
    dx = mouseX - ballX
    dy = mouseY - ballY
    dlen = sqrt (dx * dx + dy * dy)
    (dnormX, dnormY) = vecMult (dx, dy) (1/dlen)
    (drx, dry) = (dnormX * radius, dnormY * radius)
    (projX, projY) = vecMult (drx, dry) ((vx * drx + vy * dry) / (drx^2 + dry^2))

defaultSpeed = 15

normalizeVelocity :: (Double, Double) -> Int -> (Double, Double)
normalizeVelocity (x, y) speedLevel
  | magnitude == 0 = (target, 0)
  | otherwise = (x * target / magnitude, y * target / magnitude)
  where
    magnitude = sqrt (x * x + y * y)
    target = defaultSpeed * intToDouble speedLevel
    intToDouble n = fromIntegral (max 1 n)


-- | Rising edge: emit 'Just ()' only when a 'Bool' changes from False to True.
rhineEdge :: Monad m => ClSF m cl Bool (Maybe ())
rhineEdge = timeless $ unfold False $ \current previous ->
  Result current (if current && not previous then Just () else Nothing)

physics :: (Double, Double) -> ClSF AppMonad GameClock (GameState, Int) GameState
physics initVel = proc (gameState, v) -> do
    let (xVel, yVel) = vel $ ball gameState
    let mp = mpos gameState
    xpos <- integral -< xVel
    ypos <- integral -< yVel
    xbounce <- rhineEdge -< ((xpos > rightMax) || (xpos < leftMax))
    ybounce <- rhineEdge -< ((ypos < bottom) || (ypos > top))
    mouseIntersect <- rhineEdge -< intersectsMouse (round xpos, round ypos) ballRadius mp

    let bounceEv = case (xbounce, ybounce) of
          (Just (), Just ()) -> Just (negate xVel, negate yVel)
          (Just (), Nothing) -> Just (negate xVel, yVel)
          (Nothing, Just ()) -> Just (xVel, negate yVel)
          (Nothing, Nothing) -> Nothing
        intersectEv = case mouseIntersect of
          Just () -> Just (bounceVelocity (xpos, ypos) (xVel, yVel) 12.5 mp)
          Nothing -> Nothing
        velocityEvent = case bounceEv of
          Just velocity -> Just velocity
          Nothing -> intersectEv
        score' = score gameState + (if mouseIntersect /= Nothing then 1 else 0)

    -- arrMCl (\event -> liftIO $ when (isJust event) (putStrLn "intersect")) -< mouseIntersect
    -- arrMCl (\event -> liftIO $ when (isJust event) (putStrLn $ "velocityEvent" ++ (show event))) -< velocityEvent
    -- arrMCl (\event -> liftIO $ when (isJust event) (putStrLn $ "intersectEv" ++ (show event))) -< intersectEv

    (vx', vy') <- accumulateWith (\c l -> maybe l id c) (0, 0) -< velocityEvent

    let updatedBall = Ball (xpos, ypos) (normalizeVelocity (vx', vy') v)

    returnA -< (gameState {ball = updatedBall, score = score'})

update :: (GameState, Maybe GameInput) -> GameState
update (state, event) =
  case event of
    (Just (MousePos (Point (x, y)))) -> state {mpos = (x, y)}
    (Just (KeyPress Types.Enter)) -> state {dir = flipDir (dir state)}
    (Just (KeyPress Types.Space)) -> state {dir = flipDir (dir state)}
    _ -> state


isGameOver :: GameState -> Bool
isGameOver state = y < bottom - 30 || y > top + 30 || x > rightMax + 30 || x < leftMax -30
    where (x, y) = pos $ ball state

-- | When the game is lost we want to show the GameOver text for some time and then restart the game
restartGame :: GameState -> ClSFExcept GameClock (Maybe GameInput, Int) GameState App void
restartGame initial = do
  _ <- try $ runGame initial
  restartGame initial

runGame :: GameState -> ClSF AppMonad GameClock (Maybe GameInput, Int) GameState
runGame initial =  feedback initial $ (aggregator initial)
  where
    aggregator :: GameState -> ClSF AppMonad GameClock ((Maybe GameInput, Int), GameState) (GameState, GameState)
    aggregator initial = proc ((input, v), currentState) -> do
      physicsUpdated <- (physics (vel $ ball initial)) -< (currentState, v)
      gameUpdated <- arr update -< (physicsUpdated, input)
      throwMaybe -< guard $ isGameOver gameUpdated
      returnA -< (gameUpdated, gameUpdated)

updateCapsule :: (Maybe GameInput, Int) -> Int
updateCapsule (event, vel) =
  case event of
    (Just (KeyPress Types.Up)) -> vel + 1
    (Just (KeyPress Types.Down)) -> vel - 1
    _ -> vel

capsule ::  Monad m => ClSF m GameClock (Maybe GameInput) Int
capsule = feedback 0 $ aggregator
  where
    aggregator :: Monad m => ClSF m GameClock (Maybe GameInput, Int) (Int, Int)
    aggregator = arr updateCapsule >>> arr (\s -> (s, s))


flipDir :: Dir -> Dir
flipDir Types.Left = Types.Right
flipDir Types.Right = Types.Left

-- * User input
-- | Select only those input events that correspond to turns of the snake
type UserClock = GlossClockUTC IO (SelectClock GlossEventClockIO GameInput)

-- | parseInput, Ticks whenever the user wants to turn right or left
userClock :: UserClock
userClock =
  glossClockUTC $
    SelectClock
      { mainClock = GlossEventClockIO,
        select = \e -> case e of
          (G.EventMotion (x, y)) -> Just (MousePos (Point (float2Double x, float2Double y)))
          (G.EventKey (G.SpecialKey G.KeyEnter) G.Down _ _) -> Just $ KeyPress Enter
          (G.EventKey (G.SpecialKey G.KeySpace) G.Down _ _) -> Just $ KeyPress Space
          (G.EventKey (G.SpecialKey G.KeyPadAdd) G.Down _ _) -> Just $ KeyPress Types.Up
          (G.EventKey (G.SpecialKey G.KeyPadSubtract) G.Down _ _) -> Just $ KeyPress Types.Down
          (G.EventKey (G.SpecialKey G.KeyUp) G.Down _ _) -> Just $ KeyPress Types.Up
          (G.EventKey (G.SpecialKey G.KeyDown) G.Down _ _) -> Just $ KeyPress Types.Down
          _ -> Nothing
      }

-- | User input sensor as Event ClSF
user :: ClSF GlossConc UserClock () GameInput
user = tagS -- This simply returns the value of the current event

type GameClock = GlossConcTClock IO (Millisecond 50)
gameClock :: GameClock
gameClock = glossConcTClock waitClock

-- * Visualization

-- | Scale and paint a gloss picture
visualize :: BehaviourF GlossConc UTCTime Picture ()
visualize = arrMCl $ paintAllIO

-- | Draw at 30 FPS
type VisualizationClock = GlossClockUTC IO GlossSimClockIO

visualizationClock :: VisualizationClock
visualizationClock = glossClockUTC GlossSimClockIO

type App = GlossConcT IO
type AppMonad = ExceptT () (GlossConcT IO)


gameClSF :: GameState -> ClSF App GameClock (Maybe GameInput) GameModel
gameClSF init = proc (event) -> do
  vel_ <- capsule -< event
  state_ <- safely $ restartGame init -< (event, vel_)
  returnA -< GameModel {state = state_, velScale = vel_, gameOverElapsed = 0}

rhine :: Rhine GlossConc (UserClock `SequentialClock` (GameClock `SequentialClock` VisualizationClock)) () ()
rhine =
  user @@ userClock
    -- The choice of resampling buffer here has a big influence on the game play.
    -- A FIFO buffer will make sure that no user input is lost, but it also means that only one turn is performed per step.
    >-- fifoBounded 1000 --> (gameClSF initialGameState >-> (arr drawModel) @@ gameClock) >-- keepLast mempty
    --> visualize @@ visualizationClock

