{-# LANGUAGE Arrows #-} 

module Main (main) where

import FRP.Yampa hiding(event)
import qualified Graphics.Gloss.Interface.IO.Game as G
import Graphics.Gloss

import GlossInterface
import Types hiding(vel)
import Rendering
import Game
import GHC.Float (float2Double)

main :: IO ()
main = do
    playYampaIO
      (InWindow "Pong" (gameWidth, (gameWidth + 100)) (200, 200))
      white
      30
      (mainSF)

drawIO :: IO Picture -> Picture -> IO Picture
drawIO picIO pic = picIO >>= \x -> return $ pictures [x, pic]

-- main but with a long running IO operation. 
-- Because SF is pure we cannot perform IO in it, so either main SF or rendering has to be IO
mainSF :: SF (Event InputEvent) (IO Picture)
mainSF = proc (input) -> do
  (vel, capsulePic) <- capsuleSF -< input
  gamePic <- gameSF -< (input, vel)
  returnA -< drawIO gamePic (translate 0 100 capsulePic)

gameSF :: SF (Event InputEvent, Int) (IO Picture)
gameSF = first parseInputMain >>> wholeGame >>> (arr drawGameIO)

capsuleSF :: SF (Event InputEvent) (Int, Picture)
capsuleSF = parseInputCapsule >>> capsule >>> identity &&& arr drawCapsule

parseInputMain :: SF (Event InputEvent) GameInput
parseInputMain = arr $ \event ->
  case event of
    Event (G.EventMotion (x, y)) -> event `tag` MousePos (Point (float2Double x, float2Double y))
    Event (G.EventKey (G.SpecialKey G.KeyEnter) G.Down _ _) -> event `tag` KeyPress Enter
    Event (G.EventKey (G.SpecialKey G.KeySpace) G.Down _ _) -> event `tag` KeyPress Space
    _ -> event `tag`(MousePos None)

parseInputCapsule :: SF (Event InputEvent) (Event Int)
parseInputCapsule = arr $ \event ->
  case event of
    Event (G.EventKey (G.SpecialKey G.KeyPadAdd) G.Down _ _) -> event `tag` (1)
    Event (G.EventKey (G.SpecialKey G.KeyPadSubtract) G.Down _ _) -> event `tag` (-1)
    Event (G.EventKey (G.SpecialKey G.KeyUp) G.Down _ _) -> event `tag` (1)
    Event (G.EventKey (G.SpecialKey G.KeyDown) G.Down _ _) -> event `tag` (-1)
    _ -> event `tag` 0
