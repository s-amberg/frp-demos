{-# LANGUAGE Arrows #-} 

module Main (main) where

import FRP.Yampa
import qualified Graphics.Gloss.Interface.IO.Game as G
import Graphics.Gloss

import GlossInterface
import Types
import Rendering
import Game
import GHC.Float (float2Double)
import qualified Graphics.Gloss.Interface.IO.Game as G
import qualified Graphics.Gloss.Interface.IO.Game as G
import qualified Graphics.Gloss.Interface.IO.Game as G

main :: IO ()
main = do
    playYampaIO
      (InWindow "Pong" (gameWidth, (gameWidth + 100)) (200, 200))
      white
      30
      (mainSFCapIO ())

-- mainSF :: () -> SF (Event InputEvent) Picture
-- mainSF _ = proc (input) -> do
--   game <- gameSF () -< input
--   capsule <- siblingMainSF () -< input
--   returnA -< (pictures [(game), translate 0 300 capsule])

mainSFCap :: () -> SF (Event InputEvent) Picture
mainSFCap _ = proc (input) -> do
  capsule <- encapsulateMainSF () -< input
  let capsulePic = drawCapsule capsule
  game <- gameSF () -< (input, capsule)
  returnA -< (pictures [(game), translate 0 100 capsulePic])

gameSF :: () -> SF (Event InputEvent, Int) Picture
gameSF g = first parseInputMain >>> wholeGame g >>> (arr drawGame)


drawIO :: IO Picture -> Picture -> IO Picture
drawIO picIO pic = picIO >>= \x -> return $ pictures [x, pic]

-- main but with a long running IO operation. 
-- Because SF is pure we cannot perform IO in it, so either main SF or rendering has to be IO
mainSFCapIO :: () -> SF (Event InputEvent) (IO Picture)
mainSFCapIO _ = proc (input) -> do
  capsule <- encapsulateMainSF () -< input
  let capsulePic = drawCapsule capsule
  game <- gameSFIO () -< (input, capsule)
  returnA -< drawIO game (translate 0 100 capsulePic)

gameSFIO :: () -> SF (Event InputEvent, Int) (IO Picture)
gameSFIO g = first parseInputMain >>> wholeGame g >>> (arr drawGameIO)

encapsulateMainSF :: () -> SF (Event InputEvent) Int
encapsulateMainSF g = parseInputCapsule >>> capsule

siblingMainSF :: () -> SF (Event InputEvent) Picture
siblingMainSF g = parseInputCapsule >>> capsule >>> (arr drawCapsule)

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
