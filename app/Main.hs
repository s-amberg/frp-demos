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

main :: IO ()
main = do
    playYampa
      (InWindow "Pong" (gameWidth, (gameWidth + 100)) (200, 200))
      white
      30
      (mainSF ())

mainSF :: () -> SF (Event (), Event InputEvent) Picture
mainSF g = second parseInput >>> wholeGame g >>> (arr drawGame)

parseInput :: SF (Event InputEvent) GameInput
parseInput = arr $ \event ->
  case event of
    Event (G.EventMotion (x, y)) -> event `tag` Point (float2Double x, float2Double y)
    _ -> event `tag` None
