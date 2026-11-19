module Main (main) where

import FRP.Rhine.Gloss

import Game (rhine)
import Rendering (gameWidth)

main :: IO ()
main = flowGlossIO settings rhine
  where
    settings = defaultSettings
      { display = InWindow "Rhine Pong" (gameWidth, gameWidth + 100) (200, 200)
      , backgroundColor = white
      , stepsPerSecond = 30
      }
