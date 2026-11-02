module Lib
    ( displayPicture, playGame
    ) where

import Graphics.Gloss
import Graphics.Gloss.Interface.IO.Display (displayIO, Controller (controllerSetRedraw))
import Graphics.Gloss.Interface.IO.Game
import Data.IORef

draw :: Picture
draw = pictures [
    color red $ rectangleSolid 100 100
    ]

drawIO :: IO Picture
drawIO = return draw

d = (InWindow "Pong" (410, 500) (200, 200))
c = white

displayPicture :: IO ()
displayPicture = do
    picRef <- newIORef blank
    initialPic <- drawIO >>= writeIORef picRef
    displayIO 
        d
        c
        (readIORef picRef)
        (\c -> controllerSetRedraw c)

playGame = do 
    picRef <- newIORef blank
    initialPic <- drawIO >>= writeIORef picRef
    playIO 
            d
            c
            frequency
            0
            (const $ readIORef picRef) -- An action to convert the world to a picture
            (\e t -> return (t + delta)) -- A function to handle input events
            (\d t -> let delta' = realToFrac d - t
                   in if delta' > 0
                        then return 0.0
                        else return (-delta')) -- A function to step the world one iteration. It is passed the period of time (in seconds) needing to be advanced
  where
    frequency = 10
    delta = 0.01 / fromIntegral frequency