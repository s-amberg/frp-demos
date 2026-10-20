module Main (main) where

import Lib
import Paddle
import PaddleColor
import Control.Exception

main :: IO ()
-- main = PaddleColor.runScreen

main = do
    x <- assertTrue
    if(x) then Lib.runScreen else error "assert failed"
-- main = Paddle.runPaddle


assertTrue :: IO (Bool)
assertTrue = do
    let x1 = (bounceVelocity (0, 0) (3, 0) 5 (3, 0) == (-3, 0))
    let x1' = (bounceVelocity (0, 0) (3, 0) 15 (3, 0) == (-3, 0))
    let x2 = (bounceVelocity (0, 0) (0, 3) 5 (0, 3) == (0, -3))
    -- let x3 = ((bounceVelocity (0, 0) (-3, 1) 5 (3, 2)) == (3/13, 41/13))
    return (all (==True) [x1, x1', x2])
