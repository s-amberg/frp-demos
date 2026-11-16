module Rendering (drawGame, drawGameIO, gameWidth, drawCapsule) where

import Graphics.Gloss
import Types
import GHC.Float (double2Float, float2Int, int2Float)
import Numeric 
import Dimensions
import Dimensions (wallWidth)

import Control.Concurrent

wallHeight :: Float
wallHeight = 50

gameWidth = (float2Int wallWidth) + 100

tilePrecision :: Int
tilePrecision = 10

tileS :: Float
tileS = 90

tileRoundness :: Float
tileRoundness = 4

textScale :: Float
textScale = 0.2

wallColor :: Color
wallColor = makeColorI 14 79 7 220

ballColor :: Color
ballColor = makeColorI 169 15 15 220

formatFloatN floatNum numOfDecimals = showFFloat (Just numOfDecimals) floatNum ""

getPoint :: Float -> Float -> Float -> Float -> (Float,Float)
getPoint x y r th = (x+r*cos th, y+r*sin th)

rect :: Float -> Float -> Picture
rect w h = polygon $ rectanglePath w h

drawWall w h = color wallColor $ rect w h

drawBall :: (Double, Double) -> Picture
drawBall (x, y) = translate (double2Float x) (double2Float y)(pictures [color ballColor $ circleSolid (int2Float ballRadius)])

gameOverMessage :: Picture
gameOverMessage = pictures [ translate 0 0  $ color translucentWhite $ rectangleSolid (int2Float gameWidth+100) (int2Float gameWidth+100)
                           , translate (-120) 0 $ scale 0.5 0.5 $ color black $ text "Game Over"
                           ]
  where translucentWhite = makeColorI 255 255 255 150

-- | Draw current board representation depending on the status of the game.
-- All tiles will be drawn at all tiles and game over message is drawn onto
-- the game board when game status is GameOver
drawGame :: GameState -> Picture
drawGame gameState =
    let b = pos $ ball gameState
    in pictures $ 
        [ drawBall b
        , translate 0 (wallWidth/2) (drawWall (wallWidth + wallHeight) wallHeight)
        , translate 0 (-wallWidth/2) (drawWall (wallWidth + wallHeight) wallHeight)
        , translate (-wallWidth/2) 0  (drawWall wallHeight (wallWidth - wallHeight))
        , translate (wallWidth/2) 0 (drawWall wallHeight (wallWidth - wallHeight))
        , translate (-wallWidth/2 - wallHeight/2 + 1) 80 $ scale 0.1 0.1 $ color white $ text $ "" ++ show (score gameState)
        , translate (-wallWidth/2 - wallHeight/2 + 1) 60 $ scale 0.1 0.1 $ color white $ text $ "X: " ++ show (round $ fst b)
        , translate (-wallWidth/2 - wallHeight/2 + 1) 40 $ scale 0.1 0.1 $ color white $ text $ "Y: " ++ show (round $ snd b)
        ] ++ gameOverPicture
  where gameOverPicture = [gameOverMessage | status gameState == GameOver]

-- | Draw current board representation depending on the status of the game.
-- All tiles will be drawn at all tiles and game over message is drawn onto
-- the game board when game status is GameOver
drawGameIO :: GameState -> IO Picture
drawGameIO gameState = do
  image <- loadImageIO gameState
  return $ pictures $ 
        [ drawBall b
        , image
        , translate 0 (wallWidth/2) (drawWall (wallWidth + wallHeight) wallHeight)
        , translate 0 (-wallWidth/2) (drawWall (wallWidth + wallHeight) wallHeight)
        , translate (-wallWidth/2) 0  (drawWall wallHeight (wallWidth - wallHeight))
        , translate (wallWidth/2) 0 (drawWall wallHeight (wallWidth - wallHeight))
        , translate (-wallWidth/2 - wallHeight/2 + 1) 80 $ scale 0.1 0.1 $ color white $ text $ "" ++ show (score gameState)
        , translate (-wallWidth/2 - wallHeight/2 + 1) 60 $ scale 0.1 0.1 $ color white $ text $ "X: " ++ show (round $ fst b)
        , translate (-wallWidth/2 - wallHeight/2 + 1) 40 $ scale 0.1 0.1 $ color white $ text $ "Y: " ++ show (round $ snd b)
        , translate (-wallWidth/2 - wallHeight/2 + 1) 20 $ scale 0.1 0.1 $ color white $ text $ "velx: " ++ show (round $ fst $ vel $ ball gameState)
        ] ++ gameOverPicture
  where 
    b = pos $ ball gameState
    gameOverPicture = [gameOverMessage | status gameState == GameOver]



drawCapsule :: Int -> Picture
drawCapsule v = pictures [color black $ scale 0.1 0.1 $ text $ "Velocity: " ++ show v]


loadImage:: GameState -> IO Picture
loadImage gameState = do
  
  loadBMP (imagePath $ dir $ gameState)
  where
    base = "resources/"
    dirStr Types.Left = "left"
    dirStr Types.Right = "right"
    imagePath d = base ++ (dirStr d) ++ ".bmp"

loadImageIO:: GameState -> IO Picture
loadImageIO gameState = do
  
  if (dir $ gameState) == Types.Right then threadDelay (1 * 10^5) else return()
  loadBMP (imagePath $ dir $ gameState)
  where
    base = "resources/"
    dirStr Types.Left = "left"
    dirStr Types.Right = "right"
    imagePath d = base ++ (dirStr d) ++ ".bmp"
