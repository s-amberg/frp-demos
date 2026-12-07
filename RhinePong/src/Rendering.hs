module Rendering
  ( drawGame
  , drawCapsule
  , drawModel
  , gameWidth
  ) where

import GHC.Float (double2Float, int2Float)
import Graphics.Gloss

import Dimensions (wallWidth, ballRadius)
import Types

wallHeight :: Float
wallHeight = 50

gameWidth :: Int
gameWidth = round wallWidth + 100

wallColor :: Color
wallColor = makeColorI 14 79 7 220

ballColor :: Color
ballColor = makeColorI 169 15 15 220

rect :: Float -> Float -> Picture
rect w h = polygon (rectanglePath w h)

drawWall :: Float -> Float -> Picture
drawWall w h = color wallColor (rect w h)

ballPic :: Picture
ballPic = (pictures [color ballColor $ thickCircle (int2Float ballRadius) 2])

drawBall :: (Double, Double) -> Picture -> Picture
drawBall (x, y) ball = translate (double2Float x) (double2Float y) ball

gameOverMessage :: Picture
gameOverMessage = pictures
  [ translate 0 0 (color translucentWhite (rectangleSolid 500 500))
  , translate (-120) 0 (scale 0.5 0.5 (color black (text "Game Over")))
  , translate (-85) (-35) (scale 0.25 0.25 (color black (text "Press R to restart")))
  ]
  where
    translucentWhite = makeColorI 255 255 255 150

drawGame :: GameState -> IO Picture
drawGame gameState = do
  image <- loadImage gameState
  return $ pictures $ 
       [ drawBall b (pictures [image, ballPic])
        , translate 0 (wallWidth / 2) (drawWall (wallWidth + wallHeight) wallHeight)
        , translate 0 (-wallWidth / 2) (drawWall (wallWidth + wallHeight) wallHeight)
        , translate (-wallWidth / 2) 0 (drawWall wallHeight (wallWidth - wallHeight))
        , translate (wallWidth / 2) 0 (drawWall wallHeight (wallWidth - wallHeight))
        , translate (-wallWidth / 2 - wallHeight / 2 + 1) 80 (scale 0.1 0.1 (color white (text (show (score gameState)))))
        , translate (-wallWidth / 2 - wallHeight / 2 + 1) 60 (scale 0.1 0.1 (color white (text ("X: " ++ show (round (fst b))))))
        , translate (-wallWidth / 2 - wallHeight / 2 + 1) 40 (scale 0.1 0.1 (color white (text ("Y: " ++ show (round (snd b))))))
        -- , translate (-wallWidth / 2 - wallHeight / 2 + 1) 20 (scale 0.1 0.1 (color white (text ("Mx: " ++ show (fst (mpos gameState))))))
        -- , translate (-wallWidth / 2 - wallHeight / 2 + 1) 0 (scale 0.1 0.1 (color white (text ("Mx: " ++ show (snd (mpos gameState))))))
        ] ++ gameOverPicture
  where
    b = pos $ ball gameState
    gameOverPicture = [gameOverMessage | status gameState == GameOver]


drawCapsule :: Int -> Picture
drawCapsule speed = pictures [ color black $ scale 0.1 0.1 $ text $ "Velocity: " ++ show speed ]

drawModel :: GameModel -> IO Picture
drawModel model = (drawGame . state) model >>= \gamePic ->
  return $ pictures [
    gamePic , 
    (drawCapsule. velScale) model
  ]

loadImage:: GameState -> IO Picture
loadImage gameState = loadBMP (imagePath $ dir $ gameState) 
  where
    base = "resources/maelle-50x-"
    dirStr Types.Left = "left"
    dirStr Types.Right = "right"
    imagePath d = base ++ (dirStr d) ++ ".bmp"
