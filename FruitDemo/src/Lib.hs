{-# LANGUAGE Arrows #-}

module Lib where
 

import WXFruit
import FRP.Yampa hiding (left, right, next)
import Control.Arrow hiding (left, right)
import qualified Graphics.UI.WX as WX
import Data.Maybe

-- Elements of the game.

bg :: WXPicture
bg = wxWithColor WX.white wxfill

wallColor = WX.rgb 128 0 128

walls :: WXPicture
walls = let upper = wxPicFill (wxrect (WX.rect (WX.point 10 10)  (WX.sz 400 10)))
            left  = wxPicFill (wxrect (WX.rect (WX.point 10 10)  (WX.sz 10 400)))
            right = wxPicFill (wxrect (WX.rect (WX.point 400 10) (WX.sz 10 400)))
            lower = wxPicFill (wxrect (WX.rect (WX.point 10 400)  (WX.sz 400 10)))
        in wxWithColor wallColor (upper `wxPicOver` left `wxPicOver` right `wxPicOver` lower)

paddle :: WX.Point -> WX.Rect
paddle pos = WX.rect (WX.Point (WX.pointX pos - 12) (WX.pointY pos - 12)) (WX.sz 12 12)

gameBox :: (Num t) => WX.Size2D t
gameBox = WX.sz 415 415

data Color = Black |  Red | Blue
colorCycle Black = Red
colorCycle Red = Blue
colorCycle Blue = Black
color Black = WX.rgb 0 0 0
color Red =  WX.rgb 250 0 0
color Blue =  WX.rgb 0 0 250

intersectsMouse :: WX.Point -> Double -> WX.Point -> Bool
intersectsMouse ballPos radius mousePos = distanceSquared <= radiusSquared
    where
    dx = fromIntegral (WX.pointX ballPos - WX.pointX mousePos)
    dy = fromIntegral (WX.pointY ballPos - WX.pointY mousePos)
    distanceSquared = dx * dx + dy * dy
    radiusSquared = radius * radius

isMouseBounce :: WX.Point -> Double -> WX.Point -> Bool
isMouseBounce ballPos radius mousePos = not (distanceSquared > radiusSquared || distanceSquared == 0 )
    where
    dx = fromIntegral (WX.pointX ballPos - WX.pointX mousePos)
    dy = fromIntegral (WX.pointY ballPos - WX.pointY mousePos)
    distanceSquared = dx * dx + dy * dy
    radiusSquared = radius * radius

vecMult (x, y) n = (x * n, y * n)  
wxPointToTuple:: WX.Point -> (Int, Int)
wxPointToTuple p = (WX.pointX p , WX.pointY p)

bounceVelocity :: (Int, Int) -> (Double, Double) -> Double -> (Int, Int) -> (Double, Double)
bounceVelocity (ballX, ballY) (vx, vy) radius (mouseX, mouseY) = (vx - 2*projX, vy - 2*projY) where
    dx = fromIntegral (mouseX - ballX)
    dy = fromIntegral (mouseY - ballY)
    dlen = sqrt (dx * dx + dy * dy)
    (dnormX, dnormY) = vecMult (dx, dy) (1/dlen)
    (drx, dry) = (dnormX * radius, dnormY * radius)
    (projX, projY) = vecMult (drx, dry) ((vx * drx + vy * dry) / (drx^2 + dry^2))
    
defaultSpeed = 500

normalizeSpeed (x, y) vel = result 
  where
    magnitude = sqrt (x*x + y*y)
    targetSpeed = defaultSpeed * vel
    result = if magnitude == 0
        then (targetSpeed, 0)
        else (x * targetSpeed / magnitude, y * targetSpeed / magnitude)

-- The game screen: takes signals for the velocity of the
-- ball and the current mouse position; outputs a picture
-- of the game and a game-over event.
pball :: SF (Double,WX.Point) (WXPicture,Event ())
pball = proc (vel,mpos) -> do
  rec xi <- integral -< xVel
      yi <- integral -< yVel
      let xpos = 30 + xi
      let ypos = 30 + yi
      let ballPoint = WX.point (round (xpos - 12.5)) (round (ypos - 12.5))
      let ballS = WX.rect ballPoint (WX.sz 25 25)
      let ballPicS = wxWithColor (color ballColor) $ wxPicFill $ wxellipse ballS
      let ballPos = WX.point (round (xpos - 0.5)) (round (ypos -0.5))
      let ballPosPic = wxWithColor WX.red $ wxellipse (WX.rect ballPos (WX.sz 1 1))
      xbounce <- edge -< ((xpos > 375) || (xpos < 45))
      ybounce <- edge -< ((ypos < 45) || (ypos > 375))
      mouseIntersect <- edge -< intersectsMouse ballPos 12.5 mpos
      ballColor <- accumHold Black -< mouseIntersect `tag` colorCycle
      let bounceEv = mapMerge (\_-> (negate xVel, yVel)) (\_-> (xVel, negate yVel)) (\_ _ -> (negate xVel, negate yVel)) xbounce ybounce
      let intersectEv = mouseIntersect `tag` (bounceVelocity (wxPointToTuple ballPos) (xVel, yVel) 12.5 (wxPointToTuple mpos))
      let evs = lMerge bounceEv intersectEv
      let sfEvs (x,y) = arr (\vel -> normalizeSpeed (x,y) vel)
      (xVel, yVel) <- drSwitch (arr (\x-> normalizeSpeed (defaultSpeed, defaultSpeed) x)) -< (vel, fmap sfEvs evs)

      let paddleS = paddle mpos
      let paddlePicS = wxWithColor WX.green $ wxPicFill $ wxellipse paddleS
      gameOver <- edge -< ypos > 450
      let gamePic = walls `wxPicOver` ballPosPic `wxPicOver` paddlePicS `wxPicOver` ballPicS `wxPicOver` bg
  returnA -< (gamePic,gameOver)

-- The game-over screen.
death :: SF a (WXPicture,Event b)
death = proc _ -> do
  returnA -< (deathPic,noEvent)
    where deathPic = wxwrite "Game Over!" (WX.Point 170 200)

-- The game GUI: wrapper around the game-on and
-- and game-over screens.
pbgame :: WXGUI (Double,Event ()) (Event ())
pbgame = wxHBox $ proc (vel,restart) -> do
  rec let next = (gameOver `tag` death) `merge` (restart `tag` pball)
      mpos <- wxmouse -< ()
      (gamePic,gameOver) <- wxBoxSF (drSwitch pball) -< ((vel,mpos),next)
  _ <- wxpicture (psize gameBox) -< ppic gamePic
  returnA -< gameOver

-- The game-control GUI: widgets for controlling
-- the speed of the ball and restarting the game.
pbcontrol :: WXGUI (Event ()) (Double,Event ())
pbcontrol = wxVBox $ proc gameOver -> do
  rec _ <- wxtext id -< (ttext ("Speed: " ++ (show vel))) 
      v <- wxslider Vert 1 10 (sselection 5) -< id
      let vel = (fromIntegral v / 10)
      stopped <- wxBoxSF (hold False)
        -< (playAgain `tag` False) `merge` (gameOver `tag` True)
      playAgain <- wxbutton (btext "Play Again") -< benabled stopped
  returnA -< (vel,playAgain)

-- The top-level GUI: puts it all together.
paddleBall :: WXGUI () ()
paddleBall = wxHBox $ proc _ -> do
  rec gameOver <- wxBox pbgame -< (vel,playAgain)
      (vel,playAgain) <- wxBox pbcontrol -< gameOver
  returnA -< ()

runScreen :: IO ()
runScreen = startGUI "PaddleBall" paddleBall