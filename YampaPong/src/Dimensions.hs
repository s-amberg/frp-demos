module Dimensions(wallWidth, top, bottom, rightMax, leftMax, ballRadius) where
import GHC.Float

wallWidth :: Float
wallWidth = 400
wallHeight = 50

top :: Double
top = float2Double wallWidth/2 - 50
bottom = -top
rightMax = top
leftMax = bottom

ballRadius :: Int
ballRadius = 25

