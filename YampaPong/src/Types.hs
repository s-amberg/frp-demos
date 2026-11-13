module Types ( InputEvent
             , Row
             , Column
             , GameState(..)
             , GameStatus(..)
             , GameInput()
             , GameInputType(..)
             , KeyPress(..)
             , MousePos(..)
             , Ball(..)
             , Dir(..)
             ) where

import FRP.Yampa (Event)
import qualified Graphics.Gloss.Interface.IO.Game as G

-- | A usefule type synonym for Gloss event values, to avoid confusion
-- between Gloss and Yampa.
type InputEvent = G.Event

type Row = Int
type Column = Int

data GameStatus = InProgress
                | GameOver
                deriving (Eq, Show)

data Ball = Ball {
    pos :: (Double, Double),
    vel :: (Double, Double)
} deriving (Show)

data Dir = Left|Right deriving(Show, Eq)

data GameState = GameState {  ball :: Ball
                            , mpos :: (Double, Double)
                            , score :: Int
                            , status :: GameStatus
                            , dir :: Dir
                            } deriving (Show)

-- type Point = (Float, Float) 
data MousePos =  Point (Double, Double)  | None deriving (Show)
data KeyPress = Enter | Space

data GameInputType = MousePos MousePos | KeyPress KeyPress

type GameInput = Event GameInputType