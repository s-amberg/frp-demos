module Types
  ( InputEvent
  , Row
  , Column
  , GameState(..)
  , GameStatus(..)
  , GameInput(..)
  , KeyPress(..)
  , MousePos(..)
  , Ball(..)
  , Dir(..)
  , GameModel(..)
  ) where

import qualified Graphics.Gloss.Interface.IO.Game as G

type InputEvent = G.Event
type Row = Int
type Column = Int

data GameStatus = InProgress | GameOver
  deriving (Eq, Show)

data Ball = Ball
  { pos :: (Double, Double)
  , vel :: (Double, Double)
  } deriving (Show)

data Dir = Left | Right
  deriving (Eq, Show)

data GameState = GameState
  { ball :: Ball
  , mpos :: (Double, Double)
  , score :: Int
  , status :: GameStatus
  , dir :: Dir
  } deriving (Show)

data GameModel = GameModel
  { state :: GameState
  , gameOverElapsed :: Double
  , velScale :: Int
  }

data MousePos = Point (Double, Double) | None
  deriving (Eq, Show)

data KeyPress = Enter | Space | Restart | Up | Down
  deriving (Eq, Show)

data GameInput = MousePos MousePos | KeyPress KeyPress
  deriving (Eq, Show)
