module GaleJump.Types
  ( Tile (..)
  , tileToChar
  , charToTile
  , isSolid
  , isHazard
  , Input (..)
  , neutralInput
  , Vec2 (..)
  , Player (..)
  , defaultPlayer
  , PhysicsConfig (..)
  , defaultPhysics
  , Level (..)
  , GameStatus (..)
  , World (..)
  , initWorld
  , NetPacket (..)
  , NetMetrics (..)
  ) where

import Data.Map.Strict (Map)

data Tile
  = Air
  | Solid
  | Spike
  | Spring
  | Checkpoint
  | Goal
  | Coin
  | Spawn
  deriving (Eq, Ord, Show, Read)

tileToChar :: Tile -> Char
tileToChar Air        = '.'
tileToChar Solid      = '#'
tileToChar Spike      = '^'
tileToChar Spring     = 'S'
tileToChar Checkpoint = 'C'
tileToChar Goal       = 'G'
tileToChar Coin       = 'o'
tileToChar Spawn      = 'P'

charToTile :: Char -> Either String Tile
charToTile '.' = Right Air
charToTile ' ' = Right Air
charToTile '#' = Right Solid
charToTile '^' = Right Spike
charToTile 'S' = Right Spring
charToTile 'C' = Right Checkpoint
charToTile 'G' = Right Goal
charToTile 'o' = Right Coin
charToTile 'P' = Right Spawn
charToTile c   = Left ("Unknown tile character: '" ++ [c] ++ "'")

isSolid :: Tile -> Bool
isSolid Solid = True
isSolid _     = False

isHazard :: Tile -> Bool
isHazard Spike = True
isHazard _     = False

data Input = Input
  { inLeft  :: !Bool
  , inRight :: !Bool
  , inJump  :: !Bool
  , inDash  :: !Bool
  } deriving (Eq, Show, Read)

neutralInput :: Input
neutralInput = Input False False False False

data Vec2 = Vec2
  { vx :: !Double
  , vy :: !Double
  } deriving (Eq, Show, Read)

data Player = Player
  { pPos         :: !Vec2
  , pVel         :: !Vec2
  , pWidth       :: !Double
  , pHeight      :: !Double
  , pGrounded    :: !Bool
  , pWallDir     :: !Int     -- -1 left wall, 0 none, +1 right wall
  , pCoyoteTimer :: !Double  -- seconds left to still jump after leaving ledge
  , pJumpBuffer  :: !Double  -- seconds left for a buffered jump press
  , pDashTimer   :: !Double  -- remaining dash duration
  , pDashReady   :: !Bool
  , pFacing      :: !Int     -- -1 left, +1 right
  , pDeaths      :: !Int
  , pCoins       :: !Int
  , pSpawn       :: !Vec2
  } deriving (Eq, Show, Read)

defaultPlayer :: Vec2 -> Player
defaultPlayer spawn = Player
  { pPos         = spawn
  , pVel         = Vec2 0 0
  , pWidth       = 0.72
  , pHeight      = 0.88
  , pGrounded    = False
  , pWallDir     = 0
  , pCoyoteTimer = 0
  , pJumpBuffer  = 0
  , pDashTimer   = 0
  , pDashReady   = True
  , pFacing      = 1
  , pDeaths      = 0
  , pCoins       = 0
  , pSpawn       = spawn
  }

data PhysicsConfig = PhysicsConfig
  { cfgDt            :: !Double  -- fixed timestep (1/60s)
  , cfgGravity       :: !Double  -- cells / s^2
  , cfgMaxFall       :: !Double  -- terminal velocity
  , cfgWallSlideMax  :: !Double
  , cfgMoveSpeed     :: !Double
  , cfgAccelGround   :: !Double
  , cfgAccelAir      :: !Double
  , cfgFriction      :: !Double
  , cfgJumpSpeed     :: !Double
  , cfgSpringSpeed   :: !Double
  , cfgDashSpeed     :: !Double
  , cfgDashDuration  :: !Double
  , cfgCoyoteTime    :: !Double  -- seconds
  , cfgJumpBuffer    :: !Double  -- seconds
  } deriving (Eq, Show, Read)

defaultPhysics :: PhysicsConfig
defaultPhysics = PhysicsConfig
  { cfgDt           = 1.0 / 60.0
  , cfgGravity      = 38.0
  , cfgMaxFall      = 22.0
  , cfgWallSlideMax = 5.5
  , cfgMoveSpeed    = 9.5
  , cfgAccelGround  = 70.0
  , cfgAccelAir     = 42.0
  , cfgFriction     = 58.0
  , cfgJumpSpeed    = 15.2
  , cfgSpringSpeed  = 21.5
  , cfgDashSpeed    = 18.0
  , cfgDashDuration = 0.14
  , cfgCoyoteTime   = 0.115  -- ~7 frames at 60Hz
  , cfgJumpBuffer   = 0.125  -- ~7.5 frames at 60Hz
  }

data Level = Level
  { lvlName   :: !String
  , lvlAuthor :: !String
  , lvlWidth  :: !Int
  , lvlHeight :: !Int
  , lvlTiles  :: !(Map (Int, Int) Tile)
  , lvlSpawn  :: !Vec2
  } deriving (Eq, Show, Read)

data GameStatus
  = Playing
  | Cleared !Int
  deriving (Eq, Show, Read)

data World = World
  { wLevel  :: !Level
  , wPlayer :: !Player
  , wFrame  :: !Int
  , wStatus :: !GameStatus
  } deriving (Eq, Show, Read)

initWorld :: Level -> World
initWorld lvl = World
  { wLevel  = lvl
  , wPlayer = defaultPlayer (lvlSpawn lvl)
  , wFrame  = 0
  , wStatus = Playing
  }

data NetPacket = NetPacket
  { pktFrame :: !Int
  , pktPeer  :: !String
  , pktInput :: !Input
  , pktPos   :: !Vec2
  } deriving (Eq, Show, Read)

data NetMetrics = NetMetrics
  { nmRttMs        :: !Double
  , nmRollbacks    :: !Int
  , nmPacketsSent  :: !Int
  , nmPacketsRecv  :: !Int
  , nmDropped      :: !Int
  , nmMaxRewind    :: !Int
  } deriving (Eq, Show, Read)
