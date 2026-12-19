module GaleJump.Net
  ( RollbackState (..)
  , initRollback
  , applyRemoteInput
  , advanceRollback
  , replayRollback
  , serializePacket
  , parsePacket
  ) where

import Data.List (intercalate)
import qualified Data.Map.Strict as Map
import GaleJump.Physics (stepWorld)
import GaleJump.Types

data RollbackState = RollbackState
  { rbConfig       :: !PhysicsConfig
  , rbSnapshots    :: !(Map.Map Int World)
  , rbLocalInputs  :: !(Map.Map Int Input)
  , rbRemoteInputs :: !(Map.Map Int Input)
  , rbCurrent      :: !World
  , rbMetrics      :: !NetMetrics
  } deriving (Eq, Show)

initRollback :: PhysicsConfig -> Level -> RollbackState
initRollback cfg lvl =
  let w0 = initWorld lvl
   in RollbackState
        { rbConfig       = cfg
        , rbSnapshots    = Map.singleton 0 w0
        , rbLocalInputs  = Map.empty
        , rbRemoteInputs = Map.empty
        , rbCurrent      = w0
        , rbMetrics      = NetMetrics 24.0 0 0 0 0 0
        }

-- | Advance local simulation by one deterministic fixed-timestep frame.
advanceRollback :: Input -> RollbackState -> RollbackState
advanceRollback inp rb =
  let f = wFrame (rbCurrent rb)
      w' = stepWorld (rbConfig rb) inp (rbCurrent rb)
      snaps = pruneOld (f + 1) (Map.insert (f + 1) w' (rbSnapshots rb))
      locals = pruneOld (f + 1) (Map.insert f inp (rbLocalInputs rb))
      m = rbMetrics rb
   in rb
        { rbSnapshots   = snaps
        , rbLocalInputs = locals
        , rbCurrent     = w'
        , rbMetrics     = m { nmPacketsSent = nmPacketsSent m + 1 }
        }

-- | Apply a late-arriving remote input for frame `targetFrame`.
-- If it differs from what was predicted, rewind to the snapshot at `targetFrame`
-- and deterministically re-simulate forward to the current frame.
applyRemoteInput :: Int -> Input -> RollbackState -> RollbackState
applyRemoteInput targetFrame remoteInp rb =
  let curFrame = wFrame (rbCurrent rb)
      m0 = rbMetrics rb
      prevPredicted = Map.findWithDefault neutralInput targetFrame (rbLocalInputs rb)
      m1 = m0 { nmPacketsRecv = nmPacketsRecv m0 + 1 }
   in if targetFrame >= curFrame || prevPredicted == remoteInp
        then rb { rbRemoteInputs = Map.insert targetFrame remoteInp (rbRemoteInputs rb), rbMetrics = m1 }
        else
          case Map.lookup targetFrame (rbSnapshots rb) of
            Nothing -> rb { rbMetrics = m1 { nmDropped = nmDropped m1 + 1 } }
            Just snap ->
              let replayed = replayRollback (rbConfig rb) targetFrame curFrame snap remoteInp (rbLocalInputs rb)
                  rewind = curFrame - targetFrame
               in rb
                    { rbCurrent      = replayed
                    , rbRemoteInputs = Map.insert targetFrame remoteInp (rbRemoteInputs rb)
                    , rbMetrics      = m1
                        { nmRollbacks = nmRollbacks m1 + 1
                        , nmMaxRewind = max (nmMaxRewind m1) rewind
                        }
                    }

replayRollback :: PhysicsConfig -> Int -> Int -> World -> Input -> Map.Map Int Input -> World
replayRollback cfg startFrame endFrame snap overrideInp inputs =
  let go f w
        | f >= endFrame = w
        | otherwise =
            let inp = if f == startFrame
                        then overrideInp
                        else Map.findWithDefault neutralInput f inputs
             in go (f + 1) (stepWorld cfg inp w)
   in go startFrame snap

pruneOld :: Int -> Map.Map Int a -> Map.Map Int a
pruneOld curFrame = Map.filterWithKey (\k _ -> k >= curFrame - 120)

serializePacket :: NetPacket -> String
serializePacket p =
  let i = pktInput p
      v = pktPos p
   in intercalate ","
        [ show (pktFrame p)
        , pktPeer p
        , boolBit (inLeft i)
        , boolBit (inRight i)
        , boolBit (inJump i)
        , boolBit (inDash i)
        , show (vx v)
        , show (vy v)
        ]
  where
    boolBit True  = "1"
    boolBit False = "0"

parsePacket :: String -> Either String NetPacket
parsePacket s =
  case splitComma s of
    [fS, peer, lS, rS, jS, dS, xS, yS] -> do
      f <- readE "frame" fS
      px <- readE "posX" xS
      py <- readE "posY" yS
      pure NetPacket
        { pktFrame = f
        , pktPeer  = peer
        , pktInput = Input (lS == "1") (rS == "1") (jS == "1") (dS == "1")
        , pktPos   = Vec2 px py
        }
    _ -> Left ("Malformed packet: expected 8 comma-separated fields, got: " ++ s)
  where
    readE label str = case reads str of
      [(v, "")] -> Right v
      _         -> Left ("Invalid " ++ label ++ ": " ++ str)
    splitComma [] = [""]
    splitComma (',' : xs) = "" : splitComma xs
    splitComma (c : xs) = case splitComma xs of
      (h : t) -> (c : h) : t
      []      -> [[c]]
