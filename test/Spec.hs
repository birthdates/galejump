module Main (main) where

import Control.Monad (unless)
import GaleJump.Editor
import GaleJump.Level
import GaleJump.Net
import GaleJump.Physics
import GaleJump.Types
import System.Exit (exitFailure)

assert :: String -> Bool -> IO ()
assert label cond =
  if cond
    then putStrLn ("  [PASS] " ++ label)
    else do
      putStrLn ("  [FAIL] " ++ label)
      exitFailure

main :: IO ()
main = do
  putStrLn "Running GaleJump test suite..."

  -- 1. Level parsing & serialization round-trip
  let lvl = defaultLevel
      ser = serializeLevel lvl
  case parseLevel ser of
    Left err -> assert ("level round-trip parse: " ++ err) False
    Right lvl2 -> do
      assert "level name preserved" (lvlName lvl == lvlName lvl2)
      assert "level dimensions preserved" (lvlWidth lvl == lvlWidth lvl2 && lvlHeight lvl == lvlHeight lvl2)
      assert "level tiles preserved" (lvlTiles lvl == lvlTiles lvl2)

  -- 2. Physics: coyote-time allows jumping right after leaving ledge
  let w0 = initWorld lvl
      pAir = (wPlayer w0) { pGrounded = False, pCoyoteTimer = 0.08 }
      wAir = w0 { wPlayer = pAir }
      wJump = stepWorld defaultPhysics (Input False False True False) wAir
  assert "coyote-time jump gives upward velocity" (vy (pVel (wPlayer wJump)) < -10.0)

  -- 3. Physics: jump buffer triggers jump upon landing
  let pBuf = (wPlayer w0) { pGrounded = False, pCoyoteTimer = 0.0, pJumpBuffer = 0.09 }
      pGroundedNoInput = pBuf { pGrounded = True }
      wBuf = stepWorld defaultPhysics neutralInput (w0 { wPlayer = pGroundedNoInput })
  assert "jump buffer fires on landing" (vy (pVel (wPlayer wBuf)) < -10.0)

  -- 4. Physics: dash grants burst horizontal velocity and consumes dash charge
  let pDash = (wPlayer w0) { pGrounded = False, pDashReady = True, pFacing = 1 }
      wDash = stepWorld defaultPhysics (Input False False False True) (w0 { wPlayer = pDash })
  assert "dash sets high horizontal velocity" (vx (pVel (wPlayer wDash)) > 15.0)
  assert "dash consumes charge in air" (not (pDashReady (wPlayer wDash)))

  -- 5. Editor: paint, undo, redo
  let ed0 = initEditor lvl
      ed1 = paintAtCursor (selectBrush Spike ed0)
      ed2 = undoEdit ed1
      ed3 = redoEdit ed2
  assert "editor paint marks dirty" (edDirty ed1)
  assert "editor undo restores previous level" (edLevel ed2 == edLevel ed0)
  assert "editor redo reapplies painted level" (edLevel ed3 == edLevel ed1)

  -- 6. Rollback networking: packet round-trip & deterministic rewind
  let pkt = NetPacket 42 "peer-1" (Input False True True False) (Vec2 5.25 10.5)
  case parsePacket (serializePacket pkt) of
    Left err   -> assert ("packet round-trip: " ++ err) False
    Right pkt2 -> assert "packet round-trip matches" (pkt == pkt2)

  let rb0 = initRollback defaultPhysics lvl
      rb1 = foldl (\r _ -> advanceRollback (Input False True False False) r) rb0 [1 .. 15 :: Int]
      rb2 = applyRemoteInput 10 (Input False True True False) rb1
  assert "rollback increments counter on mismatch" (nmRollbacks (rbMetrics rb2) == 1)
  assert "rollback records max rewind frames" (nmMaxRewind (rbMetrics rb2) == 5)
  unless (wFrame (rbCurrent rb2) == 15) $ assert "rollback preserves current frame" False
  putStrLn "  [PASS] rollback preserves current frame"

  putStrLn "All GaleJump tests passed!"
