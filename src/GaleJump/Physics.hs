module GaleJump.Physics
  ( stepWorld
  , stepPlayer
  , aabbOverlaps
  , approach
  ) where

import qualified Data.Map.Strict as Map
import GaleJump.Level (getTile)
import GaleJump.Types

approach :: Double -> Double -> Double -> Double
approach cur target maxDelta
  | cur < target = min target (cur + maxDelta)
  | cur > target = max target (cur - maxDelta)
  | otherwise    = target

aabbOverlaps :: Vec2 -> Double -> Double -> Int -> Int -> Bool
aabbOverlaps (Vec2 px py) w h tx ty =
  let x1 = fromIntegral tx
      y1 = fromIntegral ty
   in px < x1 + 1.0 && px + w > x1 && py < y1 + 1.0 && py + h > y1

stepWorld :: PhysicsConfig -> Input -> World -> World
stepWorld cfg inp w =
  case wStatus w of
    Cleared _ -> w
    Playing ->
      let (p', lvl', status') = stepPlayer cfg inp (wLevel w) (wFrame w + 1) (wPlayer w)
       in w
            { wLevel  = lvl'
            , wPlayer = p'
            , wFrame  = wFrame w + 1
            , wStatus = status'
            }

stepPlayer :: PhysicsConfig -> Input -> Level -> Int -> Player -> (Player, Level, GameStatus)
stepPlayer cfg inp lvl nextFrame p0 =
  let dt = cfgDt cfg
      dir = (if inRight inp then 1 else 0) - (if inLeft inp then 1 else 0) :: Int
      facing' = if dir /= 0 then dir else pFacing p0

      -- Update coyote time and jump buffer
      coyote' = if pGrounded p0 then cfgCoyoteTime cfg else max 0 (pCoyoteTimer p0 - dt)
      jbuf'   = if inJump inp then cfgJumpBuffer cfg else max 0 (pJumpBuffer p0 - dt)

      -- Dash handling
      (velDash, dashTimer', dashReady') =
        if inDash inp && pDashReady p0 && pDashTimer p0 <= 0
          then (Vec2 (fromIntegral facing' * cfgDashSpeed cfg) 0, cfgDashDuration cfg, False)
          else if pDashTimer p0 > 0
                 then (pVel p0, max 0 (pDashTimer p0 - dt), pDashReady p0)
                 else (pVel p0, 0, pDashReady p0 || pGrounded p0)

      -- Horizontal velocity
      vxTarget = fromIntegral dir * cfgMoveSpeed cfg
      accel = if pGrounded p0 then cfgAccelGround cfg else cfgAccelAir cfg
      vx1 =
        if dashTimer' > 0
          then vx velDash
          else if dir /= 0
                 then approach (vx velDash) vxTarget (accel * dt)
                 else approach (vx velDash) 0 (cfgFriction cfg * dt)

      -- Gravity and wall slide
      vyGrav =
        if dashTimer' > 0
          then 0
          else
            let maxF = if pWallDir p0 /= 0 && vy velDash > 0
                         then cfgWallSlideMax cfg
                         else cfgMaxFall cfg
             in min maxF (vy velDash + cfgGravity cfg * dt)

      -- Jump execution (coyote time + jump buffer + wall jump)
      canGroundJump = coyote' > 0
      canWallJump   = not canGroundJump && pWallDir p0 /= 0
      (vx2, vy2, coyote2, jbuf2)
        | jbuf' > 0 && canGroundJump =
            (vx1, negate (cfgJumpSpeed cfg), 0, 0)
        | jbuf' > 0 && canWallJump =
            (negate (fromIntegral (pWallDir p0)) * cfgMoveSpeed cfg * 1.1, negate (cfgJumpSpeed cfg * 0.94), 0, 0)
        | otherwise =
            (vx1, vyGrav, coyote', jbuf')

      -- Move and resolve collisions on X then Y
      (px1, vxFinal, wallDir') = moveX lvl (pPos p0) (pWidth p0) (pHeight p0) (vx2 * dt) vx2
      (py1, vyFinal, grounded') = moveY lvl (Vec2 px1 (vy (pPos p0))) (pWidth p0) (pHeight p0) (vy2 * dt) vy2

      pMoved = p0
        { pPos         = Vec2 px1 py1
        , pVel         = Vec2 vxFinal vyFinal
        , pGrounded    = grounded'
        , pWallDir     = wallDir'
        , pCoyoteTimer = if grounded' then cfgCoyoteTime cfg else coyote2
        , pJumpBuffer  = jbuf2
        , pDashTimer   = dashTimer'
        , pDashReady   = dashReady' || grounded'
        , pFacing      = facing'
        }

      -- Interact with non-solid tiles (coins, springs, spikes, checkpoints, goal)
   in resolveInteractions cfg nextFrame lvl pMoved

moveX :: Level -> Vec2 -> Double -> Double -> Double -> Double -> (Double, Double, Int)
moveX lvl (Vec2 px py) w h dx vxCur =
  let nx = px + dx
      y0 = floor py
      y1 = floor (py + h - 0.001)
      txLeft  = floor nx
      txRight = floor (nx + w - 0.001)
      hitLeft  = dx < 0 && any (\y -> isSolid (getTile lvl txLeft y)) [y0 .. y1]
      hitRight = dx > 0 && any (\y -> isSolid (getTile lvl txRight y)) [y0 .. y1]
   in if hitLeft
        then (fromIntegral (txLeft + 1), 0, -1)
        else if hitRight
               then (fromIntegral txRight - w, 0, 1)
               else (nx, vxCur, 0)

moveY :: Level -> Vec2 -> Double -> Double -> Double -> Double -> (Double, Double, Bool)
moveY lvl (Vec2 px py) w h dy vyCur =
  let ny = py + dy
      x0 = floor px
      x1 = floor (px + w - 0.001)
      tyTop = floor ny
      tyBot = floor (ny + h - 0.001)
      hitTop = dy < 0 && any (\x -> isSolid (getTile lvl x tyTop)) [x0 .. x1]
      hitBot = dy >= 0 && any (\x -> isSolid (getTile lvl x tyBot)) [x0 .. x1]
   in if hitBot
        then (fromIntegral tyBot - h, 0, True)
        else if hitTop
               then (fromIntegral (tyTop + 1), 0, False)
               else (ny, vyCur, False)

resolveInteractions :: PhysicsConfig -> Int -> Level -> Player -> (Player, Level, GameStatus)
resolveInteractions cfg nextFrame lvl p =
  let (Vec2 px py) = pPos p
      w = pWidth p
      h = pHeight p
      x0 = floor px
      x1 = floor (px + w - 0.001)
      y0 = floor py
      y1 = floor (py + h - 0.001)
      coords = [(x, y) | x <- [x0 .. x1], y <- [y0 .. y1]]
      tilesHere = [(c, getTile lvl (fst c) (snd c)) | c <- coords]
      fellOut = py > fromIntegral (lvlHeight lvl) + 1.5
      hitSpike = any (\(_, t) -> isHazard t) tilesHere
      hitSpring = any (\(_, t) -> t == Spring) tilesHere
      hitGoal = any (\(_, t) -> t == Goal) tilesHere
      coinsHere = [c | (c, Coin) <- tilesHere]
      checkpoints = [c | (c, Checkpoint) <- tilesHere]
   in if fellOut || hitSpike
        then
          ( (defaultPlayer (pSpawn p)) { pDeaths = pDeaths p + 1 }
          , lvl
          , Playing
          )
        else
          let lvlNoCoins =
                if null coinsHere
                  then lvl
                  else lvl { lvlTiles = foldr Map.delete (lvlTiles lvl) coinsHere }
              newSpawn = case checkpoints of
                ((cx, cy) : _) -> Vec2 (fromIntegral cx + 0.14) (fromIntegral cy + 0.12)
                []             -> pSpawn p
              p1 = p
                { pCoins = pCoins p + length coinsHere
                , pSpawn = newSpawn
                , pVel   = if hitSpring then Vec2 (vx (pVel p)) (negate (cfgSpringSpeed cfg)) else pVel p
                , pGrounded = if hitSpring then False else pGrounded p
                }
              status = if hitGoal then Cleared nextFrame else Playing
           in (p1, lvlNoCoins, status)
