module GaleJump.Render
  ( renderWorldAnsi
  , renderEditorAnsi
  , renderHelpOverlay
  ) where

import GaleJump.Editor (EditorState (..), palette)
import GaleJump.Level (getTile)
import GaleJump.Types

renderWorldAnsi :: World -> Maybe Vec2 -> NetMetrics -> String
renderWorldAnsi w mGhost nm =
  let lvl = wLevel w
      p = wPlayer w
      px = round (vx (pPos p)) :: Int
      py = round (vy (pPos p)) :: Int
      gx = fmap (round . vx) mGhost :: Maybe Int
      gy = fmap (round . vy) mGhost :: Maybe Int
      cell x y
        | x == px && y == py = "\x1b[1;36m@\x1b[0m"
        | gx == Just x && gy == Just y = "\x1b[2;35m&\x1b[0m"
        | otherwise = styledTile (getTile lvl x y)
      row y = concat [cell x y | x <- [0 .. lvlWidth lvl - 1]]
      statusStr = case wStatus w of
        Playing   -> "PLAY"
        Cleared f -> "CLEARED in " ++ show f ++ "f"
      hud =
        "\x1b[1;37mGaleJump\x1b[0m | " ++ lvlName lvl
        ++ " | " ++ statusStr
        ++ " | Frame: " ++ show (wFrame w)
        ++ " | Coins: " ++ show (pCoins p)
        ++ " | Deaths: " ++ show (pDeaths p)
        ++ "\n"
        ++ "Coyote: " ++ showMs (pCoyoteTimer p)
        ++ " | JBuf: " ++ showMs (pJumpBuffer p)
        ++ " | Dash: " ++ (if pDashReady p then "READY" else "COOL")
        ++ " | RTT: " ++ show (round (nmRttMs nm) :: Int) ++ "ms"
        ++ " | Rollbacks: " ++ show (nmRollbacks nm)
      border = "+" ++ replicate (lvlWidth lvl) '-' ++ "+"
      body = unlines ["|" ++ row y ++ "|" | y <- [0 .. lvlHeight lvl - 1]]
   in unlines [hud, border] ++ body ++ border
        ++ "\nControls: a/d move, w/space jump, k dash, e editor, ? help, q quit"

renderEditorAnsi :: EditorState -> String
renderEditorAnsi es =
  let lvl = edLevel es
      (cx, cy) = edCursor es
      cell x y
        | x == cx && y == cy = "\x1b[1;33m[\x1b[0m"
        | otherwise          = styledTile (getTile lvl x y)
      row y = concat [cell x y | x <- [0 .. lvlWidth lvl - 1]]
      pal = unwords [show i ++ ":" ++ [tileToChar t] | (i, t) <- zip ([1 ..] :: [Int]) palette]
      header =
        "\x1b[1;33mGaleJump Level Editor\x1b[0m | " ++ lvlName lvl
        ++ (if edDirty es then " *" else "")
        ++ " | Brush: " ++ show (edBrush es)
        ++ " | Cursor: (" ++ show cx ++ "," ++ show cy ++ ")"
        ++ "\nPalette: " ++ pal
      border = "+" ++ replicate (lvlWidth lvl) '-' ++ "+"
      body = unlines ["|" ++ row y ++ "|" | y <- [0 .. lvlHeight lvl - 1]]
   in unlines [header, border] ++ body ++ border ++ "\n" ++ edStatus es

renderHelpOverlay :: String
renderHelpOverlay = unlines
  [ "+---------------------- GaleJump Help ----------------------+"
  , "|  a / d       Move left / right                            |"
  , "|  w / Space   Jump (with 115ms coyote-time & 125ms buffer) |"
  , "|  k           Air dash                                     |"
  , "|  r           Restart level from spawn                     |"
  , "|  e           Toggle integrated level editor               |"
  , "|  u / y       Undo / Redo (in editor)                      |"
  , "|  1..8        Select tile brush (in editor)                |"
  , "|  ?           Toggle this help overlay                     |"
  , "|  q           Quit                                         |"
  , "+-----------------------------------------------------------+"
  ]

styledTile :: Tile -> String
styledTile Air        = " "
styledTile Solid      = "\x1b[32m#\x1b[0m"
styledTile Spike      = "\x1b[1;31m^\x1b[0m"
styledTile Spring     = "\x1b[1;33mS\x1b[0m"
styledTile Checkpoint = "\x1b[1;34mC\x1b[0m"
styledTile Goal       = "\x1b[1;35mG\x1b[0m"
styledTile Coin       = "\x1b[33mo\x1b[0m"
styledTile Spawn      = "\x1b[36mP\x1b[0m"

showMs :: Double -> String
showMs s = show (round (s * 1000) :: Int) ++ "ms"
