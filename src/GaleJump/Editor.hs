module GaleJump.Editor
  ( EditorState (..)
  , initEditor
  , moveCursor
  , selectBrush
  , paintAtCursor
  , undoEdit
  , redoEdit
  , palette
  ) where

import GaleJump.Level (setTile)
import GaleJump.Types

palette :: [Tile]
palette = [Solid, Air, Spike, Spring, Coin, Checkpoint, Spawn, Goal]

data EditorState = EditorState
  { edLevel  :: !Level
  , edCursor :: !(Int, Int)
  , edBrush  :: !Tile
  , edUndo   :: ![Level]
  , edRedo   :: ![Level]
  , edDirty  :: !Bool
  , edStatus :: !String
  } deriving (Eq, Show)

initEditor :: Level -> EditorState
initEditor lvl = EditorState
  { edLevel  = lvl
  , edCursor = (2, max 1 (lvlHeight lvl - 4))
  , edBrush  = Solid
  , edUndo   = []
  , edRedo   = []
  , edDirty  = False
  , edStatus = "Editor ready — arrows/WASD move, 1-8 brush, Space paint, u/r undo/redo, s save"
  }

moveCursor :: Int -> Int -> EditorState -> EditorState
moveCursor dx dy es =
  let (cx, cy) = edCursor es
      lvl = edLevel es
      nx = max 0 (min (lvlWidth lvl - 1) (cx + dx))
      ny = max 0 (min (lvlHeight lvl - 1) (cy + dy))
   in es { edCursor = (nx, ny) }

selectBrush :: Tile -> EditorState -> EditorState
selectBrush t es = es { edBrush = t, edStatus = "Brush: " ++ show t }

paintAtCursor :: EditorState -> EditorState
paintAtCursor es =
  let (cx, cy) = edCursor es
      lvl' = setTile cx cy (edBrush es) (edLevel es)
   in if lvl' == edLevel es
        then es
        else es
          { edLevel  = lvl'
          , edUndo   = take 64 (edLevel es : edUndo es)
          , edRedo   = []
          , edDirty  = True
          , edStatus = "Painted " ++ show (edBrush es) ++ " at (" ++ show cx ++ "," ++ show cy ++ ")"
          }

undoEdit :: EditorState -> EditorState
undoEdit es = case edUndo es of
  []       -> es { edStatus = "Nothing to undo." }
  (p : ps) -> es
    { edLevel  = p
    , edUndo   = ps
    , edRedo   = edLevel es : edRedo es
    , edDirty  = True
    , edStatus = "Undid edit (" ++ show (length ps) ++ " left)."
    }

redoEdit :: EditorState -> EditorState
redoEdit es = case edRedo es of
  []       -> es { edStatus = "Nothing to redo." }
  (n : ns) -> es
    { edLevel  = n
    , edUndo   = edLevel es : edUndo es
    , edRedo   = ns
    , edDirty  = True
    , edStatus = "Redid edit (" ++ show (length ns) ++ " left)."
    }
