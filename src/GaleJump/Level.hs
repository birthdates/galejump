module GaleJump.Level
  ( getTile
  , setTile
  , parseLevel
  , serializeLevel
  , loadLevelFile
  , saveLevelFile
  , builtinLevels
  , defaultLevel
  ) where

import Control.Exception (IOException, try)
import Data.List (intercalate)
import qualified Data.Map.Strict as Map
import GaleJump.Types

getTile :: Level -> Int -> Int -> Tile
getTile lvl x y
  | x < 0 || y < 0 || x >= lvlWidth lvl || y >= lvlHeight lvl =
      if y >= lvlHeight lvl then Air else Solid
  | otherwise = Map.findWithDefault Air (x, y) (lvlTiles lvl)

setTile :: Int -> Int -> Tile -> Level -> Level
setTile x y t lvl
  | x < 0 || y < 0 || x >= lvlWidth lvl || y >= lvlHeight lvl = lvl
  | t == Air = lvl { lvlTiles = Map.delete (x, y) (lvlTiles lvl) }
  | t == Spawn = lvl
      { lvlTiles = Map.insert (x, y) Spawn (Map.filter (/= Spawn) (lvlTiles lvl))
      , lvlSpawn = Vec2 (fromIntegral x + 0.14) (fromIntegral y + 0.12)
      }
  | otherwise = lvl { lvlTiles = Map.insert (x, y) t (lvlTiles lvl) }

parseLevel :: String -> Either String Level
parseLevel raw =
  let ls = filter (not . null) (lines (filter (/= '\r') raw))
      (meta, grid) = span isMeta ls
      name = lookupMeta "name" "Untitled" meta
      author = lookupMeta "author" "anonymous" meta
   in if null grid
        then Left "Level file has no tile grid rows."
        else
          let h = length grid
              w = maximum (map length grid)
              pad r = r ++ replicate (w - length r) '.'
              rows = zip [0 ..] (map pad grid)
              parseRow (y, row) =
                traverse (\(x, ch) -> fmap (\t -> ((x, y), t)) (charToTile ch)) (zip [0 ..] row)
           in do
                parsedRows <- traverse parseRow rows
                let entries = concat parsedRows
                    nonAir = Map.fromList [((x, y), t) | ((x, y), t) <- entries, t /= Air]
                    spawns = [(x, y) | ((x, y), Spawn) <- entries]
                    spawnVec = case spawns of
                      ((sx, sy) : _) -> Vec2 (fromIntegral sx + 0.14) (fromIntegral sy + 0.12)
                      []             -> Vec2 2.14 (fromIntegral (max 1 (h - 3)) + 0.12)
                 in Right Level
                      { lvlName   = name
                      , lvlAuthor = author
                      , lvlWidth  = w
                      , lvlHeight = h
                      , lvlTiles  = nonAir
                      , lvlSpawn  = spawnVec
                      }
  where
    isMeta s = take 1 s == "@"
    lookupMeta key def ms =
      let prefix = "@" ++ key ++ ":"
       in case [drop (length prefix) m | m <- ms, take (length prefix) m == prefix] of
            (v : _) -> trim v
            []      -> def
    trim = reverse . dropWhile (== ' ') . reverse . dropWhile (== ' ')

serializeLevel :: Level -> String
serializeLevel lvl =
  let header =
        [ "@name: " ++ lvlName lvl
        , "@author: " ++ lvlAuthor lvl
        ]
      row y = [tileToChar (getTile lvl x y) | x <- [0 .. lvlWidth lvl - 1]]
      rows = [row y | y <- [0 .. lvlHeight lvl - 1]]
   in intercalate "\n" (header ++ rows) ++ "\n"

loadLevelFile :: FilePath -> IO (Either String Level)
loadLevelFile path = do
  res <- try (readFile path) :: IO (Either IOException String)
  pure $ case res of
    Left err  -> Left ("Could not read level '" ++ path ++ "': " ++ show err)
    Right txt -> parseLevel txt

saveLevelFile :: FilePath -> Level -> IO (Either String ())
saveLevelFile path lvl = do
  res <- try (writeFile path (serializeLevel lvl)) :: IO (Either IOException ())
  pure $ case res of
    Left err -> Left ("Could not save level '" ++ path ++ "': " ++ show err)
    Right () -> Right ()

defaultLevel :: Level
defaultLevel =
  case builtinLevels of
    (l : _) -> l
    []      -> error "builtinLevels cannot be empty"

builtinLevels :: [Level]
builtinLevels =
  [ mustParse skylineRaw
  , mustParse chasmRaw
  ]
  where
    mustParse s = case parseLevel s of
      Right l  -> l
      Left err -> error ("Invalid built-in level: " ++ err)

skylineRaw :: String
skylineRaw = unlines
  [ "@name: Skyline Sprint"
  , "@author: birthdates"
  , "........................................"
  , "........................................"
  , "..................................o...G."
  , "..................................#####."
  , ".............................o.........."
  , "...........................####........."
  , ".....................o..C..............."
  , "..................######................"
  , ".............o.........................."
  , "..........#####........................."
  , "..P...o................................."
  , "######..S...^^^....###...^^^....S......."
  , "######.###..###....###...###...###...###"
  , "########################################"
  ]

chasmRaw :: String
chasmRaw = unlines
  [ "@name: Coyote Chasm"
  , "@author: birthdates"
  , "........................................"
  , ".....................................G.."
  , "...................................#####"
  , "..............................o........."
  , "...........................####........."
  , ".....................o..S..............."
  , "..................#####.###............."
  , "............o..........................."
  , ".........#####.........................."
  , "..P..o.................................."
  , "#######....^^^.....###.....^^^...C..####"
  , "#######..#######...###...###############"
  , "########################################"
  ]
