module Main (main) where

import Control.Concurrent (threadDelay)
import Data.Char (digitToInt, isDigit)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import GaleJump.Editor
import GaleJump.Level
import GaleJump.Net
import GaleJump.Physics (stepWorld)
import GaleJump.Render
import GaleJump.Types
import System.Environment (getArgs)
import System.IO (BufferMode (NoBuffering), hFlush, hReady, hSetBuffering, hSetEcho, stdin, stdout)

data Mode
  = ModePlay
  | ModeEditor
  | ModeHelp
  deriving (Eq)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--version"] -> putStrLn "galejump 0.1.0.0"
    ["--help"]    -> printUsage
    ["-h"]        -> printUsage
    ["--bench"]   -> runBenchmark
    ["--demo"]    -> runDemo
    ["--editor"]  -> startApp ModeEditor defaultLevel "levels/skyline.gjl"
    ["--editor", path] -> loadOrFail path >>= \lvl -> startApp ModeEditor lvl path
    [path]        -> loadOrFail path >>= \lvl -> startApp ModePlay lvl path
    []            -> startApp ModePlay defaultLevel "levels/skyline.gjl"
    _             -> do
      putStrLn "Invalid arguments. Run with --help for usage."
      printUsage

printUsage :: IO ()
printUsage = putStrLn $ unlines
  [ "galejump 0.1.0.0 — Precision 2D platformer with rollback netcode & level editor"
  , ""
  , "Usage:"
  , "  galejump                  Launch interactive game (preloaded Skyline Sprint)"
  , "  galejump <level.gjl>      Launch game with a custom level file"
  , "  galejump --demo           Run scripted live demo with ghost peer & rollback metrics"
  , "  galejump --editor [file]  Launch integrated level editor"
  , "  galejump --bench          Run physics & rollback simulation benchmark"
  , "  galejump --version        Print version"
  , "  galejump --help           Show this help message"
  ]

loadOrFail :: FilePath -> IO Level
loadOrFail path = do
  res <- loadLevelFile path
  case res of
    Right lvl -> pure lvl
    Left err  -> do
      putStrLn ("Error: " ++ err)
      putStrLn "Falling back to built-in level 'Skyline Sprint'."
      pure defaultLevel

runDemo :: IO ()
runDemo = do
  let lvl = defaultLevel
      cfg = defaultPhysics
      rb0 = initRollback cfg lvl
      totalFrames = 220
  putStrLn "\x1b[2J\x1b[HStarting GaleJump live demo (rollback + ghost sync)..."
  let go f rb ghostW
        | f >= totalFrames = do
            let m = rbMetrics rb
            putStrLn $ "\nDemo complete! Frames: " ++ show f
              ++ " | Rollbacks: " ++ show (nmRollbacks m)
              ++ " | Max rewind: " ++ show (nmMaxRewind m) ++ "f"
              ++ " | Packets sent/recv: " ++ show (nmPacketsSent m) ++ "/" ++ show (nmPacketsRecv m)
        | otherwise = do
            let inp = demoInput f
                ghostInp = demoInput (max 0 (f - 4))
                rb1 = advanceRollback inp rb
                rb2 = if f > 12 && f `mod` 37 == 0
                        then applyRemoteInput (f - 5) (inp { inJump = True }) rb1
                        else rb1
                ghostW' = stepWorld cfg ghostInp ghostW
            putStr "\x1b[H"
            putStrLn (renderWorldAnsi (rbCurrent rb2) (Just (pPos (wPlayer ghostW'))) (rbMetrics rb2))
            hFlush stdout
            threadDelay 35000
            go (f + 1) rb2 ghostW'
  go 0 rb0 (initWorld lvl)

demoInput :: Int -> Input
demoInput f
  | f < 18    = Input False True False False
  | f < 26    = Input False True True False
  | f < 55    = Input False True False False
  | f < 64    = Input False True True False
  | f < 100   = Input False True False (f == 78)
  | f < 110   = Input False True True False
  | f < 150   = Input False True False False
  | otherwise = Input False True (f `mod` 25 == 0) False

runBenchmark :: IO ()
runBenchmark = do
  let cfg = defaultPhysics
      lvl = defaultLevel
      frames = 100000 :: Int
  putStrLn $ "Running GaleJump deterministic physics benchmark (" ++ show frames ++ " frames)..."
  t0 <- getCurrentTime
  let finalW = iterateN frames (stepWorld cfg (Input False True False False)) (initWorld lvl)
  _ <- pure $! wFrame finalW
  t1 <- getCurrentTime
  let elapsed = realToFrac (diffUTCTime t1 t0) :: Double
      fps = fromIntegral frames / max 0.000001 elapsed
  putStrLn $ "  Physics:  " ++ show frames ++ " frames in "
    ++ show (round (elapsed * 1000) :: Int) ++ " ms ("
    ++ show (round fps :: Int) ++ " frames/sec)"

  let rbFrames = 5000 :: Int
  t2 <- getCurrentTime
  let rbEnd = iterateN rbFrames (\rb ->
        let f = wFrame (rbCurrent rb)
            r1 = advanceRollback (Input False True (f `mod` 15 == 0) False) rb
         in if f > 10 && f `mod` 50 == 0
              then applyRemoteInput (f - 6) (Input False True True False) r1
              else r1) (initRollback cfg lvl)
  _ <- pure $! nmRollbacks (rbMetrics rbEnd)
  t3 <- getCurrentTime
  let rbElapsed = realToFrac (diffUTCTime t3 t2) :: Double
      rbFps = fromIntegral rbFrames / max 0.000001 rbElapsed
  putStrLn $ "  Rollback: " ++ show rbFrames ++ " frames (" ++ show (nmRollbacks (rbMetrics rbEnd))
    ++ " rollbacks) in " ++ show (round (rbElapsed * 1000) :: Int) ++ " ms ("
    ++ show (round rbFps :: Int) ++ " frames/sec)"

iterateN :: Int -> (a -> a) -> a -> a
iterateN 0 _ x = x
iterateN n f x = let x' = f x in x' `seq` iterateN (n - 1) f x'

startApp :: Mode -> Level -> FilePath -> IO ()
startApp initMode lvl savePath = do
  hSetBuffering stdin NoBuffering
  hSetEcho stdin False
  hSetBuffering stdout NoBuffering
  putStr "\x1b[2J\x1b[H"
  loop initMode (initRollback defaultPhysics lvl) (initEditor lvl) savePath
  hSetEcho stdin True

loop :: Mode -> RollbackState -> EditorState -> FilePath -> IO ()
loop mode rb es path = do
  putStr "\x1b[H"
  case mode of
    ModePlay   -> putStrLn (renderWorldAnsi (rbCurrent rb) Nothing (rbMetrics rb))
    ModeEditor -> putStrLn (renderEditorAnsi es)
    ModeHelp   -> putStrLn renderHelpOverlay
  hFlush stdout
  ready <- hReady stdin
  if not ready
    then do
      threadDelay 16000
      let rb' = if mode == ModePlay then advanceRollback neutralInput rb else rb
      loop mode rb' es path
    else do
      ch <- getChar
      case ch of
        'q' -> putStrLn "\nThanks for playing GaleJump!"
        '?' -> loop (if mode == ModeHelp then ModePlay else ModeHelp) rb es path
        'e' ->
          let nextMode = if mode == ModeEditor then ModePlay else ModeEditor
              rb' = if mode == ModeEditor then initRollback defaultPhysics (edLevel es) else rb
           in loop nextMode rb' es path
        _ -> case mode of
          ModeHelp -> loop ModePlay rb es path
          ModePlay ->
            let inp = case ch of
                  'a' -> Input True False False False
                  'd' -> Input False True False False
                  'w' -> Input False False True False
                  ' ' -> Input False False True False
                  'k' -> Input False False False True
                  _   -> neutralInput
                rb' = if ch == 'r'
                        then initRollback defaultPhysics (wLevel (rbCurrent rb))
                        else advanceRollback inp rb
             in loop ModePlay rb' es path
          ModeEditor -> handleEditorKey ch rb es path

handleEditorKey :: Char -> RollbackState -> EditorState -> FilePath -> IO ()
handleEditorKey ch rb es path = case ch of
  'w' -> loop ModeEditor rb (moveCursor 0 (-1) es) path
  's' -> do
    res <- saveLevelFile path (edLevel es)
    let es' = case res of
          Right () -> es { edDirty = False, edStatus = "Saved to " ++ path }
          Left err -> es { edStatus = "Save failed: " ++ err }
    loop ModeEditor rb es' path
  'a' -> loop ModeEditor rb (moveCursor (-1) 0 es) path
  'd' -> loop ModeEditor rb (moveCursor 1 0 es) path
  'j' -> loop ModeEditor rb (moveCursor 0 1 es) path
  ' ' -> loop ModeEditor rb (paintAtCursor es) path
  'u' -> loop ModeEditor rb (undoEdit es) path
  'y' -> loop ModeEditor rb (redoEdit es) path
  c | isDigit c ->
        let idx = digitToInt c - 1
            es' = if idx >= 0 && idx < length palette
                    then selectBrush (palette !! idx) es
                    else es
         in loop ModeEditor rb es' path
  _ -> loop ModeEditor rb es path
