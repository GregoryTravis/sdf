module Main where

import Control.Concurrent (threadDelay)
import Control.Monad
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.IORef
import Data.List (elemIndex, isPrefixOf)
import Data.Maybe
import qualified Graphics.UI.GLFW as G
import System.Environment
import System.Exit
import System.IO

import GL (readPixels)
import Player
import Routes

usage :: String
usage = unlines
  [ "usage: sdf-app [route]"
  , ""
  , "routes: " ++ unwords names
  , "or a command such as winky"
  , ""
  , "left/right: previous/next route    space: new random version"
  , "i: infinity    f: full screen    escape: leave full screen, or quit" ]

-- infinity first, since it is the main attraction
names :: [String]
names = infinityName : map (display . fst) routes

-- The "/" route
display :: String -> String
display "" = "random"
display name = name

load :: String -> IO (Either String Player)
load name
  | name == infinityName = Right <$> playInfinity
  | otherwise = either (return . Left) (>>= playSingle) (lookupRoute (if name == "random" then "" else name))

main :: IO ()
main = do
  -- Finder used to pass a -psn argument
  args <- filter (not . ("-psn" `isPrefixOf`)) <$> getArgs
  case args of
    ["--test", dir] -> withWindow False (test dir)
    [name] | not ("-" `isPrefixOf` name) -> withWindow True (run name)
    [] -> withWindow True (run infinityName)
    _ -> putStr usage

withWindow :: Bool -> (G.Window -> IO ()) -> IO ()
withWindow visible action = do
  G.setErrorCallback (Just (\_ msg -> hPutStrLn stderr msg))
  ok <- G.init
  unless ok $ die "Could not start GLFW"
  mapM_ G.windowHint
    [ G.WindowHint'ContextVersionMajor 3, G.WindowHint'ContextVersionMinor 3
    , G.WindowHint'OpenGLProfile G.OpenGLProfile'Core, G.WindowHint'OpenGLForwardCompat True
    , G.WindowHint'Visible visible ]
  window <- G.createWindow 1024 768 "sdf" Nothing Nothing
  case window of
    Just w -> do
      G.makeContextCurrent window
      G.swapInterval 1
      action w
    _ -> die "Could not open a window"
  G.terminate

run :: String -> G.Window -> IO ()
run firstName window = do
  start <- load firstName
  first <- either (\e -> die (e ++ "\n\n" ++ usage)) return start
  current <- newIORef (firstName, first)
  windowed <- newIORef Nothing
  setTitle firstName
  let switch name = do
        result <- load name
        case result of
          Left err -> hPutStrLn stderr (name ++ ": " ++ err)
          Right player -> do
            readIORef current >>= playerStop . snd
            writeIORef current (name, player)
            setTitle name
      move d = do
        (name, _) <- readIORef current
        let i = fromMaybe 0 (elemIndex name names)
        switch (names !! ((i + d) `mod` length names))
      toggleFullscreen = do
        saved <- readIORef windowed
        case saved of
          Just (x, y, w, h) -> do
            G.setWindowed window w h x y
            writeIORef windowed Nothing
          Nothing -> do
            (x, y) <- G.getWindowPos window
            (w, h) <- G.getWindowSize window
            monitor <- G.getPrimaryMonitor
            forM_ monitor $ \m -> do
              mode <- G.getVideoMode m
              forM_ mode $ \v -> do
                G.setFullscreen window m v
                writeIORef windowed (Just (x, y, w, h))
        G.swapInterval 1
      onKey _ key _ G.KeyState'Pressed _ = case key of
        G.Key'Right -> move 1
        G.Key'Left -> move (-1)
        G.Key'Space -> readIORef current >>= switch . fst
        G.Key'I -> switch infinityName
        G.Key'F -> toggleFullscreen
        G.Key'Escape -> do
          full <- isJust <$> readIORef windowed
          if full then toggleFullscreen else G.setWindowShouldClose window True
        _ -> return ()
      onKey _ _ _ _ _ = return ()
      loop = do
        done <- G.windowShouldClose window
        unless done $ do
          hidden <- G.getWindowIconified window
          if hidden
            then threadDelay 100000
            else do
              now <- fromMaybe 0 <$> G.getTime
              size <- G.getFramebufferSize window
              (w, _) <- G.getWindowSize window
              (x, y) <- G.getCursorPos window
              let scale = fromIntegral (fst size) / fromIntegral (max 1 w)
              (_, player) <- readIORef current
              playerFrame player now size (x * scale, y * scale)
              G.swapBuffers window
          G.pollEvents
          loop
  G.setKeyCallback window (Just onKey)
  loop
  where setTitle name = G.setWindowTitle window ("sdf: " ++ name ++ "   (left/right: route, space: new, i: infinity, f: full screen)")

-- | Draw a frame of everything into picture files, and time infinity.
test :: FilePath -> G.Window -> IO ()
test dir window = do
  size <- G.getFramebufferSize window
  let (w, h) = size
      mouse = (fromIntegral w * 0.7, fromIntegral h * 0.4)
      save name = do
        pixels <- readPixels size
        B.writeFile (dir ++ "/" ++ name ++ ".pam") $
          BC.pack ("P7\nWIDTH " ++ show w ++ "\nHEIGHT " ++ show h ++ "\nDEPTH 4\nMAXVAL 255\nTUPLTYPE RGB_ALPHA\nENDHDR\n") <> pixels
  quick <- lookupEnv "QUICK"
  results <- forM (if isJust quick then [] else tail names ++ ["filaoa", "vlad", "hrLimonTwaist", "winky"]) $ \name -> do
    result <- load name
    case result of
      Left err -> False <$ putStrLn ("FAIL " ++ name ++ ": " ++ err)
      Right player -> do
        playerFrame player 0 size mouse
        playerFrame player 3 size mouse
        save name
        playerStop player
        return True
  player <- playInfinity
  start <- fromMaybe 0 <$> G.getTime
  times <- forM [0, 1 / 60 .. 23 :: Double] $ \t -> do
    t0 <- fromMaybe 0 <$> G.getTime
    threadDelay (max 0 (round ((start + t - t0) * 1e6)))
    t0 <- fromMaybe 0 <$> G.getTime
    playerFrame player t size mouse
    -- Reading a pixel waits for the drawing to finish
    _ <- readPixels (1, 1)
    t1 <- fromMaybe 0 <$> G.getTime
    when (any (\s -> abs (t - s) < 1 / 121) [3, 7, 10, 14, 17]) $ save ("infinity-" ++ show (round (t * 100) :: Int))
    return (t1 - t0, t)
  putStrLn $ "slowest infinity frames (seconds, at time): " ++ show (take 8 (reverse (sortPairs times)))
  putStrLn $ "average: " ++ show (sum (map fst times) / fromIntegral (length times))
  unless (and results) exitFailure
  where sortPairs = foldr insert []
        insert x [] = [x]
        insert x (y:ys) | x <= y = x : y : ys
                        | otherwise = y : insert x ys
