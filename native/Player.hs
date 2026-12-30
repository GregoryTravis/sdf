-- | Plays an animation in whatever OpenGL context is current. The native
-- counterpart of web/render.js.
module Player
( Player(..)
, playSingle
, playInfinity ) where

import Control.Exception (evaluate)
import Data.IORef
import System.IO

import E
import GL
import Infinity
import Shader

data Player = Player
  { playerFrame :: Double -> (Int, Int) -> (Double, Double) -> IO ()
    -- ^ Draw, given the time in seconds, the size in pixels, and the mouse in
    -- pixels from the top left.
  , playerStop :: IO () }

playSingle :: Color -> IO (Either String Player)
playSingle color = do
  result <- newProgram (vertexShader DesktopGL) (singleShader DesktopGL color)
  start <- newIORef Nothing
  canvas <- newCanvas
  return $ player canvas start <$> result
  where
    player canvas start program = Player frame (deleteProgram program >> deleteCanvas canvas)
      where frame now size (mx, my) = do
              t0 <- maybe (writeIORef start (Just now) >> return now) return =<< readIORef start
              draw canvas program size 1 [("time", now - t0), ("mx", mx), ("my", my)]

-- | The next shape on its way to being ready. Each stage takes long enough to
-- notice, so they are done one at a time, some frames apart.
data Next
  = Generate
  | Compile String
  | Link (IO (Either String Program))
  | FirstDraw Program     -- The driver finishes compiling when it is first used
  | Ready Program

advance :: Canvas -> Next -> IO Next
advance canvas next = case next of
  Generate -> do
    shader <- singleShader DesktopGL <$> infinityShape
    Compile shader <$ evaluate (length shader)
  Compile shader -> Link <$> newProgramInSteps (vertexShader DesktopGL) shader
  Link link -> link >>= either (\err -> Generate <$ hPutStrLn stderr err) (return . FirstDraw)
  FirstDraw program -> Ready program <$ draw canvas program (16, 16) 0 []
  Ready _ -> return next

finish :: Canvas -> Next -> IO Program
finish _ (Ready program) = return program
finish canvas next = advance canvas next >>= finish canvas

-- | Fades from one shape to the next, forever.
data Step = Step { stepStart :: Double, stepOne :: Program, stepNext :: Next, stepFrames :: Int }

playInfinity :: IO Player
playInfinity = do
  canvas <- newCanvas
  first <- finish canvas Generate
  current <- newIORef Nothing
  let stepDuration = playDuration + transitionDuration
      frame now size _ = do
        step <- maybe (return (Step now first Generate 0)) (swapIfDue now) =<< readIORef current
        let t = now - stepStart step
            x = min 1 (max 0 ((t - playDuration) / transitionDuration))
            fading = x > 0
            frames = stepFrames step + 1
        next <- if fading then Ready <$> finish canvas (stepNext step)
                else if frames `mod` 20 == 0 then advance canvas (stepNext step)
                else return (stepNext step)
        draw canvas (stepOne step) size 1 [("time", t)]
        case next of
          Ready two | fading -> draw canvas two size (x * x * (3 - 2 * x)) [("time", t - stepDuration)]
          _ -> return ()
        writeIORef current (Just step { stepNext = next, stepFrames = frames })
      swapIfDue now step
        | late < stepDuration = return step
        | otherwise = do
            two <- finish canvas (stepNext step)
            deleteProgram (stepOne step)
            -- Normally exactly one step later; after a pause, start afresh.
            let start = if late < 2 * stepDuration then stepStart step + stepDuration else now
            return $ Step start two Generate 0
        where late = now - stepStart step
      stop = do
        step <- readIORef current
        case step of
          Nothing -> deleteProgram first
          Just s -> deleteProgram (stepOne s) >> finish canvas (stepNext s) >>= deleteProgram
        deleteCanvas canvas
  return $ Player frame stop
