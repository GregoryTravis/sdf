{-# LANGUAGE ForeignFunctionInterface #-}

-- | infinity, callable from SdfView.m, which must make its OpenGL context
-- current before each call.
module Saver where

import Foreign.C.Types
import Foreign.StablePtr

import Player

foreign export ccall sdf_start :: IO (StablePtr Player)
foreign export ccall sdf_frame :: StablePtr Player -> CDouble -> CInt -> CInt -> IO ()
foreign export ccall sdf_stop :: StablePtr Player -> IO ()

sdf_start :: IO (StablePtr Player)
sdf_start = playInfinity >>= newStablePtr

sdf_frame :: StablePtr Player -> CDouble -> CInt -> CInt -> IO ()
sdf_frame ptr now w h = do
  player <- deRefStablePtr ptr
  playerFrame player (realToFrac now) (fromIntegral w, fromIntegral h) (0, 0)

sdf_stop :: StablePtr Player -> IO ()
sdf_stop ptr = do
  deRefStablePtr ptr >>= playerStop
  freeStablePtr ptr
