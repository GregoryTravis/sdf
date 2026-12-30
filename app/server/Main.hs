module Main where

import Server
import Util

main :: IO ()
main = do
  noBuffering
  runServer
