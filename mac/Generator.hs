-- | Prints the fragment shader of the next shape for infinity. SdfView.m runs it.
module Main where

import Infinity
import Shader

main :: IO ()
main = infinityShape >>= putStr . singleShader DesktopGL
