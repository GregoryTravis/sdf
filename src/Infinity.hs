module Infinity
( getShapeFunction
, playDuration
, transitionDuration ) where

import Compile
import Random

-- Seconds a shape is shown alone, and seconds spent blending into the next.
-- web/render.js has the same two numbers.
playDuration, transitionDuration :: Double
playDuration = 5.0
transitionDuration = 2.0

-- | The body of a GLSL function returning the color of a random shape.
getShapeFunction :: IO String
getShapeFunction = compileFunction <$> crecipes
