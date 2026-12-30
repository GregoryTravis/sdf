-- | infinity plays a new random shape every few seconds, fading between them.
module Infinity
( infinityShape
, playDuration
, transitionDuration ) where

import Color
import E
import Random

-- Seconds a shape is shown alone, and seconds spent fading into the next.
-- web/render.js has the same two numbers.
playDuration, transitionDuration :: Double
playDuration = 5.0
transitionDuration = 2.0

infinityShape :: IO Color
infinityShape = crecipes
