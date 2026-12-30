-- | Every animation, by name. All front ends (server, standalone, Android)
-- take their routes from here.
module Routes
( routes
, lookupRoute
, infinityName ) where

import Data.List.Split (splitOn)

import Color
import Commander
import E
import Interactive
import Random
import Seq
import Transform

-- Not in `routes`, since it is a sequence of shaders and not a single one.
infinityName :: String
infinityName = "infinity"

stdColorer :: Shape -> IO Color
stdColorer = return . smooth white black . evalShape

-- The first one, with the empty name, is the server's "/".
routes :: [(String, IO Color)]
routes =
  [ ("", crecipes)
  , ("seq-seqSpiral", stdColorer seqSpiral)
  , ("seq-seqTwoSteps", stdColorer seqTwoSteps)
  , ("legg", legg)
  , ("c", aCircle)
  , ("lcd", lcd)
  , ("dropshadow", dropshadow)
  , ("chunky", chunky)
  , ("bubbles", bubbles)
  , ("filaoa", filaoaBub)
  , ("tapTest", tapTest)
  , ("debug", debug)
  , ("artifact", artifactBub)
  , ("graph", graph)
  , ("flowerBand", flowerBand)
  , ("bspTest", bspTest)
  , ("bspColorTest", bspColorTest)
  , ("potd", potdC)
  , ("potd4", potd4)
  , ("newpotd", newpotdC)
  , ("modgriddy", modgriddy)
  , ("gradgriddy", gradgriddy)
  , ("comp0", comp0)
  , ("compMesmer", compMesmer)
  , ("nutsoRainbow", nutsoRainbow 0.2)
  , ("rainbowy", rainbowy)
  , ("cs", someCircles)
  , ("m", mouseCircleE)
  , ("i", interpo1)
  , ("ip", interpoPile)
  , ("rr", realRandom)
  , ("rro", realRandomOsc)
  , ("rrp", realRandomPile)
  , ("outline", anOutlineE)
  , ("ocr", outlinecrecipes)
  ]

-- | A named route, or failing that a '+'-separated command such as "winky".
-- Left is an explanation of why there is no such thing.
lookupRoute :: String -> Either String (IO Color)
lookupRoute name =
  case lookup name routes of
    Just gen -> Right gen
    Nothing -> case appl randomCommander (splitOn "+" name) of
      Result (Just gen) _ -> Right gen
      result -> Left (formatLog result)
