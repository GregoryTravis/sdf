-- | Complete fragment shaders. These are the only copies of the GLSL that
-- surrounds the generated code.
module Shader
( Target(..)
, vertexShader
, singleShader
, infinityShader
, infinityTemplate ) where

import qualified Data.Text as T

import Color
import Compile
import E

data Target = WebGL2 | DesktopGL

header :: Target -> String
header WebGL2 = "#version 300 es\nprecision highp float;\n"
header DesktopGL = "#version 330 core\n"

vertexShader :: Target -> String
vertexShader target = header target ++ unlines
  [ "layout(location = 0) in vec4 position;"
  , "void main() { gl_Position = position; }" ]

-- The -1..1 square fills the shorter side of the window.
common :: String
common = unlines
  [ "uniform vec2 resolution;"
  , "out vec4 fragColor;"
  , "vec2 toUV(vec2 p) {"
  , "  return (2.0 * p - resolution) / min(resolution.x, resolution.y);"
  , "}" ]

singleShader :: Target -> Color -> String
singleShader target color = header target ++ common ++ unlines
  [ "uniform float time;"
  , "uniform float mx;"
  , "uniform float my;"
  , "void main() {"
  , "  vec2 uv = toUV(gl_FragCoord.xy);"
  , "  vec2 mouse = toUV(vec2(mx, my));"
  , compileSingle color
  , "  fragColor = topColor;"
  , "}" ]

-- | Blends two shapes. The times and the blend are computed by the caller, in
-- double precision, so that they stay accurate however long it has been running.
infinityTemplate :: Target -> String
infinityTemplate target = header target ++ common ++ unlines
  [ "uniform float oneTime;"
  , "uniform float twoTime;"
  , "uniform float blend;"
  , "FUNCTIONS_HERE"
  , "void main() {"
  , "  vec2 uv = toUV(gl_FragCoord.xy);"
  , "  fragColor = mix(one(uv, oneTime), two(uv, twoTime), blend);"
  , "}" ]

infinityShader :: Target -> String -> String -> String
infinityShader target one two =
  T.unpack $ T.replace (T.pack "FUNCTIONS_HERE") (T.pack functions) (T.pack $ infinityTemplate target)
  where functions = function "one" one ++ function "two" two
        function name body = "vec4 " ++ name ++ "(vec2 uv, float time) {\n" ++ body ++ "}\n"
