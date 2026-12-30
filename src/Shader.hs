-- | Complete fragment shaders. These are the only copies of the GLSL that
-- surrounds the generated code.
module Shader
( Target(..)
, vertexShader
, singleShader ) where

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
