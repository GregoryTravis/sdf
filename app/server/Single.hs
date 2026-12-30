module Single
( singleHandler ) where

import qualified Data.Map as M

import E
import Shader
import Template
import Util

singleHandler :: Color -> IO String
singleHandler color = do
  let shader = singleShader WebGL2 color
  msp shader
  generateExe "web/single.html" $ M.fromList [("SHADER_ASDF", shader)]
