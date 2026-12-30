{-# LANGUAGE ForeignFunctionInterface #-}

-- | The handful of OpenGL calls needed to fill a window with a fragment shader.
module GL
( Program
, newProgram
, newProgramInSteps
, deleteProgram
, Canvas
, newCanvas
, deleteCanvas
, draw
, readPixels ) where

import Control.Monad
import qualified Data.ByteString.Internal as B
import Data.Word
import Foreign
import Foreign.C.String
import Foreign.C.Types

type GLenum = CUInt
type GLuint = CUInt
type GLint = CInt

foreign import ccall unsafe "glCreateShader" glCreateShader :: GLenum -> IO GLuint
foreign import ccall unsafe "glShaderSource" glShaderSource :: GLuint -> GLint -> Ptr CString -> Ptr GLint -> IO ()
foreign import ccall unsafe "glCompileShader" glCompileShader :: GLuint -> IO ()
foreign import ccall unsafe "glDeleteShader" glDeleteShader :: GLuint -> IO ()
foreign import ccall unsafe "glGetShaderiv" glGetShaderiv :: GLuint -> GLenum -> Ptr GLint -> IO ()
foreign import ccall unsafe "glGetShaderInfoLog" glGetShaderInfoLog :: GLuint -> GLint -> Ptr GLint -> CString -> IO ()
foreign import ccall unsafe "glCreateProgram" glCreateProgram :: IO GLuint
foreign import ccall unsafe "glAttachShader" glAttachShader :: GLuint -> GLuint -> IO ()
foreign import ccall unsafe "glLinkProgram" glLinkProgram :: GLuint -> IO ()
foreign import ccall unsafe "glGetProgramiv" glGetProgramiv :: GLuint -> GLenum -> Ptr GLint -> IO ()
foreign import ccall unsafe "glGetProgramInfoLog" glGetProgramInfoLog :: GLuint -> GLint -> Ptr GLint -> CString -> IO ()
foreign import ccall unsafe "glDeleteProgram" glDeleteProgram :: GLuint -> IO ()
foreign import ccall unsafe "glUseProgram" glUseProgram :: GLuint -> IO ()
foreign import ccall unsafe "glGetUniformLocation" glGetUniformLocation :: GLuint -> CString -> IO GLint
foreign import ccall unsafe "glUniform1f" glUniform1f :: GLint -> CFloat -> IO ()
foreign import ccall unsafe "glUniform2f" glUniform2f :: GLint -> CFloat -> CFloat -> IO ()
foreign import ccall unsafe "glGenVertexArrays" glGenVertexArrays :: GLint -> Ptr GLuint -> IO ()
foreign import ccall unsafe "glBindVertexArray" glBindVertexArray :: GLuint -> IO ()
foreign import ccall unsafe "glDeleteVertexArrays" glDeleteVertexArrays :: GLint -> Ptr GLuint -> IO ()
foreign import ccall unsafe "glGenBuffers" glGenBuffers :: GLint -> Ptr GLuint -> IO ()
foreign import ccall unsafe "glBindBuffer" glBindBuffer :: GLenum -> GLuint -> IO ()
foreign import ccall unsafe "glDeleteBuffers" glDeleteBuffers :: GLint -> Ptr GLuint -> IO ()
foreign import ccall unsafe "glBufferData" glBufferData :: GLenum -> CPtrdiff -> Ptr CFloat -> GLenum -> IO ()
foreign import ccall unsafe "glEnableVertexAttribArray" glEnableVertexAttribArray :: GLuint -> IO ()
foreign import ccall unsafe "glVertexAttribPointer" glVertexAttribPointer :: GLuint -> GLint -> GLenum -> Word8 -> GLint -> Ptr () -> IO ()
foreign import ccall unsafe "glViewport" glViewport :: GLint -> GLint -> GLint -> GLint -> IO ()
foreign import ccall unsafe "glDrawArrays" glDrawArrays :: GLenum -> GLint -> GLint -> IO ()
foreign import ccall unsafe "glReadPixels" glReadPixels :: GLint -> GLint -> GLint -> GLint -> GLenum -> GLenum -> Ptr Word8 -> IO ()

foreign import ccall unsafe "glEnable" glEnable :: GLenum -> IO ()
foreign import ccall unsafe "glBlendColor" glBlendColor :: CFloat -> CFloat -> CFloat -> CFloat -> IO ()
foreign import ccall unsafe "glBlendFunc" glBlendFunc :: GLenum -> GLenum -> IO ()

newtype Program = Program GLuint

-- | Compile vertex and fragment shaders. Left is the compiler's complaint.
newProgram :: String -> String -> IO (Either String Program)
newProgram vertex fragment = join (newProgramInSteps vertex fragment)

-- | The same, in two steps of roughly equal length: compiling, and then the
-- action that this returns, linking.
newProgramInSteps :: String -> String -> IO (IO (Either String Program))
newProgramInSteps vertex fragment = do
  vs <- compileShader 0x8B31 vertex
  fs <- compileShader 0x8B30 fragment
  return $ do
    prog <- glCreateProgram
    glAttachShader prog vs
    glAttachShader prog fs
    glLinkProgram prog
    linked <- alloca $ \p -> glGetProgramiv prog 0x8B82 p >> peek p
    logs <- sequence [infoLog glGetShaderInfoLog vs, infoLog glGetShaderInfoLog fs, infoLog glGetProgramInfoLog prog]
    mapM_ glDeleteShader [vs, fs]
    if linked /= 0
      then return $ Right (Program prog)
      else Left (concat logs) <$ glDeleteProgram prog

generate :: (GLint -> Ptr GLuint -> IO ()) -> IO GLuint
generate f = alloca $ \p -> f 1 p >> peek p

compileShader :: GLenum -> String -> IO GLuint
compileShader ty source = do
  shader <- glCreateShader ty
  withCString source $ \s -> with s $ \ps -> glShaderSource shader 1 ps nullPtr
  glCompileShader shader
  -- Asking for the result makes the driver finish now
  _ <- alloca $ \p -> glGetShaderiv shader 0x8B81 p >> peek p
  return shader

infoLog :: (GLuint -> GLint -> Ptr GLint -> CString -> IO ()) -> GLuint -> IO String
infoLog get obj = allocaBytes size $ \buf -> do
  poke buf 0
  get obj (fromIntegral size) nullPtr buf
  peekCString buf
  where size = 4096

deleteProgram :: Program -> IO ()
deleteProgram (Program prog) = glDeleteProgram prog

-- | A triangle that covers everything. 
data Canvas = Canvas GLuint GLuint

newCanvas :: IO Canvas
newCanvas = do
  vao <- generate glGenVertexArrays
  vbo <- generate glGenBuffers
  glBindVertexArray vao
  glBindBuffer arrayBuffer vbo
  withArrayLen [-1, -1, 3, -1, -1, 3] $ \n p ->
    glBufferData arrayBuffer (fromIntegral (n * sizeOf (0 :: CFloat))) p 0x88E4
  glEnableVertexAttribArray 0
  glVertexAttribPointer 0 2 0x1406 0 0 nullPtr
  return $ Canvas vao vbo
  where arrayBuffer = 0x8892

deleteCanvas :: Canvas -> IO ()
deleteCanvas (Canvas vao vbo) = do
  with vao $ glDeleteVertexArrays 1
  with vbo $ glDeleteBuffers 1

-- | Fill a viewport of the given size, in pixels, over what is already there: an
-- opacity of 0 is invisible, and 1 hides it.
draw :: Canvas -> Program -> (Int, Int) -> Double -> [(String, Double)] -> IO ()
draw (Canvas vao _) (Program prog) (w, h) opacity uniforms = do
  -- Always blending, even if opaque, because the driver compiles the shader again
  -- when that changes.
  glEnable 0x0BE2
  glBlendColor 0 0 0 (realToFrac opacity)
  glBlendFunc 0x8003 0x8004
  glViewport 0 0 (fromIntegral w) (fromIntegral h)
  glUseProgram prog
  resolution <- location "resolution"
  glUniform2f resolution (fromIntegral w) (fromIntegral h)
  forM_ uniforms $ \(name, x) -> do
    loc <- location name
    glUniform1f loc (realToFrac x)
  glBindVertexArray vao
  glDrawArrays 4 0 3
  where location name = withCString name (glGetUniformLocation prog)

-- | What was drawn, as RGBA bytes, bottom row first.
readPixels :: (Int, Int) -> IO B.ByteString
readPixels (w, h) = B.create (w * h * 4) $
  glReadPixels 0 0 (fromIntegral w) (fromIntegral h) 0x1908 0x1401
