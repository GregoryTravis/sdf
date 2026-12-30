{-# language OverloadedStrings #-}

module Server
( runServer ) where

import qualified Data.ByteString.Lazy as LBS
import Data.ByteString (ByteString)
import qualified Data.Map as M
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Data.Text.Lazy as LT
import qualified Data.Text.Lazy.Encoding as LT
import Network.HTTP.Types (Status, notFound404, ok200)
import Network.Wai
import Network.Wai.Handler.Warp (run)

import Infinity
import Routes
import Shader
import Single

runServer :: IO ()
runServer = do
  putStrLn "http://localhost:8000/ and http://localhost:8000/infinity.html"
  run 8000 app

app :: Application
app request respond = do
  let path = T.unpack . T.drop 1 . T.decodeUtf8Lenient $ rawPathInfo request
  respond =<< M.findWithDefault (animation path) path files

-- Everything that is not an animation
files :: M.Map String (IO Response)
files = M.fromList
  [ ("function", plain <$> getShapeFunction)
  , ("infinity-main.glsl", return $ plain (infinityTemplate WebGL2))
  , ("infinity.html", file "text/html" "web/infinity.html")
  , ("render.js", file "application/javascript" "web/render.js")
  , ("twgl-full.module.js", file "application/javascript" "web/twgl-full.module.js")
  , ("favicon.ico", return $ responseLBS notFound404 [] "") ]
  where file contentType path = responseLBS ok200 [("Content-Type", contentType)] <$> LBS.readFile path
        plain = text ok200 "text/plain; charset=utf-8"

-- A named route, or a command such as /winky
animation :: String -> IO Response
animation name =
  case lookupRoute name of
    Right gen -> text ok200 html <$> (gen >>= singleHandler)
    Left explanation -> return $ text notFound404 "text/plain; charset=utf-8" ("??" ++ explanation)
  where html = "text/html; charset=utf-8"

text :: Status -> ByteString -> String -> Response
text status contentType s = responseLBS status [("Content-Type", contentType)] (LT.encodeUtf8 (LT.pack s))
